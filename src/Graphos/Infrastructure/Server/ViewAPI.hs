-- | View catalog endpoints of @graphos serve@ (view-catalog-api):
--
-- * @GET /api/views@ — the views of @<dir>/views/@ with counts or errors.
-- * @GET /api/view?id=<id>@ — one view, normalized to the canonical shape.
--
-- Safety (design D2, D3, D5): an identifier is validated by
-- 'Graphos.Domain.View.mkViewId' before any path is built, so the file name
-- has no separator and the file is directly inside the views directory.
-- Content is only ever read through 'readViewFile', which opens the file with
-- @O_NOFOLLOW | O_NONBLOCK@ and checks the opened descriptor ('getFdStatus'):
-- a symbolic link swapped in after a listing is refused by the kernel, a FIFO
-- cannot block the open and is refused as not regular, and the size is
-- checked on the descriptor before at most @limit + 1@ bytes are read from
-- it. No check-then-open race remains. Error bodies carry fixed messages,
-- never an exception text or a file system path.
--
-- Both routes are reads: they follow the read origin policy of
-- "Graphos.Infrastructure.Server.OriginPolicy" and sit behind the Host guard
-- of 'Graphos.Infrastructure.Server.Static.serveAppGuarded'.
module Graphos.Infrastructure.Server.ViewAPI
  ( ViewCatalog
  , newViewCatalog
  , newViewCatalogWith
  , viewsDirFor
  , isViewRoute
  , viewApp
  , listViewFiles
  , readViewFile
  , ReadFailure(..)
  , FileMeta(..)
  ) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.QSem (QSem, newQSem, waitQSem, signalQSem)
import Control.Exception (IOException, bracket, bracket_, evaluate, try)
import Data.Aeson (Value, ToJSON(..), encode, object, (.=))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (POSIXTime)
import Network.HTTP.Types
  ( Status, Header, status200, status400, status404, status405, status413, status422
  , hContentType, methodGet, methodOptions )
import Network.Wai
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath ((</>), takeExtension, dropExtension)
import System.IO (hClose, hSetBinaryMode)
import System.Posix.Files
  ( FileStatus, getFdStatus, getSymbolicLinkStatus, isRegularFile, fileSize, fileID
  , modificationTimeHiRes, statusChangeTimeHiRes )
import System.Posix.IO
  ( OpenMode(ReadOnly), OpenFileFlags(..), defaultFileFlags, openFd, fdToHandle, closeFd )
import System.Posix.Types (Fd)

import Graphos.Domain.View
import Graphos.UseCase.IngestView
import Graphos.Infrastructure.Server.OriginPolicy (RequestPolicy(..), requestPolicy, rewriteOriginHeaders)
import Graphos.Infrastructure.Server.QueryAPI (preflightResponse)

-- | The views directory, its bounds, the catalog summary cache keyed by
-- identifier (invalidated when the size or modification time changes), and
-- a lock so concurrent catalog requests never decode files concurrently.
data ViewCatalog = ViewCatalog
  { vcDir    :: FilePath
  , vcLimits :: ViewLimits
  , vcCache  :: IORef (Map.Map ViewId (FileMeta, ViewSummary))
  , vcScan   :: MVar ()
  , vcReads  :: QSem      -- ^ at most 'maxConcurrentReads' @/api/view@ reads at once
  }

-- | Concurrent @/api/view@ reads (each holds up to one file of the limit).
maxConcurrentReads :: Int
maxConcurrentReads = 4

-- | The views directory of a served output directory.
viewsDirFor :: FilePath -> FilePath
viewsDirFor dir = dir </> "views"

newViewCatalog :: FilePath -> IO ViewCatalog
newViewCatalog = newViewCatalogWith defaultViewLimits

newViewCatalogWith :: ViewLimits -> FilePath -> IO ViewCatalog
newViewCatalogWith lim dir =
  ViewCatalog dir lim <$> newIORef Map.empty <*> newMVar () <*> newQSem maxConcurrentReads

-- | Whether a request path belongs to this module.
isViewRoute :: [Text] -> Bool
isViewRoute = \case
  ["api", "views"] -> True
  ["api", "view"]  -> True
  _                -> False

-- ───────────────────────────────────────────────
-- File access
-- ───────────────────────────────────────────────

-- | Size and modification time of a view file.
data FileMeta = FileMeta
  { fmSize  :: !Integer
  , fmMTime :: !POSIXTime
  , fmCTime :: !POSIXTime   -- ^ status change: a chmod or chown invalidates the entry
  , fmInode :: !Integer     -- ^ a replacement by rename invalidates it too
  } deriving (Eq, Show)

metaOf :: FileStatus -> FileMeta
metaOf st = FileMeta (fromIntegral (fileSize st)) (modificationTimeHiRes st)
                     (statusChangeTimeHiRes st) (fromIntegral (fileID st))

-- | Why a view file could not be read. 'NotAView' covers absence, symbolic
-- links, FIFOs, directories and any other non-regular file alike, so the
-- API cannot be used to probe the file system.
data ReadFailure
  = NotAView
  | FileTooLarge !Int
  deriving (Eq, Show)

viewPath :: FilePath -> ViewId -> FilePath
viewPath dir vid = dir </> (T.unpack (viewIdText vid) <> ".json")

-- | Open a view file without following a symbolic link and without blocking,
-- check the opened descriptor, and read at most @limit + 1@ bytes from it.
readViewFile :: Int -> FilePath -> ViewId -> IO (Either ReadFailure (FileMeta, BS.ByteString))
readViewFile limit dir vid = do
  opened <- try (openFd (viewPath dir vid) ReadOnly defaultFileFlags { nofollow = True, nonBlock = True })
              :: IO (Either IOException Fd)
  case opened of
    Left _ -> pure (Left NotAView)
    Right fd -> do
      stE <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
      case stE of
        Left _ -> closeFd fd >> pure (Left NotAView)
        Right st
          | not (isRegularFile st) -> closeFd fd >> pure (Left NotAView)
          | fromIntegral (fileSize st) > limit -> closeFd fd >> pure (Left (FileTooLarge (fromIntegral (fileSize st))))
          | otherwise -> do
              let meta = metaOf st
                  -- Read the stat'ed size plus one byte: a file that grew
                  -- meanwhile shows as longer, and is refused past the limit.
                  want = min limit (fromIntegral (fileSize st)) + 1
              r <- try (bracket (fdToHandle fd) hClose $ \h -> do
                     hSetBinaryMode h True
                     BS.hGet h want) :: IO (Either IOException BS.ByteString)
              pure $ case r of
                Left _ -> Left NotAView
                Right bytes
                  | BS.length bytes > limit -> Left (FileTooLarge (BS.length bytes))
                  | otherwise -> Right (meta, bytes)

-- | The candidate views of a directory, sorted by identifier, at most
-- @cap@ of them, and whether more valid names exist. Names are filtered and
-- capped before any per-entry system call; each kept entry is then
-- @lstat@'ed (no content read) and kept only when it is a regular file, so
-- non-regular entries are dropped after the cap (design D4).
listViewFiles :: Int -> FilePath -> IO ([(ViewId, FileMeta)], Bool)
listViewFiles cap dir = do
  exists <- doesDirectoryExist dir
  if not exists then pure ([], False) else do
    namesE <- try (listDirectory dir) :: IO (Either IOException [FilePath])
    let ids = sort $ mapMaybe idOf (either (const []) id namesE)
        (kept, rest) = splitAt cap ids
    metas <- mapM (\vid -> fmap ((,) vid) <$> lstatMeta vid) kept
    pure ([ m | Just m <- metas ], not (null rest))
  where
    idOf name
      | takeExtension name == ".json"
      , let stem = dropExtension name
      , stem <> ".json" == name = mkViewId (T.pack stem)
      | otherwise = Nothing
    lstatMeta vid = do
      stE <- try (getSymbolicLinkStatus (viewPath dir vid)) :: IO (Either IOException FileStatus)
      pure $ case stE of
        Right st | isRegularFile st -> Just (metaOf st)
        _ -> Nothing

-- ───────────────────────────────────────────────
-- Application
-- ───────────────────────────────────────────────

viewApp :: ViewCatalog -> Application
viewApp cat req respond = do
  RequestPolicy origin readHeaders <- requestPolicy req
  let respondRead = respond . mapResponseHeaders (rewriteOriginHeaders readHeaders)
      method = requestMethod req
  if method == methodOptions
    then respond (preflightResponse origin)
    else if method /= methodGet
      then respondRead (textResponse status405 "Method not allowed")
      else case pathInfo req of
        ["api", "views"] -> handleCatalog cat >>= respondRead
        ["api", "view"]  -> handleView cat req >>= respondRead
        _                -> respondRead (textResponse status404 "Not found")

-- | @GET /api/views@. At most 'catalogLimit' + 1 files are considered;
-- unchanged files come from the cache. Summaries are forced before they are
-- cached, so no decoded view outlives its summary, and cold scans run one at
-- a time.
handleCatalog :: ViewCatalog -> IO Response
handleCatalog cat = withMVar (vcScan cat) $ \() -> do
  (files, more) <- listViewFiles (catalogLimit + 1) (vcDir cat)
  cache <- readIORef (vcCache cat)
  entries <- mapM (summarize cache) files
  writeIORef (vcCache cat) (Map.fromList entries)
  pure $ jsonResponse status200 (catalogJSON more [ s | (_, (_, s)) <- entries ])
  where
    lim = vcLimits cat
    summarize cache (vid, meta) = case Map.lookup vid cache of
      Just hit@(m, _) | m == meta -> pure (vid, hit)
      _ -> do
        r <- readViewFile (vlMaxBytes lim) (vcDir cat) vid
        summary <- evaluate $ case r of
          Left NotAView -> summarizeView vid (fmSize meta) (Left (ViewMalformed "the view file cannot be read as a regular file"))
          Left (FileTooLarge n) -> summarizeView vid (fromIntegral n) (Left (ViewTooLarge n (vlMaxBytes lim)))
          Right (_, bytes) -> summarizeViewBytes lim vid bytes
        pure (vid, (meta, summary))

-- | @GET /api/view?id=<id>@.
handleView :: ViewCatalog -> Request -> IO Response
handleView cat req =
  case lookup "id" (queryString req) of
    Just (Just raw) -> case TE.decodeUtf8' raw of
      Right t | Just vid <- mkViewId t -> fetch vid
      Right t -> pure (badId (Just t))
      Left _  -> pure (badId Nothing)
    _ -> pure $ jsonResponse status400 (viewErrorJSON "missing id parameter: use /api/view?id=<view id>" Nothing)
  where
    lim = vcLimits cat
    badId mt = jsonResponse status400 $ viewErrorJSON
      ("invalid view id: an id is 1 to " <> T.pack (show viewIdMaxLength)
       <> " characters of A-Z a-z 0-9 . _ - starting with a letter or digit, without \"..\"")
      (T.take 200 <$> mt)
    fetch vid = do
      let idText = viewIdText vid
      r <- bracket_ (waitQSem (vcReads cat)) (signalQSem (vcReads cat)) $ do
        res <- readViewFile (vlMaxBytes lim) (vcDir cat) vid
        -- normalize inside the slot so decoding is bounded by it too
        case res of
          Left failure -> pure (Left failure)
          Right (_, bytes) -> Right <$> evaluate (normalizeView lim vid bytes)
      pure $ case r of
        Left NotAView -> jsonResponse status404 (viewErrorJSON "no view with this id" (Just idText))
        Left (FileTooLarge n) -> tooLarge idText n
        Right normalized -> case normalized of
          Right g -> jsonResponse status200 (toJSON g)
          Left (ViewTooLarge n _) -> tooLarge idText n
          Left err -> jsonResponse status422 (viewErrorJSON (viewErrorMessage err) (Just idText))
    tooLarge idText n = jsonResponse status413 $ object
      [ "error" .= viewErrorMessage (ViewTooLarge n (vlMaxBytes lim))
      , "id" .= idText
      , "limit_bytes" .= vlMaxBytes lim
      ]

noSniff :: Header
noSniff = ("X-Content-Type-Options", "nosniff")

jsonResponse :: Status -> Value -> Response
jsonResponse st v = responseLBS st [(hContentType, "application/json; charset=utf-8"), noSniff] (encode v)

textResponse :: Status -> BSL.ByteString -> Response
textResponse st = responseLBS st [(hContentType, "text/plain; charset=utf-8"), noSniff]
