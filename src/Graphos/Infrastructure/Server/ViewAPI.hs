-- | View catalog endpoints of @graphos serve@ (view-catalog-api):
--
-- * @GET /api/views@ — the views of @<dir>/views/@ with counts or errors.
-- * @GET /api/view?id=<id>@ — one view, normalized to the canonical shape.
--
-- Safety (design D2, D3, D5): an identifier is validated by
-- 'Graphos.Domain.View.mkViewId' before any path is built; a view must be a
-- regular file (@lstat@, so symbolic links are refused whatever their target)
-- whose canonical path lies inside the canonical views directory; files are
-- size-checked before they are read and read at most one byte past the
-- limit. Both routes are reads: they follow the read origin policy of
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
  , resolveViewFile
  , ViewFile(..)
  ) where

import Control.Exception (IOException, try)
import Data.Aeson (Value, ToJSON(..), encode, object, (.=))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (POSIXTime)
import Network.HTTP.Types
  ( Status, status200, status400, status404, status405, status413, status422
  , hContentType, methodGet, methodOptions )
import Network.Wai
import System.Directory (canonicalizePath, doesDirectoryExist, listDirectory)
import System.FilePath ((</>), isAbsolute, makeRelative, splitDirectories, takeExtension, dropExtension)
import System.IO (IOMode(ReadMode), withBinaryFile)
import System.Posix.Files (FileStatus, getSymbolicLinkStatus, isRegularFile, fileSize, modificationTimeHiRes)

import Graphos.Domain.View
import Graphos.UseCase.IngestView
import Graphos.Infrastructure.Server.OriginPolicy (RequestPolicy(..), requestPolicy, rewriteOriginHeaders)
import Graphos.Infrastructure.Server.QueryAPI (preflightResponse)

-- | The views directory, its bounds and the catalog summary cache keyed by
-- file name, invalidated when the size or modification time changes.
data ViewCatalog = ViewCatalog
  { vcDir    :: FilePath
  , vcLimits :: ViewLimits
  , vcCache  :: IORef (Map.Map ViewId (Integer, POSIXTime, ViewSummary))
  }

-- | The views directory of a served output directory.
viewsDirFor :: FilePath -> FilePath
viewsDirFor dir = dir </> "views"

newViewCatalog :: FilePath -> IO ViewCatalog
newViewCatalog dir = newViewCatalogWith defaultViewLimits dir

newViewCatalogWith :: ViewLimits -> FilePath -> IO ViewCatalog
newViewCatalogWith lim dir = ViewCatalog dir lim <$> newIORef Map.empty

-- | Whether a request path belongs to this module.
isViewRoute :: [Text] -> Bool
isViewRoute = \case
  ["api", "views"] -> True
  ["api", "view"]  -> True
  _                -> False

-- | A resolved view file: canonical path, size in bytes, modification time.
data ViewFile = ViewFile
  { vfPath  :: FilePath
  , vfSize  :: Integer
  , vfMTime :: POSIXTime
  } deriving (Eq, Show)

-- | Resolve an identifier to a view file. 'Nothing' when the entry is
-- absent, is not a regular file (symbolic links included), or resolves
-- outside the views directory.
resolveViewFile :: FilePath -> ViewId -> IO (Maybe ViewFile)
resolveViewFile dir vid = do
  let path = dir </> (T.unpack (viewIdText vid) <> ".json")
  stE <- try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus)
  case stE of
    Left _ -> pure Nothing
    Right st
      | not (isRegularFile st) -> pure Nothing
      | otherwise -> do
          canon <- try ((,) <$> canonicalizePath dir <*> canonicalizePath path) :: IO (Either IOException (FilePath, FilePath))
          pure $ case canon of
            Right (cDir, cPath) | inside cDir cPath ->
              Just (ViewFile cPath (fromIntegral (fileSize st)) (modificationTimeHiRes st))
            _ -> Nothing
  where
    inside root p =
      let rel = makeRelative root p
      in not (isAbsolute rel) && case splitDirectories rel of
           [_] -> True     -- directly inside, no sub-directory
           _   -> False

-- | The views of a directory, sorted by identifier: entries named
-- @<valid id>.json@ that resolve to regular files inside the directory.
listViewFiles :: FilePath -> IO [(ViewId, ViewFile)]
listViewFiles dir = do
  exists <- doesDirectoryExist dir
  if not exists then pure [] else do
    namesE <- try (listDirectory dir) :: IO (Either IOException [FilePath])
    let names = either (const []) sort namesE
        ids = catMaybes
          [ mkViewId (T.pack stem)
          | name <- names
          , takeExtension name == ".json"
          , let stem = dropExtension name
          , stem <> ".json" == name
          ]
    resolved <- mapM (\vid -> fmap ((,) vid) <$> resolveViewFile dir vid) (sort ids)
    pure (catMaybes resolved)

-- | Read at most @limit + 1@ bytes: 'Left' the observed size when the file
-- is larger than the limit (it may have grown since it was stat'ed).
readBounded :: Int -> FilePath -> IO (Either Int BS.ByteString)
readBounded limit path = withBinaryFile path ReadMode $ \h -> do
  bytes <- BS.hGet h (limit + 1)
  pure (if BS.length bytes > limit then Left (BS.length bytes) else Right bytes)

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

-- | @GET /api/views@. At most 'catalogLimit' + 1 files are summarized (the
-- extra one only tells @truncated@); unchanged files come from the cache.
handleCatalog :: ViewCatalog -> IO Response
handleCatalog cat = do
  files <- listViewFiles (vcDir cat)
  cache <- readIORef (vcCache cat)
  let considered = take (catalogLimit + 1) files
  entries <- mapM (summarize cache) considered
  writeIORef (vcCache cat) (Map.fromList [ (vid, e) | (vid, e) <- entries ])
  -- 'catalogJSON' sees at most limit + 1 summaries, enough to report
  -- @truncated@ without decoding the rest.
  pure $ jsonResponse status200 (catalogJSON [ s | (_, (_, _, s)) <- entries ])
  where
    lim = vcLimits cat
    summarize cache (vid, vf) = case Map.lookup vid cache of
      Just hit@(size, mtime, _) | size == vfSize vf && mtime == vfMTime vf -> pure (vid, hit)
      _ -> do
        summary <- summarizeFile vid vf
        pure (vid, (vfSize vf, vfMTime vf, summary))
    summarizeFile vid vf
      | vfSize vf > fromIntegral (vlMaxBytes lim) =
          pure (summarizeView vid (vfSize vf) (Left (ViewTooLarge (fromIntegral (vfSize vf)) (vlMaxBytes lim))))
      | otherwise = do
          r <- try (readBounded (vlMaxBytes lim) (vfPath vf)) :: IO (Either IOException (Either Int BS.ByteString))
          pure $ case r of
            Left e -> summarizeView vid (vfSize vf) (Left (ViewMalformed ("the view file cannot be read: " <> T.pack (show e))))
            Right (Left n) -> summarizeView vid (fromIntegral n) (Left (ViewTooLarge n (vlMaxBytes lim)))
            Right (Right bytes) -> summarizeViewBytes lim vid bytes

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
      mFile <- resolveViewFile (vcDir cat) vid
      case mFile of
        Nothing -> pure $ jsonResponse status404 (viewErrorJSON "no view with this id" (Just idText))
        Just vf
          | vfSize vf > fromIntegral (vlMaxBytes lim) ->
              pure (tooLarge idText (fromIntegral (vfSize vf)))
          | otherwise -> do
              r <- try (readBounded (vlMaxBytes lim) (vfPath vf)) :: IO (Either IOException (Either Int BS.ByteString))
              pure $ case r of
                Left _ -> jsonResponse status404 (viewErrorJSON "no view with this id" (Just idText))
                Right (Left n) -> tooLarge idText n
                Right (Right bytes) -> case normalizeView lim vid bytes of
                  Right g -> jsonResponse status200 (toJSON g)
                  Left (ViewTooLarge n _) -> tooLarge idText n
                  Left err -> jsonResponse status422 (viewErrorJSON (viewErrorMessage err) (Just idText))
    tooLarge idText n = jsonResponse status413 $ object
      [ "error" .= viewErrorMessage (ViewTooLarge n (vlMaxBytes lim))
      , "id" .= idText
      , "limit_bytes" .= vlMaxBytes lim
      ]

jsonResponse :: Status -> Value -> Response
jsonResponse st v = responseLBS st [(hContentType, "application/json; charset=utf-8")] (encode v)

textResponse :: Status -> BSL.ByteString -> Response
textResponse st = responseLBS st [(hContentType, "text/plain; charset=utf-8")]
