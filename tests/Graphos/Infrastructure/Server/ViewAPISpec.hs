-- | HTTP surface of the view catalog (view-catalog-api): listing, fetching,
-- traversal and symlink refusal, size bounds, malformed files, and the serve
-- access policy (origin headers, preflight, methods, Host guard, --no-api).
module Graphos.Infrastructure.Server.ViewAPISpec (spec) where

import Test.Hspec
import Control.Exception (bracket)
import Control.Monad (forM_)
import Data.Aeson (Value(..), eitherDecode, toJSON)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BSL
import Data.ByteString (ByteString)
import Data.IORef (newIORef, readIORef, writeIORef, modifyIORef)
import qualified Data.Text as T
import qualified Data.Vector as V
import Network.HTTP.Types
  ( Method, Status, ResponseHeaders, RequestHeaders, methodGet, methodPost, methodPut, methodOptions
  , status200, status400, status403, status404, status405, status413, status422
  , decodePathSegments, parseQuery )
import Network.Wai
import Network.Wai.Internal (ResponseReceived(..))
import System.Directory (createDirectoryIfMissing)
import System.Environment (lookupEnv, unsetEnv, setEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (createSymbolicLink, createNamedPipe, rename, setFileMode)
import System.Timeout (timeout)
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Data.IORef (atomicWriteIORef)

import Graphos.Domain.View (ViewLimits(..), defaultViewLimits, mkViewId)
import Graphos.Infrastructure.Server.Static (serveAppGuarded)
import Graphos.Infrastructure.Server.ViewAPI
  ( newViewCatalog, newViewCatalogWith, viewApp, readViewFile, ReadFailure(..) )
import Graphos.UseCase.Query.SliceSpec (pagingFixture)

runReq :: Application -> Method -> ByteString -> Maybe ByteString -> RequestHeaders
       -> IO (Status, ResponseHeaders, BSL.ByteString)
runReq app method path host hdrs = do
  let (rawPath, rawQuery) = BS8.break (== '?') path
      req = defaultRequest
        { requestMethod     = method
        , rawPathInfo       = rawPath
        , rawQueryString    = rawQuery
        , pathInfo          = decodePathSegments rawPath
        , queryString       = parseQuery (BS8.drop 1 rawQuery)
        , requestHeaders    = hdrs
        , requestHeaderHost = host
        }
  out <- newIORef Nothing
  _ <- app req $ \resp -> do
    let (st, hs, withStream) = responseToStream resp
    acc <- newIORef []
    withStream $ \stream -> stream (\b -> modifyIORef acc (B.toLazyByteString b :)) (pure ())
    b <- BSL.concat . reverse <$> readIORef acc
    writeIORef out (Just (st, hs, b))
    pure ResponseReceived
  readIORef out >>= maybe (fail "no response") pure

get :: Application -> ByteString -> IO (Status, ResponseHeaders, BSL.ByteString)
get app p = runReq app methodGet p Nothing []

field :: T.Text -> Value -> Maybe Value
field k (Object o) = KM.lookup (Key.fromText k) o
field _ _ = Nothing

decodeV :: BSL.ByteString -> Value
decodeV b = either (error . ("not JSON: " <>)) id (eitherDecode b)

ids :: Value -> [Maybe Value]
ids v = case field "views" v of
  Just (Array a) -> map (field "id") (V.toList a)
  _ -> []

withEnvUnset :: String -> IO a -> IO a
withEnvUnset k act = bracket (lookupEnv k <* unsetEnv k) (maybe (pure ()) (setEnv k)) (const act)

-- | A served directory with a views/ sub-directory, written by @setup@.
withViews :: (FilePath -> IO ()) -> (FilePath -> Application -> IO a) -> IO a
withViews setup k = withSystemTempDirectory "graphos-views" $ \dir -> do
  let views = dir </> "views"
  createDirectoryIfMissing True views
  setup views
  cat <- newViewCatalog views
  k dir (viewApp cat)

visA, cyB :: String
visA = "{\"title\":\"Alpha\",\"nodes\":[{\"id\":\"x\"},{\"id\":\"y\"},{\"id\":\"z\"}],\"edges\":[{\"from\":\"x\",\"to\":\"y\"},{\"from\":\"y\",\"to\":\"z\"}]}"
cyB = "{\"elements\":[{\"data\":{\"id\":\"a\"}},{\"data\":{\"id\":\"b\"}},{\"data\":{\"source\":\"a\",\"target\":\"b\"}}]}"

spec :: Spec
spec = around_ (withEnvUnset "GRAPHOS_SERVE_ALLOWED_ORIGINS") $ describe "view catalog API" $ do
  describe "GET /api/views" $ do
    it "lists views with titles and counts, sorted by id" $
      withViews (\v -> writeFile (v </> "b.json") cyB >> writeFile (v </> "a.json") visA) $ \_ app -> do
        (st, hs, body) <- get app "/api/views"
        st `shouldBe` status200
        lookup "Content-Type" hs `shouldBe` Just "application/json; charset=utf-8"
        let v = decodeV body
        ids v `shouldBe` [Just (String "a"), Just (String "b")]
        Just (Array a) <- pure (field "views" v)
        [ea, eb] <- pure (V.toList a)
        (field "title" ea, field "nodes" ea, field "edges" ea, field "source" ea)
          `shouldBe` (Just (String "Alpha"), Just (toJSON (3 :: Int)), Just (toJSON (2 :: Int)), Just (String "views/a.json"))
        (field "title" eb, field "nodes" eb, field "edges" eb, field "valid" eb)
          `shouldBe` (Just (String "b"), Just (toJSON (2 :: Int)), Just (toJSON (1 :: Int)), Just (Bool True))
        field "truncated" v `shouldBe` Just (Bool False)

    it "lists a malformed file as invalid with its error" $
      withViews (\v -> writeFile (v </> "broken.json") "{\"nodes\": [") $ \_ app -> do
        (_, _, body) <- get app "/api/views"
        Just (Array a) <- pure (field "views" (decodeV body))
        [e] <- pure (V.toList a)
        field "valid" e `shouldBe` Just (Bool False)
        field "nodes" e `shouldBe` Nothing
        fmap (\case String m -> "not valid JSON" `T.isInfixOf` m; _ -> False) (field "error" e) `shouldBe` Just True

    it "answers an empty catalog when views/ does not exist" $
      withSystemTempDirectory "graphos-noviews" $ \dir -> do
        cat <- newViewCatalog (dir </> "views")
        (st, _, body) <- get (viewApp cat) "/api/views"
        st `shouldBe` status200
        field "views" (decodeV body) `shouldBe` Just (Array V.empty)

    it "lists only regular files with valid names directly inside views/" $
      withViews (\v -> do
          writeFile (v </> "ok.json") visA
          writeFile (v </> "target.txt") visA
          createSymbolicLink (v </> "target.txt") (v </> "link.json")
          writeFile (v </> ".hidden.json") visA
          writeFile (v </> "notes.txt") visA
          createDirectoryIfMissing True (v </> "sub")
          writeFile (v </> "sub" </> "x.json") visA
          createDirectoryIfMissing True (v </> "dir.json")) $ \_ app -> do
        (_, _, body) <- get app "/api/views"
        ids (decodeV body) `shouldBe` [Just (String "ok")]

    it "refreshes a summary when the file changes" $
      withViews (\v -> writeFile (v </> "a.json") visA) $ \dir app -> do
        _ <- get app "/api/views"
        writeFile (dir </> "views" </> "a.json") "{\"nodes\":[{\"id\":\"only\"}]}"
        (_, _, body) <- get app "/api/views"
        Just (Array a) <- pure (field "views" (decodeV body))
        map (field "nodes") (V.toList a) `shouldBe` [Just (toJSON (1 :: Int))]

  describe "GET /api/view" $ do
    it "returns a canonical view" $
      withViews (\v -> writeFile (v </> "a.json") visA) $ \_ app -> do
        (st, _, body) <- get app "/api/view?id=a"
        st `shouldBe` status200
        let v = decodeV body
        field "title" v `shouldBe` Just (String "Alpha")
        field "id" v `shouldBe` Just (String "a")

    it "returns a Cytoscape.js file in the canonical shape with defaults" $
      withViews (\v -> writeFile (v </> "b.json") cyB) $ \_ app -> do
        (st, _, body) <- get app "/api/view?id=b"
        st `shouldBe` status200
        let v = decodeV body
        field "elements" v `shouldBe` Nothing
        Just (Array ns) <- pure (field "nodes" v)
        map (field "label") (V.toList ns) `shouldBe` [Just (String "a"), Just (String "b")]
        Just (Array es) <- pure (field "edges" v)
        map (\e -> (field "from" e, field "to" e, field "relation" e)) (V.toList es)
          `shouldBe` [(Just (String "a"), Just (String "b"), Just (String "related"))]

    it "refuses traversal identifiers with 400 without reading outside views/" $
      withViews (\v -> writeFile (v </> "a.json") visA) $ \dir app -> do
        writeFile (dir </> "graph.json") visA
        forM_ [ "/api/view?id=../graph", "/api/view?id=%2e%2e%2fgraph", "/api/view?id=/etc/passwd"
              , "/api/view?id=a%2Fb", "/api/view?id=..", "/api/view?id=.hidden", "/api/view?id="
              , "/api/view?id=%00a", "/api/view" ] $ \p -> do
          (st, _, body) <- get app p
          (p, st) `shouldBe` (p, status400)
          field "nodes" (decodeV body) `shouldBe` Nothing

    it "refuses a symbolic link escaping views/ with 404" $
      withViews (const (pure ())) $ \dir app -> do
        writeFile (dir </> "secret.json") visA
        createSymbolicLink (dir </> "secret.json") (dir </> "views" </> "leak.json")
        (st, _, body) <- get app "/api/view?id=leak"
        st `shouldBe` status404
        BS8.unpack (BSL.toStrict body) `shouldNotContain` "Alpha"

    it "refuses a symbolic link even to a file inside views/" $
      withViews (\v -> writeFile (v </> "real.json") visA >> createSymbolicLink (v </> "real.json") (v </> "alias.json")) $ \_ app -> do
        (st, _, _) <- get app "/api/view?id=alias"
        st `shouldBe` status404

    it "refuses, on the descriptor itself, a symbolic link present at open time" $
      withViews (const (pure ())) $ \dir _ -> do
        writeFile (dir </> "secret.json") visA
        createSymbolicLink (dir </> "secret.json") (dir </> "views" </> "leak.json")
        Just vid <- pure (mkViewId "leak")
        r <- readViewFile (8 * 1024 * 1024) (dir </> "views") vid
        fmap snd r `shouldBe` Left NotAView

    it "refuses a FIFO without blocking" $
      withViews (\v -> createNamedPipe (v </> "fifo.json") 0o600) $ \_ app -> do
        r <- timeout 5000000 (get app "/api/view?id=fifo")
        fmap (\(st, _, _) -> st) r `shouldBe` Just status404
        c <- timeout 5000000 (get app "/api/views")
        fmap (\(_, _, b) -> ids (decodeV b)) c `shouldBe` Just []

    it "never serves a symlink target while the entry is swapped under it" $
      withViews (const (pure ())) $ \dir app -> do
        let views = dir </> "views"
            secret = "{\"title\":\"SECRET-TARGET\",\"nodes\":[{\"id\":\"s\"}]}"
        writeFile (dir </> "secret.json") secret
        writeFile (views </> "race.json") visA
        stop <- newIORef False
        done <- newEmptyMVar
        _ <- forkIO $ do
          let loop i = do
                halt <- readIORef stop
                if halt then putMVar done () else do
                  if even (i :: Int)
                    then writeFile (views </> "reg.tmp") visA >> rename (views </> "reg.tmp") (views </> "race.json")
                    else createSymbolicLink (dir </> "secret.json") (views </> "lnk.tmp") >> rename (views </> "lnk.tmp") (views </> "race.json")
                  loop (i + 1)
          loop 0
        bodies <- mapM (const (get app "/api/view?id=race")) [1 .. 2000 :: Int]
        catBodies <- mapM (const (get app "/api/views")) [1 .. 50 :: Int]
        atomicWriteIORef stop True
        takeMVar done
        let leaked = [ () | (_, _, b) <- bodies ++ catBodies, "SECRET-TARGET" `BS8.isInfixOf` BSL.toStrict b ]
        length leaked `shouldBe` 0

    it "reports an unreadable file with a fixed message, no path" $
      withViews (\v -> writeFile (v </> "locked.json") visA >> setFileMode (v </> "locked.json") 0) $ \dir app -> do
        (_, _, body) <- get app "/api/views"
        let txt = BS8.unpack (BSL.toStrict body)
        txt `shouldNotContain` dir
        txt `shouldNotContain` "permission"

    it "re-reads a catalogued file after a chmod (ctime in the cache key)" $
      withViews (\v -> writeFile (v </> "a.json") visA) $ \dir app -> do
        (_, _, b1) <- get app "/api/views"
        Just (Array a1) <- pure (field "views" (decodeV b1))
        map (field "valid") (V.toList a1) `shouldBe` [Just (Bool True)]
        setFileMode (dir </> "views" </> "a.json") 0
        (_, _, b2) <- get app "/api/views"
        Just (Array a2) <- pure (field "views" (decodeV b2))
        map (field "valid") (V.toList a2) `shouldBe` [Just (Bool False)]

    it "sets nosniff on JSON responses" $
      withViews (const (pure ())) $ \_ app -> do
        (_, hs, _) <- get app "/api/views"
        lookup "X-Content-Type-Options" hs `shouldBe` Just "nosniff"

    it "answers 404 for an unknown id" $
      withViews (const (pure ())) $ \_ app -> do
        (st, _, body) <- get app "/api/view?id=nope"
        st `shouldBe` status404
        field "id" (decodeV body) `shouldBe` Just (String "nope")

    it "refuses an oversize file with 413 naming the limit (default 8 MiB)" $
      withViews (\v -> writeFile (v </> "big.json") ("{\"nodes\":[{\"id\":\"" <> replicate (8 * 1024 * 1024) 'a' <> "\"}]}")) $ \_ app -> do
        (st, _, body) <- get app "/api/view?id=big"
        st `shouldBe` status413
        field "limit_bytes" (decodeV body) `shouldBe` Just (toJSON (8388608 :: Int))
        -- the catalog lists it as invalid without counts
        (_, _, cat) <- get app "/api/views"
        Just (Array a) <- pure (field "views" (decodeV cat))
        map (field "valid") (V.toList a) `shouldBe` [Just (Bool False)]

    it "honours a configured byte limit" $
      withSystemTempDirectory "graphos-views-lim" $ \dir -> do
        createDirectoryIfMissing True (dir </> "views")
        writeFile (dir </> "views" </> "a.json") visA
        cat <- newViewCatalogWith defaultViewLimits { vlMaxBytes = 32 } (dir </> "views")
        (st, _, _) <- get (viewApp cat) "/api/view?id=a"
        st `shouldBe` status413

    it "refuses a malformed file with 422 and a positioned message" $
      withViews (\v -> writeFile (v </> "bad.json") "{\"nodes\":[{\"id\":\"a\"}],\"edges\":[{\"from\":\"a\",\"to\":\"ghost\"}]}") $ \_ app -> do
        (st, _, body) <- get app "/api/view?id=bad"
        st `shouldBe` status422
        case field "error" (decodeV body) of
          Just (String m) -> do
            m `shouldSatisfy` T.isInfixOf "edges[0].to"
            m `shouldSatisfy` T.isInfixOf "ghost"
          other -> expectationFailure (show other)

    it "refuses deep nesting with 422" $
      withViews (\v -> writeFile (v </> "deep.json") ("{\"nodes\":[{\"id\":\"a\",\"x\":" <> replicate 65 '[' <> replicate 65 ']' <> "}]}")) $ \_ app -> do
        (st, _, _) <- get app "/api/view?id=deep"
        st `shouldBe` status422

  describe "access policy" $ do
    it "gives a refused origin no allow-origin header, with Vary: Origin" $
      withViews (\v -> writeFile (v </> "a.json") visA) $ \_ app ->
        forM_ ["/api/views", "/api/view?id=a", "/api/view?id=nope"] $ \p -> do
          (_, hs, _) <- runReq app methodGet p Nothing [("Origin", "https://evil.example")]
          lookup "Access-Control-Allow-Origin" hs `shouldBe` Nothing
          lookup "Vary" hs `shouldBe` Just "Origin"

    it "echoes a loopback origin" $
      withViews (\v -> writeFile (v </> "a.json") visA) $ \_ app -> do
        (st, hs, _) <- runReq app methodGet "/api/view?id=a" Nothing [("Origin", "http://localhost:5173")]
        st `shouldBe` status200
        lookup "Access-Control-Allow-Origin" hs `shouldBe` Just "http://localhost:5173"
        lookup "Content-Type" hs `shouldBe` Just "application/json; charset=utf-8"

    it "answers a preflight from a refused origin with 403" $
      withViews (const (pure ())) $ \_ app -> do
        (st, hs, _) <- runReq app methodOptions "/api/views" Nothing [("Origin", "https://evil.example")]
        st `shouldBe` status403
        lookup "Access-Control-Allow-Origin" hs `shouldBe` Nothing
        (st', _, _) <- runReq app methodOptions "/api/views" Nothing [("Origin", "http://127.0.0.1:8090")]
        st' `shouldBe` status200

    it "refuses writes with 405" $
      withViews (const (pure ())) $ \_ app ->
        forM_ [(methodPost, "/api/views"), (methodPut, "/api/view?id=a")] $ \(m, p) -> do
          (st, _, _) <- runReq app m p Nothing []
          st `shouldBe` status405

  describe "through graphos serve (serveAppGuarded)" $ do
    let withServe noApi k = withSystemTempDirectory "graphos-serve-views" $ \dir -> do
          createDirectoryIfMissing True (dir </> "views")
          writeFile (dir </> "views" </> "a.json") visA
          writeFile (dir </> "graph.json") "{}"
          ref <- newIORef pagingFixture
          cat <- newViewCatalog (dir </> "views")
          k (serveAppGuarded "127.0.0.1" dir Nothing (dir </> "graph.json") ref cat False noApi)
    it "serves the view routes on the default port" $ withServe False $ \app -> do
      (st, _, body) <- runReq app methodGet "/api/views" (Just "localhost:8080") []
      st `shouldBe` status200
      ids (decodeV body) `shouldBe` [Just (String "a")]
    it "refuses a rebinding Host before the view routes run" $ withServe False $ \app ->
      forM_ ["/api/views", "/api/view?id=a"] $ \p -> do
        (st, _, _) <- runReq app methodGet p (Just "attacker.example:8080") []
        (p, st) `shouldBe` (p, status403)
    it "answers 404 under --no-api" $ withServe True $ \app -> do
      (st, _, _) <- runReq app methodGet "/api/views" (Just "localhost:8080") []
      st `shouldBe` status404
