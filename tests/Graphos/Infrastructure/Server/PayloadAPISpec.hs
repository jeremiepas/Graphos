{-# LANGUAGE OverloadedStrings #-}
-- | @GET /api/payload@ (openspec change viewer-remote-payload): the interned
-- viewer payload a remote-mode graph.html boots from, served as a read on the
-- shared API app (origin policy, 405), refused before any build to
-- cross-site and refused-origin requests and above a size estimate, and
-- built one at a time.
module Graphos.Infrastructure.Server.PayloadAPISpec (spec) where

import Test.Hspec
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (bracket)
import Data.Aeson (Value(..), eitherDecode)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BSL
import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.IORef (newIORef, readIORef, writeIORef, modifyIORef)
import Data.List (sort)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Types
  ( Method, Status, ResponseHeaders, RequestHeaders, methodGet, methodPost
  , status200, status403, status405, status413, status503, decodePathSegments, parseQuery )
import Network.Wai
import Network.Wai.Internal (ResponseReceived(..))
import System.Directory (makeAbsolute)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

import Graphos.Domain.Types
import Graphos.Domain.Config (defaultOtelConfig)
import Graphos.Infrastructure.Export.HTML (payloadBytesEstimate, convertAggregate)
import Graphos.Infrastructure.Logging (LogLevel(..))
import Graphos.Infrastructure.Observability.SDK (initObservability, ObservabilityEnv(..))
import Graphos.Infrastructure.Server.QueryAPI (apiApp)
import Graphos.Infrastructure.Server.PayloadAPI
  ( PayloadRequest(..), newPayloadGate, handleViewerPayloadWith )
import Graphos.Infrastructure.Wiring (productionAppEnvWithConfig)
import Graphos.UseCase.Load (LoadResult(..), loadGraphFromFile)
import Graphos.UseCase.Pipeline (runPipeline)
import Graphos.UseCase.Query.SliceSpec (pagingFixture)

runResponse :: Response -> IO (Status, ResponseHeaders, BSL.ByteString)
runResponse resp = do
  let (st, hs, withStream) = responseToStream resp
  acc <- newIORef []
  withStream $ \stream -> stream (\b -> modifyIORef acc (B.toLazyByteString b :)) (pure ())
  b <- BSL.concat . reverse <$> readIORef acc
  pure (st, hs, b)

runReq :: Application -> Method -> ByteString -> RequestHeaders -> IO (Status, ResponseHeaders, BSL.ByteString)
runReq app method path hdrs = do
  let (rawPath, rawQuery) = BS8.break (== '?') path
      req = defaultRequest
        { requestMethod  = method
        , rawPathInfo    = rawPath
        , pathInfo       = decodePathSegments rawPath
        , queryString    = parseQuery (BS8.drop 1 rawQuery)
        , requestHeaders = hdrs
        }
  out <- newIORef Nothing
  _ <- app req $ \resp -> do
    r <- runResponse resp
    writeIORef out (Just r)
    pure ResponseReceived
  readIORef out >>= maybe (fail "no response") pure

-- | The estimate the route compares with its cap.
estimateOf :: LoadResult -> Int
estimateOf lr = payloadBytesEstimate (lrGraph lr) (lrCommunities lr) (map convertAggregate (lrCommunityAggregates lr))

-- | A same-origin GET as the viewer sends it.
plainRequest :: PayloadRequest
plainRequest = PayloadRequest { prOpenReads = False, prOriginRefused = False, prFetchSite = Just "same-origin" }

-- | Call the handler with a fresh gate and collect the response.
callPayload :: Int -> PayloadRequest -> LoadResult -> IO (Status, ResponseHeaders, BSL.ByteString)
callPayload cap pr lr = do
  gate <- newPayloadGate
  handleViewerPayloadWith gate cap pr lr runResponse

decodeObj :: BSL.ByteString -> KM.KeyMap Value
decodeObj b = case eitherDecode b of
  Right (Object o) -> o
  other -> error ("not a JSON object: " ++ show other)

arr :: T.Text -> KM.KeyMap Value -> [Value]
arr k o = case KM.lookup (Key.fromText k) o of
  Just (Array a) -> toList a
  other -> error ("no array " ++ show k ++ ": " ++ show other)

-- | A graph.json whose nodes carry their community only in their metadata.
jgfFixture :: FilePath
jgfFixture = "tests/fixtures/jgf/community-metadata-only.json"

-- | Per-node community ids written in a graph.json, in node-id order (the
-- order of the payload's strings table); -1 for a node without one.
jsonCommunityIds :: BSL.ByteString -> [(T.Text, Int)]
jsonCommunityIds raw = case eitherDecode raw of
  Right (Object top) | Just (Object g) <- KM.lookup "graph" top ->
    sort [ (nid, comm) | (nid, n) <- nodesOf (KM.lookup "nodes" g)
                       , let comm = case n of
                               Object o | Just (Object md) <- KM.lookup "metadata" o
                                        , Just (Number c) <- KM.lookup "community_id" md -> round c
                               _ -> -1 ]
  other -> error ("not a graph.json: " ++ show other)
  where
    nodesOf (Just (Object m)) = [ (Key.toText k, v) | (k, v) <- KM.toList m ]
    nodesOf (Just (Array a)) = [ (i, v) | v@(Object o) <- toList a, Just (String i) <- [KM.lookup "id" o] ]
    nodesOf _ = []

-- | The payload inlined in an embedded graph.html.
inlinePayload :: T.Text -> Maybe Value
inlinePayload html =
  let marker = "const _payloadData = "
      (_, rest) = T.breakOn marker html
      (json, _) = T.breakOn ";\n</script>" (T.drop (T.length marker) rest)
  in if T.null json then Nothing
     else either (const Nothing) Just (eitherDecode (BSL.fromStrict (TE.encodeUtf8 json)))

withEnv :: String -> Maybe String -> IO a -> IO a
withEnv k v act = bracket
  (lookupEnv k <* maybe (unsetEnv k) (setEnv k) v)
  (maybe (unsetEnv k) (setEnv k))
  (const act)

spec :: Spec
spec = describe "GET /api/payload (viewer-remote-payload)" $ do
  it "answers the interned payload of the loaded graph, never cached" $ do
    (st, hs, body) <- runReq (apiApp pagingFixture) methodGet "/api/payload" []
    st `shouldBe` status200
    lookup "Content-Type" hs `shouldBe` Just "application/json; charset=utf-8"
    lookup "Cache-Control" hs `shouldBe` Just "no-store"
    let o = decodeObj body
    sort (map Key.toText (KM.keys o)) `shouldBe`
      ["aggregates", "edges", "files", "kinds", "nodes", "relations", "strings"]
    length (arr "nodes" o) `shouldBe` 1220
    length (arr "strings" o) `shouldBe` 1220
    length (arr "aggregates" o) `shouldBe` 2

  it "carries, node for node, the community ids of the graph.json it serves (#404)" $ do
    raw <- BSL.readFile jgfFixture
    loaded <- loadGraphFromFile jgfFixture
    lr <- either (fail . T.unpack) pure loaded
    (_, _, body) <- callPayload maxBound plainRequest lr
    let o = decodeObj body
        ids = [ i | String i <- arr "strings" o ]
        comms = [ round c | Object n <- arr "nodes" o, Just (Number c) <- [KM.lookup "community_id" n] ]
        expected = jsonCommunityIds raw
    zip ids comms `shouldBe` expected
    map snd expected `shouldSatisfy` any (>= 0)

  it "serves the payload an embedded graph.html of the same build inlines, compositions included" $
    withSystemTempDirectory "graphos-payload-e2e" $ \tmp -> do
      input <- makeAbsolute "example/ts-lsp-test"
      obsEnv <- initObservability LogError defaultOtelConfig Nothing (tmp </> "traces")
      let appEnv = productionAppEnvWithConfig (otelLogEnv obsEnv) obsEnv defaultGraphosConfig
          out = tmp </> "out"
          config = defaultConfig
            { cfgInputPath = input, cfgOutputDir = out, cfgNoViz = False
            , cfgFresh = True, cfgMetricsPort = Nothing, cfgNoObservability = True }
      result <- runPipeline appEnv config
      either (expectationFailure . T.unpack) (const (pure ())) result
      html <- TE.decodeUtf8 . BSL.toStrict <$> BSL.readFile (out </> "graph.html")
      embedded <- maybe (fail "graph.html has no inline payload") pure (inlinePayload html)
      loaded <- loadGraphFromFile (out </> "graph.json")
      lr <- either (fail . T.unpack) pure loaded
      (st, _, body) <- callPayload maxBound plainRequest lr
      st `shouldBe` status200
      served <- either fail pure (eitherDecode body) :: IO Value
      served `shouldBe` embedded
      -- the comparison covers the composition badges of the aggregates
      case served of
        Object o -> [ () | Object a <- arr "aggregates" o, Just (Object _) <- [KM.lookup "composition" a] ]
                      `shouldSatisfy` (not . null)
        _ -> expectationFailure "payload is not an object"

  it "answers 413 with the estimate and the cap above the cap, before building" $ do
    (st, _, body) <- callPayload 100 plainRequest pagingFixture
    st `shouldBe` status413
    let o = decodeObj body
    KM.member "error" o `shouldBe` True
    KM.lookup "cap_bytes" o `shouldBe` Just (Number 100)
    KM.lookup "estimated_bytes" o `shouldBe` Just (Number (fromIntegral (estimateOf pagingFixture)))
    KM.member "nodes" o `shouldBe` False

  it "estimates from the strings it would carry: at least the served size, not wildly above" $ do
    loaded <- loadGraphFromFile jgfFixture
    lr <- either (fail . T.unpack) pure loaded
    (_, _, small) <- callPayload maxBound plainRequest lr
    (_, _, big) <- callPayload maxBound plainRequest pagingFixture
    let check l b = do
          let est = estimateOf l
              actual = fromIntegral (BSL.length b) :: Int
          est `shouldSatisfy` (>= actual)
          est `shouldSatisfy` (<= 4 * actual + 4096)
    check lr small
    check pagingFixture big

  it "refuses a cross-site request and a refused origin with 403 before building" $ do
    (st1, _, b1) <- callPayload maxBound plainRequest { prFetchSite = Just "cross-site" } pagingFixture
    st1 `shouldBe` status403
    KM.member "nodes" (decodeObj b1) `shouldBe` False
    (st2, _, _) <- callPayload maxBound plainRequest { prOriginRefused = True } pagingFixture
    st2 `shouldBe` status403
    -- same-site and a request without the header (curl, older browsers) are served
    (st3, _, _) <- callPayload maxBound plainRequest { prFetchSite = Just "same-site" } pagingFixture
    st3 `shouldBe` status200
    (st4, _, _) <- callPayload maxBound plainRequest { prFetchSite = Nothing } pagingFixture
    st4 `shouldBe` status200
    -- the explicit * opt-in opens every read, this one included
    (st5, _, _) <- callPayload maxBound PayloadRequest { prOpenReads = True, prOriginRefused = True, prFetchSite = Just "cross-site" } pagingFixture
    st5 `shouldBe` status200

  it "builds one payload at a time: a second request meanwhile gets 503 with Retry-After" $ do
    gate <- newPayloadGate
    inFirst <- newEmptyMVar
    releaseFirst <- newEmptyMVar
    firstDone <- newEmptyMVar
    _ <- forkIO $ do
      r <- handleViewerPayloadWith gate maxBound plainRequest pagingFixture $ \resp -> do
        putMVar inFirst ()
        takeMVar releaseFirst
        runResponse resp
      putMVar firstDone r
    takeMVar inFirst
    (st, hs, _) <- handleViewerPayloadWith gate maxBound plainRequest pagingFixture runResponse
    st `shouldBe` status503
    lookup "Retry-After" hs `shouldBe` Just "5"
    putMVar releaseFirst ()
    (st1, _, _) <- takeMVar firstDone
    st1 `shouldBe` status200
    -- the slot is free again
    (st2, _, _) <- handleViewerPayloadWith gate maxBound plainRequest pagingFixture runResponse
    st2 `shouldBe` status200

  it "through the API app: refused origin and cross-site get 403, an allowed origin is echoed, writes 405" $
    withEnv "GRAPHOS_SERVE_ALLOWED_ORIGINS" Nothing $ do
      let app = apiApp pagingFixture
      (stOk, hsOk, _) <- runReq app methodGet "/api/payload" [("Origin", "http://localhost:8080"), ("Sec-Fetch-Site", "same-site")]
      stOk `shouldBe` status200
      lookup "Access-Control-Allow-Origin" hsOk `shouldBe` Just "http://localhost:8080"
      (stBad, hsBad, _) <- runReq app methodGet "/api/payload" [("Origin", "https://evil.example")]
      stBad `shouldBe` status403
      lookup "Access-Control-Allow-Origin" hsBad `shouldBe` Nothing
      (stImg, _, _) <- runReq app methodGet "/api/payload" [("Sec-Fetch-Site", "cross-site")]
      stImg `shouldBe` status403
      (stPost, _, _) <- runReq app methodPost "/api/payload" []
      stPost `shouldBe` status405

  it "under the explicit * opt-in, any origin may read it" $
    withEnv "GRAPHOS_SERVE_ALLOWED_ORIGINS" (Just "*") $ do
      (st, hs, _) <- runReq (apiApp pagingFixture) methodGet "/api/payload" [("Origin", "https://elsewhere.example"), ("Sec-Fetch-Site", "cross-site")]
      st `shouldBe` status200
      lookup "Access-Control-Allow-Origin" hs `shouldBe` Just "*"
