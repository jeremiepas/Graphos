{-# LANGUAGE OverloadedStrings #-}
-- | @GET /api/payload@ (openspec change viewer-remote-payload): the interned
-- viewer payload a remote-mode graph.html boots from, served as a read on the
-- shared API app (origin policy, 405), with a size cap.
module Graphos.Infrastructure.Server.PayloadAPISpec (spec) where

import Test.Hspec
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
import Network.HTTP.Types
  ( Method, Status, ResponseHeaders, RequestHeaders, methodGet, methodPost
  , status200, status405, status413, decodePathSegments, parseQuery )
import Network.Wai
import Network.Wai.Internal (ResponseReceived(..))

import Graphos.Infrastructure.Server.QueryAPI (apiApp)
import Graphos.Infrastructure.Server.PayloadAPI (handleViewerPayloadWith)
import Graphos.UseCase.Load (loadGraphFromFile)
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
    (_, _, body) <- runResponse (handleViewerPayloadWith maxBound lr)
    let o = decodeObj body
        ids = [ i | String i <- arr "strings" o ]
        comms = [ round c | Object n <- arr "nodes" o, Just (Number c) <- [KM.lookup "community_id" n] ]
        expected = jsonCommunityIds raw
    zip ids comms `shouldBe` expected
    map snd expected `shouldSatisfy` any (>= 0)

  it "answers 413 with the estimate and the cap above the cap" $ do
    (st, _, body) <- runResponse (handleViewerPayloadWith 100 pagingFixture)
    st `shouldBe` status413
    let o = decodeObj body
    KM.member "error" o `shouldBe` True
    KM.lookup "cap_bytes" o `shouldBe` Just (Number 100)
    KM.member "estimated_bytes" o `shouldBe` True
    KM.member "nodes" o `shouldBe` False

  it "is a read: allowed origins are echoed, others are not, writes are refused" $ do
    (_, hsOk, _) <- runReq (apiApp pagingFixture) methodGet "/api/payload" [("Origin", "http://localhost:8080")]
    lookup "Access-Control-Allow-Origin" hsOk `shouldBe` Just "http://localhost:8080"
    (_, hsBad, _) <- runReq (apiApp pagingFixture) methodGet "/api/payload" [("Origin", "https://evil.example")]
    lookup "Access-Control-Allow-Origin" hsBad `shouldBe` Nothing
    (st, _, _) <- runReq (apiApp pagingFixture) methodPost "/api/payload" []
    st `shouldBe` status405
