{-# LANGUAGE OverloadedStrings #-}
-- | HTTP surface of the slice API and query groups on the shared
-- @graphos serve@ API app (progressive-graph-interface §1, §4): routing,
-- status codes, caps over the wire, hash tracking across a mutation, and the
-- group-set persistence round-trip.
module Graphos.Infrastructure.Server.SliceAPISpec (spec) where

import Test.Hspec
import Data.Aeson (Value(..), eitherDecode)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BSL
import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.IORef (IORef, newIORef, readIORef, writeIORef, modifyIORef)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Vector as V
import qualified Data.Text.Encoding as TE
import Network.HTTP.Types
  ( Method, Status, ResponseHeaders, RequestHeaders, methodGet, methodPost, methodPut, methodDelete, methodOptions
  , status200, status400, status401, status403, status413, status415, status404, status405, status409, status501
  , decodePathSegments, parseQuery )
import Network.Wai
import Network.Wai.Internal (ResponseReceived(..))
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

import Graphos.Infrastructure.Server.QueryAPI (apiApp, apiAppRef, SharedLoad(..))
import Graphos.Infrastructure.Server.SliceAPI (groupsFileFor)
import Graphos.UseCase.Load (LoadResult)
import Graphos.UseCase.Query.SliceSpec (pagingFixture)
import Graphos.UseCase.Query.GroupsSpec (groupsFixture)

-- | Run one request against an application.
runReq :: Application -> Method -> ByteString -> RequestHeaders -> BSL.ByteString
       -> IO (Status, ResponseHeaders, BSL.ByteString)
runReq app method path hdrs body = do
  let (rawPath, rawQuery) = BS8.break (== '?') path
      req0 = defaultRequest
        { requestMethod  = method
        , rawPathInfo    = rawPath
        , pathInfo       = decodePathSegments rawPath
        , queryString    = parseQuery (BS8.drop 1 rawQuery)
        , requestHeaders = hdrs
        }
  chunks <- newIORef (BSL.toChunks body)
  let req = setRequestBodyChunks (do
        cs <- readIORef chunks
        case cs of
          []       -> pure BS8.empty
          (c : r)  -> writeIORef chunks r >> pure c) req0
  out <- newIORef Nothing
  _ <- app req $ \resp -> do
    let (st, hs, withStream) = responseToStream resp
    acc <- newIORef []
    withStream $ \stream -> stream (\b -> modifyIORef acc (B.toLazyByteString b :)) (pure ())
    b <- BSL.concat . reverse <$> readIORef acc
    writeIORef out (Just (st, hs, b))
    pure ResponseReceived
  readIORef out >>= maybe (fail "no response") pure

jsonCT :: RequestHeaders
jsonCT = [("Content-Type", "application/json")]

get :: Application -> ByteString -> IO (Status, ResponseHeaders, BSL.ByteString)
get app p = runReq app methodGet p [] ""

decodeObj :: BSL.ByteString -> KM.KeyMap Value
decodeObj b = case eitherDecode b of
  Right (Object o) -> o
  other -> error ("not a JSON object: " ++ show other)

at :: [Text] -> KM.KeyMap Value -> Value
at [] o = Object o
at [k] o = maybe Null id (KM.lookup (Key.fromText k) o)
at (k : ks) o = case KM.lookup (Key.fromText k) o of
  Just (Object o') -> at ks o'
  _ -> Null

arrLen :: Value -> Int
arrLen (Array a) = V.length a
arrLen _ = -1

fromStr :: Value -> Text
fromStr (String t) = t
fromStr v = error ("not a string: " ++ show v)

withShared :: LoadResult -> FilePath -> (Application -> IORef LoadResult -> IO a) -> IO a
withShared lr graphPath k = do
  ref <- newIORef lr
  k (apiAppRef (SharedLoadRef ref graphPath)) ref

spec :: Spec
spec = describe "slice + group HTTP API (graph-slice-api, query-groups)" $ do
  let app = apiApp pagingFixture

  describe "CORS preflight (#372)" $ do
    let preflight p reqMethod reqHeaders =
          runReq app methodOptions p
            [ ("Origin", "http://localhost:5173")
            , ("Access-Control-Request-Method", reqMethod)
            , ("Access-Control-Request-Headers", reqHeaders) ] ""
        allowed hs = ( lookup "Access-Control-Allow-Origin" hs
                     , lookup "Access-Control-Allow-Methods" hs
                     , lookup "Access-Control-Allow-Headers" hs )
        expected = ( Just "*"
                   , Just "GET, POST, PUT, OPTIONS"
                   , Just "Content-Type, X-API-Key" )
    it "allows a cross-origin JSON POST to /api/groups/resolve" $ do
      (st, hs, _) <- preflight "/api/groups/resolve" "POST" "content-type"
      st `shouldBe` status200
      allowed hs `shouldBe` expected
    it "allows a cross-origin PUT to /api/groups with an X-API-Key header" $ do
      (st, hs, _) <- preflight "/api/groups" "PUT" "content-type, x-api-key"
      st `shouldBe` status200
      allowed hs `shouldBe` expected
    it "answers the same preflight on every API route" $ do
      (st, hs, _) <- preflight "/api/cypher/mutate" "POST" "content-type, x-api-key"
      st `shouldBe` status200
      allowed hs `shouldBe` expected

  describe "GET /api/slice/overview" $ do
    it "returns aggregates, totals and hash only, with CORS" $ do
      (st, hs, body) <- get app "/api/slice/overview"
      st `shouldBe` status200
      lookup "Access-Control-Allow-Origin" hs `shouldBe` Just "*"
      let o = decodeObj body
      at ["totals", "nodes"] o `shouldBe` Number 1220
      at ["totals", "communities"] o `shouldBe` Number 2
      arrLen (at ["aggregates"] o) `shouldBe` 2
      KM.member "nodes" o `shouldBe` False
      KM.member "edges" o `shouldBe` False

    it "returns a different hash after the shared graph is replaced by a mutation" $
      withSystemTempDirectory "graphos-slice-hash" $ \dir ->
        withShared pagingFixture (dir </> "graph.json") $ \sapp _ -> do
          (_, _, b1) <- get sapp "/api/slice/overview"
          (stm, _, _) <- runReq sapp methodPost "/api/cypher/mutate" [("X-API-Key", "graphos-dev")]
                           "{\"query\":\"MERGE (m:Module {id: 'brandNew'})\"}"
          stm `shouldBe` status200
          (_, _, b2) <- get sapp "/api/slice/overview"
          at ["graph_hash"] (decodeObj b1) `shouldNotBe` at ["graph_hash"] (decodeObj b2)
          at ["totals", "nodes"] (decodeObj b2) `shouldBe` Number 1221

  describe "GET /api/slice/community" $ do
    it "pages a 1,200-member community to completion in 3 pages of 500" $ do
      let walk cur acc n = do
            let q = "/api/slice/community?id=1&size=500" <> maybe "" ("&cursor=" <>) cur
            (st, _, body) <- get app q
            st `shouldBe` status200
            let o = decodeObj body
                ids = [ i | Object nd <- toList' (at ["nodes"] o), String i <- [at ["id"] nd] ]
            at ["totals", "members"] o `shouldBe` Number 1200
            case at ["next_cursor"] o of
              String c -> walk (Just (TE.encodeUtf8 c)) (acc ++ ids) (n + 1 :: Int)
              _        -> pure (acc ++ ids, n + 1)
      (ids, pages) <- walk Nothing [] 0
      pages `shouldBe` 3
      Set.size (Set.fromList ids) `shouldBe` 1200

    it "caps a 10^9 page size at the hard cap and says so" $ do
      (st, _, body) <- get app "/api/slice/community?id=1&size=1000000000"
      st `shouldBe` status200
      let o = decodeObj body
      arrLen (at ["nodes"] o) `shouldBe` 1200
      at ["page", "size", "effective"] o `shouldBe` Number 2000
      at ["truncated", "page_size"] o `shouldBe` Bool True
      at ["totals", "members"] o `shouldBe` Number 1200

    it "clamps a page size beyond Int range instead of wrapping" $ do
      (st, _, body) <- get app "/api/slice/community?id=1&size=1000000000000000000000000000000"
      st `shouldBe` status200
      let o = decodeObj body
      at ["page", "size", "capped"] o `shouldBe` Bool True
      at ["page", "size", "effective"] o `shouldBe` Number 2000
      (sn, _, nb) <- get app "/api/slice/neighborhood?id=m0000&depth=99999999999999999999&limit=99999999999999999999"
      sn `shouldBe` status200
      at ["truncated", "depth"] (decodeObj nb) `shouldBe` Bool True
      at ["truncated", "node_cap"] (decodeObj nb) `shouldBe` Bool True

    it "404s an unknown community and 400s a missing or non-numeric id" $ do
      (s1, _, b1) <- get app "/api/slice/community?id=77"
      s1 `shouldBe` status404
      at ["ids"] (decodeObj b1) `shouldBe` Array (V.fromList [String "77"])
      (s2, _, _) <- get app "/api/slice/community"
      s2 `shouldBe` status400
      (s3, _, _) <- get app "/api/slice/community?id=abc"
      s3 `shouldBe` status400

    it "409s a cursor issued for a previous graph" $ do
      (s, _, _) <- get app "/api/slice/community?id=1&cursor=0000000000000000:500"
      s `shouldBe` status409

  describe "GET /api/slice/neighborhood" $ do
    it "returns a capped neighbourhood with truncation flags" $ do
      (st, _, body) <- get app "/api/slice/neighborhood?id=m0000&depth=2&limit=200"
      st `shouldBe` status200
      let o = decodeObj body
      arrLen (at ["nodes"] o) `shouldSatisfy` (<= 200)
      arrLen (at ["nodes"] o) `shouldSatisfy` (> 0)
      at ["truncated", "out"] o `shouldSatisfy` isBool
      at ["truncated", "in"] o `shouldSatisfy` isBool
      at ["truncated", "beyond_depth"] o `shouldSatisfy` isBool

    it "returns 404 naming an unknown node, with no slice payload" $ do
      (st, _, body) <- get app "/api/slice/neighborhood?id=ghost"
      st `shouldBe` status404
      let o = decodeObj body
      fromStr (at ["error"] o) `shouldBe` "node not found: ghost"
      KM.member "nodes" o `shouldBe` False

  describe "query group routes" $ do
    let gapp = apiApp groupsFixture

    it "GET /api/groups/evaluate returns totals, community counts and a bounded page" $ do
      (st, _, body) <- get gapp "/api/groups/evaluate?q=token&size=100"
      st `shouldBe` status200
      let o = decodeObj body
      at ["totals", "members"] o `shouldBe` Number 3041
      arrLen (at ["members"] o) `shouldBe` 100
      at ["truncated", "more_pages"] o `shouldBe` Bool True

    it "POST /api/groups/resolve applies first-match-wins in body order" $ do
      let body = "{\"groups\":[{\"name\":\"tests\",\"query\":\"test\",\"color\":\"#888888\"},"
              <> "{\"name\":\"auth\",\"query\":\"token\",\"color\":\"#ff8800\"}],"
              <> "\"node_ids\":[\"verifyTokenTest\",\"authToken_7\"]}"
      (st, _, b) <- runReq gapp methodPost "/api/groups/resolve" jsonCT body
      st `shouldBe` status200
      let o = decodeObj b
      at ["assignments", "verifyTokenTest"] o `shouldBe` Number 0
      at ["assignments", "authToken_7"] o `shouldBe` Number 1

    it "refuses a resolve body not declared as JSON (415), so a cross-site form post cannot reach it" $ do
      (st, _, _) <- runReq gapp methodPost "/api/groups/resolve" [("Content-Type", "text/plain")]
                      "{\"groups\":[]}"
      st `shouldBe` status415

    it "answers 413 for an oversized resolve body, declared or streamed" $ do
      (s1, _, _) <- runReq gapp methodPost "/api/groups/resolve"
                      (("Content-Length", "99999999") : jsonCT) "{\"groups\":[]}"
      s1 `shouldBe` status413
      let padded = "{\"groups\":[]" <> BSL.replicate (1024 * 1024) 32 <> "}"
      (s2, _, _) <- runReq gapp methodPost "/api/groups/resolve" jsonCT padded
      s2 `shouldBe` status413

    it "bounds node_ids to the group page cap and flags the truncation" $ do
      let ids = BSL.intercalate "," [ "\"authToken_" <> BSL.fromStrict (BS8.pack (show i)) <> "\"" | i <- [0 .. 5999 :: Int] ]
          body = "{\"groups\":[{\"name\":\"auth\",\"query\":\"token\",\"color\":\"#f80\"}],\"node_ids\":[" <> ids <> "]}"
      (st, _, b) <- runReq gapp methodPost "/api/groups/resolve" jsonCT body
      st `shouldBe` status200
      let o = decodeObj b
      at ["truncated", "node_ids"] o `shouldBe` Bool True
      case at ["assignments"] o of
        -- 3,000 of the first 5,000 ids exist; the rest are reported unknown
        Object a -> (KM.size a, arrLen (at ["unknown_ids"] o)) `shouldBe` (3000, 2000)
        other -> expectationFailure ("assignments not an object: " ++ show other)

    it "rejects more than 16 groups in one resolve" $ do
      let g i = "{\"name\":\"g" <> BSL.fromStrict (BS8.pack (show i)) <> "\",\"query\":\"token\",\"color\":\"#fff\"}"
          body = "{\"groups\":[" <> BSL.intercalate "," (map g [0 .. 16 :: Int]) <> "]}"
      (st, _, _) <- runReq gapp methodPost "/api/groups/resolve" jsonCT body
      st `shouldBe` status400

    it "rejects GET on the resolve route and DELETE on the groups route (405)" $ do
      (s1, _, _) <- get gapp "/api/groups/resolve"
      s1 `shouldBe` status405
      (s2, _, _) <- runReq gapp methodDelete "/api/groups" [] ""
      s2 `shouldBe` status405

    it "is read-only: evaluating and resolving groups leaves the shared graph unchanged" $
      withSystemTempDirectory "graphos-groups-ro" $ \dir ->
        withShared groupsFixture (dir </> "graph.json") $ \sapp ref -> do
          before' <- readIORef ref
          _ <- get sapp "/api/groups/evaluate?q=token"
          _ <- runReq sapp methodPost "/api/groups/resolve" jsonCT
                 "{\"groups\":[{\"name\":\"a\",\"query\":\"token\",\"color\":\"#fff\"}]}"
          after' <- readIORef ref
          after' `shouldBe` before'

    it "answers 501 for persistence when no graph file backs the server" $ do
      (st, _, _) <- get gapp "/api/groups"
      st `shouldBe` status501

  describe "group set persistence (beside graph.json)" $ do
    let setBody = "{\"version\":1,\"groups\":["
          <> "{\"name\":\"auth\",\"query\":\"auth token\",\"color\":\"#ff8800\"},"
          <> "{\"name\":\"tests\",\"query\":\"test\",\"color\":\"#888\",\"hidden\":true},"
          <> "{\"name\":\"widgets\",\"query\":\"widget\",\"color\":\"#00aa00\",\"isolated\":true}]}"

    it "starts empty, saves with a token, and reads back the same order, colors and flags" $
      withSystemTempDirectory "graphos-groups" $ \dir ->
        withShared groupsFixture (dir </> "graph.json") $ \sapp _ -> do
          (s0, _, b0) <- get sapp "/api/groups"
          s0 `shouldBe` status200
          arrLen (at ["groups"] (decodeObj b0)) `shouldBe` 0
          (sp, _, _) <- runReq sapp methodPut "/api/groups" [("X-API-Key", "graphos-dev")] setBody
          sp `shouldBe` status200
          doesFileExist (groupsFileFor (dir </> "graph.json")) `shouldReturn` True
          (s1, _, b1) <- get sapp "/api/groups"
          s1 `shouldBe` status200
          let o = decodeObj b1
              groups = [ g | Object g <- toList' (at ["groups"] o) ]
          map (at ["name"]) groups `shouldBe` [String "auth", String "tests", String "widgets"]
          map (at ["color"]) groups `shouldBe` [String "#ff8800", String "#888", String "#00aa00"]
          map (at ["hidden"]) groups `shouldBe` [Bool False, Bool True, Bool False]
          map (at ["isolated"]) groups `shouldBe` [Bool False, Bool False, Bool True]
          at ["graph_hash"] o `shouldSatisfy` (/= Null)

    it "exports the saved set as a download that re-imports identically" $
      withSystemTempDirectory "graphos-groups-export" $ \dir ->
        withShared groupsFixture (dir </> "graph.json") $ \sapp _ -> do
          _ <- runReq sapp methodPut "/api/groups" [("X-API-Key", "graphos-dev")] setBody
          (se, hs, exported) <- get sapp "/api/groups/export"
          se `shouldBe` status200
          lookup "Content-Disposition" hs `shouldBe` Just "attachment; filename=\"query-groups.json\""
          -- import the export into a second server (another "browser")
          withSystemTempDirectory "graphos-groups-import" $ \dir2 ->
            withShared groupsFixture (dir2 </> "graph.json") $ \sapp2 _ -> do
              (si, _, _) <- runReq sapp2 methodPut "/api/groups" [("X-API-Key", "graphos-dev")] exported
              si `shouldBe` status200
              (_, _, reread) <- get sapp2 "/api/groups"
              at ["groups"] (decodeObj reread) `shouldBe` at ["groups"] (decodeObj exported)

    it "refuses an unauthenticated save and an invalid set" $
      withSystemTempDirectory "graphos-groups-auth" $ \dir ->
        withShared groupsFixture (dir </> "graph.json") $ \sapp _ -> do
          (s1, _, _) <- runReq sapp methodPut "/api/groups" [] setBody
          s1 `shouldSatisfy` (`elem` [status401, status403])
          (s2, _, _) <- runReq sapp methodPut "/api/groups" [("X-API-Key", "graphos-dev")]
                          "{\"version\":1,\"groups\":[{\"name\":\"x\",\"query\":\"auth\",\"color\":\"red\"}]}"
          s2 `shouldBe` status400
          doesFileExist (groupsFileFor (dir </> "graph.json")) `shouldReturn` False
  where
    toList' (Array a) = toList a
    toList' _ = []
    isBool (Bool _) = True
    isBool _ = False
