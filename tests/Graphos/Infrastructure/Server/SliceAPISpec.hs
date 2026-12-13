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
import System.Environment (lookupEnv, setEnv, unsetEnv)
import Control.Exception (bracket)
import Control.Monad (forM_)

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

-- | Run an action with one environment variable set, restoring it after.
withEnv :: String -> String -> IO a -> IO a
withEnv k v act = bracket (lookupEnv k <* setEnv k v) (maybe (unsetEnv k) (setEnv k)) (const act)

withShared :: LoadResult -> FilePath -> (Application -> IORef LoadResult -> IO a) -> IO a
withShared lr graphPath k = do
  ref <- newIORef lr
  k (apiAppRef (SharedLoadRef ref graphPath)) ref

spec :: Spec
spec = describe "slice + group HTTP API (graph-slice-api, query-groups)" $ do
  let app = apiApp pagingFixture

  describe "CORS preflight (#372)" $ do
    let preflightFrom origin p reqMethod reqHeaders =
          runReq app methodOptions p
            [ ("Origin", origin)
            , ("Access-Control-Request-Method", reqMethod)
            , ("Access-Control-Request-Headers", reqHeaders) ] ""
        preflight = preflightFrom "http://localhost:5173"
        allowed hs = ( lookup "Access-Control-Allow-Origin" hs
                     , lookup "Access-Control-Allow-Methods" hs
                     , lookup "Access-Control-Allow-Headers" hs )
        expectedFor o = ( Just o
                        , Just "GET, POST, PUT, OPTIONS"
                        , Just "Content-Type, X-API-Key, X-Api-Token, Authorization" )
        expected = expectedFor "http://localhost:5173"
    it "allows a loopback-origin JSON POST to /api/groups/resolve, echoing the origin" $ do
      (st, hs, _) <- preflight "/api/groups/resolve" "POST" "content-type"
      st `shouldBe` status200
      allowed hs `shouldBe` expected
      lookup "Vary" hs `shouldBe` Just "Origin"
    it "allows a loopback-origin PUT to /api/groups with an X-API-Key header" $ do
      (st, hs, _) <- preflight "/api/groups" "PUT" "content-type, x-api-key"
      st `shouldBe` status200
      allowed hs `shouldBe` expected
    it "answers the same preflight on every API route" $ do
      (st, hs, _) <- preflight "/api/cypher/mutate" "POST" "content-type, x-api-key"
      st `shouldBe` status200
      allowed hs `shouldBe` expected
    it "accepts every loopback origin form, on any port" $
      forM_ ["http://127.0.0.1:8080", "https://localhost", "http://[::1]:3000", "http://LOCALHOST:5173"] $ \o -> do
        (st, hs, _) <- preflightFrom o "/api/groups" "PUT" "x-api-key"
        st `shouldBe` status200
        allowed hs `shouldBe` expectedFor o
    it "refuses any other origin, never answering *" $
      forM_ [ "https://evil.example", "http://localhost.evil.example", "http://127.0.0.1.evil.example"
            , "http://localhost:abc", "null", "file://" ] $ \o -> do
        (st, hs, _) <- preflightFrom o "/api/cypher/mutate" "POST" "content-type, x-api-key"
        st `shouldBe` status403
        lookup "Access-Control-Allow-Origin" hs `shouldBe` Nothing
        lookup "Access-Control-Allow-Methods" hs `shouldBe` Nothing
    it "allows an origin listed in GRAPHOS_SERVE_ALLOWED_ORIGINS" $
      withEnv "GRAPHOS_SERVE_ALLOWED_ORIGINS" "https://studio.example, https://other.example" $ do
        (st, hs, _) <- preflightFrom "https://studio.example" "/api/groups" "PUT" "x-api-key"
        st `shouldBe` status200
        allowed hs `shouldBe` expectedFor "https://studio.example"

  describe "cross-origin reads (#383)" $ do
    let getFrom o p = runReq app methodGet p [("Origin", o)] ""
        acao = lookup "Access-Control-Allow-Origin"
        reads' = [ "/api/query?q=auth", "/api/symbols?name=m0001", "/api/neighbors?id=m0001"
                 , "/api/slice/overview", "/api/slice/community?id=1&size=5"
                 , "/api/groups/evaluate?q=m00", "/api/research?terms=auth", "/api/unknown" ]
    it "answers no allow-origin to a refused origin on every read route" $
      forM_ reads' $ \p -> do
        (_, hs, _) <- getFrom "https://evil.example" p
        (p, acao hs, lookup "Vary" hs) `shouldBe` (p, Nothing, Just "Origin")
    it "echoes a loopback origin (the graphos-studio dev stack) on every read route" $
      forM_ reads' $ \p -> do
        (_, hs, _) <- getFrom "http://127.0.0.1:8090" p
        (p, acao hs) `shouldBe` (p, Just "http://127.0.0.1:8090")
    it "answers no allow-origin to a refused origin on POST /api/groups/resolve" $ do
      (st, hs, _) <- runReq app methodPost "/api/groups/resolve"
                       (("Origin", "https://evil.example") : jsonCT)
                       "{\"groups\":[{\"name\":\"g\",\"query\":\"m00\",\"color\":\"#ff0000\"}],\"node_ids\":[]}"
      st `shouldBe` status200
      acao hs `shouldBe` Nothing
    it "echoes an origin listed in GRAPHOS_SERVE_ALLOWED_ORIGINS" $
      withEnv "GRAPHOS_SERVE_ALLOWED_ORIGINS" "https://studio.example" $ do
        (_, hs, _) <- getFrom "https://studio.example" "/api/groups"
        acao hs `shouldBe` Just "https://studio.example"
        (_, he, _) <- getFrom "https://evil.example" "/api/groups"
        acao he `shouldBe` Nothing
    it "answers * on reads under the GRAPHOS_SERVE_ALLOWED_ORIGINS=* opt-in, never on preflights or writes" $
      withEnv "GRAPHOS_SERVE_ALLOWED_ORIGINS" "*" $
        withSystemTempDirectory "graphos-cors-wildcard" $ \dir ->
          withShared pagingFixture (dir </> "graph.json") $ \sapp _ -> do
            (_, hr, _) <- runReq sapp methodGet "/api/query?q=auth" [("Origin", "https://evil.example")] ""
            acao hr `shouldBe` Just "*"
            (sp, hp, _) <- runReq sapp methodOptions "/api/cypher/mutate"
                             [ ("Origin", "https://evil.example")
                             , ("Access-Control-Request-Method", "POST") ] ""
            sp `shouldBe` status403
            acao hp `shouldBe` Nothing
            (sm, hm, _) <- runReq sapp methodPost "/api/cypher/mutate"
                             [ ("Origin", "https://evil.example"), ("X-API-Key", "graphos-dev")
                             , ("Content-Type", "application/json") ]
                             "{\"query\":\"MERGE (m:Module {id: 'wild'})\"}"
            sm `shouldBe` status403
            acao hm `shouldBe` Nothing

  describe "cross-origin writes (#372)" $ do
    let mutateFrom hdrs sapp = runReq sapp methodPost "/api/cypher/mutate"
          (("Content-Type", "application/json") : hdrs)
          "{\"query\":\"MERGE (m:Module {id: 'crossOrigin'})\"}"
        putGroupsFrom hdrs sapp = runReq sapp methodPut "/api/groups"
          (("Content-Type", "application/json") : hdrs)
          "{\"version\":1,\"groups\":[{\"name\":\"g\",\"query\":\"auth\",\"color\":\"#ff0000\"}]}"
        nodesOf sapp = do
          (_, _, b) <- get sapp "/api/slice/overview"
          pure (at ["totals", "nodes"] (decodeObj b))
    it "refuses the graphos-dev token from a non-allowed origin, for mutate and group saves" $
      withSystemTempDirectory "graphos-cors-refuse" $ \dir ->
        withShared pagingFixture (dir </> "graph.json") $ \sapp _ -> do
          let evil = [("Origin", "https://evil.example"), ("X-API-Key", "graphos-dev")]
          (sm, hm, _) <- mutateFrom evil sapp
          sm `shouldBe` status403
          lookup "Access-Control-Allow-Origin" hm `shouldBe` Nothing
          nodesOf sapp `shouldReturn` Number 1220
          (sp, hp, _) <- putGroupsFrom evil sapp
          sp `shouldBe` status403
          lookup "Access-Control-Allow-Origin" hp `shouldBe` Nothing
          doesFileExist (groupsFileFor (dir </> "graph.json")) `shouldReturn` False
    it "accepts the graphos-dev token from a loopback origin and echoes it" $
      withSystemTempDirectory "graphos-cors-loopback" $ \dir ->
        withShared pagingFixture (dir </> "graph.json") $ \sapp _ -> do
          let local = [("Origin", "http://127.0.0.1:5173"), ("X-API-Key", "graphos-dev")]
          (sm, hm, _) <- mutateFrom local sapp
          sm `shouldBe` status200
          lookup "Access-Control-Allow-Origin" hm `shouldBe` Just "http://127.0.0.1:5173"
          nodesOf sapp `shouldReturn` Number 1221
          (sp, hp, _) <- putGroupsFrom local sapp
          sp `shouldBe` status200
          lookup "Access-Control-Allow-Origin" hp `shouldBe` Just "http://127.0.0.1:5173"
    it "accepts the graphos-dev token with no Origin header (curl, scripts)" $
      withSystemTempDirectory "graphos-cors-none" $ \dir ->
        withShared pagingFixture (dir </> "graph.json") $ \sapp _ -> do
          (sm, hm, _) <- mutateFrom [("X-API-Key", "graphos-dev")] sapp
          sm `shouldBe` status200
          lookup "Access-Control-Allow-Origin" hm `shouldBe` Nothing
    it "accepts a configured secret token from any origin, but not graphos-dev" $
      withEnv "GRAPHOS_SERVE_API_KEY" "s3cret-token" $
        withSystemTempDirectory "graphos-cors-secret" $ \dir ->
          withShared pagingFixture (dir </> "graph.json") $ \sapp _ -> do
            (sd, _, _) <- mutateFrom [("Origin", "https://evil.example"), ("X-API-Key", "graphos-dev")] sapp
            sd `shouldBe` status401
            (sm, hm, _) <- mutateFrom [("Origin", "https://studio.example"), ("Authorization", "Bearer s3cret-token")] sapp
            sm `shouldBe` status200
            lookup "Access-Control-Allow-Origin" hm `shouldBe` Nothing
            nodesOf sapp `shouldReturn` Number 1221

  describe "GET /api/slice/overview" $ do
    it "returns aggregates, totals and hash only, with no wildcard origin" $ do
      (st, hs, body) <- get app "/api/slice/overview"
      st `shouldBe` status200
      lookup "Access-Control-Allow-Origin" hs `shouldBe` Nothing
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

    it "changes the hash on a property-only edit and 409s a cursor issued before it (#371)" $
      withSystemTempDirectory "graphos-slice-relabel" $ \dir ->
        withShared pagingFixture (dir </> "graph.json") $ \sapp _ -> do
          (_, _, b1) <- get sapp "/api/slice/overview"
          (s1, _, p1) <- get sapp "/api/slice/community?id=1&size=500"
          s1 `shouldBe` status200
          cursor <- case at ["next_cursor"] (decodeObj p1) of
            String c -> pure (TE.encodeUtf8 c)
            v        -> fail ("no next_cursor: " ++ show v)
          (s2, _, _) <- get sapp ("/api/slice/community?id=1&size=500&cursor=" <> cursor)
          s2 `shouldBe` status200
          (stm, _, _) <- runReq sapp methodPost "/api/cypher/mutate" [("X-API-Key", "graphos-dev")]
                           "{\"query\":\"MATCH (n) WHERE n.id = 'm0005' SET n.label = 'Renamed'\"}"
          stm `shouldBe` status200
          (_, _, b2) <- get sapp "/api/slice/overview"
          at ["graph_hash"] (decodeObj b1) `shouldNotBe` at ["graph_hash"] (decodeObj b2)
          at ["totals", "nodes"] (decodeObj b2) `shouldBe` Number 1220
          (s3, _, _) <- get sapp ("/api/slice/community?id=1&size=500&cursor=" <> cursor)
          s3 `shouldBe` status409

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
