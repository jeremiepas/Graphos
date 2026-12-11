{-# LANGUAGE ScopedTypeVariables #-}
-- | The MCP request loop under bad input (mcp-request-resilience): every
-- malformed, oversized or failing request gets a JSON-RPC error or a bounded
-- result, the server keeps serving, and the output carries only JSON lines.
module Graphos.Infrastructure.Server.MCPResilienceSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Monad (when)
import Data.Time (diffUTCTime, getCurrentTime)
import Data.Aeson (Value(..), decodeStrict, encode, object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as BSL
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Short (fromText)
import System.FilePath ((</>))
import System.IO (IOMode(..), withBinaryFile)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Graphos.Domain.Types (Node(..), FileType(..), Edge(..), EdgeId(..)
                            , Relation(..), Confidence(..), CommunityMap
                            , extractionFromLists)
import Graphos.Domain.Graph (Graph, buildGraph)
import Graphos.Domain.Analysis (analyze)
import Graphos.Domain.Context (SelectedContext(..), budgetForComplexity)
import Graphos.UseCase.SelectContext (selectContextBounded, selectContextWithHistory, classifyComplexity)
import Graphos.Infrastructure.Server.MCP

mkNode :: Int -> Node
mkNode i = Node
  { nodeId = nid i, nodeLabel = fromText (if i == 0 then "HubCore" else "leaf" <> nid i)
  , nodeFileType = CodeFile, nodeSourceFile = fromText "src/Hub.hs", nodeSource = Nothing
  , nodeLineStart = Nothing, nodeLineEnd = Nothing, nodeCommunityId = Just 1
  , nodeDegree = Nothing, nodeIsBridge = Nothing, nodeExtra = Nothing
  , nodeKind = Nothing, nodeSignature = Nothing, nodePresentBits = 0 }

nid :: Int -> T.Text
nid i = T.pack ("n" ++ show i)

-- | A hub n0 with 200 leaves.
hubGraph :: Graph
hubGraph = buildGraph False $ extractionFromLists
  (map mkNode [0 .. 200])
  [ Edge (EdgeId (T.pack ("e" ++ show k))) (nid 0) (nid k) Calls 1.0 (Confidence 1.0) Nothing
  | k <- [1 .. 200] ]

-- | The hub's community, inflated to 40,000 members.
megaCommunities :: CommunityMap
megaCommunities = Map.fromList [(1, map nid [0 .. 39999])]

-- | The hub's real community only.
smallCommunities :: CommunityMap
smallCommunities = Map.fromList [(1, map nid [0 .. 200])]

-- | A path of 40,000 generated ("Collapsed") nodes in one community.
generatedPath :: Graph
generatedPath = buildGraph False $ extractionFromLists
  [ (mkNode i) { nodeKind = Just (fromText "Collapsed") } | i <- [0 .. 39999] ]
  [ Edge (EdgeId (T.pack ("p" ++ show k))) (nid k) (nid (k + 1)) Calls 1.0 (Confidence 1.0) Nothing
  | k <- [0 .. 39998] ]

generatedComms :: CommunityMap
generatedComms = Map.fromList [(1, map nid [0 .. 39999])]

testLimits :: McpLimits
testLimits = defaultMcpLimits

-- | Feed raw bytes to a session and return its output lines.
runRaw :: McpLimits -> BS.ByteString -> IO [BS.ByteString]
runRaw limits = runRawOn limits hubGraph megaCommunities False

-- | 'runRaw' on a given graph; with @brokenMemory@ the memory directory path
-- is an existing regular file, so writing a conversation throws.
runRawOn :: McpLimits -> Graph -> CommunityMap -> Bool -> BS.ByteString -> IO [BS.ByteString]
runRawOn limits g comms brokenMemory input = withSystemTempDirectory "mcp-resilience" $ \dir -> do
  let inP = dir </> "in"
      outP = dir </> "out"
      memP = dir </> "memory"
  BS.writeFile inP input
  when brokenMemory $ BS.writeFile memP "not a directory"
  withBinaryFile inP ReadMode $ \inH ->
    withBinaryFile outP WriteMode $ \outH ->
      runMCPSession limits memP g comms inH outH
  out <- BS.readFile outP
  pure (filter (not . BS.null) (C8.split '\n' out))

-- | Feed lines; every output line must be a JSON object.
runLines :: McpLimits -> [BS.ByteString] -> IO [KM.KeyMap Value]
runLines limits = runLinesOn limits hubGraph megaCommunities False

runLinesOn :: McpLimits -> Graph -> CommunityMap -> Bool -> [BS.ByteString] -> IO [KM.KeyMap Value]
runLinesOn limits g comms brokenMemory ls = do
  out <- runRawOn limits g comms brokenMemory (BS.concat [l <> "\n" | l <- ls])
  mapM asObject out

asObject :: BS.ByteString -> IO (KM.KeyMap Value)
asObject l = case decodeStrict l of
  Just (Object o) -> pure o
  _ -> expectationFailure ("non-JSON output line: " ++ show l) >> pure KM.empty

req :: Int -> T.Text -> Value -> BS.ByteString
req i m ps = BSL.toStrict (encode (object [ "jsonrpc" .= ("2.0" :: T.Text), "id" .= i
                                          , "method" .= m, "params" .= ps ]))

call :: Int -> T.Text -> [(T.Text, Value)] -> BS.ByteString
call i tool args = req i "tools/call" (object [ "name" .= tool
                                              , "arguments" .= KM.fromList [(Key.fromText k, v) | (k, v) <- args] ])

field :: T.Text -> KM.KeyMap Value -> Maybe Value
field k = KM.lookup (Key.fromText k)

errorCode :: KM.KeyMap Value -> Maybe Value
errorCode o = case field "error" o of
  Just (Object e) -> field "code" e
  _ -> Nothing

-- | The tool payload of a successful tools/call response.
toolPayload :: KM.KeyMap Value -> IO (KM.KeyMap Value)
toolPayload o = case field "result" o of
  Just (Object r) | Just (Array cs) <- field "content" r
                  , [Object c] <- foldr (:) [] cs
                  , Just (String t) <- field "text" c
                  , Just (Object p) <- decodeStrict (TE.encodeUtf8 t) -> pure p
  _ -> expectationFailure ("not a tool result: " ++ show o) >> pure KM.empty

ping :: Int -> BS.ByteString
ping i = req i "ping" (object [])

spec :: Spec
spec = describe "MCP request resilience" $ do
  describe "request loop" $ do
    it "answers a parse error and keeps serving" $ do
      [e, ok] <- runLines testLimits ["{not json", req 2 "tools/list" (object [])]
      errorCode e `shouldBe` Just (Number (-32700))
      field "id" e `shouldBe` Just Null
      field "id" ok `shouldBe` Just (Number 2)
      field "result" ok `shouldSatisfy` maybe False (const True)

    it "survives invalid UTF-8 bytes" $ do
      [e, ok] <- runLines testLimits ["{\"id\":1,\"method\":\"\xff\xfe\"}", ping 3]
      errorCode e `shouldBe` Just (Number (-32700))
      field "id" ok `shouldBe` Just (Number 3)

    it "rejects an oversized message without holding it and keeps serving" $ do
      let limits = testLimits { mlMaxLineBytes = 100 }
      [e, ok] <- runLines limits [C8.replicate 100000 'x', ping 4]
      errorCode e `shouldBe` Just (Number (-32600))
      field "id" ok `shouldBe` Just (Number 4)

    it "does not answer notifications" $ do
      out <- runLines testLimits
        [ "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}", ping 5 ]
      map (field "id") out `shouldBe` [Just (Number 5)]

    it "answers malformed requests with -32600 and the id when it has one" $ do
      out <- runLines testLimits
        [ "[1,2]", "42", "{\"id\":6}", "{\"id\":7,\"method\":\"tools/call\",\"params\":[1]}"
        , "{\"id\":{\"x\":1},\"method\":\"ping\"}", ping 8 ]
      map errorCode out `shouldBe` replicate 5 (Just (Number (-32600))) ++ [Nothing]
      map (field "id") out `shouldBe`
        [Just Null, Just Null, Just (Number 6), Just (Number 7), Just Null, Just (Number 8)]

    it "answers bad tool calls with -32602 and an unknown method with -32601" $ do
      out <- runLines testLimits
        [ req 9 "tools/call" (object [])
        , req 10 "tools/call" (object ["name" .= ("get_node" :: T.Text), "arguments" .= ("x" :: T.Text)])
        , call 11 "no_such_tool" []
        , call 12 "get_node" []
        , req 13 "no/such/method" (object []) ]
      map errorCode out `shouldBe`
        map (Just . Number) [-32602, -32602, -32602, -32602, -32601]

    it "ignores an unboundable integer argument instead of hanging" $ do
      [r] <- runLines testLimits
        ["{\"jsonrpc\":\"2.0\",\"id\":14,\"method\":\"tools/call\",\"params\":{\"name\":\"god_nodes\",\"arguments\":{\"top_n\":1e1000000000}}}"]
      errorCode r `shouldBe` Nothing

    it "processes a final line without a newline, then stops at end of input" $ do
      out <- runRaw testLimits (ping 15 <> "\n" <> ping 16)
      objs <- mapM asObject out
      map (field "id") objs `shouldBe` [Just (Number 15), Just (Number 16)]

  describe "node caps" $ do
    it "caps get_neighbors on a hub and reports the omission" $ do
      [r] <- runLines testLimits [call 20 "get_neighbors" [("node_id", String "n0"), ("maxRequestNodes", Number 10)]]
      p <- toolPayload r
      field "truncated" p `shouldBe` Just (Bool True)
      field "omitted" p `shouldBe` Just (Number 190)
      fmap (\case Array a -> length a; _ -> -1) (field "neighbors" p) `shouldBe` Just 10

    it "returns a small neighbourhood whole with truncated false" $ do
      [r] <- runLines testLimits [call 21 "get_neighbors" [("node_id", String "n5")]]
      p <- toolPayload r
      field "truncated" p `shouldBe` Just (Bool False)
      field "omitted" p `shouldBe` Just (Number 0)

    it "never raises the server ceiling from a tool argument" $ do
      let limits = testLimits { mlMaxRequestNodes = 5 }
      [r] <- runLines limits [call 22 "get_neighbors" [("node_id", String "n0"), ("maxRequestNodes", String "1000")]]
      p <- toolPayload r
      field "omitted" p `shouldBe` Just (Number 195)

    it "bounds get_community on a 40,000-member community" $ do
      [r] <- runLines testLimits [call 23 "get_community" [("node_id", String "n0"), ("maxRequestNodes", Number 5000)]]
      p <- toolPayload r
      field "members" p `shouldBe` Just (Number 40000)
      field "truncated" p `shouldBe` Just (Bool True)
      field "omitted" p `shouldBe` Just (Number 35000)
      fmap (\case Array a -> length a; _ -> -1) (field "member_ids" p) `shouldBe` Just 5000

    it "caps select_context on a 40,000-member community" $ do
      [r] <- runLines testLimits [call 24 "select_context" [("question", String "HubCore")]]
      p <- toolPayload r
      field "timed_out" p `shouldBe` Nothing
      field "truncated" p `shouldBe` Just (Bool True)
      -- 40,000 distinct candidates, 5,000 expanded
      field "expansion_omitted" p `shouldBe` Just (Number 35000)

    it "flags no truncation on a small select_context expansion" $ do
      [r] <- runLinesOn testLimits hubGraph smallCommunities False
               [call 25 "select_context" [("question", String "HubCore")]]
      p <- toolPayload r
      field "truncated" p `shouldBe` Just (Bool False)
      field "expansion_omitted" p `shouldBe` Just (Number 0)

    it "answers get_community on a large graph of generated nodes within the deadline" $ do
      -- 40,000 generated path nodes: every interior one is an articulation
      -- point, so a per-call bridge pass filtered against the generated
      -- nodes was quadratic. The bridge set and node index are built once.
      let limits = testLimits { mlTimeoutMicros = Just 2000000 }
      [r] <- runLinesOn limits generatedPath generatedComms False
               [call 26 "get_community" [("node_id", String "n20000")]]
      p <- toolPayload r
      field "timed_out" p `shouldBe` Nothing
      field "members" p `shouldBe` Just (Number 40000)
      fmap (\case Array a -> length a; _ -> -1) (field "member_ids" p) `shouldBe` Just 20
      field "is_bridge" p `shouldBe` Just (Bool False)

  describe "timeouts" $ do
    it "returns a truncated, well-formed result instead of an error when a request times out" $ do
      let limits = testLimits { mlTimeoutMicros = Just 0 }
      [r] <- runLines limits [call 30 "select_context" [("question", String "HubCore")]]
      errorCode r `shouldBe` Nothing
      p <- toolPayload r
      field "truncated" p `shouldBe` Just (Bool True)
      field "timed_out" p `shouldBe` Just (Bool True)

    it "honours a smaller per-call requestTimeoutMs" $ do
      [r] <- runLines testLimits [call 31 "get_neighbors" [("node_id", String "n0"), ("requestTimeoutMs", Number 0)]]
      p <- toolPayload r
      field "timed_out" p `shouldBe` Just (Bool True)

    it "interrupts CPU-bound pure work" $ do
      started <- getCurrentTime
      outcome <- runToolBounded (Just 100000) $ \_ ->
        -- never terminates; it allocates, so the timeout can interrupt it
        pure (Map.size (foldl' (\m i -> Map.insert i i m) Map.empty [(1 :: Integer) ..]))
      elapsed <- (`diffUTCTime` started) <$> getCurrentTime
      case outcome of
        ToolTimedOut _ -> elapsed `shouldSatisfy` (< 5)
        _ -> expectationFailure "expected a timeout"

    it "does not interrupt add_conversation under a 0 deadline" $ do
      let limits = testLimits { mlTimeoutMicros = Just 0 }
      [r] <- runLines limits [call 32 "add_conversation" [("question", String "why")]]
      p <- toolPayload r
      field "status" p `shouldBe` Just (String "saved")

    it "never half-applies cypher_mutate: a 0 deadline leaves the graph untouched" $ do
      [r, lookup'] <- runLines testLimits
        [ call 33 "cypher_mutate" [ ("query", String "MERGE (m:Module {id: 'm9'})")
                                  , ("requestTimeoutMs", Number 0) ]
        , call 34 "get_node" [("node_id", String "m9")] ]
      p <- toolPayload r
      field "timed_out" p `shouldBe` Just (Bool True)
      field "applied" p `shouldBe` Just (Bool False)
      errorCode lookup' `shouldBe` Just (Number (-32602))

    it "applies cypher_mutate within the deadline" $ do
      [r, lookup'] <- runLines testLimits
        [ call 35 "cypher_mutate" [("query", String "MERGE (m:Module {id: 'm9'})")]
        , call 36 "get_node" [("node_id", String "m9")] ]
      p <- toolPayload r
      field "summary" p `shouldSatisfy` maybe False (const True)
      errorCode lookup' `shouldBe` Nothing

    it "answers a throwing tool with -32603 through the loop and keeps serving" $ do
      [e, ok] <- runLinesOn testLimits hubGraph megaCommunities True
        [call 37 "add_conversation" [("question", String "why")], ping 38]
      errorCode e `shouldBe` Just (Number (-32603))
      field "id" e `shouldBe` Just (Number 37)
      field "id" ok `shouldBe` Just (Number 38)

    it "harvests the last partial result on timeout" $ do
      outcome <- runToolBounded (Just 50000) $ \publish -> do
        publish (object ["stage" .= ("selection" :: T.Text)])
        threadDelay 10000000
        pure (Right Null :: Either T.Text Value)
      case outcome of
        ToolTimedOut (Just (Object o)) -> field "stage" o `shouldBe` Just (String "selection")
        _ -> expectationFailure "expected a harvested partial result"

    it "turns an exception into a failure, not a crash" $ do
      outcome <- runToolBounded Nothing $ \_ -> pure (Right (String (error "boom")) :: Either T.Text Value)
      case outcome of
        ToolFailed msg -> T.unpack msg `shouldContain` "boom"
        _ -> expectationFailure "expected ToolFailed"

    it "leaves a fast request untouched" $ do
      outcome <- runToolBounded (Just 5000000) $ \_ -> pure (Right (Number 1) :: Either T.Text Value)
      case outcome of
        ToolDone (Right (Number 1)) -> pure ()
        _ -> expectationFailure "expected ToolDone"

  describe "selectContextBounded" $ do
    let hubComms = Map.fromList [(1, map nid [0 .. 200])]
        analysis = analyze hubGraph hubComms Map.empty
        budget = budgetForComplexity (classifyComplexity "HubCore" hubGraph) 3000
    it "expands at most the node budget and reports what it left out" $ do
      let (ctx, omitted) = selectContextBounded 50 False hubGraph hubComms analysis "HubCore" budget
      omitted `shouldBe` 151
      length (scNodes ctx) `shouldSatisfy` (<= 50)
      map fst (scNodes ctx) `shouldContain` [nid 0]
    it "matches the unbounded selection when the cap is not reached" $ do
      let (ctx, omitted) = selectContextBounded 1000 False hubGraph hubComms analysis "HubCore" budget
      omitted `shouldBe` 0
      ctx `shouldBe` selectContextWithHistory False hubGraph hubComms analysis "HubCore" budget

  describe "readBoundedLine" $ do
    it "splits lines, strips CR and reports oversize lines" $ do
      ls <- withSystemTempDirectory "mcp-lines" $ \dir -> do
        let p = dir </> "in"
        BS.writeFile p ("ab\r\n" <> C8.replicate 50 'z' <> "\ncd")
        withBinaryFile p ReadMode $ \h -> do
          r <- newLineReader h
          mapM (const (readBoundedLine 10 r)) [1 .. 4 :: Int]
      ls `shouldBe` [Line "ab", LineTooLong 50, Line "cd", LineEOF]
