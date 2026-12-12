-- | Differential select_context end to end through the live MCP server
-- (differential-context-selection, tasks 2.1–2.3): consecutive calls in one
-- session, a follow-up question, reset, and the sent record across
-- cypher_mutate deletions, re-creations and property changes.
module Graphos.Infrastructure.Server.MCPDifferentialContextSpec (spec) where

import Data.Aeson (Value(..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Text.Short (fromText)
import qualified Data.Vector as V
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Graphos.Domain.Graph (Graph, buildGraph)
import Graphos.Domain.Types ( Node(..), Edge(..), EdgeId(..), FileType(..), Relation(..)
                            , Confidence(..), CommunityMap, extractionFromLists )
import Graphos.Infrastructure.Server.MCP
import Graphos.UseCase.DifferentialContext (sentNodeIds, sentNodeCount)

-- ───────────────────────────────────────────────
-- Fixtures
-- ───────────────────────────────────────────────

codeNode :: T.Text -> T.Text -> Node
codeNode nid label = Node
  { nodeId = nid, nodeLabel = fromText label, nodeFileType = CodeFile
  , nodeSourceFile = fromText "src/Config.hs", nodeSource = Nothing
  , nodeLineStart = Nothing, nodeLineEnd = Nothing, nodeCommunityId = Nothing
  , nodeDegree = Nothing, nodeIsBridge = Nothing, nodeExtra = Nothing
  , nodeKind = Nothing, nodeSignature = Nothing, nodePresentBits = 0 }

mkEdge :: T.Text -> T.Text -> Edge
mkEdge s t = Edge
  { edgeId = EdgeId (s <> "->" <> t), edgeSource = s, edgeTarget = t
  , edgeRelation = Calls, edgeConfidence = Confidence 1.0, edgeWeight = 1.0
  , edgeExtra = Nothing }

-- | A config community (parseConfig and its helpers) and an error-handling
-- community, linked by parseConfig → handleErrorHandling, which both list.
-- "parseConfig" selects the config community; the follow-up "parseConfig
-- error handling" best matches handleErrorHandling and selects both.
fixtureGraph :: Graph
fixtureGraph = buildGraph True $ extractionFromLists
  [ codeNode "parse_config" "parseConfig"
  , codeNode "config_loader" "loadConfigFile"
  , codeNode "config_validator" "validateConfig"
  , codeNode "config_defaults" "defaultConfig"
  , codeNode "read_file" "readFileStrict"
  , codeNode "error_handler" "handleErrorHandling"
  , codeNode "error_report" "reportError"
  , codeNode "log_error" "logError"
  ]
  [ mkEdge "parse_config" "config_loader", mkEdge "parse_config" "config_validator"
  , mkEdge "config_loader" "read_file", mkEdge "config_validator" "config_defaults"
  , mkEdge "parse_config" "error_handler", mkEdge "error_handler" "log_error"
  , mkEdge "error_handler" "error_report" ]

fixtureComms :: CommunityMap
fixtureComms = Map.fromList
  [ (1, ["parse_config", "config_loader", "config_validator", "config_defaults", "read_file", "error_handler"])
  , (2, ["error_handler", "error_report", "log_error"]) ]

withServer :: (McpServer -> IO a) -> IO a
withServer act = withSystemTempDirectory "graphos-diff" $ \memDir ->
  newSessionServer defaultMcpLimits memDir fixtureGraph fixtureComms >>= act

args :: [(T.Text, Value)] -> KM.KeyMap Value
args kvs = KM.fromList [ (Key.fromText k, v) | (k, v) <- kvs ]

toolObject :: McpServer -> T.Text -> [(T.Text, Value)] -> IO (KM.KeyMap Value)
toolObject srv name kvs = do
  out <- callTool srv name (args kvs)
  case out of
    ToolDone (Right (Object o)) -> pure o
    ToolDone r -> expectationFailure ("unexpected result: " ++ show r) >> pure KM.empty
    ToolFailed m -> expectationFailure ("tool failed: " ++ show m) >> pure KM.empty
    ToolTimedOut _ -> expectationFailure "tool timed out" >> pure KM.empty

-- | select_context with verbose metadata (to read the node ids back).
select :: McpServer -> T.Text -> [(T.Text, Value)] -> IO (KM.KeyMap Value)
select srv q extra = toolObject srv "select_context" ([("question", String q), ("verbose", Bool True)] ++ extra)

intField :: T.Text -> KM.KeyMap Value -> Maybe Int
intField k o = case KM.lookup (Key.fromText k) o of
  Just (Number n) -> Just (round n)
  _ -> Nothing

textField :: T.Text -> KM.KeyMap Value -> Maybe T.Text
textField k o = case KM.lookup (Key.fromText k) o of
  Just (String t) -> Just t
  _ -> Nothing

-- | The selected node ids, from the verbose metadata.
selectedIds :: KM.KeyMap Value -> [T.Text]
selectedIds o = case KM.lookup "node_metadata" o of
  Just (Array xs) -> [ i | Object m <- V.toList xs, Just (String i) <- [KM.lookup "id" m] ]
  _ -> []

diffOn :: [(T.Text, Value)]
diffOn = [("differential", Bool True)]

spec :: Spec
spec = describe "MCP select_context differential mode" $ do
  it "Repeated question in differential mode: no nodes, omitted_known = first nodes_selected, reference line" $
    withServer $ \srv -> do
      first <- select srv "parseConfig" []
      let n = intField "nodes_selected" first
      n `shouldSatisfy` maybe False (> 0)
      -- The default response is unchanged: no differential fields
      KM.member "omitted_known" first `shouldBe` False
      KM.member "strategy" first `shouldBe` False
      second <- select srv "parseConfig" diffOn
      intField "nodes_selected" second `shouldBe` Just 0
      intField "omitted_known" second `shouldBe` n
      intField "omitted_known_edges" second `shouldBe` intField "edges_selected" first
      intField "edges_selected" second `shouldBe` Just 0
      textField "strategy" second `shouldBe` Just "differential_context"
      fmap (T.isPrefixOf "Already provided: ") (textField "context" second) `shouldBe` Just True
      fmap (T.isInfixOf "in communities 1, 2") (textField "context" second) `shouldBe` Just True

  it "Follow-up question returns a smaller context with only new nodes" $
    withServer $ \srv -> withServer $ \fresh -> do
      first <- select srv "parseConfig" []
      let firstIds = Set.fromList (selectedIds first)
      followUp <- select srv "parseConfig error handling" diffOn
      plain <- select fresh "parseConfig error handling" []
      let followIds = selectedIds followUp
      -- The follow-up overlaps the first answer, so something was skipped
      intField "omitted_known" followUp `shouldSatisfy` maybe False (> 0)
      intField "nodes_selected" followUp `shouldSatisfy` (< intField "nodes_selected" plain)
      filter (`Set.member` firstIds) followIds `shouldBe` []
      -- And it is a subset of the non-differential answer
      filter (`notElem` selectedIds plain) followIds `shouldBe` []

  it "Reset restores a full context" $
    withServer $ \srv -> withServer $ \fresh -> do
      _ <- select srv "parseConfig" []
      again <- select srv "parseConfig" (diffOn ++ [("reset", Bool True)])
      plain <- select fresh "parseConfig" []
      selectedIds again `shouldBe` selectedIds plain
      intField "nodes_selected" again `shouldBe` intField "nodes_selected" plain
      intField "edges_selected" again `shouldBe` intField "edges_selected" plain
      intField "omitted_known" again `shouldBe` Just 0

  it "reset without differential clears, then records the new answer" $
    withServer $ \srv -> do
      _ <- select srv "parseConfig" []
      _ <- select srv "logError" [("reset", Bool True)]
      sent <- readSentContext srv
      sentNodeIds sent `shouldSatisfy` notElem "config_defaults"
      sentNodeIds sent `shouldSatisfy` elem "log_error"

  it "every call records what it returned, differential or not" $
    withServer $ \srv -> do
      first <- select srv "parseConfig" []
      sent <- readSentContext srv
      Set.fromList (sentNodeIds sent) `shouldBe` Set.fromList (selectedIds first)

  it "Deleted node is not reported as known when re-created" $
    withServer $ \srv -> do
      first <- select srv "readFileStrict" []
      selectedIds first `shouldSatisfy` elem "read_file"
      _ <- toolObject srv "cypher_mutate" [("query", String "MATCH (n) WHERE n.id = 'read_file' DETACH DELETE n")]
      afterDelete <- readSentContext srv
      sentNodeIds afterDelete `shouldSatisfy` notElem "read_file"
      _ <- toolObject srv "cypher_mutate" [("query", String "CREATE (n:Function {id: 'read_file', label: 'readFileStrict'})")]
      again <- select srv "readFileStrict" diffOn
      selectedIds again `shouldSatisfy` elem "read_file"

  it "a node whose properties changed since it was sent is sent again" $
    withServer $ \srv -> do
      first <- select srv "parseConfig" []
      selectedIds first `shouldSatisfy` elem "config_defaults"
      _ <- toolObject srv "cypher_mutate" [("query", String "MATCH (n) WHERE n.id = 'config_defaults' SET n.signature = 'defaultConfig :: Config'")]
      again <- select srv "parseConfig" diffOn
      selectedIds again `shouldBe` ["config_defaults"]

  it "the sent record never holds more nodes than the graph" $
    withServer $ \srv -> do
      mapM_ (\q -> select srv q []) ["parseConfig", "logError", "readFileStrict", "how does the architecture work"]
      sent <- readSentContext srv
      sentNodeCount sent `shouldSatisfy` (<= 8)

  it "sessions are independent" $
    withServer $ \srv -> withServer $ \other -> do
      _ <- select srv "parseConfig" []
      o <- select other "parseConfig" diffOn
      intField "omitted_known" o `shouldBe` Just 0

  it "a timed-out call records nothing" $
    withServer $ \srv -> do
      out <- callTool srv "select_context" (args [("question", String "parseConfig"), ("requestTimeoutMs", Number 0)])
      case out of
        ToolTimedOut _ -> pure ()
        _ -> expectationFailure "expected a timeout"
      sent <- readSentContext srv
      sentNodeCount sent `shouldBe` 0

  it "reset clears the record even when the call then times out" $
    withServer $ \srv -> do
      _ <- select srv "parseConfig" []
      out <- callTool srv "select_context"
               (args [("question", String "parseConfig"), ("reset", Bool True), ("requestTimeoutMs", Number 0)])
      case out of
        ToolTimedOut _ -> pure ()
        _ -> expectationFailure "expected a timeout"
      sent <- readSentContext srv
      sentNodeCount sent `shouldBe` 0

  it "a call with an empty question records nothing" $
    withServer $ \srv -> do
      out <- callTool srv "select_context" (args [("question", String "")])
      case out of
        ToolDone (Left _) -> pure ()
        _ -> expectationFailure "expected a missing-argument error"
      sent <- readSentContext srv
      sentNodeCount sent `shouldBe` 0

  it "differential mode works on history-aware selection" $
    withServer $ \srv -> do
      _ <- toolObject srv "add_conversation"
             [ ("question", String "how is parseConfig validated")
             , ("answer_summary", String "validateConfig checks it")
             , ("source_nodes", Array (V.fromList [String "parse_config"])) ]
      let hist = [("include_history", Bool True)]
      first <- select srv "parseConfig" hist
      intField "nodes_selected" first `shouldSatisfy` maybe False (> 0)
      second <- select srv "parseConfig" (hist ++ diffOn)
      intField "nodes_selected" second `shouldBe` Just 0
      intField "omitted_known" second `shouldBe` intField "nodes_selected" first
      textField "strategy" second `shouldBe` Just "differential_context"

  it "nodes the token budget cut come back in the differential call" $
    withServer $ \srv -> do
      cut <- select srv "parseConfig" [("budget", Number 20)]
      intField "omitted" cut `shouldSatisfy` maybe False (> 0)
      sent <- readSentContext srv
      let rendered = sentNodeIds sent
      length rendered `shouldSatisfy` (< length (selectedIds cut))
      again <- select srv "parseConfig" diffOn
      intField "omitted_known" again `shouldBe` Just (length rendered)
      Set.fromList (selectedIds again)
        `shouldBe` Set.fromList (filter (`notElem` rendered) (selectedIds cut))
