-- | conversation_history by node_id and the discussed-node boost end to end
-- through the live MCP server (conversation-reverse-index, tasks 3.x, 4.1):
-- in one session, across a restart (saved in session 1, looked up in
-- session 2) and across code-graph mutations.
module Graphos.Infrastructure.Server.MCPConversationReverseIndexSpec (spec) where

import Data.Aeson (Value(..), encode, toJSON)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BSL
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Text.Short (fromText)
import qualified Data.Vector as V
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Graphos.Domain.Config (defaultTemporalConfig, defaultHistoryBoostConfig)
import Graphos.Domain.Context (ConversationNode(..))
import Graphos.Domain.Graph (degree, gNodes)
import Graphos.Domain.Types (Node(..), FileType(..), Edge(..), EdgeId(..), Relation(..), Confidence(..))
import Graphos.Infrastructure.FileSystem.Conversation (saveConversationToFile)
import Graphos.Infrastructure.Server.MCP
import Graphos.UseCase.LiveGraph (LiveGraph(..))

-- ───────────────────────────────────────────────
-- Fixtures
-- ───────────────────────────────────────────────

mkNode :: T.Text -> T.Text -> Node
mkNode i lbl = Node
  { nodeId = i, nodeLabel = fromText lbl
  , nodeFileType = CodeFile, nodeSourceFile = fromText "src/Auth.hs", nodeSource = Nothing
  , nodeLineStart = Nothing, nodeLineEnd = Nothing, nodeCommunityId = Nothing
  , nodeDegree = Nothing, nodeIsBridge = Nothing, nodeExtra = Nothing
  , nodeKind = Nothing, nodeSignature = Nothing, nodePresentBits = 0 }

mkEdge :: T.Text -> T.Text -> Edge
mkEdge s t = Edge (EdgeId (s <> "->" <> t)) s t Calls 1.0 (Confidence 1.0) Nothing

-- | Two code nodes matching "scoring" equally ("node_A" wins a tie) and a
-- router calling both, all in community 1.
fixtureNodes :: [Node]
fixtureNodes = [ mkNode "node_A" "scoringAlpha", mkNode "node_X" "scoringBeta", mkNode "router" "RequestRouter" ]

fixtureEdges :: [Edge]
fixtureEdges = [ mkEdge "router" "node_A", mkEdge "router" "node_X" ]

writeGraphFile :: FilePath -> IO FilePath
writeGraphFile dir = do
  let path = dir </> "graph.json"
  BSL.writeFile path $ encode $ Object $ KM.fromList
    [ ("schema_version", String "1")
    , ("nodes", Array (V.fromList (map toJSON fixtureNodes)))
    , ("edges", Array (V.fromList (map toJSON fixtureEdges)))
    , ("communities", toJSON (Map.fromList [(1 :: Int, map nodeId fixtureNodes)])) ]
  pure path

openServer :: FilePath -> FilePath -> IO McpServer
openServer graphPath memDir = do
  r <- openMcpServerFromFile defaultMcpLimits defaultTemporalConfig defaultHistoryBoostConfig
         defaultSemanticSearchSetup memDir graphPath
  either (\e -> fail ("graph did not load: " ++ T.unpack e)) (pure . fst) r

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

addConv :: McpServer -> T.Text -> [T.Text] -> IO T.Text
addConv srv q nodes = do
  o <- toolObject srv "add_conversation"
         [ ("question", String q), ("answer_summary", String "an answer")
         , ("source_nodes", Array (V.fromList (map String nodes))) ]
  case KM.lookup "conversation_id" o of
    Just (String c) -> pure c
    _ -> expectationFailure "no conversation_id" >> pure ""

-- | conversation_history ids for a node (optionally with a query).
idsForNode :: McpServer -> [(T.Text, Value)] -> IO [T.Text]
idsForNode srv kvs = do
  o <- toolObject srv "conversation_history" kvs
  pure $ case KM.lookup "conversation_ids" o of
    Just (Array xs) -> [ t | String t <- V.toList xs ]
    _ -> []

selected :: McpServer -> Bool -> IO [T.Text]
selected srv hist = do
  o <- toolObject srv "select_context"
         [ ("question", String "scoring"), ("include_history", Bool hist), ("verbose", Bool True) ]
  pure $ case KM.lookup "node_metadata" o of
    Just (Array xs) -> [ t | Object m <- V.toList xs, Just (String t) <- [KM.lookup "id" m] ]
    _ -> []

rank :: T.Text -> [T.Text] -> Int
rank x = length . takeWhile (/= x)

convAt :: T.Text -> T.Text -> [T.Text] -> ConversationNode
convAt cid ts nodes = ConversationNode
  { convId = cid, convQuestion = "question " <> cid, convSummary = "summary"
  , convTimestamp = ts, convRelevantNodes = nodes, convTokensUsed = 0 }

-- ───────────────────────────────────────────────
-- Spec
-- ───────────────────────────────────────────────

spec :: Spec
spec = describe "MCP conversation reverse index (conversation-reverse-index)" $ do
  it "returns exactly the conversations referencing a node, newest first (Conversations that discussed a node)" $
    withSystemTempDirectory "rev-idx" $ \dir -> do
      graphPath <- writeGraphFile dir
      srv <- openServer graphPath (dir </> "memory")
      c1 <- addConv srv "how is the beta score computed" ["node_X", "router"]
      _ <- addConv srv "unrelated routing question" ["router"]
      c3 <- addConv srv "beta score again" ["node_X"]
      idsForNode srv [("node_id", String "node_X")] `shouldReturn` [c3, c1]
      idsForNode srv [("node_id", String "node_X"), ("limit", Number 1)] `shouldReturn` [c3]
      idsForNode srv [("node_id", String "nobody")] `shouldReturn` []

  it "filters the node's conversations by query when both are given" $
    withSystemTempDirectory "rev-idx" $ \dir -> do
      graphPath <- writeGraphFile dir
      srv <- openServer graphPath (dir </> "memory")
      _ <- addConv srv "how is the beta score computed" ["node_X"]
      c2 <- addConv srv "zanzibar validation" ["node_X"]
      _ <- addConv srv "zanzibar routing" ["router"]
      idsForNode srv [("node_id", String "node_X"), ("query", String "zanzibar")] `shouldReturn` [c2]

  it "sees a conversation added in the same session (Index follows add_conversation)" $
    withSystemTempDirectory "rev-idx" $ \dir -> do
      graphPath <- writeGraphFile dir
      srv <- openServer graphPath (dir </> "memory")
      idsForNode srv [("node_id", String "node_A")] `shouldReturn` []
      c <- addConv srv "alpha question" ["node_A"]
      idsForNode srv [("node_id", String "node_A")] `shouldReturn` [c]
      o <- toolObject srv "conversation_history" [("node_id", String "node_A")]
      KM.lookup "in_memory" o `shouldSatisfy` \v -> case v of
        Just (Array xs) -> any (\x -> case x of String t -> "an answer" `T.isInfixOf` t; _ -> False) (V.toList xs)
        _ -> False

  it "names both arguments when neither query nor node_id is given (Neither query nor node_id)" $
    withSystemTempDirectory "rev-idx" $ \dir -> do
      graphPath <- writeGraphFile dir
      srv <- openServer graphPath (dir </> "memory")
      out <- callTool srv "conversation_history" (args [("limit", Number 3)])
      case out of
        ToolDone (Left err) -> do
          err `shouldSatisfy` T.isInfixOf "query"
          err `shouldSatisfy` T.isInfixOf "node_id"
        ToolDone r -> expectationFailure ("expected an error, got " ++ show r)
        _ -> expectationFailure "expected a finished call"

  it "answers a node lookup in the next session for a conversation saved in the previous one" $
    withSystemTempDirectory "rev-idx-restart" $ \dir -> do
      graphPath <- writeGraphFile dir
      let memDir = dir </> "memory"
      -- older conversations from earlier sessions, on disk
      saveConversationToFile memDir (convAt "conv_20260101T000000Z" "2026-01-01T000000Z" ["node_X"])
      saveConversationToFile memDir (convAt "conv_20260301T000000Z" "2026-03-01T000000Z" ["node_X", "ghost"])
      -- session 1
      srv1 <- openServer graphPath memDir
      cNew <- addConv srv1 "beta score in session one" ["node_X"]
      -- session 2: a fresh server on the same graph and memory directory
      srv2 <- openServer graphPath memDir
      idsForNode srv2 [("node_id", String "node_X")]
        `shouldReturn` [cNew, "conv_20260301T000000Z", "conv_20260101T000000Z"]
      -- a reference to a node absent from the graph is kept in the index
      idsForNode srv2 [("node_id", String "ghost")] `shouldReturn` ["conv_20260301T000000Z"]
      -- and the restored discussion boosts the node in history-aware selection
      ids <- selected srv2 True
      rank "node_X" ids `shouldSatisfy` (< rank "node_A" ids)

  it "boosts a discussed node with include_history only, leaving degrees and history-free selection alone" $
    withSystemTempDirectory "rev-idx" $ \dir -> do
      graphPath <- writeGraphFile dir
      srv <- openServer graphPath (dir </> "memory")
      plainHist <- selected srv True
      plainCode <- selected srv False
      rank "node_A" plainHist `shouldSatisfy` (< rank "node_X" plainHist)
      deg0 <- (\st -> degree (lgGraph (mcpLive st)) "node_X") <$> readMcpState srv
      _ <- addConv srv "a beta question" ["node_X"]
      boosted <- selected srv True
      rank "node_X" boosted `shouldSatisfy` (< rank "node_A" boosted)
      selected srv False `shouldReturn` plainCode
      deg1 <- (\st -> degree (lgGraph (mcpLive st)) "node_X") <$> readMcpState srv
      deg1 `shouldBe` deg0

  it "keeps a node's conversations across its deletion and re-creation by cypher_mutate" $
    withSystemTempDirectory "rev-idx" $ \dir -> do
      graphPath <- writeGraphFile dir
      srv <- openServer graphPath (dir </> "memory")
      c <- addConv srv "a beta question" ["node_X"]
      _ <- toolObject srv "cypher_mutate" [("query", String "MATCH (n) WHERE n.id = 'node_X' DETACH DELETE n")]
      st1 <- readMcpState srv
      Map.member "node_X" (gNodes (lgGraph (mcpLive st1))) `shouldBe` False
      idsForNode srv [("node_id", String "node_X")] `shouldReturn` [c]
      ids1 <- selected srv True
      ids1 `shouldNotContain` ["node_X"]
      _ <- toolObject srv "cypher_mutate"
             [("query", String "CREATE (n:Function {id: 'node_X', label: 'scoringBeta'})")]
      idsForNode srv [("node_id", String "node_X")] `shouldReturn` [c]
      st2 <- readMcpState srv
      Map.member "node_X" (gNodes (lgGraph (mcpLive st2))) `shouldBe` True
      Map.keys (lgDiscussed (mcpLive st2)) `shouldBe` ["node_X"]
      -- the re-created node (in no community any more) is still selected
      ids2 <- selected srv True
      ids2 `shouldContain` ["node_X"]

  it "selects a node created by cypher_mutate that matches the question (no empty selection)" $
    withSystemTempDirectory "rev-idx" $ \dir -> do
      graphPath <- writeGraphFile dir
      srv <- openServer graphPath (dir </> "memory")
      _ <- toolObject srv "cypher_mutate"
             [("query", String "CREATE (n:Function {id: 'f_quasar', label: 'quasarScanner'})")]
      o <- toolObject srv "select_context" [("question", String "quasar"), ("verbose", Bool True)]
      KM.lookup "nodes_selected" o `shouldSatisfy` maybe False (/= Number 0)
      ids <- case KM.lookup "node_metadata" o of
        Just (Array xs) -> pure [ t | Object m <- V.toList xs, Just (String t) <- [KM.lookup "id" m] ]
        _ -> pure []
      ids `shouldContain` ["f_quasar"]
