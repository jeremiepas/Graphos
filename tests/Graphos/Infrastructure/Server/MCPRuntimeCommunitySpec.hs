{-# LANGUAGE ScopedTypeVariables #-}
-- | Communities of nodes created through @cypher_mutate@
-- (mcp-graph-mutation-tools), end to end through 'newMcpServer' /
-- 'callTool': neighbour-majority assignment, runtime singletons, the
-- background re-cluster with a stubbed clusterer, persistence of the live
-- communities, and that context selection and node search reach created
-- nodes.
module Graphos.Infrastructure.Server.MCPRuntimeCommunitySpec (spec) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (ErrorCall(..), throwIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar, readMVar, tryPutMVar)
import Control.Monad (forM, forM_, void)
import Data.Aeson (Value(..), encode, toJSON)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BSL
import Data.IORef (newIORef, readIORef, writeIORef, atomicModifyIORef')
import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Text.Short (fromText)
import qualified Data.Vector as V
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Hspec

import Graphos.Domain.Types (Node(..), FileType(..), Edge(..), EdgeId(..), Relation(..), Confidence(..)
                            , CommunityMap, extractionFromLists)
import Graphos.Domain.Graph (Graph, buildGraph, gNodes)
import Graphos.Domain.Config (defaultTemporalConfig, defaultHistoryBoostConfig)
import Graphos.Domain.Context (chatCommunityId)
import Graphos.UseCase.LiveGraph (LiveGraph(..))
import Graphos.UseCase.Load (loadGraphFromFile, LoadResult(..))
import Graphos.Infrastructure.Server.MCP

-- ───────────────────────────────────────────────
-- Fixture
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

fixtureNodes :: [Node]
fixtureNodes = [ mkNode "f1" "SessionValidator", mkNode "f2" "TokenChecker", mkNode "g1" "PersistentStore" ]

fixtureEdges :: [Edge]
fixtureEdges = [ mkEdge "f1" "f2" ]

fixture :: Graph
fixture = buildGraph False (extractionFromLists fixtureNodes fixtureEdges)

-- | @f1@ is in community 4; the highest community id is 12.
fixtureComms :: CommunityMap
fixtureComms = Map.fromList [(4, ["f1", "f2"]), (12, ["g1"])]

withServer :: (McpServer -> IO a) -> IO a
withServer act = withSystemTempDirectory "mcp-runtime-comm" $ \dir ->
  newSessionServer defaultMcpLimits (dir </> "memory") fixture fixtureComms >>= act

args :: [(T.Text, Value)] -> KM.KeyMap Value
args kvs = KM.fromList [ (Key.fromText k, v) | (k, v) <- kvs ]

ok :: ToolOutcome (Either T.Text Value) -> IO (KM.KeyMap Value)
ok (ToolDone (Right (Object o))) = pure o
ok (ToolDone (Right v)) = expectationFailure ("not an object: " ++ show v) >> pure KM.empty
ok (ToolDone (Left e)) = expectationFailure ("tool error: " ++ T.unpack e) >> pure KM.empty
ok (ToolFailed e) = expectationFailure ("tool failed: " ++ T.unpack e) >> pure KM.empty
ok (ToolTimedOut _) = expectationFailure "tool timed out" >> pure KM.empty

mutate :: McpServer -> T.Text -> IO (KM.KeyMap Value)
mutate srv q = callTool srv "cypher_mutate" (args [("query", String q)]) >>= ok

mutateErr :: McpServer -> T.Text -> IO T.Text
mutateErr srv q = do
  r <- callTool srv "cypher_mutate" (args [("query", String q)])
  case r of
    ToolDone (Left e) -> pure e
    _ -> expectationFailure ("expected an error for " ++ T.unpack q) >> pure ""

field :: T.Text -> KM.KeyMap Value -> Maybe Value
field k = KM.lookup (Key.fromText k)

assigned :: KM.KeyMap Value -> Maybe Value
assigned = field "assigned_communities"

communityOf :: McpServer -> T.Text -> IO (Maybe Value)
communityOf srv nid = do
  r <- callTool srv "get_community" (args [("node_id", String nid)])
  case r of
    ToolDone (Right (Object o)) -> pure (field "community_id" o)
    _ -> pure Nothing

liveOf :: McpServer -> IO LiveGraph
liveOf srv = mcpLive <$> readMcpState srv

-- | Every code node in exactly one community, none in community 0.
expectPartition :: LiveGraph -> Expectation
expectPartition lg = do
  let code = Map.keysSet (gNodes (lgGraph lg))
      members = [ m | (c, ms) <- Map.toList (lgCommunities lg), c /= chatCommunityId
                    , m <- ms, Set.member m code ]
  sort members `shouldBe` Set.toAscList code
  [ m | m <- Map.findWithDefault [] chatCommunityId (lgCommunities lg), Set.member m code ] `shouldBe` []
  filter null (Map.elems (lgCommunities lg)) `shouldBe` []

obj :: [(T.Text, Value)] -> Value
obj = Object . args

createNear :: Int -> T.Text
createNear i = "MATCH (a) WHERE a.id = 'f1' CREATE (n:Function {id: 'helper" <> T.pack (show i)
               <> "', label: 'helper" <> T.pack (show i) <> "'}), (n)-[:Calls]->(a)"

-- | A clusterer stub: every code node in one community numbered 0 (so the
-- server must renumber it away from community 0), counting its calls.
oneCommunity :: Graph -> (CommunityMap, Map.Map Int Double)
oneCommunity g = (Map.singleton 0 (Map.keys (gNodes g)), Map.singleton 0 0.5)

-- ───────────────────────────────────────────────
-- Spec
-- ───────────────────────────────────────────────

spec :: Spec
spec = describe "Runtime communities of cypher_mutate (mcp-graph-mutation-tools)" $ do
  it "describes community assignment and re-clustering in the tools/list entry of cypher_mutate" $ do
    let descs = [ d | (n, d, _) <- allTools, n == "cypher_mutate" ]
    length descs `shouldBe` 1
    forM_ descs $ \d -> forM_ ["assigned_communities", "recluster_scheduled", "community ids may change"
                               , "live communities", "recluster_after"] $ \w ->
      d `shouldSatisfy` T.isInfixOf w
  assignmentSpec
  validationSpec
  reachSpec
  reclusterSpec
  persistenceSpec
  metadataCommunitySpec

assignmentSpec :: Spec
assignmentSpec = describe "Community assignment for nodes created at runtime" $ do
  it "Node joins its neighbour's community" $ withServer $ \srv -> do
    r <- mutate srv "MATCH (a {id: 'f1'}) CREATE (n:Function {id: 'f_new'})-[:Calls]->(a)"
    assigned r `shouldBe` Just (obj [("f_new", Number 4)])
    communityOf srv "f_new" `shouldReturn` Just (Number 4)
    liveOf srv >>= expectPartition

  it "Isolated node gets its own community, not community 0" $ withServer $ \srv -> do
    r <- mutate srv "CREATE (n:Concept {id: 'c_new'})"
    assigned r `shouldBe` Just (obj [("c_new", Number 13)])
    communityOf srv "c_new" `shouldReturn` Just (Number 13)

  it "Singleton joins a community when connected" $ withServer $ \srv -> do
    _ <- mutate srv "CREATE (n:Concept {id: 'c_new'})"
    r <- mutate srv "MATCH (c), (a) WHERE c.id = 'c_new' AND a.id = 'f1' CREATE (c)-[:Calls]->(a)"
    assigned r `shouldBe` Just (obj [])
    communityOf srv "c_new" `shouldReturn` Just (Number 4)
    lg <- liveOf srv
    Map.member 13 (lgCommunities lg) `shouldBe` False
    expectPartition lg

  it "Cypher n.community and get_node report the assigned community" $ withServer $ \srv -> do
    r <- mutate srv "MATCH (a {id: 'f1'}) CREATE (n:Function {id: 'f_new'})-[:Calls]->(a)"
    assigned r `shouldBe` Just (obj [("f_new", Number 4)])
    q <- callTool srv "cypher_query" (args [("query", String "MATCH (n) WHERE n.id = 'f_new' RETURN n.community")]) >>= ok
    field "rows" q `shouldBe` Just (toJSON [[Number 4]])
    gn <- callTool srv "get_node" (args [("node_id", String "f_new")]) >>= ok
    field "community_id" gn `shouldBe` Just (Number 4)
    -- loaded nodes report their community as well
    q2 <- callTool srv "cypher_query" (args [("query", String "MATCH (n) WHERE n.id = 'g1' RETURN n.community")]) >>= ok
    field "rows" q2 `shouldBe` Just (toJSON [[Number 12]])

  it "rejects writing the community property, applying nothing" $ withServer $ \srv -> do
    st0 <- liveOf srv
    e1 <- mutateErr srv "MATCH (n) WHERE n.id = 'f1' SET n.community = 12"
    e1 `shouldSatisfy` T.isInfixOf "community"
    e2 <- mutateErr srv "MATCH (n) WHERE n.id = 'f1' REMOVE n.community"
    e2 `shouldSatisfy` T.isInfixOf "community"
    e3 <- mutateErr srv "CREATE (n:Function {id: 'x', community: 4})"
    e3 `shouldSatisfy` T.isInfixOf "community"
    st1 <- liveOf srv
    lgVersion st1 `shouldBe` lgVersion st0
    lgCommunities st1 `shouldBe` lgCommunities st0

  it "Node joins its neighbour's community when that is code community 0" $
    withSystemTempDirectory "mcp-runtime-comm" $ \dir -> do
      srv <- newSessionServer defaultMcpLimits (dir </> "memory") fixture
               (Map.fromList [(0, ["f1", "f2"]), (12, ["g1"])])
      r <- mutate srv "MATCH (a {id: 'f1'}) CREATE (n:Function {id: 'f_new'})-[:Calls]->(a)"
      assigned r `shouldBe` Just (obj [("f_new", Number 0)])
      communityOf srv "f_new" `shouldReturn` Just (Number 0)
      i <- mutate srv "CREATE (n:Concept {id: 'c_new'})"
      assigned i `shouldBe` Just (obj [("c_new", Number 13)])

  it "a deleted node leaves its community, and an emptied community is removed" $ withServer $ \srv -> do
    _ <- mutate srv "MATCH (n) WHERE n.id = 'g1' DETACH DELETE n"
    lg <- liveOf srv
    Map.member 12 (lgCommunities lg) `shouldBe` False
    expectPartition lg

  it "reports no assignment and no re-cluster for a property-only mutation" $ withServer $ \srv -> do
    r <- mutate srv "MATCH (n) WHERE n.id = 'f1' SET n.label = 'Renamed'"
    assigned r `shouldBe` Just (obj [])
    field "recluster_scheduled" r `shouldBe` Just (Bool False)

  it "places nodes created by concurrent writers under the write lock" $ withServer $ \srv -> do
    dones <- forM [1 .. 8 :: Int] $ \w -> do
      d <- newEmptyMVar
      void $ forkIO $ do
        rs <- forM [1 .. 5 :: Int] $ \k -> callTool srv "cypher_mutate" (args [("query", String (createNear (w * 100 + k)))])
        putMVar d [ () | ToolDone (Right _) <- rs ]
      pure d
    oks <- concat <$> mapM takeMVar dones
    length oks `shouldBe` 40
    lg <- liveOf srv
    Map.size (gNodes (lgGraph lg)) `shouldBe` 43
    lgVersion lg `shouldBe` 40
    sort (Map.findWithDefault [] 4 (lgCommunities lg)) `shouldBe`
      sort ("f1" : "f2" : [ "helper" <> T.pack (show (w * 100 + k)) | w <- [1 .. 8 :: Int], k <- [1 .. 5 :: Int] ])
    expectPartition lg

validationSpec :: Spec
validationSpec = describe "invalid input" $ do
  it "rejects a missing query, a parse error, a duplicate id and an unknown relation, applying nothing" $
    withServer $ \srv -> do
      st0 <- liveOf srv
      e1 <- do
        r <- callTool srv "cypher_mutate" (args [])
        case r of
          ToolDone (Left e) -> pure e
          _ -> expectationFailure "expected a missing-argument error" >> pure ""
      e1 `shouldSatisfy` T.isInfixOf "query"
      e2 <- mutateErr srv "CREATE (n:Function {id: "
      e2 `shouldSatisfy` T.isInfixOf "parse"
      _ <- mutateErr srv "CREATE (n:Function {id: 'f1'})"
      _ <- mutateErr srv "MATCH (a), (b) WHERE a.id = 'f1' AND b.id = 'g1' CREATE (a)-[:NotARelation]->(b)"
      st1 <- liveOf srv
      lgVersion st1 `shouldBe` lgVersion st0
      lgCommunities st1 `shouldBe` lgCommunities st0

reachSpec :: Spec
reachSpec = describe "reads reach created nodes" $ do
  it "select_context and search_semantic return a node created next to a community" $ withServer $ \srv -> do
    _ <- mutate srv "MATCH (a) WHERE a.id = 'f1' CREATE (n:Function {id: 'q_new', label: 'QuasarDispatcher'}), (n)-[:Calls]->(a)"
    sc <- callTool srv "select_context" (args [("question", String "QuasarDispatcher"), ("verbose", Bool True)]) >>= ok
    show (field "node_metadata" sc) `shouldContain` "q_new"
    ss <- callTool srv "search_semantic" (args [("query", String "QuasarDispatcher"), ("mode", String "text")]) >>= ok
    show (field "results" ss) `shouldContain` "q_new"

  it "select_context reaches an isolated created node through its own community" $ withServer $ \srv -> do
    _ <- mutate srv "CREATE (n:Concept {id: 'c_new', label: 'ZephyrineConcept'})"
    sc <- callTool srv "select_context" (args [("question", String "ZephyrineConcept"), ("verbose", Bool True)]) >>= ok
    show (field "node_metadata" sc) `shouldContain` "c_new"

reclusterSpec :: Spec
reclusterSpec = describe "Periodic re-clustering after structural mutations" $ do
  it "Threshold triggers a re-cluster; community 0 is carried over" $
    withSystemTempDirectory "mcp-recluster" $ \dir -> do
      calls <- newIORef (0 :: Int)
      let stub g = atomicModifyIORef' calls (\n -> (n + 1, ())) >> pure (oneCommunity g)
      srv <- withReclustering (ReclusterSetup 3 stub)
               <$> newSessionServer defaultMcpLimits (dir </> "memory") fixture fixtureComms
      _ <- callTool srv "add_conversation" (args [("question", String "why"), ("source_nodes", toJSON ["f1" :: T.Text])]) >>= ok
      zeroBefore <- Map.lookup chatCommunityId . lgCommunities <$> liveOf srv
      rs <- mapM (mutate srv . createNear) [1, 2, 3]
      map (field "recluster_scheduled") rs `shouldBe` map (Just . Bool) [False, False, True]
      awaitRecluster srv
      readIORef calls `shouldReturn` 1
      lg <- liveOf srv
      expectPartition lg
      Map.keys (Map.delete chatCommunityId (lgCommunities lg)) `shouldBe` [1]
      Map.lookup chatCommunityId (lgCommunities lg) `shouldBe` zeroBefore
      lgReclusters lg `shouldBe` 1
      lgRuntimeCommunities lg `shouldBe` Set.empty
      q <- callTool srv "cypher_query" (args [("query", String "MATCH (n) WHERE n.id = 'g1' RETURN n.community")]) >>= ok
      field "rows" q `shouldBe` Just (toJSON [[Number 1]])
      gn <- callTool srv "get_node" (args [("node_id", String "f1")]) >>= ok
      field "community_id" gn `shouldBe` Just (Number 1)
      r4 <- mutate srv (createNear 4)
      field "recluster_scheduled" r4 `shouldBe` Just (Bool False)
      assigned r4 `shouldBe` Just (obj [("helper4", Number 1)])

  it "makes nodes whose community a re-cluster changed unsent for differential select_context" $
    withSystemTempDirectory "mcp-recluster" $ \dir -> do
      srv <- withReclustering (ReclusterSetup 1 (pure . oneCommunity))
               <$> newSessionServer defaultMcpLimits (dir </> "memory") fixture fixtureComms
      let sel = callTool srv "select_context"
                  (args [("question", String "SessionValidator"), ("verbose", Bool True), ("differential", Bool True)]) >>= ok
          selectedIds o = case field "node_metadata" o of
            Just (Array xs) -> [ i | Object m <- V.toList xs, Just (String i) <- [field "id" m] ]
            _ -> []
      first <- sel
      selectedIds first `shouldContain` ["f1"]
      again <- sel
      selectedIds again `shouldNotContain` ["f1"]
      -- a property-free structural mutation far from f1, then the re-cluster
      -- moves f1 from community 4 to 1 and stamps its record
      _ <- mutate srv "CREATE (n:Concept {id: 'far'})"
      awaitRecluster srv
      communityOf srv "f1" `shouldReturn` Just (Number 1)
      after' <- sel
      selectedIds after' `shouldContain` ["f1"]

  it "never re-clusters when recluster_after is 0" $
    withSystemTempDirectory "mcp-recluster" $ \dir -> do
      calls <- newIORef (0 :: Int)
      let stub g = atomicModifyIORef' calls (\n -> (n + 1, ())) >> pure (oneCommunity g)
      srv <- withReclustering (ReclusterSetup 0 stub)
               <$> newSessionServer defaultMcpLimits (dir </> "memory") fixture fixtureComms
      rs <- mapM (mutate srv . createNear) [1 .. 5]
      map (field "recluster_scheduled") rs `shouldBe` replicate 5 (Just (Bool False))
      awaitRecluster srv
      readIORef calls `shouldReturn` 0

  it "Reads continue during a re-cluster" $
    withSystemTempDirectory "mcp-recluster" $ \dir -> do
      started <- newEmptyMVar
      gate <- newEmptyMVar
      let stub g = do
            void (tryPutMVar started ())
            readMVar gate
            pure (oneCommunity g)
      srv <- withReclustering (ReclusterSetup 1 stub)
               <$> newSessionServer defaultMcpLimits (dir </> "memory") fixture fixtureComms
      r <- mutate srv (createNear 1)
      field "recluster_scheduled" r `shouldBe` Just (Bool True)
      takeMVar started
      got <- timeout 5000000 (callTool srv "get_node" (args [("node_id", String "helper1")]) >>= ok)
      fmap (field "id") got `shouldBe` Just (Just (String "helper1"))
      -- a write that changes no structure goes through too
      w <- timeout 5000000 (mutate srv "MATCH (n) WHERE n.id = 'f1' SET n.label = 'Renamed'")
      fmap (const ()) w `shouldBe` Just ()
      putMVar gate ()
      awaitRecluster srv
      lg <- liveOf srv
      Map.keys (lgCommunities lg) `shouldBe` [1]
      expectPartition lg

  it "Re-cluster overtaken by a mutation: published over the current graph, then run again" $
    withSystemTempDirectory "mcp-recluster" $ \dir -> do
      started <- newEmptyMVar
      gate <- newEmptyMVar
      seen <- newIORef ([] :: [Int])
      let stub g = do
            n <- atomicModifyIORef' seen (\xs -> (Map.size (gNodes g) : xs, length xs))
            if n == 0 then putMVar started () >> readMVar gate else pure ()
            -- each run's partition names the graph size it saw
            pure (Map.singleton (Map.size (gNodes g)) (Map.keys (gNodes g)), Map.empty)
      srv <- withReclustering (ReclusterSetup 1 stub)
               <$> newSessionServer defaultMcpLimits (dir </> "memory") fixture fixtureComms
      _ <- mutate srv (createNear 1)
      takeMVar started
      _ <- mutate srv (createNear 2)
      putMVar gate ()
      awaitRecluster srv
      reverse <$> readIORef seen `shouldReturn` [4, 5]
      lg <- liveOf srv
      -- the first run published with helper2 placed by the runtime rule;
      -- the second run, over all five nodes, published after it
      Map.toList (lgCommunities lg) `shouldBe` [(1, sort (Map.keys (gNodes (lgGraph lg))))]
      lgReclusters lg `shouldBe` 2
      Map.size (gNodes (lgGraph lg)) `shouldBe` 5

  it "publishes the first run's partition over the current graph, placing nodes created meanwhile" $
    withSystemTempDirectory "mcp-recluster" $ \dir -> do
      started <- newEmptyMVar
      gate <- newEmptyMVar
      let stub g = do
            void (tryPutMVar started ())
            readMVar gate
            pure (oneCommunity g)
      srv <- withReclustering (ReclusterSetup 2 stub)
               <$> newSessionServer defaultMcpLimits (dir </> "memory") fixture fixtureComms
      _ <- mutate srv (createNear 1)
      _ <- mutate srv (createNear 2)
      takeMVar started
      -- created after the snapshot, next to f1; then a deletion of a snapshot node
      _ <- mutate srv (createNear 3)
      _ <- mutate srv "MATCH (n) WHERE n.id = 'g1' DETACH DELETE n"
      putMVar gate ()
      -- the snapshot missed two structural mutations: with threshold 2 the
      -- worker runs again over the current graph
      awaitRecluster srv
      lg <- liveOf srv
      expectPartition lg
      lgReclusters lg `shouldBe` 2
      Map.member "g1" (lgNodeComm lg) `shouldBe` False
      Map.lookup "helper3" (lgNodeComm lg) `shouldBe` Map.lookup "f1" (lgNodeComm lg)

  it "is not starved by a stream of mutations faster than one clustering" $
    withSystemTempDirectory "mcp-recluster" $ \dir -> do
      let stub g = threadDelay 100000 >> pure (oneCommunity g)
      srv <- withReclustering (ReclusterSetup 1 stub)
               <$> newSessionServer defaultMcpLimits (dir </> "memory") fixture fixtureComms
      stop <- newIORef False
      done <- newEmptyMVar
      void $ forkIO $ do
        let loop i = do
              halt <- readIORef stop
              if halt then putMVar done i else do
                _ <- callTool srv "cypher_mutate" (args [("query", String (createNear i))])
                threadDelay 5000
                loop (i + 1)
        loop (1 :: Int)
      -- while mutations keep arriving (every ~5 ms, a clustering takes 100 ms)
      let waitFor k = do
            lg <- liveOf srv
            if lgReclusters lg >= k then pure True else threadDelay 20000 >> waitFor k
      published <- timeout 20000000 (waitFor 3)
      writeIORef stop True
      n <- takeMVar done
      published `shouldBe` Just True
      n `shouldSatisfy` (> 3)
      awaitRecluster srv
      liveOf srv >>= expectPartition

  it "restarts after a clusterer that throws, on the next structural mutation" $
    withSystemTempDirectory "mcp-recluster" $ \dir -> do
      calls <- newIORef (0 :: Int)
      let stub g = do
            n <- atomicModifyIORef' calls (\k -> (k + 1, k))
            if n == 0 then throwIO (ErrorCall "clusterer exploded") else pure (oneCommunity g)
      srv <- withReclustering (ReclusterSetup 1 stub)
               <$> newSessionServer defaultMcpLimits (dir </> "memory") fixture fixtureComms
      _ <- mutate srv (createNear 1)
      awaitRecluster srv
      readIORef calls `shouldReturn` 1
      lgReclusters <$> liveOf srv `shouldReturn` 0
      communityOf srv "helper1" `shouldReturn` Just (Number 4)
      r <- mutate srv (createNear 2)
      field "recluster_scheduled" r `shouldBe` Just (Bool True)
      awaitRecluster srv
      readIORef calls `shouldReturn` 2
      lg <- liveOf srv
      lgReclusters lg `shouldBe` 1
      expectPartition lg

  it "keeps a conversation recorded during a re-cluster in community 0, selectable with history" $
    withSystemTempDirectory "mcp-recluster" $ \dir -> do
      started <- newEmptyMVar
      gate <- newEmptyMVar
      let stub g = do
            void (tryPutMVar started ())
            readMVar gate
            pure (oneCommunity g)
      srv <- withReclustering (ReclusterSetup 1 stub)
               <$> newSessionServer defaultMcpLimits (dir </> "memory") fixture fixtureComms
      _ <- mutate srv (createNear 1)
      takeMVar started
      c <- callTool srv "add_conversation"
             (args [("question", String "zanzibar retries"), ("source_nodes", toJSON ["f1" :: T.Text])]) >>= ok
      let convId' = case field "conversation_id" c of
            Just (String i) -> i
            _ -> ""
      putMVar gate ()
      awaitRecluster srv
      lg <- liveOf srv
      lgReclusters lg `shouldBe` 1
      Map.lookup chatCommunityId (lgCommunities lg) `shouldBe` Just [convId']
      expectPartition lg
      sc <- callTool srv "select_context"
              (args [("question", String "zanzibar"), ("include_history", Bool True), ("verbose", Bool True)]) >>= ok
      show (field "node_metadata" sc) `shouldContain` T.unpack convId'

-- | A JGF graph whose nodes carry @metadata.community_id@ but whose
-- @graph.metadata.graphos@ has no @communities@ section (#333).
metadataCommunitySpec :: Spec
metadataCommunitySpec = describe "get_community on a JGF graph with node-metadata communities only" $
  it "finds the community rebuilt from the nodes' community_id" $
    withSystemTempDirectory "mcp-meta-comm" $ \dir -> do
      r <- openMcpServerFromFile defaultMcpLimits defaultTemporalConfig defaultHistoryBoostConfig
             defaultSemanticSearchSetup (dir </> "memory") "tests/fixtures/jgf/community-metadata-only.json"
      srv <- either (\e -> fail ("graph did not load: " ++ T.unpack e)) (pure . fst) r
      c <- callTool srv "get_community" (args [("node_id", String "auth_login")]) >>= ok
      field "community_id" c `shouldBe` Just (Number 0)
      field "members" c `shouldBe` Just (Number 2)
      field "member_ids" c `shouldBe` Just (toJSON ["auth_login", "auth_token" :: T.Text])
      s <- callTool srv "get_community" (args [("node_id", String "store_save")]) >>= ok
      field "community_id" s `shouldBe` Just (Number 3)

persistenceSpec :: Spec
persistenceSpec = describe "Persistence carries live communities" $ do
  let writeGraphFile dir = do
        let path = dir </> "graph.json"
        BSL.writeFile path $ encode $ Object $ KM.fromList
          [ ("schema_version", String "1")
          , ("nodes", Array (V.fromList (map toJSON fixtureNodes)))
          , ("edges", Array (V.fromList (map toJSON fixtureEdges)))
          , ("communities", toJSON fixtureComms)
          , ("community_labels", toJSON (Map.fromList [(4 :: Int, "Auth" :: T.Text), (12, "Storage")])) ]
        pure path
      open dir path = do
        r <- openMcpServerFromFile defaultMcpLimits defaultTemporalConfig defaultHistoryBoostConfig
               defaultSemanticSearchSetup (dir </> "memory") path
        either (\e -> fail ("graph did not load: " ++ T.unpack e)) (pure . fst) r
      reload path = loadGraphFromFile path >>= either (fail . T.unpack) pure

  it "Persisted runtime node keeps its community; conversations stay out of the file" $
    withSystemTempDirectory "mcp-persist-comm" $ \dir -> do
      path <- writeGraphFile dir
      srv <- open dir path
      c <- callTool srv "add_conversation" (args [("question", String "why"), ("source_nodes", toJSON ["f1" :: T.Text])]) >>= ok
      let convId' = case field "conversation_id" c of
            Just (String i) -> i
            _ -> ""
      convId' `shouldNotBe` ""
      _ <- mutate srv "MATCH (a {id: 'f1'}) CREATE (n:Function {id: 'f_new'})-[:Calls]->(a)"
      _ <- mutate srv "CREATE (n:Concept {id: 'c_new'})"
      r <- callTool srv "cypher_mutate" (args [("query", String "MATCH (n) WHERE n.id = 'g1' DETACH DELETE n"), ("persist", Bool True)]) >>= ok
      field "backup" r `shouldSatisfy` (/= Nothing)
      lr <- reload path
      Map.lookup 4 (lrCommunities lr) `shouldBe` Just ["f1", "f2", "f_new"]
      Map.lookup 13 (lrCommunities lr) `shouldBe` Just ["c_new"]
      Map.member 12 (lrCommunities lr) `shouldBe` False
      Map.member chatCommunityId (lrCommunities lr) `shouldBe` False
      concat (Map.elems (lrCommunities lr)) `shouldNotContain` [convId']
      Map.lookup 4 (lrCommunityLabels lr) `shouldBe` Just "Auth"
      fmap nodeCommunityId (Map.lookup "f_new" (gNodes (lrGraph lr))) `shouldBe` Just (Just 4)

  it "a persisted graph carries the re-clustered communities" $
    withSystemTempDirectory "mcp-persist-comm" $ \dir -> do
      path <- writeGraphFile dir
      srv0 <- open dir path
      let srv = withReclustering (ReclusterSetup 1 (pure . oneCommunity)) srv0
      _ <- mutate srv (createNear 1)
      awaitRecluster srv
      _ <- callTool srv "cypher_mutate" (args [("query", String "MATCH (n) WHERE n.id = 'f1' SET n.label = 'Renamed'"), ("persist", Bool True)]) >>= ok
      lr <- reload path
      Map.toList (lrCommunities lr) `shouldBe` [(1, ["f1", "f2", "g1", "helper1"])]
      lrCommunityLabels lr `shouldBe` Map.empty
      forM_ (Map.elems (gNodes (lrGraph lr))) $ \n -> nodeCommunityId n `shouldBe` Just 1
