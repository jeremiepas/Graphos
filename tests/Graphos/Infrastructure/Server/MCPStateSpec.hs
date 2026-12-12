-- | The live MCP server state (mcp-mutable-graph-state): every tool observes
-- a Cypher mutation and an in-session conversation, conversations leave the
-- code structure alone, and a reader never sees a half-applied mutation.
-- Scenarios run through the request loop, as MCPResilienceSpec does.
module Graphos.Infrastructure.Server.MCPStateSpec (spec) where

import Control.Concurrent (forkIO, yield)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar, newMVar, modifyMVar_, readMVar)
import Control.Monad (forM, forM_, replicateM, unless)
import Data.Aeson (Value(..), decodeStrict, encode, object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as BSL
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (nub)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Short (fromText)
import qualified Data.Vector as V
import System.FilePath ((</>))
import System.IO (IOMode(..), withBinaryFile)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import Test.QuickCheck hiding (Confidence)

import Graphos.Domain.Types (Node(..), FileType(..), Edge(..), EdgeId(..)
                            , Relation(..), Confidence(..), CommunityMap
                            , extractionFromLists)
import Graphos.Domain.Graph (Graph, buildGraph, gNodes, gEdges, degree)
import Graphos.Domain.Graph.Index (GraphIndex(..))
import Graphos.Domain.Graph.Analysis (CachedFGL(..))
import Graphos.Domain.Context (ConversationNode(..), chatCommunityId)
import Graphos.UseCase.Conversation (ConversationOverlay(..), emptyOverlay, addConversationToState, historyView)
import Graphos.UseCase.LiveGraph (LiveGraph(..), refreshDerived)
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

-- | A hub @router@ calling four handlers; @f1@ sits on the only path from
-- @router@ to @store@, so it is a bridge.
fixture :: Graph
fixture = buildGraph False $ extractionFromLists
  [ mkNode "router" "RequestRouter", mkNode "f1" "SessionValidator"
  , mkNode "h2" "LoginHandler", mkNode "h3" "LogoutHandler", mkNode "h4" "TokenRefresher"
  , mkNode "store" "PersistentStore" ]
  [ mkEdge "router" "f1", mkEdge "router" "h2", mkEdge "router" "h3", mkEdge "router" "h4"
  , mkEdge "f1" "store" ]

fixtureComms :: CommunityMap
fixtureComms = Map.fromList [(1, ["router", "f1", "h2", "h3", "h4"]), (2, ["store"])]

-- ───────────────────────────────────────────────
-- Request-loop helpers
-- ───────────────────────────────────────────────

-- | Feed one session the given lines and return one decoded object per
-- output line (any non-JSON line fails the test).
session :: [BS.ByteString] -> IO [KM.KeyMap Value]
session ls = withSystemTempDirectory "mcp-state" $ \dir -> do
  let inP = dir </> "in"
      outP = dir </> "out"
  BS.writeFile inP (BS.concat [l <> "\n" | l <- ls])
  withBinaryFile inP ReadMode $ \inH ->
    withBinaryFile outP WriteMode $ \outH ->
      runMCPSession defaultMcpLimits (dir </> "memory") fixture fixtureComms inH outH
  out <- BS.readFile outP
  forM (filter (not . BS.null) (C8.split '\n' out)) $ \l -> case decodeStrict l of
    Just (Object o) -> pure o
    _ -> expectationFailure ("non-JSON output line: " ++ show l) >> pure KM.empty

call :: Int -> T.Text -> [(T.Text, Value)] -> BS.ByteString
call i tool args = BSL.toStrict $ encode $ object
  [ "jsonrpc" .= ("2.0" :: T.Text), "id" .= i, "method" .= ("tools/call" :: T.Text)
  , "params" .= object [ "name" .= tool
                       , "arguments" .= KM.fromList [(Key.fromText k, v) | (k, v) <- args] ] ]

field :: T.Text -> KM.KeyMap Value -> Maybe Value
field k = KM.lookup (Key.fromText k)

isError :: KM.KeyMap Value -> Bool
isError = KM.member "error"

payload :: KM.KeyMap Value -> IO (KM.KeyMap Value)
payload o = case field "result" o of
  Just (Object r) | Just (Array cs) <- field "content" r
                  , [Object c] <- V.toList cs
                  , Just (String t) <- field "text" c
                  , Just (Object p) <- decodeStrict (TE.encodeUtf8 t) -> pure p
  _ -> expectationFailure ("not a tool result: " ++ show o) >> pure KM.empty

-- | The @id@ of every object in an array field.
idsIn :: T.Text -> KM.KeyMap Value -> [T.Text]
idsIn k p = case field k p of
  Just (Array a) -> [ i | Object o <- V.toList a, Just (String i) <- [field "id" o] ]
  _ -> []

texts :: T.Text -> KM.KeyMap Value -> [T.Text]
texts k p = case field k p of
  Just (Array a) -> [ t | String t <- V.toList a ]
  _ -> []

-- ───────────────────────────────────────────────
-- Spec
-- ───────────────────────────────────────────────

spec :: Spec
spec = describe "MCP live graph state" $ do
  pureSpec
  mutationSpec
  conversationSpec
  concurrencySpec

pureSpec :: Spec
pureSpec = describe "pure state model" $ do
  let conv = ConversationNode "conv_1" "how is auth wired" "via the router" "t" ["f1", "missing"] 0

  it "addConversationToState adds the node, its one-way edges and community 0 membership" $ do
    let (ov, comms) = addConversationToState conv emptyOverlay fixtureComms
    Map.keys (coNodes ov) `shouldBe` ["conv_1"]
    map (\e -> (edgeSource e, edgeTarget e)) (coEdges ov) `shouldBe` [("conv_1", "f1"), ("conv_1", "missing")]
    Map.lookup chatCommunityId comms `shouldBe` Just ["conv_1"]
    Map.delete chatCommunityId comms `shouldBe` fixtureComms
    -- recording it again replaces it rather than listing it twice
    let (ov2, comms2) = addConversationToState conv ov comms
    length (coEdges ov2) `shouldBe` 2
    Map.lookup chatCommunityId comms2 `shouldBe` Just ["conv_1"]

  it "historyView adds the overlay and drops edges to unknown nodes" $ do
    let (ov, _) = addConversationToState conv emptyOverlay fixtureComms
        view = historyView fixture ov
    Map.member "conv_1" (gNodes view) `shouldBe` True
    Map.member ("conv_1", "f1") (gEdges view) `shouldBe` True
    Map.member ("conv_1", "missing") (gEdges view) `shouldBe` False
    historyView fixture emptyOverlay `shouldBe` fixture

  it "historyView minus the overlay is the code graph (QuickCheck)" $
    property $ forAll genGraphAndConvs $ \(g, convs) ->
      let ov = foldl (\o c -> fst (addConversationToState c o Map.empty)) emptyOverlay convs
          view = historyView g ov
          ids = Map.keysSet (coNodes ov)
      in Map.withoutKeys (gNodes view) ids === gNodes g
         .&&. Map.filterWithKey (\(s, t) _ -> not (Set.member s ids || Set.member t ids)) (gEdges view)
              === gEdges g
         .&&. Set.isSubsetOf ids (Map.keysSet (gNodes view))

  it "refreshDerived drops a deleted node from the index and from every community" $ do
    st <- emptyMcpStateWith fixture fixtureComms
    let live = mcpLive st
        g' = buildGraph False $ extractionFromLists
               [ n | n <- Map.elems (gNodes fixture), nodeId n /= "f1" ]
               [ e | e <- Map.elems (gEdges fixture), edgeSource e /= "f1", edgeTarget e /= "f1" ]
        live' = refreshDerived True g' live
        idx = lgIndex live'
    concat (Map.elems (giLabelIndex idx)) `shouldNotContain` ["f1"]
    Map.member "f1" (giAdj idx) `shouldBe` False
    Map.member "f1" (cfgIdxMap (lgCachedFGL live')) `shouldBe` False
    concat (Map.elems (lgCommunities live')) `shouldNotContain` ["f1"]
    Map.member "f1" (lgNodeComm live') `shouldBe` False
    Set.member "f1" (lgBridges live) `shouldBe` True
    Set.member "f1" (lgBridges live') `shouldBe` False
    lgVersion live' `shouldBe` lgVersion live + 1

-- | A state over a graph and communities, through the server constructor.
emptyMcpStateWith :: Graph -> CommunityMap -> IO McpState
emptyMcpStateWith g comms = withSystemTempDirectory "mcp-state" $ \dir ->
  newSessionServer defaultMcpLimits (dir </> "memory") g comms >>= readMcpState

genGraphAndConvs :: Gen (Graph, [ConversationNode])
genGraphAndConvs = do
  n <- chooseInt (1, 12)
  let ids = [ T.pack ("n" ++ show i) | i <- [0 .. n - 1] ]
  es <- listOf ((,) <$> elements ids <*> elements ids)
  let g = buildGraph False $ extractionFromLists
            [ mkNode i ("label" <> i) | i <- ids ]
            [ mkEdge s t | (s, t) <- nub es, s /= t ]
  k <- chooseInt (0, 4)
  convs <- forM [1 .. k] $ \j -> do
    refs <- sublistOf (ids ++ ["ghost"])
    pure (ConversationNode (T.pack ("conv_" ++ show j)) "q" "a" "t" refs 0)
  pure (g, convs)

mutationSpec :: Spec
mutationSpec = describe "Cypher mutations" $ do
  it "index-backed tools see a Cypher mutation" $ do
    [m, q, n, c] <- session
      [ call 1 "cypher_mutate" [("query", String "CREATE (n:Function {id: 'f_new', label: 'brandNewHelper'})")]
      , call 2 "query_graph" [("question", String "brandNewHelper")]
      , call 3 "get_node" [("node_id", String "f_new")]
      , call 4 "cypher_query" [("query", String "MATCH (n:Function) RETURN n.id")] ]
    isError m `shouldBe` False
    qp <- payload q
    idsIn "nodes" qp `shouldContain` ["f_new"]
    isError n `shouldBe` False
    cp <- payload c
    show (field "rows" cp) `shouldContain` "f_new"

  it "a created node without neighbours gets a fresh community (mcp-graph-mutation-tools)" $ do
    [_, c] <- session
      [ call 1 "cypher_mutate" [("query", String "CREATE (n:Function {id: 'f_new', label: 'brandNewHelper'})")]
      , call 2 "get_community" [("node_id", String "f_new")] ]
    isError c `shouldBe` False
    cp <- payload c
    field "community_id" cp `shouldBe` Just (Number 3)

  it "a deleted node disappears from every tool" $ do
    [s0, m, gn, nb, q, sp, gc, s1, br] <- session
      [ call 1 "graph_stats" []
      , call 2 "cypher_mutate" [("query", String "MATCH (n) WHERE n.id = 'f1' DETACH DELETE n")]
      , call 3 "get_node" [("node_id", String "f1")]
      , call 4 "get_neighbors" [("node_id", String "f1")]
      , call 5 "query_graph" [("question", String "SessionValidator")]
      , call 6 "shortest_path" [("from", String "f1"), ("to", String "store")]
      , call 7 "get_community" [("node_id", String "router")]
      , call 8 "graph_stats" []
      , call 9 "bridge_nodes" [] ]
    isError m `shouldBe` False
    isError gn `shouldBe` True
    isError nb `shouldBe` True
    qp <- payload q
    idsIn "nodes" qp `shouldNotContain` ["f1"]
    spp <- payload sp
    field "found" spp `shouldBe` Just (Bool False)
    gcp <- payload gc
    texts "member_ids" gcp `shouldNotContain` ["f1"]
    field "members" gcp `shouldBe` Just (Number 4)
    p0 <- payload s0
    p1 <- payload s1
    field "node_count" p0 `shouldBe` Just (Number 6)
    field "node_count" p1 `shouldBe` Just (Number 5)
    brp <- payload br
    texts "bridge_nodes" brp `shouldNotContain` ["f1"]

  it "a failed mutation leaves the state unchanged" $ do
    [s0, m, s1, gn] <- session
      [ call 1 "graph_stats" []
      , call 2 "cypher_mutate" [("query", String "CREATE (n:Function {id: 'f1', label: 'Duplicate'})")]
      , call 3 "graph_stats" []
      , call 4 "get_node" [("node_id", String "f1")] ]
    isError m `shouldBe` True
    p0 <- payload s0
    p1 <- payload s1
    p1 `shouldBe` p0
    gp <- payload gn
    field "label" gp `shouldBe` Just (String "SessionValidator")

  it "a property-only mutation is visible to the index" $ do
    [_, q] <- session
      [ call 1 "cypher_mutate" [("query", String "MATCH (n) WHERE n.id = 'h4' SET n.label = 'RenamedQuasar'")]
      , call 2 "query_graph" [("question", String "RenamedQuasar")] ]
    qp <- payload q
    idsIn "nodes" qp `shouldContain` ["h4"]

conversationSpec :: Spec
conversationSpec = describe "in-session conversations" $ do
  it "a new conversation is visible in the same session" $ do
    [a, h] <- session
      [ call 1 "add_conversation" [ ("question", String "how is auth wired")
                                  , ("answer_summary", String "through the request router")
                                  , ("source_nodes", toJSONList ["f1"]) ]
      , call 2 "conversation_history" [("query", String "auth")] ]
    ap' <- payload a
    field "in_chat_community" ap' `shouldBe` Just (Bool True)
    hp <- payload h
    texts "in_memory" hp `shouldSatisfy` any (T.isInfixOf "how is auth wired")
    texts "in_memory" hp `shouldSatisfy` any (T.isInfixOf "through the request router")
    -- the file was written too, but the exchange is listed once
    texts "from_disk" hp `shouldBe` []
    field "total_matches" hp `shouldBe` Just (Number 1)

  it "two conversations in the same second get distinct ids" $ do
    [a1, a2, h] <- session
      [ call 1 "add_conversation" [("question", String "first quokka question")]
      , call 2 "add_conversation" [("question", String "second quokka question")]
      , call 3 "conversation_history" [("query", String "quokka")] ]
    p1 <- payload a1
    p2 <- payload a2
    field "conversation_id" p1 `shouldNotBe` field "conversation_id" p2
    hp <- payload h
    length (texts "in_memory" hp) `shouldBe` 2

  it "a new conversation is reachable by select_context with history only" $ do
    let sel i hist = call i "select_context"
          [ ("question", String "zanzibar"), ("include_history", Bool hist), ("verbose", Bool True) ]
    [a, withH, withoutH] <- session
      [ call 1 "add_conversation" [ ("question", String "zanzibar")
                                  , ("source_nodes", toJSONList ["f1"]) ]
      , sel 2 True
      , sel 3 False ]
    convId' <- payload a >>= \p -> case field "conversation_id" p of
      Just (String c) -> pure c
      _ -> expectationFailure "no conversation id" >> pure ""
    pw <- payload withH
    po <- payload withoutH
    idsIn "node_metadata" pw `shouldContain` [convId']
    idsIn "node_metadata" po `shouldNotContain` [convId']

  it "code structure is unchanged by conversations" $ do
    let probes i = [ call i "god_nodes" [], call (i + 1) "bridge_nodes" []
                   , call (i + 2) "get_neighbors" [("node_id", String "router")]
                   , call (i + 3) "cypher_query" [("query", String "MATCH (n) RETURN n.id")]
                   , call (i + 4) "graph_stats" [] ]
    out <- session (probes 1
                    ++ [call 10 "add_conversation" [ ("question", String "why is the router a hub")
                                                   , ("source_nodes", toJSONList ["router", "f1"]) ]]
                    ++ probes 20)
    length out `shouldBe` 11
    map isError out `shouldBe` replicate 11 False
    let pre = map (field "result") (take 5 out)
        post = map (field "result") (drop 6 out)
    post `shouldBe` pre

  it "conversation nodes never raise a code node's degree" $ do
    st <- emptyMcpStateWith fixture fixtureComms
    let conv = ConversationNode "conv_1" "q" "a" "t" ["router"] 0
        (ov, _) = addConversationToState conv emptyOverlay fixtureComms
    degree (lgGraph (mcpLive st)) "router" `shouldBe` degree fixture "router"
    Map.member "conv_1" (gNodes (lgGraph (mcpLive st))) `shouldBe` False
    Map.member "conv_1" (gNodes (historyView fixture ov)) `shouldBe` True
  where
    toJSONList = Array . V.fromList . map String

-- | Readers in parallel with a stream of mutations: every snapshot's index,
-- traversal cache and node → community map agree with its graph, and no
-- read tool call fails.
concurrencySpec :: Spec
concurrencySpec = describe "concurrent readers and writers" $
  it "every read sees a state whose derived structures match its graph (100 mutations)" $
    withSystemTempDirectory "mcp-state" $ \dir -> do
      srv <- newSessionServer defaultMcpLimits (dir </> "memory") fixture fixtureComms
      stop <- newIORef False
      failures <- newMVar ([] :: [String])
      let record msg = modifyMVar_ failures (pure . (msg :))
          readerLoop k nReads = do
            done <- readIORef stop
            if done then pure nReads else do
              st <- readMcpState srv
              let live = mcpLive st
                  ids = Map.keysSet (gNodes (lgGraph live))
                  idx = lgIndex live
                  indexed = Set.fromList (concat (Map.elems (giLabelIndex idx)))
                  fglIds = Map.keysSet (cfgIdxMap (lgCachedFGL live))
                  commIds = Map.keysSet (lgNodeComm live)
              unless (fglIds == ids) $ record ("FGL out of sync at v" ++ show (lgVersion live))
              unless (indexed `Set.isSubsetOf` ids) $ record ("index out of sync at v" ++ show (lgVersion live))
              unless (all (`Set.member` indexed) [ i | i <- Set.toList ids, "helper" `T.isPrefixOf` i ]) $
                record ("created node missing from index at v" ++ show (lgVersion live))
              unless (commIds `Set.isSubsetOf` ids) $ record ("community map out of sync at v" ++ show (lgVersion live))
              r <- callTool srv (if even (nReads + k) then "query_graph" else "graph_stats")
                            (KM.fromList [("question", String "helper")])
              case r of
                ToolDone (Right _) -> pure ()
                _ -> record "a read tool call failed"
              yield
              readerLoop k (nReads + 1 :: Int)
      dones <- replicateM 4 newEmptyMVar
      forM_ (zip [0 :: Int ..] dones) $ \(k, d) -> forkIO (readerLoop k 0 >>= putMVar d)
      forM_ [1 .. 100 :: Int] $ \i -> do
        let new = T.pack ("helper" ++ show i)
            q = if odd i
                  then "CREATE (n:Function {id: '" <> new <> "', label: '" <> new <> "'})"
                  else "MATCH (n) WHERE n.id = 'helper" <> T.pack (show (i - 1)) <> "' DETACH DELETE n"
        r <- callTool srv "cypher_mutate" (KM.fromList [("query", String q)])
        case r of
          ToolDone (Right _) -> pure ()
          _ -> record ("mutation " ++ show i ++ " failed")
        yield
      writeIORef stop True
      readCounts <- mapM takeMVar dones
      sum readCounts `shouldSatisfy` (> 0)
      final <- readMcpState srv
      lgVersion (mcpLive final) `shouldBe` 100
      Map.size (gNodes (lgGraph (mcpLive final))) `shouldBe` Map.size (gNodes fixture)
      readMVar failures `shouldReturn` []
