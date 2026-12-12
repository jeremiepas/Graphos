{-# LANGUAGE ScopedTypeVariables #-}
-- | Recency-weighted context selection (temporal-context-scoring, tasks 3.1 /
-- 3.2): a recent conversation outranks an old one, and selection over
-- undated (code-only) graphs is identical to the unweighted selection.
module Graphos.UseCase.SelectContextTemporalSpec (spec) where

import Data.IORef (newIORef, readIORef, writeIORef)
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson (Value(..))
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Text.Short (fromText)
import Data.Time (UTCTime(..), addUTCTime, fromGregorian, secondsToDiffTime, formatTime, defaultTimeLocale
                 , getCurrentTime)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import qualified Data.Vector as V
import System.Directory (doesFileExist, getFileSize)
import Test.Hspec
import Test.QuickCheck hiding (Confidence, label, labels)

import Graphos.Domain.Analysis (analyze)
import Graphos.Domain.Config.Temporal (TemporalConfig(..), defaultTemporalConfig)
import Graphos.Domain.Context ( ConversationNode(..), SelectedContext(..), QueryComplexity(..)
                              , SelectionStrategy(..)
                              , budgetForComplexity, conversationNodeToNode, chatCommunityId )
import Graphos.Domain.Graph (Graph, buildGraph)
import Graphos.Domain.Types ( Node(..), Edge(..), EdgeId(..), FileType(..), Relation(..)
                            , Confidence(..), CommunityMap, extractionFromLists )
import Graphos.Infrastructure.Server.MCP ( handleSelectContextAt, handleSelectContextWith
                                         , McpState(..), McpServer, ToolOutcome(..), callTool
                                         , newMcpServer, newSessionServer, readMcpState
                                         , withTemporal, defaultMcpLimits )
import Graphos.UseCase.LiveGraph (addConversationLive)
import Graphos.UseCase.Load (loadGraphFromFile, lrGraph, lrCommunities, lrCohesion)
import Graphos.UseCase.SelectContext ( Recency(..), selectContextBounded, selectContextBoundedAt
                                     , selectContextWithHistory, selectContextWithHistoryAt
                                     , classifyComplexity )

-- | 2026-04-17T18:00:00Z
refTime :: UTCTime
refTime = UTCTime (fromGregorian 2026 4 17) (secondsToDiffTime (18 * 3600))

daysBefore :: Double -> UTCTime
daysBefore d = addUTCTime (realToFrac (negate d * 86400)) refTime

codeNode :: T.Text -> T.Text -> Node
codeNode nid label = Node
  { nodeId = nid, nodeLabel = fromText label, nodeFileType = CodeFile
  , nodeSourceFile = fromText "src/Scoring.hs", nodeSource = Nothing
  , nodeLineStart = Nothing, nodeLineEnd = Nothing, nodeCommunityId = Nothing
  , nodeDegree = Nothing, nodeIsBridge = Nothing, nodeExtra = Nothing
  , nodeKind = Nothing, nodeSignature = Nothing, nodePresentBits = 0 }

mkEdge :: T.Text -> T.Text -> Edge
mkEdge s t = Edge
  { edgeId = EdgeId (s <> "->" <> t), edgeSource = s, edgeTarget = t
  , edgeRelation = Calls, edgeConfidence = Confidence 0.8, edgeWeight = 1.0
  , edgeExtra = Nothing }

-- | A conversation captured @days@ before the reference time; @compact@
-- picks the timestamp form add_conversation writes.
conversation :: T.Text -> Double -> Bool -> ConversationNode
conversation cid days compact = ConversationNode
  { convId = cid
  , convQuestion = "how is relevance scoring weighted"
  , convSummary = "summary"
  , convTimestamp = T.pack (formatTime defaultTimeLocale fmt (daysBefore days))
  , convRelevantNodes = ["code_scoring"]
  , convTokensUsed = 0 }
  where fmt = if compact then "%Y-%m-%dT%H%M%SZ" else "%Y-%m-%dT%H:%M:%SZ"

-- | Two conversations matching the query equally, captured 60 days and 1 day
-- before the reference time. The old one sorts first by id, so without
-- recency weighting it ranks first.
historyGraph :: Graph
historyGraph = historyGraphWith []

-- | 'historyGraph' plus extra undated code nodes.
historyGraphWith :: [Node] -> Graph
historyGraphWith extra =
  let convs = [ conversation "conv_a_old" 60 True, conversation "conv_b_new" 1 False ]
      nodes = codeNode "code_scoring" "relevanceScore" : map conversationNodeToNode convs ++ extra
      edges = [ mkEdge (convId c) "code_scoring" | c <- convs ]
  in buildGraph False (extractionFromLists nodes edges)

historyComms :: CommunityMap
historyComms = Map.fromList [(chatCommunityId, ["conv_a_old", "conv_b_new"]), (1, ["code_scoring"])]

recency :: Recency
recency = RecencyAt defaultTemporalConfig refTime

selectedIds :: SelectedContext -> [T.Text]
selectedIds = map fst . scNodes

-- | Position of a node in a ranking (length when absent).
rankOf :: T.Text -> [T.Text] -> Int
rankOf x xs = length (takeWhile (/= x) xs)

-- ───────────────────────────────────────────────
-- End to end through the live MCP server (mcp-mutable-graph-state)
-- ───────────────────────────────────────────────

-- | A session server over one code node whose conversation overlay holds two
-- conversations captured 60 days and 1 day before the real current time
-- (add_conversation would stamp both with "now", so the overlay is built
-- directly). The server reads the clock itself on every select_context.
historyServer :: FilePath -> IO McpServer
historyServer dir = do
  now <- getCurrentTime
  let ago days = T.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H%M%SZ"
                           (addUTCTime (realToFrac (negate days * 86400 :: Double)) now))
      conv cid days = ConversationNode
        { convId = cid, convQuestion = "how is relevance scoring weighted"
        , convSummary = "summary", convTimestamp = ago days
        , convRelevantNodes = ["code_scoring"], convTokensUsed = 0 }
      g = buildGraph False (extractionFromLists [codeNode "code_scoring" "relevanceScore"] [])
      memDir = dir </> "memory"
  srv0 <- newSessionServer defaultMcpLimits memDir g (Map.fromList [(1, ["code_scoring"])])
  st <- readMcpState srv0
  let live = foldl (flip addConversationLive) (mcpLive st)
               [conv "conv_a_old" 60, conv "conv_b_new" 1]
  newMcpServer defaultMcpLimits memDir st { mcpLive = live }

-- | The ids select_context returned, in selection order (verbose node_metadata).
selectContextIds :: McpServer -> Bool -> IO [T.Text]
selectContextIds srv includeHistory = do
  out <- callTool srv "select_context" (KM.fromList
           [ ("question", String "scoring"), ("include_history", Bool includeHistory)
           , ("verbose", Bool True) ])
  case out of
    ToolDone (Right (Object o)) | Just (Array xs) <- KM.lookup "node_metadata" o ->
      pure [ t | Object m <- V.toList xs, Just (String t) <- [KM.lookup "id" m] ]
    other -> expectationFailure ("unexpected select_context outcome: " ++ showOutcome other) >> pure []
  where
    showOutcome (ToolDone r) = "ToolDone " ++ show r
    showOutcome (ToolFailed m) = "ToolFailed " ++ show m
    showOutcome (ToolTimedOut p) = "ToolTimedOut " ++ show p

-- ───────────────────────────────────────────────
-- Random undated graphs (code-only selection unchanged)
-- ───────────────────────────────────────────────

wordPool :: [T.Text]
wordPool = [ "parse", "lexer", "token", "graph", "query", "score", "render", "module"
           , "export", "cluster", "config", "main" ]

queryPool :: [T.Text]
queryPool = [ "parse", "graph query", "how does the architecture work", "token score render"
            , "parse lexer token graph query score render", "config", "cluster export main"
            , "explain module structure", "unknownterm" ]

data UndatedCase = UndatedCase Graph CommunityMap T.Text Bool

instance Show UndatedCase where
  show (UndatedCase _ comms q h) = "UndatedCase comms=" ++ show comms ++ " query=" ++ show q
                                   ++ " includeHistory=" ++ show h

instance Arbitrary UndatedCase where
  arbitrary = do
    n <- chooseInt (1, 40)
    labels <- vectorOf n $ do
      k <- chooseInt (1, 3)
      ws <- vectorOf k (elements wordPool)
      pure (T.intercalate "_" ws)
    let ids = [ T.pack ("n" ++ show i) | i <- [1 .. n] ]
        nodes = zipWith codeNode ids labels
    m <- chooseInt (0, 3 * n)
    edges <- vectorOf m ((,) <$> elements ids <*> elements ids)
    commOf <- vectorOf n (chooseInt (0, 4))
    q <- elements queryPool
    h <- arbitrary
    let g = buildGraph False (extractionFromLists nodes [ mkEdge s t | (s, t) <- edges, s /= t ])
        comms = Map.fromListWith (flip (++)) [ (c, [i]) | (i, c) <- zip ids commOf ]
    pure (UndatedCase g comms q h)

newtype AnyTime = AnyTime UTCTime deriving Show

instance Arbitrary AnyTime where
  arbitrary = do
    secs <- chooseInteger (0, 200 * 365 * 86400)
    pure (AnyTime (addUTCTime (fromIntegral secs) (UTCTime (fromGregorian 1970 1 1) 0)))

newtype ValidConfig = ValidConfig TemporalConfig deriving Show

instance Arbitrary ValidConfig where
  arbitrary = do
    Positive halfLife <- arbitrary
    NonNegative minB  <- arbitrary
    NonNegative extra <- arbitrary
    pure (ValidConfig (TemporalConfig halfLife (minB + extra) minB))

spec :: Spec
spec = describe "SelectContext recency weighting" $ do
  describe "Recent conversation ranks above an old one" $ do
    let budget = budgetForComplexity (classifyComplexity "scoring" historyGraph) 3000
    it "ranks the 1-day-old conversation above the 60-day-old one with include_history" $ do
      let ids = selectedIds (selectContextWithHistoryAt recency True historyGraph historyComms
                               (analyze historyGraph historyComms Map.empty) "scoring" budget)
      ids `shouldContain` ["conv_b_new"]
      ids `shouldContain` ["conv_a_old"]
      rankOf "conv_b_new" ids `shouldSatisfy` (< rankOf "conv_a_old" ids)

    it "ranks them by id without recency weighting (the boost is what flips the order)" $ do
      let ids = selectedIds (selectContextWithHistory True historyGraph historyComms
                               (analyze historyGraph historyComms Map.empty) "scoring" budget)
      rankOf "conv_a_old" ids `shouldSatisfy` (< rankOf "conv_b_new" ids)

    it "ranks the recent conversation first in the exploratory (BFS) strategy too" $ do
      -- more than 10 matches and more than 5 terms make the query exploratory
      let helpers = [ codeNode (T.pack ("helper" ++ show i)) "weighted_helper" | i <- [1 .. 11 :: Int] ]
          g = historyGraphWith helpers
          q = "relevance scoring weighted query graph token render"
          b = budgetForComplexity Exploratory 3000
          ids = selectedIds (selectContextWithHistoryAt recency True g historyComms
                               (analyze g historyComms Map.empty) q b)
      classifyComplexity q g `shouldBe` Exploratory
      ids `shouldContain` ["conv_b_new"]
      rankOf "conv_b_new" ids `shouldSatisfy` (< rankOf "conv_a_old" ids)

    it "ranks the recent conversation first in the path-based strategy" $ do
      -- 11-15 matches with at most 5 terms make the query cross-module
      let helpers = [ codeNode (T.pack ("helper" ++ show i)) "weighted_helper" | i <- [1 .. 11 :: Int] ]
          g = buildGraph False (extractionFromLists
                (codeNode "code_scoring" "relevanceScore"
                   : map conversationNodeToNode [ conversation "conv_a_old" 60 True
                                                , conversation "conv_b_new" 1 False ]
                   ++ helpers)
                (mkEdge "code_scoring" "helper1"
                   : [ mkEdge c "code_scoring" | c <- ["conv_a_old", "conv_b_new"] ]))
          q = "scoring weighted"
          b = budgetForComplexity CrossModule 3000
          comms = Map.insert 1 ("code_scoring" : map nodeId helpers) historyComms
          withR = selectContextWithHistoryAt recency True g comms (analyze g comms Map.empty) q b
          withoutR = selectContextWithHistory True g comms (analyze g comms Map.empty) q b
      classifyComplexity q g `shouldBe` CrossModule
      scStrategy withR `shouldBe` PathBased
      selectedIds withR `shouldContain` ["conv_b_new"]
      selectedIds withR `shouldContain` ["conv_a_old"]
      rankOf "conv_b_new" (selectedIds withR) `shouldSatisfy` (< rankOf "conv_a_old" (selectedIds withR))
      rankOf "conv_a_old" (selectedIds withoutR) `shouldSatisfy` (< rankOf "conv_b_new" (selectedIds withoutR))

    it "orders architectural candidates by recency, keeping undated ones in between" $ do
      let comms = Map.fromList [(0, ["conv_a_old"]), (1, ["code_scoring"]), (5, ["conv_b_new"])]
          q = "how does the architecture work"
          b = budgetForComplexity Architectural 3000
          analysis = analyze historyGraph comms Map.empty
      classifyComplexity q historyGraph `shouldBe` Architectural
      selectedIds (selectContextWithHistoryAt recency True historyGraph comms analysis q b)
        `shouldBe` ["conv_b_new", "code_scoring", "conv_a_old"]
      selectedIds (selectContextWithHistory True historyGraph comms analysis q b)
        `shouldBe` ["code_scoring", "conv_a_old", "conv_b_new"]

    it "orders select_context's node_ids the same way through the MCP handler" $ do
      ref <- newIORef Null
      let args = KM.fromList [ ("question", String "scoring"), ("include_history", Bool True) ]
      _ <- handleSelectContextAt recency maxBound (writeIORef ref) historyGraph historyComms
             (analyze historyGraph historyComms Map.empty) args
      published <- readIORef ref
      case published of
        Object o | Just (Array xs) <- KM.lookup "node_ids" o -> do
          let ids = [ t | String t <- V.toList xs ]
          rankOf "conv_b_new" ids `shouldSatisfy` (< rankOf "conv_a_old" ids)
        other -> expectationFailure ("unexpected published value: " ++ show other)

  describe "End to end through the MCP server (callTool select_context)" $ do
    it "ranks this session's recent conversation above the old one with include_history=true" $
      withSystemTempDirectory "temporal-e2e" $ \dir -> do
        ids <- historyServer dir >>= \srv -> selectContextIds srv True
        ids `shouldContain` ["conv_b_new"]
        ids `shouldContain` ["conv_a_old"]
        rankOf "conv_b_new" ids `shouldSatisfy` (< rankOf "conv_a_old" ids)

    it "keeps id order when the boost is flat (min_boost = max_boost = 1: no recency effect)" $
      withSystemTempDirectory "temporal-e2e" $ \dir -> do
        srv <- withTemporal (TemporalConfig 7 1 1) <$> historyServer dir
        ids <- selectContextIds srv True
        ids `shouldContain` ["conv_a_old"]
        rankOf "conv_a_old" ids `shouldSatisfy` (< rankOf "conv_b_new" ids)

    it "selects no conversation with include_history=false" $
      withSystemTempDirectory "temporal-e2e" $ \dir -> do
        ids <- historyServer dir >>= \srv -> selectContextIds srv False
        ids `shouldNotContain` ["conv_a_old"]
        ids `shouldNotContain` ["conv_b_new"]

  describe "Code-only selection unchanged" $ do
    it "selects the same nodes in the same order on any undated graph, at any reference time" $
      property $ \(UndatedCase g comms q h) (AnyTime now) (ValidConfig cfg) ->
        let analysis = analyze g comms Map.empty
            budget = budgetForComplexity (classifyComplexity q g) 3000
        in selectContextBoundedAt (RecencyAt cfg now) 25 h g comms analysis q budget
             === selectContextBounded 25 h g comms analysis q budget

    it "leaves include_history=false selection unchanged when the graph holds dated conversations outside it" $ do
      let analysis = analyze historyGraph historyComms Map.empty
      mapM_ (\q -> do
               let budget = budgetForComplexity (classifyComplexity q historyGraph) 3000
               selectContextWithHistoryAt recency False historyGraph historyComms analysis q budget
                 `shouldBe` selectContextWithHistory False historyGraph historyComms analysis q budget)
            ["relevanceScore", "scoring", "how is relevance scoring weighted"]

    it "returns the same select_context result through the MCP handler on an undated graph" $
      property $ \(UndatedCase g comms q h) (AnyTime now) -> ioProperty $ do
        let analysis = analyze g comms Map.empty
            args = KM.fromList [ ("question", String q), ("include_history", Bool h), ("verbose", Bool True) ]
        withRecency <- handleSelectContextAt (RecencyAt defaultTemporalConfig now) 100 (\_ -> pure ())
                         g comms analysis args
        without <- handleSelectContextWith 100 (\_ -> pure ()) g comms analysis args
        pure (withRecency === without)

    it "is unchanged on the repo fixture graphos-out/graph.json when present" $ do
      let fixture = "graphos-out/graph.json"
      exists <- doesFileExist fixture
      size <- if exists then getFileSize fixture else pure 0
      if size == 0
        then pendingWith ("Fixture " ++ fixture ++ " not present; comparison skipped")
        else do
          loaded <- loadGraphFromFile fixture
          case loaded of
            Left err -> expectationFailure (T.unpack err)
            Right lr -> do
              let g = lrGraph lr
                  comms = lrCommunities lr
                  analysis = analyze g comms (lrCohesion lr)
              mapM_ (\q -> do
                       let budget = budgetForComplexity (classifyComplexity q g) 3000
                       selectContextBoundedAt recency 5000 False g comms analysis q budget
                         `shouldBe` selectContextBounded 5000 False g comms analysis q budget)
                    [ "how does the query pipeline work", "selectContext", "parse cypher query"
                    , "relevanceScore matchScore", "graph community bridge node export render" ]
