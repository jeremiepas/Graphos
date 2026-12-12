{-# LANGUAGE ScopedTypeVariables #-}
-- | Optimised selection preserves results (context-selection-performance,
-- task 2.1 and the "Optimised selection preserves results" requirement):
-- the production selection — through the graph-taking entry points, a
-- prepared 'SelectionContext' reused across calls, and the live MCP state —
-- returns exactly what the reference implementation
-- ("Graphos.UseCase.SelectContextReference", the pre-change code) returns,
-- every field and every order, with and without the recency boost.
module Graphos.UseCase.SelectContextEquivalenceSpec (spec) where

import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Text.Short (fromText)
import Data.Time (UTCTime(..), addUTCTime, defaultTimeLocale, formatTime, fromGregorian)
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import Test.Hspec
import Test.QuickCheck hiding (Confidence, label, labels)

import Graphos.Domain.Analysis (analyze)
import Graphos.Domain.Config.Temporal (TemporalConfig(..), defaultTemporalConfig)
import Graphos.Domain.Context ( ConversationNode(..), QueryComplexity(..), SelectedContext(..)
                              , SelectionStrategy(..), budgetForComplexity, chatCommunityId )
import Graphos.Domain.Graph (Graph, buildGraph, gNodes, shortestPath)
import Graphos.Domain.Graph.Analysis (toCachedFGL)
import Graphos.Domain.Types ( Analysis(..), CommunityMap, Confidence(..), Edge(..), EdgeId(..)
                            , FileType(..), Node(..), Relation(..), extractionFromLists )
import Graphos.Domain.Types.Node (setNodeExtraCapturedAt)
import Graphos.UseCase.LiveGraph (LiveGraph(..), addConversationLive, mkLiveGraph, refreshDerived, restoreConversations)
import Graphos.Domain.Graph.Index (buildIndexWithLabels)
import Graphos.UseCase.Load (loadGraphFromFile, lrCohesion, lrCommunities, lrGraph)
import Graphos.UseCase.SelectContext
  ( Recency(..), SelectionContext, classifyComplexity, classifyComplexityPrepared
  , prepareSelection, relevanceScore, selectArchitectural
  , selectCommunityAware, selectContextBoundedAt, selectContextClassified
  , selectContextPrepared, selectPathBased, selectRelevanceWeighted
  , selectionShortestPath, withSelectionCommunities )
import qualified Graphos.UseCase.SelectContextReference as Ref

-- ───────────────────────────────────────────────
-- Random cases
-- ───────────────────────────────────────────────

wordPool :: [T.Text]
wordPool = [ "parse", "Lexer", "token", "graph", "query", "score", "render", "module"
           , "export", "cluster", "config", "main", "unknown" ]

queryPool :: [T.Text]
queryPool = [ "parse", "graph query", "how does the architecture work", "token score render"
            , "parse lexer token graph query score render", "config", "cluster export main"
            , "explain module structure", "unknownterm", "unknown", "Lexer", "PARSE graph"
            , "a an parse", "" ]

refTime :: UTCTime
refTime = UTCTime (fromGregorian 2026 4 17) 0

-- | One selection input: graph, communities, analysis, query, include_history,
-- expansion cap, recency and an explicit budget class and size.
data Case = Case
  { cGraph    :: Graph
  , cComms    :: CommunityMap
  , cAnalysis :: Analysis
  , cQuery    :: T.Text
  , cHistory  :: Bool
  , cCap      :: Int
  , cRecency  :: Recency
  , cBudgetC  :: QueryComplexity
  , cBudgetN  :: Int
  }

instance Show Case where
  show c = unlines
    [ "nodes=" ++ show (Map.elems (Map.map nodeLabel (gNodes (cGraph c))))
    , "comms=" ++ show (cComms c)
    , "articulation=" ++ show (analysisArticulation (cAnalysis c))
    , "query=" ++ show (cQuery c) ++ " history=" ++ show (cHistory c) ++ " cap=" ++ show (cCap c)
    , "recency=" ++ show (cRecency c) ++ " budget=" ++ show (cBudgetC c, cBudgetN c) ]

mkNode :: T.Text -> T.Text -> Node
mkNode nid label = Node
  { nodeId = nid, nodeLabel = fromText label, nodeFileType = CodeFile
  , nodeSourceFile = fromText "src/M.hs", nodeSource = Nothing
  , nodeLineStart = Nothing, nodeLineEnd = Nothing, nodeCommunityId = Nothing
  , nodeDegree = Nothing, nodeIsBridge = Nothing, nodeExtra = Nothing
  , nodeKind = Nothing, nodeSignature = Nothing, nodePresentBits = 0 }

mkEdge :: Double -> T.Text -> T.Text -> Edge
mkEdge conf s t = Edge
  { edgeId = EdgeId (s <> "->" <> t), edgeSource = s, edgeTarget = t
  , edgeRelation = Calls, edgeConfidence = Confidence conf, edgeWeight = 1.0
  , edgeExtra = Nothing }

-- | A capture timestamp around the reference time, in one of the accepted
-- forms, or an unparsable one.
genStamp :: Gen T.Text
genStamp = do
  hours <- chooseInt (-48, 24 * 120)
  let t = addUTCTime (fromIntegral (negate hours * 3600)) refTime
  fmt <- elements [ "%Y-%m-%dT%H:%M:%SZ", "%Y-%m-%dT%H%M%SZ", "%Y-%m-%dT%H:%M:%S+02:00", "not a time" ]
  pure (T.pack (formatTime defaultTimeLocale fmt t))

genNode :: T.Text -> Gen Node
genNode nid = do
  k <- chooseInt (1, 3)
  ws <- vectorOf k (elements wordPool)
  let base = mkNode nid (T.intercalate "_" ws)
  dated <- frequency [(3, pure False), (1, pure True)]
  collapsed <- frequency [(9, pure False), (1, pure True)]
  n1 <- if dated then (`setNodeExtraCapturedAt` base) <$> genStamp else pure base
  pure (if collapsed then n1 { nodeKind = Just (fromText "Collapsed") } else n1)

instance Arbitrary Case where
  arbitrary = do
    n <- chooseInt (0, 90)
    let ids = [ T.pack ("n" ++ show i) | i <- [1 .. n] ]
        ghosts = ["ghost1", "ghost2"]
    nodes <- mapM genNode ids
    -- Self-loops and the empty graph included
    m <- if n == 0 then pure 0 else chooseInt (0, 3 * n)
    edges <- vectorOf m $ do
      s <- elements ids
      t <- elements ids
      c <- choose (0, 1)
      pure (mkEdge c s t)
    directed <- frequency [(4, pure False), (1, pure True)]
    let g = buildGraph directed (extractionFromLists nodes edges)
    -- Communities 0..5: a node may be in none, one or two (chat community 0
    -- included); stale ids and duplicates occur
    memberships <- mapM (\i -> do
                           k <- frequency [(1, pure 0), (6, pure 1), (2, pure 2)]
                           cs <- vectorOf k (chooseInt (0, 5))
                           pure [ (c, [i]) | c <- cs ]) (ids ++ ghosts)
    dup <- elements (ids ++ ghosts)
    emptyComm <- arbitrary
    let comms0 = Map.fromListWith (flip (++)) (concat memberships)
        comms1 = Map.insertWith (flip (++)) 3 [dup] comms0
        comms = if emptyComm then Map.insert 9 [] comms1 else comms1
        analysis0 = analyze g comms Map.empty
    customArt <- arbitrary
    art <- if customArt then listOf (elements (ids ++ ghosts)) else pure (analysisArticulation analysis0)
    q <- oneof [ elements queryPool
               , do k <- chooseInt (1, 7); T.unwords <$> vectorOf k (elements wordPool) ]
    h <- arbitrary
    cap <- elements [0, 1, 2, 5, 25, maxBound]
    recency <- oneof [ pure NoRecency
                     , do Positive halfLife <- arbitrary
                          NonNegative minB <- arbitrary
                          NonNegative extra <- arbitrary
                          pure (RecencyAt (TemporalConfig halfLife (minB + extra) minB) refTime)
                     , pure (RecencyAt defaultTemporalConfig refTime) ]
    bc <- elements [minBound .. maxBound]
    bn <- chooseInt (0, 3000)
    pure (Case g comms analysis0 { analysisArticulation = art } q h cap recency bc bn)

-- | The reference selection of a case, under its own classification's budget.
refSelect :: Case -> (QueryComplexity, (SelectedContext, Int))
refSelect c =
  let cls = Ref.classifyComplexity (cQuery c) (cGraph c)
  in (cls, Ref.selectContextBoundedAt (cRecency c) (cCap c) (cHistory c) (cGraph c) (cComms c)
             (cAnalysis c) (cQuery c) (budgetForComplexity cls 3000))

-- | Label a property with the strategy the reference picked and require
-- every strategy to be exercised.
withCoverage :: Case -> Property -> Property
withCoverage c =
  let (cls, (sc, _)) = refSelect c
  in cover 3 (cls == Focused) "Focused"
   . cover 3 (cls == ModuleLevel) "ModuleLevel"
   . cover 1 (cls == CrossModule) "CrossModule"
   . cover 3 (cls == Architectural) "Architectural"
   . cover 3 (cls == Exploratory) "Exploratory"
   . cover 1 (scStrategy sc == PathBased) "path found"
   . cover 3 (not (null (scNodes sc))) "non-empty selection"
   . cover 3 (not (null (scEdges sc))) "edges selected"

selectionOf :: Case -> SelectionContext -> (SelectedContext, Int)
selectionOf c sctx =
  selectContextPrepared (cRecency c) (cCap c) (cHistory c) sctx (cQuery c)
    (budgetForComplexity (cBudgetC c) (cBudgetN c))

refSelectionOf :: Case -> (SelectedContext, Int)
refSelectionOf c =
  Ref.selectContextBoundedAt (cRecency c) (cCap c) (cHistory c) (cGraph c) (cComms c) (cAnalysis c)
    (cQuery c) (budgetForComplexity (cBudgetC c) (cBudgetN c))

-- ───────────────────────────────────────────────
-- Fixed graphs
-- ───────────────────────────────────────────────

-- | A deterministic 3,000-node graph in communities of 60, with planted
-- words so every complexity class has a query, and dated nodes.
fixedGraph :: (Graph, CommunityMap)
fixedGraph =
  let n = 3000 :: Int
      ws = [ "parse", "token", "render", "graph", "score", "cache", "index", "query" ]
      word i = ws !! (i `mod` length ws)
      planted i | i == 1234 = "_zephyrine"
                | i `mod` 401 == 7 = "_quasarite"
                | i `mod` 523 == 11 = "_nebulite"
                | i `mod` 541 == 13 = "_pulsarite"
                | otherwise = ""
      nid :: Int -> T.Text
      nid i = T.pack ("n" ++ show i)
      stamp i = T.pack ("2026-0" ++ show (1 + i `mod` 4) ++ "-1" ++ show (i `mod` 10) ++ "T08:00:00Z")
      node i = (if i `mod` 50 == 3 then setNodeExtraCapturedAt (stamp i) else id)
                 (mkNode (nid i) (word i <> T.toTitle (word (i `div` 7)) <> planted i))
      edges = [ mkEdge (fromIntegral (i `mod` 10) / 10) (nid i) (nid t)
              | i <- [1 .. n - 1]
              , t <- [ (i * 7 + 3) `mod` i, (i `div` 60) * 60 + (i * 13) `mod` 60, (i * i) `mod` i ]
              , t /= i, t < n ]
      g = buildGraph False (extractionFromLists (map node [0 .. n - 1]) edges)
      comms = Map.fromListWith (flip (++)) ((chatCommunityId, [nid 5, nid 6]) :
                [ (1 + i `div` 60, [nid i]) | i <- [0 .. n - 1] ])
  in (g, comms)

fixedQueries :: [T.Text]
fixedQueries = [ "zephyrine", "quasarite", "nebulite pulsarite", "how does the architecture work"
               , "parse token", "renderGraph", "score cache index", "unknown" ]

-- | Reference and prepared selection agree on every query, with and without
-- history, with and without recency.
sameOnQueries :: Graph -> CommunityMap -> Analysis -> [T.Text] -> Expectation
sameOnQueries g comms analysis queries = do
  let sctx = prepareSelection g comms analysis
  sequence_
    [ do classifyComplexityPrepared q sctx `shouldBe` cls
         selectContextPrepared recency 5000 h sctx q budget
           `shouldBe` Ref.selectContextBoundedAt recency 5000 h g comms analysis q budget
    | q <- queries
    , let cls = Ref.classifyComplexity q g
          budget = budgetForComplexity cls 3000
    , h <- [False, True]
    , recency <- [NoRecency, RecencyAt defaultTemporalConfig refTime] ]

spec :: Spec
spec = describe "SelectContext optimised selection equals the reference" $ do
  describe "Random graphs (QuickCheck)" $ do
    it "classifies every query as the reference does" $
      property $ \c ->
        let ref = Ref.classifyComplexity (cQuery c) (cGraph c)
        in classifyComplexity (cQuery c) (cGraph c) === ref
           .&&. classifyComplexityPrepared (cQuery c)
                  (prepareSelection (cGraph c) (cComms c) (cAnalysis c)) === ref

    it "selects exactly what the reference selects (graph-taking entry point)" $
      withMaxSuccess 1000 $ checkCoverage $ property $ \c ->
        withCoverage c $
          let (cls, ref) = refSelect c
          in selectContextBoundedAt (cRecency c) (cCap c) (cHistory c) (cGraph c) (cComms c)
               (cAnalysis c) (cQuery c) (budgetForComplexity cls 3000) === ref

    it "selects exactly what the reference selects under any budget class and size" $
      withMaxSuccess 500 $ property $ \c ->
        selectionOf c (prepareSelection (cGraph c) (cComms c) (cAnalysis c)) === refSelectionOf c

    it "returns the reference classification and selection from selectContextClassified" $
      property $ \c ->
        selectContextClassified (cRecency c) (cCap c) (cHistory c)
          (prepareSelection (cGraph c) (cComms c) (cAnalysis c)) (cQuery c) (`budgetForComplexity` 3000)
          === refSelect c

    it "gives the same results when one prepared context serves many calls" $
      property $ \c (c2 :: Case) ->
        let sctx = prepareSelection (cGraph c) (cComms c) (cAnalysis c)
            other = c { cQuery = cQuery c2, cHistory = not (cHistory c), cRecency = cRecency c2 }
            -- force the first call before the next ones read the shared fields
            first = selectionOf c sctx
        in first === refSelectionOf c
           .&&. selectionOf other sctx === refSelectionOf other
           .&&. selectionOf c sctx === first

    it "finds the same shortest path as the FGL search for every node pair" $
      withMaxSuccess 300 $ property $ \c ->
        let g = cGraph c
            sctx = prepareSelection g (cComms c) (cAnalysis c)
            ids = "ghost1" : take 25 (Map.keys (gNodes g))
        in conjoin [ selectionShortestPath sctx a b === shortestPath g a b | a <- ids, b <- ids ]

    it "rebuilds community-derived data when only the communities change" $
      property $ \c (c2 :: Case) ->
        -- c2's community map over c's graph (stale ids and all)
        let comms' = cComms c2
            analysis' = analyze (cGraph c) comms' Map.empty
            sctx = withSelectionCommunities comms' analysis'
                     (prepareSelection (cGraph c) (cComms c) (cAnalysis c))
            c' = c { cComms = comms', cAnalysis = analysis' }
        in selectionOf c' sctx === refSelectionOf c'

    it "keeps the per-strategy entry points and relevanceScore equal" $
      property $ \c ->
        let g = cGraph c; cm = cComms c; a = cAnalysis c; q = cQuery c
            b = budgetForComplexity (cBudgetC c) (cBudgetN c)
            terms = filter ((> 2) . T.length) (T.words (T.toLower q))
        in selectCommunityAware g cm a q b === Ref.selectCommunityAware g cm a q b
           .&&. selectRelevanceWeighted g cm a q b === Ref.selectRelevanceWeighted g cm a q b
           .&&. selectPathBased g cm a q b === Ref.selectPathBased g cm a q b
           .&&. selectArchitectural g cm a b === Ref.selectArchitectural g cm a b
           .&&. conjoin [ relevanceScore nid g terms === Ref.relevanceScore nid g terms
                        | nid <- "ghost1" : Map.keys (gNodes g) ]

  describe "Live MCP state" $ do
    it "keeps the code and history selection contexts equal to the reference across mutations and restores" $
      property $ \c (c2 :: Case) ->
        let g = cGraph c
            comms = cComms c
            live0 = mkLiveGraph g (buildIndexWithLabels g comms Map.empty) (toCachedFGL g) comms
                      Map.empty Map.empty (cAnalysis c)
            conv = ConversationNode
              { convId = "conv_zz", convQuestion = cQuery c2 <> " parse graph", convSummary = "s"
              , convTimestamp = "2026-04-16T120000Z", convRelevantNodes = take 2 (Map.keys (gNodes g))
              , convTokensUsed = 0 }
            live1 = addConversationLive conv live0
            live2 = refreshDerived True (cGraph c2) live1
            -- A conversation from an earlier session restored at startup
            -- (mcp-conversation-persistence) must reach both contexts too.
            restored = conv { convId = "conv_yy", convTimestamp = "2026-04-10T090000Z" }
            live3 = fst (restoreConversations [restored] live0)
            live4 = fst (restoreConversations [restored] live2)
            check live =
              let codeCase = c { cGraph = lgGraph live, cComms = lgCommunities live
                               , cAnalysis = lgAnalysis live, cHistory = False }
                  histCase = codeCase { cGraph = lgHistory live, cHistory = True }
              in selectionOf codeCase (lgSelection live) === refSelectionOf codeCase
                 .&&. selectionOf histCase (lgHistorySelection live) === refSelectionOf histCase
        in check live0 .&&. check live1 .&&. check live2 .&&. check live3 .&&. check live4

  describe "Fixed graphs (regression fixtures)" $ do
    it "matches the reference on a 3,000-node graph for every complexity class" $ do
      let (g, comms) = fixedGraph
          analysis = analyze g comms Map.empty
      map (`Ref.classifyComplexity` g) (take 5 fixedQueries)
        `shouldBe` [Focused, ModuleLevel, CrossModule, Architectural, Exploratory]
      sameOnQueries g comms analysis fixedQueries

    it "matches the reference on a real graph.json when present (GRAPHOS_EQUIV_GRAPH or graphos-out/graph.json)" $ do
      envPath <- lookupEnv "GRAPHOS_EQUIV_GRAPH"
      let path = maybe "graphos-out/graph.json" id envPath
      exists <- doesFileExist path
      if not exists
        then pendingWith ("Fixture " ++ path ++ " not present; comparison skipped")
        else do
          loaded <- loadGraphFromFile path
          case loaded of
            Left err -> expectationFailure (T.unpack err)
            Right lr -> do
              let g = lrGraph lr
                  comms = lrCommunities lr
              sameOnQueries g comms (analyze g comms (lrCohesion lr))
                [ "how does the query pipeline work", "selectContext", "parse cypher query"
                , "relevanceScore budget", "graph community analysis", "zzznomatch" ]
