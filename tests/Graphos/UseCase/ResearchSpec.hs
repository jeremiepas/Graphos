module Graphos.UseCase.ResearchSpec where

import Test.Hspec
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import qualified Data.Set as Set
import Data.Set (Set)
import Data.Text.Short (fromText, toText)

import Graphos.Domain.Types
import Graphos.Domain.Graph (buildGraph)
import Graphos.Domain.Graph.Core (Graph(..))
import Graphos.Domain.Graph.Analysis (toCachedFGL)
import Graphos.Domain.Graph.Index (buildIndexWithLabels)
import Graphos.Domain.Community (CommunityComposition(..))
import Graphos.UseCase.Load (LoadResult(..))
import Graphos.UseCase.Query (queryGraphWithIndexScored, QueryResponse(..), ScoredNode(..))
import Graphos.UseCase.Query.Refine (EdgeMode (..), RefineConfig(..), refineResponse)
import Graphos.UseCase.Query.Research
import Graphos.Domain.Query.Research

testNode :: T.Text -> Node
testNode nid = Node
  { nodeId = nid
  , nodeLabel = fromText nid
  , nodeFileType = CodeFile
  , nodeSourceFile = fromText "test.hs"
  , nodeSource = Nothing
  , nodeLineStart = Nothing
  , nodeLineEnd = Nothing
  , nodeSignature = Nothing
  , nodeCommunityId = Nothing
  , nodeKind = Nothing
  , nodeDegree = Nothing
  , nodeIsBridge = Nothing
  , nodeExtra = Nothing
  , nodePresentBits = 0
  }

testEdgeR :: Relation -> T.Text -> T.Text -> Edge
testEdgeR rel src tgt = Edge
  { edgeId = EdgeId (src <> "->" <> tgt)
  , edgeSource = src
  , edgeTarget = tgt
  , edgeRelation = rel
  , edgeConfidence = Confidence 1.0
  , edgeWeight = 1.0
  , edgeExtra = Nothing
  }

testEdge :: T.Text -> T.Text -> Edge
testEdge = testEdgeR Imports

withFirst :: [a] -> (a -> Expectation) -> Expectation
withFirst (x : _) f = f x
withFirst [] _ = expectationFailure "expected a non-empty list"

noComps :: Map CommunityId CommunityComposition
noComps = Map.empty

-- | Research with default options over a plain graph.
research :: Graph -> [T.Text] -> [T.Text] -> EdgeMode -> ResearchView
research g terms seeds mode =
  let idx = buildIndexWithLabels g Map.empty Map.empty
   in buildResearchView g idx Map.empty noComps terms seeds (Just mode)

nodeIds :: ResearchView -> Set NodeId
nodeIds rv = Set.fromList [ nodeId (rnNode n) | n <- rvNodes rv ]

edgePairs :: ResearchView -> Set (NodeId, NodeId)
edgePairs rv = Set.fromList [ (edgeSource e, edgeTarget e) | e <- rvEdges rv ]

findRN :: NodeId -> ResearchView -> Maybe ResearchNode
findRN = lookupResearchNode

-- | The node ids @graphos query TERM --json@ returns with default flags.
queryIds :: Graph -> T.Text -> Set NodeId
queryIds g t =
  let idx = buildIndexWithLabels g Map.empty Map.empty
      resp = refineResponse (RefineConfig Semantic 120) (gNodes g)
               (queryGraphWithIndexScored g idx t "bfs" 2000)
   in Set.fromList (map snNodeId (qrespNodes resp))

-- | A graph where "phase", "work" and "block" overlap on some nodes.
overlapGraph :: Graph
overlapGraph = buildGraph False $ extractionFromLists
  [ testNode "PhaseRunner"        -- phase
  , testNode "PhaseWorkPlanner"   -- phase, work
  , testNode "PhaseWorkBlockSpec" -- phase, work, block
  , testNode "WorkQueue"          -- work
  , testNode "BlockStore"         -- block
  , testNode "Database"           -- none
  ]
  [ testEdge "PhaseRunner" "PhaseWorkPlanner"
  , testEdge "PhaseWorkPlanner" "WorkQueue"
  , testEdge "WorkQueue" "BlockStore"
  , testEdge "BlockStore" "Database"
  , testEdge "PhaseRunner" "Database"
  ]

spec :: Spec
spec = do
  describe "buildResearchView" $ do
    it "attributes a single matched term to a node" $ do
      let g = buildGraph False (extractionFromLists [testNode "AuthModule"] [])
          rv = research g ["Auth"] [] Semantic
      withFirst (rvNodes rv) (\node -> do
        rnDiscoveredBy node `shouldBe` ["Auth"]
        rnBestScore node `shouldSatisfy` (> 0))

    it "unions nodes matched by multiple terms" $ do
      let g = buildGraph False (extractionFromLists [testNode "AuthModule", testNode "Database"] [])
          rv = research g ["Auth", "Database"] [] Semantic
          labels = Set.fromList [toText (nodeLabel (rnNode n)) | n <- rvNodes rv]
      labels `shouldBe` Set.fromList ["AuthModule", "Database"]

    it "node set equals the set union of the per-term query results" $ do
      let terms = ["phase", "work", "block"]
          rv = research overlapGraph terms [] Semantic
          expected = Set.unions (map (queryIds overlapGraph) terms)
      expected `shouldSatisfy` (not . Set.null)
      nodeIds rv `shouldBe` expected
      rvTerms rv `shouldBe` terms

    it "single-term research has exactly the query --json node set" $ do
      let rv = research overlapGraph ["work"] [] Semantic
      nodeIds rv `shouldBe` queryIds overlapGraph "work"

    it "attributes every discovering term in input order, keeping all per-term scores" $ do
      let rv = research overlapGraph ["phase", "work", "block"] [] Semantic
      case findRN "PhaseWorkBlockSpec" rv of
        Nothing -> expectationFailure "PhaseWorkBlockSpec missing"
        Just rn -> do
          rnDiscoveredBy rn `shouldBe` ["phase", "work", "block"]
          map fst (rnScores rn) `shouldBe` ["phase", "work", "block"]
          all ((> 0) . snd) (rnScores rn) `shouldBe` True
          rnBestScore rn `shouldBe` maximum (map snd (rnScores rn))
      case findRN "WorkQueue" rv of
        Nothing -> expectationFailure "WorkQueue missing"
        Just rn -> do
          rnDiscoveredBy rn `shouldBe` ["work"]
          map fst (rnScores rn) `shouldBe` ["phase", "work", "block"]
          lookup "phase" (rnScores rn) `shouldBe` Just 0
          lookup "block" (rnScores rn) `shouldBe` Just 0

    it "fills scores with all terms, zero for non-matchers" $ do
      let g = buildGraph False (extractionFromLists [testNode "AuthOnly"] [])
          rv = research g ["Auth", "Other"] [] Semantic
      withFirst (rvNodes rv) (\node -> do
        let scoreMap = Map.fromList (rnScores node)
        length (rnScores node) `shouldBe` 2
        Map.lookup "Auth" scoreMap `shouldSatisfy` maybe False (> 0)
        Map.lookup "Other" scoreMap `shouldBe` Just 0)

    it "all-miss terms give empty nodes/edges but populated metadata" $ do
      let g = buildGraph False (extractionFromLists [testNode "Alpha"] [])
          rv = research g ["zzzz", "nonexistent"] [] Semantic
      rvNodes rv `shouldBe` []
      rvEdges rv `shouldBe` []
      rmNodeCount (rvMetadata rv) `shouldBe` 0
      rmEdgeCount (rvMetadata rv) `shouldBe` 0
      rvTerms rv `shouldBe` ["zzzz", "nonexistent"]

    it "normalises terms: trims, drops blanks and duplicates, keeps order" $ do
      let rv = research overlapGraph [" work ", "phase", "work", ""] [] Semantic
      rvTerms rv `shouldBe` ["work", "phase"]

    it "metadata carries the graph hash and the node/edge counts" $ do
      let rv = research overlapGraph ["phase", "work"] [] Semantic
          md = rvMetadata rv
      rmGraphHash md `shouldBe` gHash overlapGraph
      rmNodeCount md `shouldBe` length (rvNodes rv)
      rmEdgeCount md `shouldBe` length (rvEdges rv)

  describe "induced edges" $ do
    it "contains exactly the graph edges with both endpoints in the union" $ do
      let rv = research overlapGraph ["phase", "work", "block"] [] All
          ids = nodeIds rv
          expected = Set.fromList
            [ k | (k@(s, t), _) <- Map.toList (gEdges overlapGraph)
                , s `Set.member` ids, t `Set.member` ids ]
      edgePairs rv `shouldBe` expected
      -- Database is matched by no term, so its edges never appear.
      Set.member "Database" ids `shouldBe` False
      any (\(s, t) -> s == "Database" || t == "Database") (Set.toList (edgePairs rv)) `shouldBe` False

    it "keeps the original edge relation and confidence" $ do
      let g = buildGraph False (extractionFromLists
                [testNode "AuthA", testNode "AuthB"] [testEdgeR Calls "AuthA" "AuthB"])
          rv = research g ["Auth"] [] Semantic
      map edgeRelation (rvEdges rv) `shouldBe` [Calls]
      map edgeId (rvEdges rv) `shouldBe` [EdgeId "AuthA->AuthB"]

    it "semantic mode drops trivia-target contains edges; all keeps them" $ do
      let g = buildGraph False (extractionFromLists
                [testNode "AuthModule", testNode "AuthLogin", testNode "foo"]
                [ testEdgeR Contains "AuthModule" "foo"
                , testEdge "AuthModule" "AuthLogin" ])
          semantic = research g ["auth", "foo"] [] Semantic
          allMode  = research g ["auth", "foo"] [] All
      Set.member "foo" (nodeIds semantic) `shouldBe` True
      Set.member ("AuthModule", "foo") (edgePairs semantic) `shouldBe` False
      Set.member ("AuthModule", "AuthLogin") (edgePairs semantic) `shouldBe` True
      Set.member ("AuthModule", "foo") (edgePairs allMode) `shouldBe` True

    it "semantic mode keeps non-trivia contains edges (loaded nodes carry no degree)" $ do
      let g = buildGraph False (extractionFromLists
                [testNode "AuthModule", testNode "AuthHandler", testNode "AuthLeaf"]
                [ testEdgeR Contains "AuthModule" "AuthHandler"
                , testEdgeR Contains "AuthModule" "AuthLeaf"
                , testEdge "AuthHandler" "AuthLeaf" ])
          rv = research g ["auth"] [] Semantic
      map (nodeDegree . rnNode) (rvNodes rv) `shouldSatisfy` all (== Nothing)
      Set.member ("AuthModule", "AuthHandler") (edgePairs rv) `shouldBe` True
      Set.member ("AuthModule", "AuthLeaf") (edgePairs rv) `shouldBe` True
      edgePairs rv `shouldBe` edgePairs (research g ["auth"] [] All)

    it "semantic mode drops self-edges; all keeps them" $ do
      let g0 = buildGraph False (extractionFromLists [testNode "AuthModule"] [])
          self = testEdge "AuthModule" "AuthModule"
          g = g0 { gEdges = Map.insert ("AuthModule", "AuthModule") self (gEdges g0) }
      edgePairs (research g ["auth"] [] Semantic) `shouldBe` Set.empty
      edgePairs (research g ["auth"] [] All) `shouldBe` Set.singleton ("AuthModule", "AuthModule")

  describe "--subgraph seed expansion" $ do
    let chain = buildGraph False $ extractionFromLists
          [ testNode "AuthA", testNode "HelperB", testNode "Lonely", testNode "Far" ]
          [ testEdge "AuthA" "Lonely", testEdge "Lonely" "Far" ]

    it "adds seed matches and one hop of neighbours, never removing originals" $ do
      let base = research chain ["auth"] [] Semantic
          expanded = research chain ["auth"] ["helper"] Semantic
      nodeIds base `shouldBe` Set.fromList ["AuthA"]
      nodeIds base `Set.isSubsetOf` nodeIds expanded `shouldBe` True
      nodeIds expanded `shouldBe` Set.fromList ["AuthA", "HelperB", "Lonely"]
      -- Far is two hops away and stays out.
      Set.member "Far" (nodeIds expanded) `shouldBe` False

    it "recomputes induced edges on the expanded set" $ do
      let expanded = research chain ["auth"] ["helper"] Semantic
      edgePairs expanded `shouldBe` Set.fromList [("AuthA", "Lonely")]

    it "keeps attribution on originals and leaves expansion nodes unattributed" $ do
      let expanded = research chain ["auth"] ["helper"] Semantic
      fmap rnDiscoveredBy (findRN "AuthA" expanded) `shouldBe` Just ["auth"]
      fmap rnDiscoveredBy (findRN "Lonely" expanded) `shouldBe` Just []
      fmap rnScores (findRN "Lonely" expanded) `shouldBe` Just [("auth", 0)]

    it "expandWithSeeds is additive and includes seed-matched nodes" $ do
      let g = buildGraph False (extractionFromLists [testNode "AuthA", testNode "HelperB"] [])
          idx = buildIndexWithLabels g Map.empty Map.empty
          union = Set.fromList ["AuthA"]
          expanded = expandWithSeeds g idx union ["Helper"]
      Set.isSubsetOf union expanded `shouldBe` True
      Set.member "HelperB" expanded `shouldBe` True

    it "the expansion cap bounds the number of added neighbours" $ do
      let hub = buildGraph False $ extractionFromLists
            (testNode "AuthHub" : [ testNode ("Leaf" <> T.pack (show i)) | i <- [1 .. 20 :: Int] ])
            [ testEdge "AuthHub" ("Leaf" <> T.pack (show i)) | i <- [1 .. 20 :: Int] ]
          idx = buildIndexWithLabels hub Map.empty Map.empty
          opts = defaultResearchOptions { roExpansionCap = 5 }
          capped = expandWithSeedsCapped opts hub idx (toCachedFGL hub) (Set.fromList ["AuthHub"]) ["auth"]
          uncapped = expandWithSeeds hub idx (Set.fromList ["AuthHub"]) ["auth"]
      Set.size capped `shouldBe` 6
      Set.member "AuthHub" capped `shouldBe` True
      Set.size uncapped `shouldBe` 21

  describe "options" $ do
    it "max-nodes caps each per-term query" $ do
      let g = overlapGraph
          idx = buildIndexWithLabels g Map.empty Map.empty
          opts = defaultResearchOptions { roMaxNodes = Just 1 }
          rv = buildResearchViewWith opts g idx (toCachedFGL g) Map.empty Map.empty noComps ["work"] []
      length (rvNodes rv) `shouldBe` 1

    it "label-width elides long node labels" $ do
      let long = "Auth " <> T.replicate 20 "handler "
          g = buildGraph False (extractionFromLists [testNode long] [])
          idx = buildIndexWithLabels g Map.empty Map.empty
          opts = defaultResearchOptions { roLabelWidth = 20 }
          rv = buildResearchViewWith opts g idx (toCachedFGL g) Map.empty Map.empty noComps ["auth"] []
      withFirst (rvNodes rv) $ \n ->
        T.length (toText (nodeLabel (rnNode n))) `shouldSatisfy` (<= 21)

  describe "communities and legacy graphs (researchFromLoad)" $ do
    let g = buildGraph False (extractionFromLists [testNode "AuthModule", testNode "AuthLogin"] [testEdge "AuthModule" "AuthLogin"])
        commMap = Map.fromList [(7, ["AuthModule", "AuthLogin"])] :: CommunityMap
        idx = buildIndexWithLabels g commMap Map.empty
        lr comps labels = LoadResult
          { lrGraph = g, lrIndex = idx, lrCachedFGL = toCachedFGL g
          , lrCommunities = commMap, lrCohesion = Map.empty, lrGodNodes = []
          , lrCommunityLabels = labels, lrCompositions = comps
          , lrCommunityAggregates = [], lrDegradedRelations = 0
          , lrDegradedFileTypes = 0, lrSkippedNodes = 0, lrSkippedEdges = 0
          , lrCommunityHierarchy = Nothing }
        comp = CommunityComposition
          { ccCodeCount = 2, ccDocCount = 0, ccOtherCount = 0
          , ccDominantKind = Nothing, ccMixedRatio = 0, ccCodeDocEdges = 0 }

    it "legacy graph (no compositions) gives composition Nothing with label and count populated" $ do
      let rv = researchFromLoad defaultResearchOptions (lr Nothing Map.empty) ["auth"] []
      Map.keys (rvCommunities rv) `shouldBe` [7]
      fmap rcComposition (Map.lookup 7 (rvCommunities rv)) `shouldBe` Just Nothing
      fmap rcMemberCount (Map.lookup 7 (rvCommunities rv)) `shouldBe` Just 2
      fmap rcLabel (Map.lookup 7 (rvCommunities rv)) `shouldBe` Just (Just "Community 7")

    it "uses the graph's compositions and community labels when present" $ do
      let rv = researchFromLoad defaultResearchOptions
                 (lr (Just (Map.fromList [(7, comp)])) (Map.fromList [(7, "Auth layer")])) ["auth"] []
      fmap rcComposition (Map.lookup 7 (rvCommunities rv)) `shouldBe` Just (Just comp)
      fmap rcLabel (Map.lookup 7 (rvCommunities rv)) `shouldBe` Just (Just "Auth layer")

    it "every node carries its community id" $ do
      let rv = researchFromLoad defaultResearchOptions (lr Nothing Map.empty) ["auth"] []
      map (nodeCommunityId . rnNode) (rvNodes rv) `shouldBe` [Just 7, Just 7]

  describe "term helpers" $ do
    it "parseTermsFileContent ignores blank and comment lines and strips whitespace" $
      parseTermsFileContent "work\n\n  block  \n# note\nphase\n" `shouldBe` ["work", "block", "phase"]
    it "normaliseTerms dedups preserving first-seen order" $
      normaliseTerms ["phase", "work", "phase", " block", "work "] `shouldBe` ["phase", "work", "block"]
