-- | Report rendering tests (bounded-report-export): the report consumes the
-- precomputed Analysis values — cohesion, articulation points, bcc count —
-- and never recomputes them from the graph.
module Graphos.UseCase.ReportSpec where

import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Short (fromText)
import Test.Hspec

import Graphos.Domain.Types
import Graphos.Domain.Graph (buildGraph, Graph)
import Graphos.UseCase.Report (generateReport, bridgeNodesSection, bridgeTableCap)

spec :: Spec
spec = do
  describe "generateReport (bounded-report-export)" $ do
    let members = ["a", "b", "c"]
        ext = extractionFromLists (map testNode members) [testEdge "a" "b", testEdge "b" "c"]
        g = buildGraph False ext
        detection = Detection 0 0 True Nothing Map.empty Map.empty emptyExclusionCounts Map.empty
        baseAnalysis = Analysis
          { analysisCommunities  = Map.fromList [(0, members)]
          , analysisNullModel    = DefaultNullModel
          , analysisCohesion     = Map.fromList [(0, 0.42)]
          , analysisGodNodes     = []
          , analysisSurprises    = []
          , analysisQuestions    = []
          , analysisArticulation = ["b"]
          , analysisBccCount     = 7
          , analysisPartitionQuality = Nothing
          , analysisClusterEval = Nothing
          }
        report = generateReport g baseAnalysis defaultConfig detection [] Nothing

    it "prints the cohesion value from the analysis map (no recomputation)" $
      -- 0.42 is deliberately NOT the structural cohesion of the fixture
      -- (a chain of 3 has cohesion 2/3): the rendered value proves the
      -- report reads the clustering-time map.
      report `shouldSatisfy` T.isInfixOf "| 0 | 3 | 0.42 |"

    it "prints the articulation points from the analysis record" $ do
      report `shouldSatisfy` T.isInfixOf "Articulation points: 1"
      -- new bridge row format: label | kind | source | degree
      report `shouldSatisfy` T.isInfixOf "| b | - | test.hs | 2 |"

    it "prints the biconnected-component count from the analysis record" $
      -- 7 is deliberately not the fixture's real count (2): the rendered
      -- figure proves the report reads the precomputed value.
      report `shouldSatisfy` T.isInfixOf "Biconnected components: 7"

    it "prints the Partition quality line naming the algorithm (report-consistency)" $ do
      let q = ClusterQuality { cqAlgorithm = "bunch", cqMQ = 1.25, cqModularity = 0.5
                             , cqIntraFraction = 0.75, cqClusters = 1, cqSkip = Nothing, cqBunchRuns = Nothing
                             , cqScoredRelations = Nothing, cqHierarchy = Nothing }
          r = generateReport g baseAnalysis { analysisPartitionQuality = Just q } defaultConfig detection [] Nothing
      r `shouldSatisfy` T.isInfixOf "Partition quality (bunch): MQ = 1.2500, modularity = 0.5000, intra-edge fraction = 0.7500"
      r `shouldNotSatisfy` T.isInfixOf "Bunch skipped"

    it "prints the Configuration sweep ranking when auto selected a winner" $ do
      let sweep = ClusterEvalReport
            { cerTruth = "directory depth 2", cerTruthGroups = 2
            , cerRows =
                [ ClusterEvalRow "cosine_single_25" 90 4 1 0.31
                , ClusterEvalRow "leiden" 80 6 3 0.42
                ]
            , cerSelected = "cosine_single_25"
            , cerSkipped = []
            }
          r = generateReport g baseAnalysis { analysisClusterEval = Just sweep } defaultConfig detection [] Nothing
      r `shouldSatisfy` T.isInfixOf "## Configuration sweep"
      r `shouldSatisfy` T.isInfixOf "| 1 | cosine_single_25 | 90.00 | 4 | 1 | 0.31 |"
      r `shouldSatisfy` T.isInfixOf "Selected: cosine_single_25"

    it "names the Bunch search runs and the refinement (bunch-real-projects D3)" $ do
      let q = ClusterQuality { cqAlgorithm = "bunch", cqMQ = 2, cqModularity = 0.4
                             , cqIntraFraction = 0.5, cqClusters = 3, cqSkip = Nothing
                             , cqBunchRuns = Just (BunchRunInfo [500, 420, 77] 12 3)
                             , cqScoredRelations = Just ["imports", "calls"], cqHierarchy = Nothing }
          r = generateReport g baseAnalysis { analysisPartitionQuality = Just q } defaultConfig detection [] Nothing
      r `shouldSatisfy` T.isInfixOf "Bunch runs: 3 (500, 420, 77 files), refinement: 12 moves in 3 passes"
      r `shouldSatisfy` T.isInfixOf "Partition quality (bunch, scored over imports, calls): MQ = 2.0000"

    it "lists every level of a Bunch hierarchy and names the community level (bunch-hierarchy 4.2)" $ do
      let section = CommunityHierarchy 2
            [ HierarchyLevel 1 45 10.5771 (Just Map.empty)
            , HierarchyLevel 2 14 3.8218 (Just Map.empty)
            , HierarchyLevel 3 5 1.361 Nothing ]
          withH h = ClusterQuality { cqAlgorithm = "bunch", cqMQ = 2, cqModularity = 0.4
                                   , cqIntraFraction = 0.5, cqClusters = 14, cqSkip = Nothing
                                   , cqBunchRuns = Nothing, cqScoredRelations = Nothing, cqHierarchy = h }
          render q = generateReport g baseAnalysis { analysisPartitionQuality = Just q } defaultConfig detection [] Nothing
          r = render (withH (Just (HierarchyRun (Just section) [7, 15, 61] ["log"])))
      r `shouldSatisfy` T.isInfixOf "Bunch level 1: 45 clusters, largest 7 files, MQ = 10.5771"
      r `shouldSatisfy` T.isInfixOf "Bunch level 2: 14 clusters, largest 15 files, MQ = 3.8218"
      r `shouldSatisfy` T.isInfixOf "Bunch level 3: 5 clusters, largest 61 files, MQ = 1.3610"
      r `shouldSatisfy` T.isInfixOf "Communities: Bunch level 2 of 3"
      -- one kept level: the report is the one of a build without the options
      render (withH (Just (HierarchyRun Nothing [45] ["log"]))) `shouldBe` render (withH Nothing)

    it "names a Bunch skip next to the Leiden quality line" $ do
      let q = ClusterQuality { cqAlgorithm = "leiden", cqMQ = 1, cqModularity = 0.5
                             , cqIntraFraction = 0.75, cqClusters = 1, cqSkip = Just (BunchSkip 6000 5000)
                             , cqBunchRuns = Nothing, cqScoredRelations = Nothing, cqHierarchy = Nothing }
          r = generateReport g baseAnalysis { analysisPartitionQuality = Just q } defaultConfig detection [] Nothing
      r `shouldSatisfy` T.isInfixOf "Partition quality (leiden)"
      r `shouldSatisfy` T.isInfixOf "Bunch skipped: 6000 files exceed the cap of 5000"

    it "omits the Partition quality line for an unclustered analysis" $
      report `shouldNotSatisfy` T.isInfixOf "Partition quality"

    it "renders the no-articulation message when the shared list is empty" $ do
      let analysis' = baseAnalysis { analysisArticulation = [] }
          report' = generateReport g analysis' defaultConfig detection [] Nothing
      report' `shouldSatisfy` T.isInfixOf "No articulation points found"

    it "caps the bridge table at bridgeTableCap, drops degree ≤ 1, and totals the rest" $ do
      -- A path p0 -> p1 -> ... -> pN makes every internal node a degree-2
      -- articulation point; the two endpoints stay degree 1 and must be dropped.
      -- With far more than bridgeTableCap internal nodes the rendered table is
      -- truncated to the cap and the remainder reported in the footer.
      let (pg, pids) = pathGraph 200
          rendered = bridgeNodesSection pids pg
          rows = drop 2 (T.lines rendered)            -- skip header + separator
          dataRows = take bridgeTableCap rows         -- table is capped at the cap
      length dataRows `shouldSatisfy` (== bridgeTableCap)
      shouldSatisfy rendered (T.isInfixOf "199 articulation points, 149 omitted")
      -- degree-1 endpoints are filtered out of the table
      T.isInfixOf "| p0 |" rendered `shouldSatisfy` not
      T.isInfixOf "| p200 |" rendered `shouldSatisfy` not
      -- the new columns render label | kind | source | degree
      rendered `shouldSatisfy` T.isInfixOf "| Bridge Node | Kind | Source | Degree |"
      rendered `shouldSatisfy` T.isInfixOf "test.hs"

  describe "generateReport Extraction Coverage section" $ do
    let detectionWithCode codeFiles =
          Detection 0 0 True Nothing (Map.fromList [(CodeFiles, codeFiles)]) Map.empty emptyExclusionCounts Map.empty
        members = ["a"]
        ext = extractionFromLists (map testNode members) []
        g = buildGraph False ext
        baseAnalysis = Analysis
          { analysisCommunities  = Map.fromList [(0, members)]
          , analysisNullModel    = DefaultNullModel
          , analysisCohesion     = Map.fromList [(0, 1.0)]
          , analysisGodNodes     = []
          , analysisSurprises    = []
          , analysisQuestions    = []
          , analysisArticulation = []
          , analysisBccCount     = 0
          , analysisPartitionQuality = Nothing
          , analysisClusterEval = Nothing
          }

    it "reports files detected, files with structure, and the stubbed breakdown by extension" $ do
      -- .ts is a recognized default extractor (structural); .fs (F#) has
      -- none and routes to ExtractStub (.swift, the former example, has a
      -- grammar since remaining-language-grammars, #158).
      let codeFiles = replicate 8 "a.ts" ++ replicate 34 "a.fs"
          report = generateReport g baseAnalysis defaultConfig (detectionWithCode codeFiles) [] Nothing
      report `shouldSatisfy` T.isInfixOf "Files detected: 42"
      report `shouldSatisfy` T.isInfixOf "Files with structure: 8"
      report `shouldSatisfy` T.isInfixOf "Stubbed: 34 (.fs 34)"

    it "reports zero stubbed when every code file resolves to a real extractor" $ do
      let report = generateReport g baseAnalysis defaultConfig (detectionWithCode (replicate 5 "a.ts")) [] Nothing
      report `shouldSatisfy` T.isInfixOf "Files detected: 5"
      report `shouldSatisfy` T.isInfixOf "Files with structure: 5"
      report `shouldSatisfy` T.isInfixOf "Stubbed: 0"

-- Helpers
pathGraph :: Int -> (Graph, [Text])
pathGraph n =
  let ids = [T.pack ("p" ++ show i) | i <- [0 .. n]]
      ext = extractionFromLists (map testNode ids) (zipWith testEdge ids (drop 1 ids))
  in (buildGraph False ext, ids)
testNode :: Text -> Node
testNode nid = Node nid (fromText nid) CodeFile (fromText "test.hs") Nothing (Just 1) Nothing Nothing Nothing Nothing Nothing Nothing Nothing 0

testEdge :: Text -> Text -> Edge
testEdge src tgt = Edge (EdgeId (src <> "->" <> tgt)) src tgt Calls 1.0 (Confidence 1.0) Nothing
