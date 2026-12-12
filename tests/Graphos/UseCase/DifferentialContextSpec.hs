{-# LANGUAGE ScopedTypeVariables #-}
-- | Differential context selection (differential-context-selection, tasks
-- 1.1–1.3 and 2.1): the pure subtraction of what a session already
-- received, the sent record's update functions, and the reference line.
module Graphos.UseCase.DifferentialContextSpec (spec) where

import Data.Aeson (toJSON, Value(..))
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Text.Short (fromText)
import Test.Hspec
import Test.QuickCheck hiding (Confidence, label, labels)

import Graphos.Domain.Analysis (analyze)
import Graphos.Domain.Context (SelectedContext(..), SelectionStrategy(..), budgetForComplexity, QueryComplexity(..))
import Graphos.Domain.Graph (Graph, buildGraph, gNodes, gEdges)
import Graphos.Domain.Types ( Node(..), Edge(..), EdgeId(..), FileType(..), Relation(..)
                            , Confidence(..), CommunityMap, Analysis, extractionFromLists )
import Graphos.UseCase.DifferentialContext
import Graphos.UseCase.FormatContext (formatContextForLLM, formatContextForLLMBudgeted
                                     , formatContextForLLMRendered, Rendered(..), differentialReferenceLine
                                     , formatContextWithReference, countContextTokens)
import Graphos.UseCase.SelectContext (selectContextWithHistory)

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

fixtureNodes :: [Node]
fixtureNodes =
  [ codeNode "parse_config" "parseConfig"
  , codeNode "config_loader" "loadConfigFile"
  , codeNode "config_validator" "validateConfig"
  , codeNode "config_defaults" "defaultConfig"
  , codeNode "read_file" "readFileStrict"
  , codeNode "error_handler" "handleConfigError"
  , codeNode "log_error" "logError"
  ]

fixtureEdges :: [Edge]
fixtureEdges =
  [ mkEdge "parse_config" "config_loader", mkEdge "parse_config" "config_validator"
  , mkEdge "config_loader" "read_file", mkEdge "config_validator" "config_defaults"
  , mkEdge "parse_config" "error_handler", mkEdge "error_handler" "log_error" ]

fixtureGraph :: Graph
fixtureGraph = buildGraph True (extractionFromLists fixtureNodes fixtureEdges)

fixtureComms :: CommunityMap
fixtureComms = Map.fromList
  [ (1, ["parse_config", "config_loader", "config_validator", "config_defaults", "read_file"])
  , (2, ["error_handler", "log_error"]) ]

fixtureAnalysis :: Analysis
fixtureAnalysis = analyze fixtureGraph fixtureComms Map.empty

nodeComm :: Map.Map T.Text Int
nodeComm = Map.fromList [ (n, c) | (c, ns) <- Map.toList fixtureComms, n <- ns ]

normal :: T.Text -> SelectedContext
normal q = selectContextWithHistory False fixtureGraph fixtureComms fixtureAnalysis q (budgetForComplexity ModuleLevel 3000)

-- | A sent record holding the given nodes of the fixture, and every fixture
-- edge between two of them.
sentOf :: [T.Text] -> SentContext
sentOf ids =
  let idSet = Set.fromList ids
      ns = [ (nid, n) | (nid, n) <- Map.toList (gNodes fixtureGraph), nid `Set.member` idSet ]
      es = [ e | e <- Map.elems (gEdges fixtureGraph), edgeSource e `Set.member` idSet, edgeTarget e `Set.member` idSet ]
  in recordSent fixtureGraph ns es emptySent

nodeIds :: SelectedContext -> [T.Text]
nodeIds = map fst . scNodes

spec :: Spec
spec = describe "DifferentialContext" $ do
  describe "differentialContext" $ do
    it "Empty known set: nodes and edges equal the normal selection" $ do
      let sc = normal "parseConfig"
          d = selectContextDifferential emptySent False fixtureGraph fixtureComms fixtureAnalysis
                "parseConfig" (budgetForComplexity ModuleLevel 3000)
      nodeIds sc `shouldSatisfy` (not . null)
      scNodes (dfContext d) `shouldBe` scNodes sc
      scEdges (dfContext d) `shouldBe` scEdges sc
      dfOmitted d `shouldBe` []
      dfOmittedEdges d `shouldBe` 0

    it "Known nodes removed: three known nodes are left out and grouped by community" $ do
      let sc = normal "parseConfig"
          known3 = ["config_loader", "config_validator", "parse_config"]
          d = differentialContext (sentOf known3) nodeComm sc
      length (filter (`elem` known3) (nodeIds sc)) `shouldBe` 3
      nodeIds (dfContext d) `shouldBe` filter (`notElem` known3) (nodeIds sc)
      Set.fromList (dfOmitted d) `shouldBe` Set.fromList known3
      dfOmittedByCommunity d `shouldBe` Map.fromList [(1, ["config_loader", "config_validator", "parse_config"])]
      -- The edges among the known nodes were sent with them
      all (\e -> not (edgeSource e `elem` known3 && edgeTarget e `elem` known3)) (scEdges (dfContext d))
        `shouldBe` True
      dfOmittedEdges d `shouldBe` 2

    it "Strategy marker: the result is marked DifferentialContext, serialised differential_context" $ do
      let d = differentialContext emptySent nodeComm (normal "parseConfig")
      scStrategy (dfContext d) `shouldBe` DifferentialContext
      toJSON (scStrategy (dfContext d)) `shouldBe` String "differential_context"

    it "keeps a community only while one of its selected members remains" $ do
      let sc = normal "parseConfig"
          d = differentialContext (sentOf (nodeIds sc)) nodeComm sc
      scNodes (dfContext d) `shouldBe` []
      scEdges (dfContext d) `shouldBe` []
      scCommunities (dfContext d) `shouldBe` Map.empty
      scGodNodes (dfContext d) `shouldBe` []
      length (dfOmitted d) `shouldBe` length (scNodes sc)

    it "re-sends a node whose value changed since it was sent" $ do
      let sc = normal "parseConfig"
          changed = (codeNode "parse_config" "parseConfig") { nodeSignature = Just (fromText "parseConfig :: Text -> Config") }
          sc' = sc { scNodes = [ if nid == "parse_config" then (nid, changed) else (nid, n) | (nid, n) <- scNodes sc ] }
          d = differentialContext (sentOf (nodeIds sc)) nodeComm sc'
      nodeIds (dfContext d) `shouldBe` ["parse_config"]

    it "is always a subset of the normal selection (property)" $
      property $ \(qi :: Int) (bits :: [Bool]) ->
        let queries = ["parseConfig", "config", "handleConfigError logError", "readFileStrict", "architecture overview"]
            q = queries !! (qi `mod` length queries)
            sc = normal q
            allIds = Map.keys (gNodes fixtureGraph)
            known = [ nid | (nid, True) <- zip allIds (bits ++ repeat False) ]
            d = differentialContext (sentOf known) nodeComm sc
            out = dfContext d
        in Set.fromList (nodeIds out) `Set.isSubsetOf` Set.fromList (nodeIds sc)
           .&&. all (`elem` scEdges sc) (scEdges out)
           .&&. all (`notElem` known) (nodeIds out)
           .&&. length (nodeIds out) + length (dfOmitted d) === length (nodeIds sc)

  describe "sent record (task 2.1)" $ do
    it "records only nodes and edges whose value the current graph still holds" $ do
      let stale = (codeNode "parse_config" "parseConfigOld")
          s = recordSent fixtureGraph [("parse_config", stale), ("read_file", codeNode "read_file" "readFileStrict")]
                [mkEdge "parse_config" "config_loader", mkEdge "ghost" "read_file"] emptySent
      sentNodeIds s `shouldBe` ["read_file"]
      sentEdgeCount s `shouldBe` 1

    it "prunes deleted and changed nodes, and edges no longer in the graph" $ do
      let s = sentOf (Map.keys (gNodes fixtureGraph))
          keptNodes = [ n | n <- fixtureNodes, nodeId n /= "log_error" ]
          changedNodes = [ if nodeId n == "read_file" then n { nodeLabel = fromText "readFileLazy" } else n | n <- keptNodes ]
          g' = buildGraph True (extractionFromLists changedNodes
                 [ e | e <- fixtureEdges, edgeTarget e /= "log_error" ])
          s' = pruneSent g' s
      sentNodeCount s `shouldBe` 7
      sentEdgeCount s `shouldBe` 6
      sentNodeIds s' `shouldBe` ["config_defaults", "config_loader", "config_validator", "error_handler", "parse_config"]
      sentEdgeCount s' `shouldBe` 5
      -- A pruned record never holds more than the graph
      sentNodeCount (pruneSent g' s') `shouldBe` sentNodeCount s'

    it "keeps everything when the graph is unchanged" $ do
      let s = sentOf (Map.keys (gNodes fixtureGraph))
      pruneSent fixtureGraph s `shouldBe` s

  describe "FormatContext (task 1.3)" $ do
    it "renders the reference line (golden)" $ do
      differentialReferenceLine 12 [3, 7]
        `shouldBe` "Already provided: 12 nodes in communities 3, 7 (omitted; assumes you still hold them)"
      differentialReferenceLine 1 [4]
        `shouldBe` "Already provided: 1 node in community 4 (omitted; assumes you still hold them)"
      differentialReferenceLine 0 []
        `shouldBe` "Already provided: 0 nodes (omitted; assumes you still hold them)"

    it "labels a differential context in its header (golden)" $ do
      let sc = normal "parseConfig"
          d = differentialContext (sentOf ["config_loader", "config_validator", "parse_config"]) nodeComm sc
          header = take 1 (T.lines (formatContextForLLM (dfContext d)))
      header `shouldBe` ["## Relevant Code Graph (differential, 2 nodes, 2 edges, 1 communities)"]

    it "the rendered variant returns the budgeted text unchanged, and what it rendered" $ do
      let sc = normal "parseConfig"
          (t, k, o, z) = formatContextForLLMBudgeted 3000 sc
          (t', k', o', z', r) = formatContextForLLMRendered 3000 sc
      (t', k', o', z') `shouldBe` (t, k, o, z)
      Set.fromList (map fst (rNodes r)) `shouldBe` Set.fromList (nodeIds sc)
      length (rEdges r) `shouldBe` length (scEdges sc)

    it "a token-budget cut leaves the cut nodes out of what was rendered" $ do
      let sc = normal "parseConfig"
          (_, _, omitted, _, r) = formatContextForLLMRendered 20 sc
      omitted `shouldSatisfy` (> 0)
      length (rNodes r) `shouldSatisfy` (< length (scNodes sc))

    it "reserves the reference line's tokens out of the budget" $ do
      let sc = normal "parseConfig"
          line = differentialReferenceLine 3 [1]
          lineToks = countContextTokens line
          budgets = [10, 20 .. 300]
          check b =
            let (txt, toks, omitted, _, r) = formatContextWithReference b line sc
                (body, _, omitted', _, r') = formatContextForLLMRendered (b - lineToks) sc
                (naive, _, _, _, rNaive) = formatContextForLLMRendered b sc
            in do
              -- The line, then exactly what the formatter renders in the remaining budget
              txt `shouldBe` line <> "\n" <> body
              toks `shouldBe` countContextTokens txt
              (omitted, r) `shouldBe` (omitted', r')
              -- Never more than the unreserved rendering
              length (rNodes r) `shouldSatisfy` (<= length (rNodes rNaive))
              toks `shouldSatisfy` (<= countContextTokens (line <> "\n" <> naive))
      mapM_ check budgets
      -- At some budget the reservation renders fewer nodes than a plain prepend would
      [ b | b <- budgets
          , let (_, _, _, _, r) = formatContextWithReference b line sc
                (_, _, _, _, rNaive) = formatContextForLLMRendered b sc
          , length (rNodes r) < length (rNodes rNaive) ] `shouldSatisfy` (not . null)
