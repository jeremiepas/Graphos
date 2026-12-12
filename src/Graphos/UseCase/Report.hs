-- | Report generation - produces GRAPH_REPORT.md
module Graphos.UseCase.Report
  ( generateReport
  , bridgeNodesSection
  , bridgeTableCap
  ) where

import Data.List (intercalate, sortOn)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Short (toText)
import Numeric (showFFloat)

import Graphos.Domain.Types
import Graphos.Domain.Graph (Graph, gNodes, gEdges, neighbors)
import Graphos.UseCase.Extract.Core (partitionByExtractor, stubCoverage, StubCoverage(..), summariseExtractionErrors)

-- | Generate a markdown report.
--
-- Pure rendering (bounded-report-export): connectivity figures and cohesion
-- come from the 'Analysis' record — the values computed once during
-- clustering/analysis — never recomputed here, so rendering does no
-- whole-graph work.
generateReport :: Graph -> Analysis -> PipelineConfig -> Detection -> [ExtractionError] -> Maybe (Map.Map CommunityId Text) -> Text
generateReport g analysis config detection extractionErrs mLabels =
  let summaryLines =
        [ T.pack $ "Nodes: " ++ show (Map.size (gNodes g))
        , T.pack $ "Edges: " ++ show (Map.size (gEdges g))
        , T.pack $ "Communities: " ++ show (Map.size (analysisCommunities analysis))
        , T.pack $ "Articulation points: " ++ show (length artPoints)
        , T.pack $ "Biconnected components: " ++ show (analysisBccCount analysis)
        ]
        ++ partitionQualityLines (analysisPartitionQuality analysis)
      sourceTally = Map.fromListWith (+) [ (toText s, 1 :: Int) | n <- Map.elems (gNodes g), Just s <- [nodeSource n] ]
      sourceLines = case Map.toList sourceTally of
        [] -> []
        ts -> [ T.pack $ "Sources: " ++ unwords [(T.unpack k ++ "=" ++ show v) | (k, v) <- ts] ]
      codeFiles = Map.findWithDefault [] CodeFiles (detectionFiles detection)
      (tsFiles, lspFiles, commandFiles, stubFiles) = partitionByExtractor config codeFiles
      coverage = stubCoverage (tsFiles ++ lspFiles ++ commandFiles) stubFiles
  in T.unlines
     ( [ "# Graph Report"
       , ""
       , "## Summary"
       , ""
       ]
       ++ summaryLines ++ sourceLines
       ++ [ ""
          , "## Extraction Coverage"
          , ""
          ]
       ++ extractionCoverageLines coverage
       ++ [ ""
          , "## Extraction Errors"
          , ""
          ]
       ++ extractionErrorLines extractionErrs
       ++ [ ""
          , "## Communities"
          , ""
          , communitiesSection (analysisCommunities analysis) (analysisCohesion analysis) g mLabels
          , ""
          , "## God Nodes (Top Hubs)"
          , ""
          , godNodesSection (analysisGodNodes analysis)
          , ""
          , "## Bridge Nodes (Articulation Points)"
          , ""
          , bridgeNodesSection artPoints g
          , ""
          , "## Surprising Connections"
          , ""
          , surprisesSection (analysisSurprises analysis)
          , ""
          , "## Suggested Questions"
          , ""
          , questionsSection (analysisQuestions analysis)
          ]
       ++ clusterEvalSection (analysisClusterEval analysis)
     )
  where
    artPoints = analysisArticulation analysis

-- | The @Partition quality@ summary line (report-consistency): the
-- algorithm and the MQ, modularity and intra-edge fraction of the
-- communities written to @graph.json@, precomputed by the cluster stage.
-- A Bunch run skipped above the file cap is named next to it.
partitionQualityLines :: Maybe ClusterQuality -> [Text]
partitionQualityLines Nothing  = []
partitionQualityLines (Just q) =
  T.pack ("Partition quality (" ++ T.unpack (cqAlgorithm q) ++ scope ++ "): MQ = " ++ fmt (cqMQ q)
          ++ ", modularity = " ++ fmt (cqModularity q)
          ++ ", intra-edge fraction = " ++ fmt (cqIntraFraction q))
  : [ T.pack ("Bunch skipped: " ++ show (skipFiles sk) ++ " files exceed the cap of "
              ++ show (skipCap sk) ++ "; Leiden ran instead")
    | Just sk <- [cqSkip q] ]
  ++ [ T.pack ("Bunch runs: " ++ show (length (briRuns r)) ++ " (" ++ sizes (briRuns r) ++ " files)"
               ++ ", refinement: " ++ show (briMoves r) ++ " moves in " ++ show (briPasses r) ++ " passes")
     | Just r <- [cqBunchRuns q] ]
  ++ hierarchyLines (cqHierarchy q)
  where
    fmt x = showFFloat (Just 4) x ""
    scope = case cqScoredRelations q of
      Nothing   -> ""
      Just rels -> ", scored over " ++ T.unpack (T.intercalate ", " rels)
    sizes rs = case rs of
      [one] -> show one
      _ | length rs <= 8 -> intercalateComma (map show rs)
        | otherwise -> intercalateComma (map show (take 8 rs)) ++ ", …"
    intercalateComma = foldr1 (\a b -> a ++ ", " ++ b)

-- | The Bunch hierarchy lines (bunch-hierarchy): one line per kept level
-- with its cluster count, its largest cluster in files and its MQ, then the
-- level the communities are. Nothing when one level was kept, so a one-level
-- report is unchanged.
hierarchyLines :: Maybe HierarchyRun -> [Text]
hierarchyLines mh = case mh of
  Just HierarchyRun { hrSection = Just h, hrLargest = largest } ->
    [ T.pack ("Bunch level " ++ show (hlLevel l) ++ ": " ++ show (hlClusters l) ++ " clusters, largest "
              ++ show big ++ " files, MQ = " ++ showFFloat (Just 4) (hlMQ l) "")
    | (l, big) <- zip (chLevels h) (largest ++ repeat 0) ]
    ++ [ T.pack ("Communities: Bunch level " ++ show (chCommunityLevel h) ++ " of " ++ show (length (chLevels h))) ]
  _ -> []

-- | The @Configuration sweep@ section of an @auto@ build
-- (clustering-selection): the ranking written to @cluster_eval.json@, the
-- selected configuration and any configuration skipped above its file cap.
clusterEvalSection :: Maybe ClusterEvalReport -> [Text]
clusterEvalSection Nothing = []
clusterEvalSection (Just r) =
  [ ""
  , "## Configuration sweep"
  , ""
  , T.pack ("Ground truth: " ++ T.unpack (cerTruth r) ++ " (" ++ show (cerTruthGroups r) ++ " groups)")
  , ""
  , "| Rank | Configuration | MoJoFM | Clusters | Singletons | Modularity |"
  , "|------|---------------|--------|----------|------------|------------|"
  ]
  ++ [ T.pack ("| " ++ show i ++ " | " ++ T.unpack (cerConfig row) ++ " | "
        ++ showTwo (cerMojofm row) ++ " | " ++ show (cerClusters row) ++ " | "
        ++ show (cerSingletons row) ++ " | " ++ showTwo (cerModularity row) ++ " |")
     | (i, row) <- zip [1 :: Int ..] (cerRows r) ]
  ++ [ "", T.pack ("Selected: " ++ T.unpack (cerSelected r)) ]
  ++ [ T.pack ("Skipped: " ++ T.unpack s) | s <- cerSkipped r ]
  where
    showTwo x = showFFloat (Just 2) x ""

-- | Render the "Extraction Coverage" section lines (extraction-quality:
-- "Extraction coverage is reported in GRAPH_REPORT.md"): files detected,
-- files that produced structural nodes, and the stubbed count broken down by
-- extension. Always rendered, so a near-empty extraction is self-evident
-- from the report alone regardless of language.
extractionCoverageLines :: StubCoverage -> [Text]
extractionCoverageLines sc =
  [ T.pack $ "Files detected: " ++ show (scDetected sc)
  , T.pack $ "Files with structure: " ++ show (scStructural sc)
  , T.pack $ "Stubbed: " ++ show totalStubbed ++ breakdown
  ] ++
  -- File-level formats (.xml) are neither structural nor stubbed; the line is
  -- only rendered when such files were detected, so other reports are unchanged.
  [ T.pack $ "File-level only: " ++ show (scFileLevel sc) | scFileLevel sc > 0 ]
  where
    totalStubbed = sum (map snd (scStubbedByExt sc))
    breakdown
      | null (scStubbedByExt sc) = ""
      | otherwise = " (" ++ intercalate ", " [ ext ++ " " ++ show n | (ext, n) <- scStubbedByExt sc ] ++ ")"

-- | Per-extractor extraction-error roll-up (custom-extractors 7.2).
--
-- Bounded: one summary line naming each failing extractor and its count, then
-- at most 'errorDetailCap' rows of file/extractor/message. An extractor error
-- never removes a file from the graph (it is stub-extracted), so this section
-- explains which files are missing structure and why.
extractionErrorLines :: [ExtractionError] -> [Text]
extractionErrorLines [] = [ "No extraction errors recorded." ]
extractionErrorLines errs =
  [ T.pack $ "Files with extraction errors: " ++ show (length errs)
      ++ " (" ++ intercalate ", "
           [ T.unpack name ++ " " ++ show n
           | (name, n) <- summariseExtractionErrors errs ] ++ ")"
  , ""
  , "| File | Extractor | Error |"
  , "|---|---|---|"
  ] ++ [ "| " <> mdCell (T.pack (eeFile e)) <> " | " <> mdCell (eeExtractor e)
       <> " | " <> mdCell (eeMessage e) <> " |"
       | e <- take errorDetailCap errs ]
    ++ [ T.pack ("| … | | " ++ show (length errs - errorDetailCap) ++ " more |")
       | length errs > errorDetailCap ]
  where
    errorDetailCap = 20
    mdCell = T.replace "\n" " " . T.replace "|" "\\|"

-- | Format cohesion score to 2 decimal places
fmtCohesion :: Double -> String
fmtCohesion d = take 5 (show d)

-- | Communities table. Cohesion comes from the clustering-time map (same
-- keys as the community map by construction: producers derive it with
-- @scoreAllCohesion@ / @fmap@ over the same communities); a missing key
-- renders 0.0 rather than triggering a whole-graph recomputation.
communitiesSection :: CommunityMap -> CohesionMap -> Graph -> Maybe (Map.Map CommunityId Text) -> Text
communitiesSection commMap cohesionMap g mLabels =
  let header = "| Community | Members | Cohesion | Top Nodes |"
      sep    = "|-----------|---------|----------|-----------|"
      rows   = [T.pack $ "| " ++ show cid ++ " | " ++ show (length members)
                       ++ " | " ++ fmtCohesion (Map.findWithDefault 0.0 cid cohesionMap)
                       ++ " | " ++ intercalate ", " (take 3 [T.unpack (toText (nodeLabel n)) | nid <- members, Just n <- [Map.lookup nid (gNodes g)]])
                       ++ " |"
                | (cid, members) <- Map.toList commMap]
      labelRows = case mLabels of
        Just labels | not (Map.null labels) ->
            let header' = "\n### Community Labels (LLM)\n"
                sep'    = "| Community | Label |"
                sep2    = "|-----------|-------|"
                rows'   = [T.pack $ "| " ++ show cid ++ " | " ++ T.unpack lbl ++ " |"
                          | (cid, lbl) <- Map.toList labels]
            in T.unlines (header' : sep' : sep2 : rows')
        _ -> ""
  in T.unlines (header : sep : rows) <> labelRows

godNodesSection :: [GodNode] -> Text
godNodesSection nodes =
  let header = "| Node | Edges |"
      sep    = "|------|-------|"
      rows   = map (\g -> "| " <> gnLabel g <> " | " <> T.pack (show (gnEdges g)) <> " |") nodes
  in T.unlines (header : sep : rows)

-- | Cap on the number of articulation points rendered in the bridge table.
-- Anything beyond this many (after dropping degree ≤ 1) is omitted and totalled
-- in the footer, so a large report stays a handful of rows instead of growing
-- into a tens-of-megabytes file.
bridgeTableCap :: Int
bridgeTableCap = 50

-- | Render the bridge-node table: articulation points ranked by descending
-- degree, capped at 'bridgeTableCap'. Degree ≤ 1 nodes cannot disconnect the
-- graph, so they are filtered out; anything past the cap is tallied in the
-- footer rather than rendered.
bridgeNodesSection :: [NodeId] -> Graph -> Text
bridgeNodesSection artPoints g =
  let degOf nid = Set.size (neighbors g nid)
      relevant  = [ nid | nid <- artPoints, degOf nid > 1 ]
      ordered   = sortOn (\nid -> (negate (degOf nid), nid)) relevant
      shown     = take bridgeTableCap ordered
      omitted   = length relevant - length shown
      renderRow nid =
          case Map.lookup nid (gNodes g) of
            Just n ->
              "| " <> toText (nodeLabel n) <> " | "
              <> maybe (T.pack "-") toText (nodeKind n) <> " | "
              <> toText (nodeSourceFile n) <> " | "
              <> T.pack (show (degOf nid)) <> " |"
            Nothing ->
              "| " <> nid <> " | - | ? | " <> T.pack (show (degOf nid)) <> " |"
      footer = show (length relevant) <> " articulation points, "
             ++ show omitted <> " omitted"
  in if null shown
       then "_No articulation points found — graph is well-connected._"
       else T.unlines
              ( "| Bridge Node | Kind | Source | Degree |"
              : "|-----------|------|--------|--------|"
              : map renderRow shown )
          <> "\n" <> T.pack footer

surprisesSection :: [SurprisingConnection] -> Text
surprisesSection surprises =
  T.unlines $ map renderSurprise $ dedupSurprises surprises
  where
    renderSurprise s = "- **" <> scSource s <> " -> " <> scTarget s <> "** (" <> scRelation s <> ") " <> scWhy s
    dedupSurprises = map NE.head . NE.groupBy sameSurprise . sortOn key
      where
        key s = (scSource s, scTarget s, scRelation s, scWhy s)
        sameSurprise a b = key a == key b


questionsSection :: [SuggestedQuestion] -> Text
questionsSection questions =
  T.unlines $ map (\q -> "- " <> maybe "No question" id (sqQuestion q) <> " — " <> sqWhy q) questions