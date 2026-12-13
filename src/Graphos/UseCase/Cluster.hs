-- | Community detection orchestration.
--
-- Two modes:
--   1. Full Leiden clustering on the entire graph (existing)
--   2. Fast single-node clustering: extract a bounded subgraph around a node,
--      then run Leiden only on that subgraph. Much faster for incremental ingestion.
--
-- The stage also dispatches on a selectable clustering algorithm
-- (openspec change @bunch-search-based-modularization@): 'Leiden' (the
-- default, byte-identical to the pre-existing path) or 'BunchAlgorithm',
-- which folds the graph to its file-level MDG, runs the seeded hill-climbing
-- search of "Graphos.Domain.Community.Bunch", and pushes the file partition
-- back to every symbol node. Above the file cap the stage skips Bunch,
-- reports the skip and runs Leiden instead.
module Graphos.UseCase.Cluster
  ( clusterGraph
  , clusterGraphWithResolution
  , clusterSingle
  , joinCommunitiesToNodes
  , computeCommunityAggregates
  , colorForCommunity
    -- * Selectable clustering algorithm
  , ClusterAlgorithm(..)
  , BunchSettings(..)
  , AgglomerativeSettings(..)
  , AutoSettings(..)
  , defaultBunchSettings
  , defaultAgglomerativeSettings
  , ClusterQuality(..)
  , BunchSkip(..)
  , runClustering
  , partitionQuality
  , clusterAlgorithmFromConfig
  , capPartition
    -- * Community-shape post-pass
  , ShapeSettings(..)
  , defaultShapeSettings
  , shapeSettingsFromConfig
  , shapeParamsFor
  , shapePartition
  , shapeLargeGraph
  , bunchPartitionQuality
  , scorePartitionAs
  , restrictToRelations
  , isBunchPartition
  , autoHierarchyNote
  , stepFiveClustering
  , stepFiveClusteringWith
    -- * Live re-cluster (mcp-graph-mutation-tools)
  , reclusterGraph
  , BunchRunInfo(..)
  , defaultBunchFilesPerRun
  , defaultBunchFileCap
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Short (toText)
import qualified Data.Map.Strict as Map
import Data.List (sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)

import Graphos.Domain.Types (CommunityAggregate(..), CommunityId, CommunityMap, CohesionMap, NodeId, Node(..), Edge(..), ClusterQuality(..), BunchSkip(..), BunchRunInfo(..), HierarchyLevel(..), CommunityHierarchy(..), HierarchyRun(..), Relation(..), relationToText, extractionFromLists)
import Graphos.Domain.Config.Clustering
  ( ClusteringConfig(..)
  , ClusteringAlgorithmName(..)
  , BunchFileConfig(..)
  , BunchLevels(..)
  , renderBunchLevels
  , AgglomerativeFileConfig(..)
  , LinkageName(..)
  , DistanceName(..)
  )
import Graphos.Domain.Graph (Graph(..), buildGraph)
import Graphos.Domain.Graph.Query (breadthFirstSearch, subgraph)
import Graphos.Domain.Community (detectCommunitiesWithResolution, detectCommunitiesSeeded, Resolution(..), defaultResolution, scoreAllCohesion, undirectedView, modularity, capCommunitySizes)
import Graphos.Domain.Community.Shape
  ( ShapeParams(..)
  , ShapeReport
  , shapeCommunities
  , noShapeReport
  , capCountFor
  , largeGraphThreshold
  , autoCountTarget
  , feasibleCountTarget
  , resolveResolution
  )
import Graphos.Domain.Community.Composition (CommunityComposition(..))
import Graphos.Domain.Community.MQ (Weighting(..), modularizationQuality, mqValue, mqIntraFraction)
import Graphos.Domain.Community.Agglomerative
  ( Distance(..)
  , Linkage(..)
  , agglomerate
  , clusterCountFor
  )
import Graphos.Domain.Community.Bunch
  ( BunchConfig(..)
  , FileMDG(..)
  , PartitionedResult(..)
  , bunchClusterPartitioned
  , defaultBunchConfig
  , defaultMDGRelations
  , forbiddenMDGRelations
  , foldToFileMDGWith
  , mdgFileCount
  , mdgFileSet
  , assignmentOf
  , canonicalPartition
  )
import Graphos.Domain.Community.BunchHierarchy
  ( HierarchyConfig(..)
  , BunchLevel(..)
  , BunchHierarchy(..)
  , bunchHierarchy
  , defaultHierarchyConfig
  , stopRuleText
  )
import qualified Data.Set as Set
import qualified Data.Vector.Unboxed as VU
import qualified Data.Vector as V

-- | Run community detection with default resolution and compute cohesion scores
clusterGraph :: Graph -> (CommunityMap, CohesionMap)
clusterGraph g = clusterGraphWithResolution g defaultResolution

-- | Run community detection with a custom resolution and compute cohesion scores.
-- Handles edge cases: empty graphs and single-node graphs return empty maps.
clusterGraphWithResolution :: Graph -> Resolution -> (CommunityMap, CohesionMap)
clusterGraphWithResolution g res
  | Map.null (gNodes g) = (Map.empty, Map.empty)
  | Map.size (gNodes g) == 1 = (Map.singleton 0 [fst (Map.findMin (gNodes g))], Map.singleton 0 1.0)
  | otherwise =
      -- Cohesion is scored on the same undirected projection the partition
      -- was computed on, so a directed graph does not under-count the
      -- internal edges of its communities.
      let commMap = detectCommunitiesWithResolution g res
          cohesion = scoreAllCohesion (undirectedView g) commMap
      in (commMap, cohesion)

-- | Fast clustering for a single ingested node.
--
-- Extracts a bounded BFS subgraph (up to 'maxDepth' hops) around the given
-- node, then runs Leiden only on that subgraph. This is O(|subgraph|) instead
-- of O(|full graph|), making it fast for incremental/single-file ingestion.
--
-- Returns the community map and cohesion for the subgraph only.
-- The node may be assigned a different community than it would get in the
-- full graph, but this is acceptable for quick incremental updates.
--
-- Returns (empty, empty) if the seed node is not in the graph.
clusterSingle :: Graph -> NodeId -> Int -> Resolution -> (CommunityMap, CohesionMap)
clusterSingle graph seedNodeId maxDepth res
  | not (Map.member seedNodeId (gNodes graph)) = (Map.empty, Map.empty)
  | otherwise =
      let reachable = breadthFirstSearch graph seedNodeId maxDepth
          sub = subgraph graph reachable
      in if Map.null (gNodes sub)
         then (Map.empty, Map.empty)
         else clusterGraphWithResolution sub res

-- | Community color palette (must match HTML.hs)
communityColors :: [Text]
communityColors =
  [ "#7dd3fc", "#f472b6", "#34d399", "#fbbf24", "#a78bfa"
  , "#fb923c", "#2dd4bf", "#f87171", "#818cf8", "#4ade80"
  , "#e879f9", "#38bdf8", "#facc15", "#fb7185", "#22d3ee"
  , "#c084fc"
  ]

colorForCommunity :: Int -> Text
colorForCommunity cid = communityColors !! (cid `mod` length communityColors)

-- | Build an inverted lookup map: NodeId -> CommunityId
invertCommunityMap' :: CommunityMap -> Map.Map NodeId CommunityId
invertCommunityMap' commMap = Map.fromList
  [ (nid, cid) | (cid, nids) <- Map.toList commMap, nid <- nids ]

-- | Join community IDs to nodes by setting nodeCommunityId.
-- Pure O(N) function that maps over all nodes, looks up each NodeId in the
-- inverted CommunityMap, and sets nodeCommunityId = Just cid when found.
-- Nodes not in any community retain Nothing.
joinCommunitiesToNodes :: Graph -> CommunityMap -> Graph
joinCommunitiesToNodes graph commMap =
  let invMap = invertCommunityMap' commMap
      updateNode n = n { nodeCommunityId = case Map.lookup (nodeId n) invMap of
                Just cid -> Just cid
                Nothing  -> Nothing }
      nodes = Map.map updateNode (gNodes graph)
  in graph { gNodes = nodes }

-- | Compute community aggregates from graph, community map, cohesion map,
-- and optional LLM labels.
computeCommunityAggregates
  :: Graph
  -> CommunityMap
  -> CohesionMap
  -> [NodeId]  -- articulation points (bridge nodes)
  -> Maybe (Map.Map CommunityId Text)  -- LLM labels
  -> [CommunityAggregate]
computeCommunityAggregates graph commMap cohesionMap artPoints mLabels =
  let invMap = invertCommunityMap' commMap
      artSet = Set.fromList artPoints
      edgeList = Map.elems (gEdges graph)
      -- Count inter-community edges: source community -> target community -> count
      interEdgeCounts :: Map.Map CommunityId (Map.Map CommunityId Int)
      interEdgeCounts = foldl' step Map.empty edgeList
        where
          step :: Map.Map CommunityId (Map.Map CommunityId Int) -> Edge -> Map.Map CommunityId (Map.Map CommunityId Int)
          step m e =
            let src = edgeSource e
                tgt = edgeTarget e
            in case (Map.lookup src invMap, Map.lookup tgt invMap) of
              (Just cidSrc, Just cidTgt) | cidSrc /= cidTgt ->
                let current = Map.findWithDefault Map.empty cidSrc m
                    updated = Map.insertWith (+) cidTgt 1 current
                in Map.insert cidSrc updated m
              _ -> m
      -- Count bridge nodes (articulation points that are in a community)
      countBridge :: [NodeId] -> Int
      countBridge members = length [m | m <- members, Set.member m artSet]
      -- Extract a clean label from representative labels
      cleanLabel :: Int -> [Text] -> Text
      cleanLabel commId labels =
        let filtered = filter (\l -> T.length l > 3 && T.length l < 100) labels
        in case filtered of
            [] -> T.pack ("Community " ++ show commId)
            good -> case headMay good of
              Just clean -> clean
              Nothing -> T.pack ("Community " ++ show commId)
          
      -- Safe head for lists
      headMay :: [a] -> Maybe a
      headMay [] = Nothing
      headMay (x:_) = Just x
          
      -- Get representative labels (up to 3)
      representativeLabels :: [NodeId] -> [Text]
      representativeLabels nids =
        let nodesInComm = concatMap (\nid -> case Map.lookup nid (gNodes graph) of
                Just n -> [n]
                Nothing -> []) nids
            sorted = sortBy (comparing nodeLabel) nodesInComm
        in take 3 [toText (nodeLabel n) | n <- sorted]
    in map (\(cid, members) ->
          let repLabels = representativeLabels members
              lbl = cleanLabel cid repLabels
              -- Composition fields come from the graph's compositions
              -- (cluster-composition); zero/Nothing when absent.
              comp = gCompositions graph >>= Map.lookup cid
          in CommunityAggregate
          { caId                     = T.pack (show cid)
          , caMemberCount            = length members
          , caCohesion               = Map.findWithDefault 0.0 cid cohesionMap
          , caBridgeCount            = countBridge members
          , caColor                  = colorForCommunity cid
          , caLabel                  = case mLabels of
                Just labels -> Map.findWithDefault lbl cid labels
                Nothing   -> lbl
          , caRepresentativeLabels   = repLabels
           , caInterCommunityEdges    = Map.toList (Map.findWithDefault Map.empty cid interEdgeCounts)
          , caDominantKind           = comp >>= ccDominantKind
          , caMixedRatio             = maybe 0.0 ccMixedRatio comp
          , caCodeDocEdges           = maybe 0 ccCodeDocEdges comp
          }
        ) (Map.toList commMap)

-- ───────────────────────────────────────────────
-- Selectable clustering algorithm (bunch-search-based-modularization)
-- ───────────────────────────────────────────────

-- | The clustering algorithm of the build stage. 'Leiden' is the default and
-- is byte-identical to the pre-existing path; 'BunchAlgorithm' runs the
-- seeded search over the file-level MDG and pushes the file partition back
-- to every symbol node.
data ClusterAlgorithm
  = Leiden
  | BunchAlgorithm BunchSettings
  | AgglomerativeAlgorithm AgglomerativeSettings
  | AutoAlgorithm AutoSettings
  deriving (Eq, Show)

-- | Stage-level agglomerative settings: linkage, distance, the cut divisor
-- (@K = ceil(F / divisor)@), the file cap and the MDG relations.
data AgglomerativeSettings = AgglomerativeSettings
  { asLinkage    :: Linkage   -- ^ single, average or complete
  , asDistance   :: Distance  -- ^ euclidean, manhattan or cosine
  , asDivisor    :: Int       -- ^ cut divisor (default 25)
  , asMaxFiles   :: Int       -- ^ hard ceiling: file count above which Leiden runs instead (default 10,000)
  , asRelations  :: [Relation] -- ^ relations folded into the MDG
  } deriving (Eq, Show)

-- | Stage-level Bunch settings: the Domain search configuration plus the
-- two knobs that live above the search — the file cap and the weighting of
-- the MDG fold.
data BunchSettings = BunchSettings
  { bsConfig        :: BunchConfig -- ^ seed, population, η, annealing, iteration cap
  , bsMaxFiles      :: Int         -- ^ hard ceiling: file count above which Leiden is run instead
  , bsMaxFilesPerRun :: Int        -- ^ files per search run; above it the MDG is split by sub-tree
  , bsRelations     :: [Relation]  -- ^ relations folded into the MDG
  , bsWeighted      :: Bool        -- ^ fold the MDG with 'EdgeWeights' instead of unit weights
  , bsHierarchy     :: HierarchyConfig -- ^ levels of the Bunch hierarchy (bunch-hierarchy); one level by default
  , bsClusterLevel  :: Int         -- ^ the level whose clusters become the communities (default 1)
  } deriving (Eq, Show)

-- | Default hard ceiling (bunch-real-projects D3): 50,000 files.
defaultBunchFileCap :: Int
defaultBunchFileCap = 50000

-- | Default files per search run (bunch-real-projects D3): one search stops
-- being tractable well below 1,000 files (≈ 1 s at 164, ≈ 25 s at 440,
-- > 28 min at 1,778).
defaultBunchFilesPerRun :: Int
defaultBunchFilesPerRun = 500

defaultBunchSettings :: BunchSettings
defaultBunchSettings =
  BunchSettings defaultBunchConfig defaultBunchFileCap defaultBunchFilesPerRun defaultMDGRelations False
    defaultHierarchyConfig 1

-- | The two algorithm families the sweep needs when @auto@ runs.
data AutoSettings = AutoSettings
  { auBunch         :: BunchSettings
  , auAgglomerative :: AgglomerativeSettings
  } deriving (Eq, Show)

-- | Default agglomerative settings (design D4): single linkage, cosine
-- distance, divisor 25, cap 10,000, the default MDG relations.
defaultAgglomerativeSettings :: AgglomerativeSettings
defaultAgglomerativeSettings =
  AgglomerativeSettings Single Cosine 25 10000 defaultMDGRelations

-- | Run the stage for the selected algorithm. Pure and deterministic: the
-- Leiden path is exactly 'clusterGraphWithResolution'; the Bunch path folds
-- the file MDG over the configured relations, checks the hard ceiling
-- (falling back to Leiden with a skip entry), runs the population search —
-- per directory sub-tree above the per-run size — and the global refinement
-- ('bunchClusterPartitioned'). The returned partition is the Bunch result
-- pushed back to symbols; 'capPartition' leaves it uncapped and
-- 'mergeSmallCommunities' never applies (MQ already penalises singletons).
runClustering :: ClusterAlgorithm -> Resolution -> Graph
              -> (CommunityMap, CohesionMap, ClusterQuality)
runClustering algo res g = case algo of
  Leiden -> leidenRun Nothing
  AutoAlgorithm _ -> leidenRun Nothing
  BunchAlgorithm bs
    | n > bsMaxFiles bs ->
        let (comm, coh, q) = leidenRun (Just (BunchSkip n (bsMaxFiles bs)))
        in (comm, coh, q { cqHierarchy = hierarchyNotApplied bs })
    | otherwise         -> bunchRun bs mdg
  AgglomerativeAlgorithm as
    | n > asMaxFiles as -> leidenRun (Just (BunchSkip n (asMaxFiles as)))
    | otherwise         -> agglomerativeRun as mdg
  where
    weighting = case algo of
      BunchAlgorithm bs | bsWeighted bs -> EdgeWeights
      AgglomerativeAlgorithm _ -> EdgeWeights
      _ -> UnitWeights
    relations = case algo of
      BunchAlgorithm bs -> bsRelations bs
      AgglomerativeAlgorithm as -> asRelations as
      _ -> defaultMDGRelations
    mdg = foldToFileMDGWith relations weighting g
    n   = mdgFileCount mdg

    leidenRun skip =
      let (comm, coh) = clusterGraphWithResolution g res
      in (comm, coh, partitionQuality "leiden" g comm skip)

    bunchRun bs mdg0 =
      let result = bunchClusterPartitioned (bsMaxFilesPerRun bs) (bsConfig bs) mdg0
          (chosen, hierarchy) = bunchLevels bs mdg0 (prPartition result)
          nodesByFile = Map.fromListWith (flip (++))
            [ (nodeSourceFile nd, [nodeId nd]) | nd <- Map.elems (gNodes g) ]
          searched = Map.fromList
            [ (cid, concatMap (\f -> Map.findWithDefault [] f nodesByFile)
                              (map (mdgFiles mdg0 V.!) members))
            | (cid, members) <- zip [0 :: Int ..] chosen ]
          comm = attachPlaceholderFiles (Documents : mdgRelations (bsRelations bs)) g mdg0 searched
          info = BunchRunInfo { briRuns = prRuns result, briMoves = prMoves result, briPasses = prPasses result }
      in ( comm, scoreAllCohesion (undirectedView g) comm
         , (bunchPartitionQuality (bsRelations bs) g comm) { cqBunchRuns = Just info, cqHierarchy = hierarchy } )
      -- Cohesion is scored on the same undirected projection as for Leiden
      -- (per-community intra-edge density), so the analysis and aggregates
      -- downstream stay uniform across algorithms.

    agglomerativeRun as mdg0 =
      let links = agglomerate (asDistance as) (asLinkage as)
                    (clusterCountFor (mdgFileCount mdg0) (asDivisor as)) mdg0
          nodesByFile = Map.fromListWith (flip (++))
            [ (nodeSourceFile nd, [nodeId nd]) | nd <- Map.elems (gNodes g) ]
          searched = Map.fromList
            [ (cid, concatMap (\f -> Map.findWithDefault [] f nodesByFile)
                              (map (mdgFiles mdg0 V.!) members))
            | (cid, members) <- zip [0 :: Int ..] links ]
          comm = attachPlaceholderFiles (mdgRelations (asRelations as)) g mdg0 searched
      in ( comm, scoreAllCohesion (undirectedView g) comm
         , (partitionQuality "agglomerative" g comm Nothing)
             { cqScoredRelations = Just (map relationToText (mdgRelations (asRelations as))) } )


-- | Whether the build asked for anything beyond today's single level.
hierarchyAsked :: BunchSettings -> Bool
hierarchyAsked bs = hcLevels (bsHierarchy bs) /= BunchLevelsN 1 || bsClusterLevel bs /= 1

-- | Under @--cluster-algorithm auto@ the sweep may select Leiden or an
-- agglomerative configuration; the Bunch level options then do nothing, and
-- this is the line that says so ('Nothing' when Bunch won or no level option
-- was given).
autoHierarchyNote :: ClusterAlgorithm -> ClusterAlgorithm -> Maybe Text
autoHierarchyNote (AutoAlgorithm au) selected
  | BunchAlgorithm _ <- selected = Nothing
  | hierarchyAsked (auBunch au) = Just (T.pack
      ("Bunch hierarchy: level options not applied (--bunch-levels "
       ++ renderBunchLevels (hcLevels (bsHierarchy (auBunch au))) ++ ", --cluster-level "
       ++ show (bsClusterLevel (auBunch au)) ++ "): the configuration sweep did not select Bunch"))
autoHierarchyNote _ _ = Nothing

-- | The level options when Bunch was skipped for Leiden: nothing is built,
-- and the log says so.
hierarchyNotApplied :: BunchSettings -> Maybe HierarchyRun
hierarchyNotApplied bs
  | not (hierarchyAsked bs) = Nothing
  | otherwise = Just HierarchyRun
      { hrSection = Nothing
      , hrLargest = []
      , hrLog = [ T.pack ("Bunch hierarchy: level options not applied (--bunch-levels "
                          ++ renderBunchLevels (hcLevels (bsHierarchy bs)) ++ ", --cluster-level "
                          ++ show (bsClusterLevel bs) ++ "): Bunch was skipped for Leiden") ] }

-- | The Bunch hierarchy above a level-1 partition (bunch-hierarchy), and the
-- partition of the files at the level given to the communities. With the
-- default options nothing is computed and the level-1 partition is returned
-- as is. A level beyond the last kept one falls back to the last, and the
-- log says so.
bunchLevels :: BunchSettings -> FileMDG -> [[Int]] -> ([[Int]], Maybe HierarchyRun)
bunchLevels bs mdg0 part1
  | not (hierarchyAsked bs) = (part1, Nothing)
  | otherwise =
      let hc = (bsHierarchy bs) { hcMaxPerRun = bsMaxFilesPerRun bs }
          h = bunchHierarchy (bsConfig bs) hc mdg0 (assignmentOf (mdgFileCount mdg0) part1)
          levels = bhLevels h
          kept = length levels
          lvl = min (bsClusterLevel bs) kept
          chosenLevel = levels !! (lvl - 1)
          requested = case hcLevels hc of
            BunchLevelsN k  -> " of " ++ show k ++ " levels kept ("
            BunchLevelsAuto -> " levels kept (auto, target " ++ show (hcTarget hc) ++ "; "
          keptLine = T.pack ("Bunch hierarchy: " ++ show kept ++ requested
                     ++ intercalate ", " [ show (blClusters l) | l <- levels ] ++ " clusters); stopped because "
                     ++ stopRuleText (bhStop h))
          fallbackLine = [ T.pack ("Bunch hierarchy: --cluster-level " ++ show (bsClusterLevel bs)
                                   ++ " is beyond the " ++ show kept ++ " kept levels; the communities are level "
                                   ++ show kept)
                         | bsClusterLevel bs > kept ]
          section
            | kept > 1 = Just CommunityHierarchy
                { chCommunityLevel = lvl
                , chLevels =
                    [ HierarchyLevel
                        { hlLevel = blLevel l
                        , hlClusters = blClusters l
                        , hlMQ = blMQ l
                        , hlParents = fmap (Map.fromList . zip [0 ..] . VU.toList) (blParents l)
                        }
                    | l <- levels ]
                }
            | otherwise = Nothing
      in ( canonicalPartition (blAssignment chosenLevel)
         , Just HierarchyRun { hrSection = section
                             , hrLargest = map blLargest levels
                             , hrLog = keptLine : fallbackLine } )
  where
    intercalate sep = foldr1 (\a b -> a ++ sep ++ b)

-- | Give a community to the nodes of files left out of the MDG (import-target
-- placeholders: packages, paths outside the corpus; documentation, image and
-- office files). Each such file joins the
-- community holding most of its neighbours over @rels@, ties to the lowest
-- id; a file with no such neighbour gets a community of its own, in
-- ascending path order after the searched ones.
attachPlaceholderFiles :: [Relation] -> Graph -> FileMDG -> CommunityMap -> CommunityMap
attachPlaceholderFiles rels g mdg searched =
  let inMDG = Set.fromList (V.toList (mdgFiles mdg))
      cidOf = Map.fromList [ (nid, cid) | (cid, nids) <- Map.toList searched, nid <- nids ]
      leftOut = Map.fromListWith (flip (++))
        [ (nodeSourceFile nd, [nodeId nd]) | nd <- Map.elems (gNodes g)
        , not (nodeSourceFile nd `Set.member` inMDG) ]
      fileOfNode = Map.map nodeSourceFile (gNodes g)
      votes = Map.fromListWith (Map.unionWith (+))
        [ (f, Map.singleton cid (1 :: Int))
        | e <- Map.elems (gEdges g), edgeRelation e `elem` rels
        , (other, mine) <- [(edgeSource e, edgeTarget e), (edgeTarget e, edgeSource e)]
        , Just f <- [Map.lookup mine fileOfNode], Map.member f leftOut
        , Just cid <- [Map.lookup other cidOf] ]
      best f = do
        vs <- Map.lookup f votes
        let top = maximum (Map.elems vs)
        listToMaybe [ c | (c, v) <- Map.toAscList vs, v == top ]
      next = if Map.null searched then 0 else fst (Map.findMax searched) + 1
      (_, assigned) = foldl step (next, []) (Map.toAscList leftOut)
      step (k, acc) (f, nids) = case best f of
        Just c  -> (k, (c, nids) : acc)
        Nothing -> (k + 1, (k, nids) : acc)
  in Map.unionWith (++) searched (Map.fromListWith (++) assigned)

-- | Score a partition of the graph: MQ (unit weights), modularity and
-- intra-edge fraction, tagged with the algorithm name and the skip entry.
-- The pipeline re-scores the partition after the size-cap post-pass so the
-- report describes exactly the communities the export writes. Modularity is
-- scored on the simple undirected support graph inside 'modularity' itself
-- (modularity-undirected-view), so a @--directed@ graph, or one storing both
-- orientations of a pair, is passed as is and still yields a value in
-- @[-1/2, 1]@.
partitionQuality :: Text -> Graph -> CommunityMap -> Maybe BunchSkip -> ClusterQuality
partitionQuality name g cm skip =
  let mq = modularizationQuality g cm
  in ClusterQuality
       { cqAlgorithm     = name
       , cqMQ            = mqValue mq
       , cqModularity    = modularity g cm
       , cqIntraFraction = mqIntraFraction mq
       , cqClusters      = Map.size cm
       , cqSkip          = skip
       , cqBunchRuns     = Nothing
       , cqScoredRelations = Nothing
       , cqHierarchy     = Nothing
       }

-- | Quality of a Bunch partition, scored over the relations Bunch clustered
-- on (bunch-real-projects D2): the MDG relations minus the never-folded ones.
-- Scoring the whole exported graph instead would count the @depends_on@ /
-- @inferred@ edges added by edge inference after clustering, so the report
-- would disagree with the MQ the search optimised.
-- | Score a partition that no clustering run returned (a watch tick's
-- bounded-delta update) as the configured algorithm scores its own: over
-- the MDG relations for Bunch, with the scored relations for agglomerative,
-- over the whole graph otherwise (@auto@ included, whose choice a tick does
-- not repeat).
scorePartitionAs :: ClusterAlgorithm -> Graph -> CommunityMap -> ClusterQuality
scorePartitionAs algo g cm = case algo of
  BunchAlgorithm bs -> bunchPartitionQuality (bsRelations bs) g cm
  AgglomerativeAlgorithm as ->
    (partitionQuality "agglomerative" g cm Nothing)
      { cqScoredRelations = Just (map relationToText (mdgRelations (asRelations as))) }
  _ -> partitionQuality "leiden" g cm Nothing

bunchPartitionQuality :: [Relation] -> Graph -> CommunityMap -> ClusterQuality
bunchPartitionQuality rels g cm =
  let scored = mdgRelations rels
      inMDG = mdgFileSet g
      fileOf nid = fmap nodeSourceFile (Map.lookup nid (gNodes g))
      bothInMDG e = all (maybe False (`Set.member` inMDG) . fileOf) [edgeSource e, edgeTarget e]
      scope = buildGraph (gDirected g) $ extractionFromLists
        (Map.elems (gNodes g))
        [ e | e <- Map.elems (gEdges g), edgeRelation e `elem` scored, bothInMDG e ]
  in (partitionQuality "bunch" scope cm Nothing)
       { cqScoredRelations = Just (map relationToText scored) }

-- | The relations a Bunch MDG folds: the configured ones minus
-- 'forbiddenMDGRelations', in their configured order.
mdgRelations :: [Relation] -> [Relation]
mdgRelations rels = [ r | r <- rels, r `notElem` forbiddenMDGRelations ]

-- | The graph with the same nodes and only the edges of the given relations.
restrictToRelations :: [Relation] -> Graph -> Graph
restrictToRelations rels g =
  buildGraph (gDirected g) $ extractionFromLists
    (Map.elems (gNodes g))
    [ e | e <- Map.elems (gEdges g), edgeRelation e `elem` rels ]

-- | The community-size cap post-pass of the pipeline (spec
-- @community-size-cap@, bunch-real-projects D1), keyed on the algorithm that
-- actually produced the partition ('cqAlgorithm'): Leiden partitions —
-- including Leiden run because Bunch was above its hard ceiling — are split
-- above @frac@ of the nodes when the cap is enabled; a Bunch partition is
-- returned unsplit, because MQ already penalises loosely coupled modules and
-- a 5 % cap on a small graph allows one file per module.
capPartition :: ClusterQuality -> Bool -> Double -> Graph -> CommunityMap -> CommunityMap
capPartition q enabled frac g comm
  | isFilePartition q = comm
  | enabled           = capCommunitySizes g comm frac
  | otherwise         = comm

-- | Effective settings of the community-shape post-pass
-- (community-shape-control D7), resolved from @graphos.yaml@ and the CLI.
data ShapeSettings = ShapeSettings
  { ssCapEnabled   :: Bool       -- ^ split above the cap (@clustering.cap_enabled@)
  , ssCapFraction  :: Double     -- ^ cap fraction (@clustering.max_community_fraction@)
  , ssMergeEnabled :: Bool       -- ^ merge to the count target (@clustering.merge_to_target@)
  , ssCountTarget  :: Maybe Int  -- ^ explicit target (@clustering.count_target@); 'Nothing' = auto @K(N)@
  } deriving (Eq, Show)

-- | Cap on at 5 %, merge on, automatic target.
defaultShapeSettings :: ShapeSettings
defaultShapeSettings = ShapeSettings True 0.05 True Nothing

-- | The post-pass settings of an effective clustering configuration.
shapeSettingsFromConfig :: ClusteringConfig -> ShapeSettings
shapeSettingsFromConfig cc = ShapeSettings
  { ssCapEnabled   = ccCommunityCapEnabled cc
  , ssCapFraction  = ccMaxCommunityFraction cc
  , ssMergeEnabled = ccMergeToTarget cc
  , ssCountTarget  = ccCountTarget cc
  }

-- | The post-pass parameters for a graph of @n@ nodes: the cap when enabled,
-- and the configured or automatic target raised by the feasibility clamp
-- ('feasibleCountTarget'); @0@ when merging is disabled.
shapeParamsFor :: ShapeSettings -> Int -> ShapeParams
shapeParamsFor s n =
  let cap      = if ssCapEnabled s then Just (ssCapFraction s) else Nothing
      capCount = maybe n (`capCountFor` n) cap
      k0       = if ssMergeEnabled s then fromMaybe (autoCountTarget n) (ssCountTarget s) else 0
  in ShapeParams { spCapFraction = cap, spCountTarget = feasibleCountTarget capCount n k0 }

-- | The community-shape post-pass on a partition of the stage
-- (community-shape-control D6). A file-level partition (Bunch or
-- agglomerative) is returned unchanged, as by 'capPartition'.
shapePartition :: ClusterQuality -> ShapeSettings -> Graph -> CommunityMap
               -> (CommunityMap, ShapeReport)
shapePartition q s g comm
  | isFilePartition q = (comm, noShapeReport comm)
  | otherwise         = shapeCommunities g (shapeParamsFor s (Map.size (gNodes g))) comm

-- | Whether a graph is in the large band, where the post-pass also runs on the
-- Step 4, incremental and merge partitions and Step 5 is seeded (design D5,
-- D6). Below it the stage keeps its historical behaviour: the cap on the
-- Step 5 partition only.
shapeLargeGraph :: Graph -> Bool
shapeLargeGraph g = Map.size (gNodes g) >= largeGraphThreshold

-- | Whether a partition came from the Bunch search (not from Leiden, even when
-- Bunch was selected and skipped above its hard ceiling).
isBunchPartition :: ClusterQuality -> Bool
isBunchPartition q = cqAlgorithm q == "bunch"

-- | A file-level partition (Bunch or agglomerative) is never size-capped:
-- its cluster count is the search's or the cut's result, and the cap would
-- split it behind the algorithm's back.
isFilePartition :: ClusterQuality -> Bool
isFilePartition q = cqAlgorithm q `elem` ["bunch", "agglomerative"]

-- | Step 5 of the pipeline (spec @pipeline-clustering@, bunch-real-projects
-- D2): Leiden re-clusters the enriched graph — on a large graph
-- ('shapeLargeGraph') starting from the Step-4 partition instead of
-- singletons (community-shape-control D5); Bunch reuses its Step-4
-- partition — its MDG excludes every relation edge inference adds, so a
-- second search would only repeat the first — with cohesion recomputed on the
-- enriched graph and the quality re-scored there over the MDG relations
-- ('bunchPartitionQuality'), which inference does not touch.
stepFiveClustering :: ClusterAlgorithm -> Resolution
                   -> (CommunityMap, CohesionMap, ClusterQuality)  -- ^ Step-4 result
                   -> Graph                                       -- ^ enriched graph
                   -> (CommunityMap, CohesionMap, ClusterQuality)
stepFiveClustering = stepFiveClusteringWith True

-- | 'stepFiveClustering' with the seeding of a large graph's Leiden
-- re-cluster switchable (@clustering.seeded_recluster@,
-- @--no-seeded-recluster@): 'False' always re-clusters from singletons.
stepFiveClusteringWith :: Bool -> ClusterAlgorithm -> Resolution
                       -> (CommunityMap, CohesionMap, ClusterQuality)
                       -> Graph
                       -> (CommunityMap, CohesionMap, ClusterQuality)
stepFiveClusteringWith seeded algo res (comm4, _, q4) enriched
  | seeded && cqAlgorithm q4 == "leiden" && shapeLargeGraph enriched =
      let comm = detectCommunitiesSeeded enriched res comm4
      in ( comm, scoreAllCohesion (undirectedView enriched) comm
         , partitionQuality "leiden" enriched comm (cqSkip q4) )
  | not (isBunchPartition q4) = runClustering algo res enriched
  | otherwise =
    ( comm4
    , scoreAllCohesion (undirectedView enriched) comm4
    , (bunchPartitionQuality rels enriched comm4) { cqBunchRuns = cqBunchRuns q4, cqHierarchy = cqHierarchy q4 } )
  where
    rels = case algo of
      BunchAlgorithm bs -> bsRelations bs
      AgglomerativeAlgorithm as -> asRelations as
      _                 -> defaultMDGRelations

-- | Re-cluster a whole graph with a project's clustering configuration, as
-- the MCP server does after many runtime mutations (mcp-graph-mutation-tools
-- D4): the configured algorithm ('runClustering', auto behaving as Leiden)
-- with the size-tuned Leiden resolution, then the community-shape post-pass;
-- cohesion follows the communities returned. No LLM labelling.
reclusterGraph :: ClusteringConfig -> Graph -> (CommunityMap, CohesionMap)
reclusterGraph cc g =
  let res = resolveResolution (Map.size (gNodes g)) Nothing Nothing Nothing
      (comm, coh, quality) = runClustering (clusterAlgorithmFromConfig cc) res g
      (shaped, _) = shapePartition quality (shapeSettingsFromConfig cc) g comm
  in if shaped == comm then (comm, coh) else (shaped, scoreAllCohesion (undirectedView g) shaped)

-- | The stage algorithm selected by the effective clustering configuration
-- (@graphos.yaml@ with CLI overrides applied).
clusterAlgorithmFromConfig :: ClusteringConfig -> ClusterAlgorithm
clusterAlgorithmFromConfig cc = case ccAlgorithm cc of
  AlgoLeiden -> Leiden
  AlgoAuto   -> AutoAlgorithm AutoSettings
    { auBunch = bunchSettings
    , auAgglomerative = aggSettings
    }
  AlgoAgglomerative -> AgglomerativeAlgorithm aggSettings
  AlgoBunch  -> BunchAlgorithm bunchSettings
  where b = ccBunch cc
        a = ccAgglomerative cc
        bunchSettings = BunchSettings
          { bsConfig   = defaultBunchConfig
              { bcSeed          = fromIntegral (ccSeed cc)
              , bcPopulation    = bfPopulation b
              , bcThreshold     = bfThreshold b
              , bcAnnealing     = bfAnnealing b
              , bcMaxIterations = bfMaxIterations b
              }
          , bsMaxFiles = bfMaxFiles b
          , bsMaxFilesPerRun = bfMaxFilesPerRun b
          , bsRelations = bfRelations b
          , bsWeighted = bfWeighted b
          , bsHierarchy = HierarchyConfig
              { hcLevels = bfLevels b
              , hcTarget = bfTargetClusters b
              , hcMaxPerRun = bfMaxFilesPerRun b
              }
          , bsClusterLevel = bfLevel b
          }
        aggSettings = AgglomerativeSettings
          { asLinkage = toLinkage (afLinkage a)
          , asDistance = toDistance (afDistance a)
          , asDivisor = afDivisor a
          , asMaxFiles = afMaxFiles a
          , asRelations = bfRelations b
          }
        toLinkage LinkageSingle   = Single
        toLinkage LinkageAverage  = Average
        toLinkage LinkageComplete = Complete
        toDistance DistanceEuclidean = Euclidean
        toDistance DistanceManhattan = Manhattan
        toDistance DistanceCosine    = Cosine
