{-# LANGUAGE StrictData #-}
-- | The Bunch hierarchy (openspec change @bunch-hierarchy@, capability
-- @bunch-clustering@): clusters of clusters, as the original Bunch tool
-- builds them. Pure; no IO.
--
-- == Levels (design D1, D4)
--
-- Level 1 is the partition the build already has. Level @k+1@ is the Bunch
-- search, with the same configuration, on the /cluster graph/ of level @k@
-- ('clusterGraph'): one node per cluster, the weight of a pair the summed
-- weight of the file pairs that cross the two clusters. The cluster graph is
-- always rebuilt from the file MDG and the level-@k@ assignment, never from
-- the cluster graph of the level below, so a weight always means "file
-- pairs that cross" (D2: cluster graphs are always weighted).
--
-- A level groups clusters of the level below, so the levels nest by
-- construction: the file assignment of level @k+1@ is the parent map
-- composed with the assignment of level @k@. A level is kept only when it has
-- strictly fewer clusters than the one below; that rule also bounds the loop.
--
-- == Isolated clusters (design D3)
--
-- A node with no edge never changes MQ, so the search may leave it anywhere.
-- The loop removes the isolated nodes of a cluster graph before the search and
-- gives each one a cluster of its own afterwards.
--
-- Level 1 is not touched by this module. What it does today with a file that
-- has no edge (task 2.4): the search starts from the paper's random partition
-- and no move of an edgeless file changes MQ, so neither hill climbing nor
-- 'refinePartition' (which only tries the clusters of a file's neighbours)
-- moves it; the file stays in the cluster its seed drew, which may hold other
-- files. When the MDG has no edge at all, 'bunchClusterPartitioned' gives
-- every file a cluster of its own. That is the existing behaviour, pinned by a
-- test, and this change keeps it.
--
-- == Numbering (determinism)
--
-- At every level clusters are numbered @0..k-1@ by ascending smallest member
-- file. Because the clusters of level @k@ are numbered that way, the smallest
-- file of a cluster of level @k+1@ is the smallest file of its smallest child,
-- so ordering the new clusters by their smallest child is the same order.
module Graphos.Domain.Community.BunchHierarchy
  ( HierarchyConfig(..)
  , defaultHierarchyConfig
  , BunchLevel(..)
  , StopRule(..)
  , stopRuleText
  , BunchHierarchy(..)
  , clusterGraph
  , bunchHierarchy
  , bunchHierarchyWith
  , canonicalAssignment
  , largestCluster
  ) where

import Data.List (sort, sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU

import Graphos.Domain.Config.Clustering (BunchLevels(..))
import Graphos.Domain.Community.Bunch
  ( BunchConfig
  , FileMDG(..)
  , PartitionedResult(..)
  , assignmentOf
  , bunchClusterPartitioned
  , canonicalPartition
  , mdgEdgeCount
  , mdgFileCount
  , mdgFromPairs
  , mqOfAssignment
  )

-- | What the level loop is asked for.
data HierarchyConfig = HierarchyConfig
  { hcLevels    :: BunchLevels  -- ^ at most @N@ levels, or @auto@
  , hcTarget    :: Int          -- ^ @auto@ stops once a level has at most this many clusters
  , hcMaxPerRun :: Int          -- ^ nodes per search run on a cluster graph (as @--bunch-max-files-per-run@)
  } deriving (Eq, Show)

-- | One level, the default target of 8 clusters, 500 nodes per run.
defaultHierarchyConfig :: HierarchyConfig
defaultHierarchyConfig = HierarchyConfig (BunchLevelsN 1) 8 500

-- | One kept level.
data BunchLevel = BunchLevel
  { blLevel      :: Int                     -- ^ 1 = the partition of the files
  , blAssignment :: VU.Vector Int           -- ^ cluster of every file, canonical numbering
  , blClusters   :: Int                     -- ^ number of clusters
  , blLargest    :: Int                     -- ^ size of the largest cluster, in files
  , blMQ         :: Double                  -- ^ MQ of the level on the graph it was searched on
  , blParents    :: Maybe (VU.Vector Int)   -- ^ cluster -> cluster of the next level; 'Nothing' on the last
  } deriving (Eq, Show)

-- | The rule that ended the level loop.
data StopRule
  = StopRequested     -- ^ the requested number of levels is reached
  | StopTarget        -- ^ @auto@: the last level has at most the target count
  | StopOneCluster    -- ^ the last level has one cluster (or none)
  | StopNoEdge        -- ^ the cluster graph of the last level has no edge
  | StopNoCoarsening  -- ^ the next level did not have fewer clusters; it was discarded
  deriving (Eq, Show)

stopRuleText :: StopRule -> String
stopRuleText r = case r of
  StopRequested    -> "the requested number of levels was reached"
  StopTarget       -> "the last level has at most the target number of clusters"
  StopOneCluster   -> "the last level has a single cluster"
  StopNoEdge       -> "the cluster graph of the last level has no edge"
  StopNoCoarsening -> "the next level did not have fewer clusters"

-- | The kept levels, lowest first, and the rule that ended the loop.
data BunchHierarchy = BunchHierarchy
  { bhLevels :: [BunchLevel]
  , bhStop   :: StopRule
  } deriving (Eq, Show)

-- | Canonical form of an assignment: clusters numbered @0..k-1@ by ascending
-- smallest member.
canonicalAssignment :: VU.Vector Int -> VU.Vector Int
canonicalAssignment a = assignmentOf (VU.length a) (canonicalPartition a)

-- | Size of the largest cluster of an assignment (0 when empty).
largestCluster :: VU.Vector Int -> Int
largestCluster a
  | VU.null a = 0
  | otherwise = maximum (Map.elems (Map.fromListWith (+) [ (c, 1 :: Int) | c <- VU.toList a ]))

-- | The cluster graph of an assignment of the files of an MDG: one node per
-- cluster, indexed by ascending smallest member file and named after that
-- file (so node names ascend like file names and the sub-tree split of the
-- partitioned search still applies); two clusters are joined when an edge of
-- the MDG crosses them, with the summed weight of the crossing edges. Edges
-- inside a cluster add nothing.
clusterGraph :: FileMDG -> VU.Vector Int -> FileMDG
clusterGraph m assign =
  let part = canonicalPartition assign
      canon = assignmentOf (mdgFileCount m) part
      names = [ mdgFiles m V.! i | (i : _) <- part ]
      crossing =
        [ ((cu, cv), mdgEdgeW m VU.! e)
        | e <- [0 .. mdgEdgeCount m - 1]
        , let cu = canon VU.! (mdgEdgeU m VU.! e)
              cv = canon VU.! (mdgEdgeV m VU.! e)
        , cu /= cv ]
  in mdgFromPairs names crossing

-- | Build the hierarchy from the level-1 assignment of the files of @m@.
-- Level 1 is that assignment, renumbered canonically, with its MQ on @m@.
-- Every further level is 'bunchClusterPartitioned' with the given search
-- configuration on the connected part of the cluster graph, the isolated
-- clusters each kept alone. The loop stops at the first rule that holds, in
-- the order: requested count reached, @auto@ target reached, one cluster,
-- no edge in the cluster graph, next level not coarser (then discarded).
bunchHierarchy :: BunchConfig -> HierarchyConfig -> FileMDG -> VU.Vector Int -> BunchHierarchy
bunchHierarchy cfg hc =
  bunchHierarchyWith (prPartition . bunchClusterPartitioned (hcMaxPerRun hc) cfg) hc

-- | 'bunchHierarchy' with the search given as a function from a connected
-- cluster graph to a partition of its nodes (any lists covering every node
-- once). The level loop, the isolated nodes, the numbering and the stop rules
-- are the same; tests use it to drive the rules a real search cannot reach,
-- such as a level that does not coarsen.
bunchHierarchyWith :: (FileMDG -> [[Int]]) -> HierarchyConfig -> FileMDG -> VU.Vector Int -> BunchHierarchy
bunchHierarchyWith search hc m assign1 = go level1 []
  where
    a1 = canonicalAssignment assign1
    level1 = mkLevel 1 a1 (mqOfAssignment m a1)

    mkLevel lvl a mq = BunchLevel
      { blLevel = lvl
      , blAssignment = a
      , blClusters = if VU.null a then 0 else VU.maximum a + 1
      , blLargest = largestCluster a
      , blMQ = mq
      , blParents = Nothing
      }

    done cur acc rule = BunchHierarchy (reverse (cur : acc)) rule

    go cur acc
      | BunchLevelsN cap <- hcLevels hc, blLevel cur >= cap = done cur acc StopRequested
      | BunchLevelsAuto <- hcLevels hc, blClusters cur <= hcTarget hc = done cur acc StopTarget
      | blClusters cur <= 1 = done cur acc StopOneCluster
      | mdgEdgeCount cg == 0 = done cur acc StopNoEdge
      | k' >= blClusters cur = done cur acc StopNoCoarsening
      | otherwise =
          let next = mkLevel (blLevel cur + 1) (VU.map (parents VU.!) (blAssignment cur))
                             (mqOfAssignment cg parents)
          in go next (cur { blParents = Just parents } : acc)
      where
        cg = clusterGraph m (blAssignment cur)
        (parents, k') = nextLevel search cg

-- | The partition of a cluster graph's nodes for the next level, canonical,
-- and its cluster count. Isolated nodes are set aside and kept alone.
nextLevel :: (FileMDG -> [[Int]]) -> FileMDG -> (VU.Vector Int, Int)
nextLevel search cg =
  let k = mdgFileCount cg
      connected = [ c | c <- [0 .. k - 1], not (VU.null (mdgAdj cg V.! c)) ]
      isolated = [ c | c <- [0 .. k - 1], VU.null (mdgAdj cg V.! c) ]
      global = V.fromList connected
      local = VU.replicate k (-1) VU.// zip connected [0 ..]
      sub = mdgFromPairs (map (mdgFiles cg V.!) connected)
              [ ((local VU.! (mdgEdgeU cg VU.! e), local VU.! (mdgEdgeV cg VU.! e)), mdgEdgeW cg VU.! e)
              | e <- [0 .. mdgEdgeCount cg - 1] ]
      found = [ map (global V.!) cl | cl <- search sub, not (null cl) ]
      groups = sortOn head' (map sort (found ++ [ [c] | c <- isolated ]))
  in (assignmentOf k groups, length groups)
  where
    head' []      = maxBound
    head' (x : _) = x
