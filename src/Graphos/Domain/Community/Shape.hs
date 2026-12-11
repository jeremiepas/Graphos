{-# LANGUAGE BangPatterns #-}
-- | Community-shape post-pass (openspec change @community-shape-control@).
--
-- A pure transformation of a Leiden partition in two halves:
--
--   1. __Split__ every community above the cap (@⌊cap·N⌋@ members) with the
--      existing 'capCommunitySizes' (spec @community-size-cap@).
--   2. __Merge__ smallest-first into the best feasible neighbour until the
--      community count reaches the target @K@ ('mergeToTarget'), never letting
--      a merged community exceed the cap.
--
-- It also holds the size-banded Leiden parameters ('autoResolution') and the
-- count target with its feasibility clamp ('autoCountTarget',
-- 'feasibleCountTarget'). The Lean model of the merge loop and of the clamp is
-- @openspec/changes/community-shape-control/lean/ShapeControl.lean@.
module Graphos.Domain.Community.Shape
  ( -- * Post-pass
    ShapeParams(..)
  , ShapeReport(..)
  , shapeCommunities
  , mergeToTarget
  , noShapeReport
  , capCountFor
    -- * Auto-tuning
  , largeGraphThreshold
  , autoResolution
  , resolveResolution
  , autoCountTarget
  , feasibleCountTarget
  ) where

import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as Set

import Graphos.Domain.Community
  ( Resolution(..), defaultResolution, capCommunitySizes, oversizedCommunities, buildReverseIndex )
import Graphos.Domain.Graph (Graph, gNodes, gEdges)
import Graphos.Domain.Types (CommunityId, CommunityMap, NodeId)

-- | Parameters of the post-pass.
data ShapeParams = ShapeParams
  { spCapFraction :: Maybe Double
    -- ^ cap as a fraction of the node count; 'Nothing' = no split and no size
    -- bound on merges
  , spCountTarget :: Int
    -- ^ community-count target @K@; @0@ = no merge
  } deriving (Eq, Show)

-- | What the post-pass did, for logs and metrics.
data ShapeReport = ShapeReport
  { srPreCount      :: Int                  -- ^ communities before the pass
  , srOversized     :: [(CommunityId, Int)] -- ^ communities above the cap before the split (id, size), ascending id
  , srMerges        :: Int                  -- ^ merges performed
  , srFinalCount    :: Int                  -- ^ communities after the pass
  , srTargetReached :: Bool                 -- ^ no target, or final count at most the target
  } deriving (Eq, Show)

-- | The report of a pass that did nothing.
noShapeReport :: CommunityMap -> ShapeReport
noShapeReport cm = ShapeReport (Map.size cm) [] 0 (Map.size cm) True

-- | Largest community size the cap permits on @n@ nodes: @max 1 ⌊frac·n⌋@,
-- the same bound 'capCommunitySizes' enforces.
capCountFor :: Double -> Int -> Int
capCountFor frac n = max 1 (floor (frac * fromIntegral n))

-- | Split above the cap, then merge to the target. Pure and deterministic; a
-- partition with no community above the cap and at most @K@ communities is
-- returned unchanged, and the pass is idempotent.
shapeCommunities :: Graph -> ShapeParams -> CommunityMap -> (CommunityMap, ShapeReport)
shapeCommunities g params cm =
  let n        = Map.size (gNodes g)
      cap      = spCapFraction params
      over     = maybe [] (oversizedCommunities g cm) cap
      split    = case cap of
                   Just frac | not (null over) -> capCommunitySizes g cm frac
                   _                           -> cm
      capCount = maybe n (`capCountFor` n) cap
      k        = spCountTarget params
      (merged, merges) = mergeToTarget g capCount k split
      final    = Map.size merged
  in ( merged
     , ShapeReport
         { srPreCount      = Map.size cm
         , srOversized     = over
         , srMerges        = merges
         , srFinalCount    = final
         , srTargetReached = k <= 0 || final <= k
         } )

-- | Merge state: members, sizes and inter-community edge counts by community
-- id, the queue of communities still worth trying ordered by (size, id), and
-- the counters.
data MergeState = MergeState
  { msMembers :: !(IntMap [NodeId])
  , msSize    :: !(IntMap Int)
  , msAdj     :: !(IntMap (IntMap Int))
  , msQueue   :: !(Set (Int, CommunityId))
  , msCount   :: !Int
  , msMerges  :: !Int
  }

-- | Merge smallest-first to the count target @k@ under the size bound
-- @capCount@ (design D3). Returns the partition and the number of merges.
--
-- The smallest queued community (ties: lowest id) merges into the neighbour
-- with the most edges to it (ties: lowest id) among those whose merged size
-- stays at most @capCount@; the neighbour keeps its id and is queued again with
-- its new size. A community with no feasible neighbour leaves the queue: its
-- neighbours only grow, so it stays infeasible. The loop stops when the count
-- is at most @k@ or the queue is empty, so it terminates after at most one step
-- per community plus one per merge. @k <= 0@ performs no merge.
--
-- Edges are counted over the stored records of 'gEdges', in both directions;
-- the inter-community counts are built in one pass (no fgl algorithm).
mergeToTarget :: Graph -> Int -> Int -> CommunityMap -> (CommunityMap, Int)
mergeToTarget g capCount k cm
  | k <= 0 || Map.size cm <= k = (cm, 0)
  | otherwise = finish (go st0)
  where
    owner = buildReverseIndex cm
    adj0  = Map.foldlWithKey' addEdge IntMap.empty (gEdges g)
    addEdge acc (u, v) _ =
      case (Map.lookup u owner, Map.lookup v owner) of
        (Just cu, Just cv) | cu /= cv -> bump cu cv (bump cv cu acc)
        _                             -> acc
    bump a b = IntMap.insertWith (IntMap.unionWith (+)) a (IntMap.singleton b 1)
    sizes0 = IntMap.fromList [ (cid, length ms) | (cid, ms) <- Map.toList cm ]
    st0 = MergeState
      { msMembers = IntMap.fromList (Map.toList cm)
      , msSize    = sizes0
      , msAdj     = adj0
      , msQueue   = Set.fromList [ (s, cid) | (cid, s) <- IntMap.toList sizes0 ]
      , msCount   = Map.size cm
      , msMerges  = 0
      }

    finish st = (Map.fromDistinctAscList (IntMap.toAscList (msMembers st)), msMerges st)

    sizeOf st c = IntMap.findWithDefault 0 c (msSize st)

    go !st
      | msCount st <= k = st
      | otherwise = case Set.minView (msQueue st) of
          Nothing -> st
          Just ((sa, a), q') ->
            let nbrs     = IntMap.findWithDefault IntMap.empty a (msAdj st)
                feasible = [ (b, w) | (b, w) <- IntMap.toAscList nbrs
                                    , sa + sizeOf st b <= capCount ]
            in case bestNeighbour feasible of
                 Nothing -> go st { msQueue = q' }
                 Just b  -> go (mergeInto a sa b st { msQueue = q' })

    mergeInto a sa b st =
      let sb     = sizeOf st b
          adjA   = IntMap.delete b (IntMap.findWithDefault IntMap.empty a (msAdj st))
          adj1   = IntMap.delete a (msAdj st)
          repoint acc c w = IntMap.adjust (IntMap.insertWith (+) b w . IntMap.delete a) c acc
          adj2   = IntMap.foldlWithKey' repoint adj1 adjA
          adj3   = IntMap.adjust (\m -> IntMap.unionWith (+) (IntMap.delete a m) adjA) b adj2
          ma     = IntMap.findWithDefault [] a (msMembers st)
          mb     = IntMap.findWithDefault [] b (msMembers st)
      in st { msMembers = IntMap.insert b (ma ++ mb) (IntMap.delete a (msMembers st))
            , msSize    = IntMap.insert b (sa + sb) (IntMap.delete a (msSize st))
            , msAdj     = adj3
            , msQueue   = Set.insert (sa + sb, b) (Set.delete (sb, b) (msQueue st))
            , msCount   = msCount st - 1
            , msMerges  = msMerges st + 1
            }

-- | The candidate with the greatest edge count; ties go to the lowest id. The
-- input is in ascending id order, and a later candidate replaces the current
-- best only on a strictly greater count.
bestNeighbour :: [(CommunityId, Int)] -> Maybe CommunityId
bestNeighbour = fmap fst . foldl pick Nothing
  where
    pick Nothing c = Just c
    pick (Just best@(_, wb)) c@(_, w)
      | w > wb    = Just c
      | otherwise = Just best

-- | Graphs with at least this many nodes are in the large band: pinned Leiden
-- parameters, a count target, the Step 4 / incremental / merge post-pass and
-- the seeded Step 5 re-cluster.
largeGraphThreshold :: Int
largeGraphThreshold = 100000

-- | Leiden parameters by graph size (PRD §5.2, §5.3; spec
-- @community-detection@). The first band is 'defaultResolution'.
autoResolution :: Int -> Resolution
autoResolution n
  | n < 1000                = defaultResolution
  | n < 10000               = band 0.8 5 30
  | n < largeGraphThreshold = band 0.5 10 20
  | otherwise               = band 0.4 15 12
  where
    band gamma minSize iters =
      defaultResolution { resGamma = gamma, resMinSize = minSize, resMaxIterations = iters }

-- | The auto-tuned resolution for @n@ nodes with each explicitly given
-- parameter (gamma, minimum size, maximum iterations) taking precedence.
resolveResolution :: Int -> Maybe Double -> Maybe Int -> Maybe Int -> Resolution
resolveResolution n mGamma mMinSize mIters =
  let auto = autoResolution n
  in auto { resGamma         = fromMaybe (resGamma auto) mGamma
          , resMinSize       = fromMaybe (resMinSize auto) mMinSize
          , resMaxIterations = fromMaybe (resMaxIterations auto) mIters
          }

-- | The default count target @K(N)@: @N div 1000@ in the large band, @0@ (no
-- merge) below it.
autoCountTarget :: Int -> Int
autoCountTarget n
  | n >= largeGraphThreshold = n `div` 1000
  | otherwise                = 0

-- | Raise a positive target @k@ to @⌈n / capCount⌉@ when it is smaller, so that
-- @k@ communities of at most @capCount@ nodes can hold all @n@ nodes. @k <= 0@
-- stays @0@ (no merge).
feasibleCountTarget :: Int -> Int -> Int -> Int
feasibleCountTarget capCount n k
  | k <= 0    = 0
  | otherwise = max k ((n + c - 1) `div` c)
  where c = max 1 capCount
