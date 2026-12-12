{-# LANGUAGE StrictData #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Graphos.Domain.Community
  ( detectCommunities
  , detectCommunitiesWithResolution
  , detectCommunitiesSeeded
  , cohesionScore
  , scoreAllCohesion
  , undirectedView

  , Resolution(..)
  , MergeStrategy(..)
  , defaultResolution
  , resolutionEcho
  , mergeSmallCommunities

  , countMoves

  , buildReverseIndex
  , communityOf

   , selectRepresentatives
   , filterEdgesByNodeSet

   , bestCommunityFor

   , capCommunitySizes
   , oversizedCommunities

   , CommunityStats(..)
   , computeCommunityStats
   , supportPairs
   , modularity
    , localMovesFrom

    , cohesionWeighted
   , CommunityStatsWeighted(..)
   , computeCommunityStatsWeighted
   , weightedModularity
   , bestCommunityWeighted

  , CommunityComposition(..)
  , CompositionMap
  , computeCompositions
  ) where

import Control.DeepSeq (deepseq, NFData(..))
import Control.Monad.ST (ST, runST)
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.List (sort, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text.Short (toText)
import qualified Data.Vector.Unboxed as VU
import qualified Data.Vector.Unboxed.Mutable as VUM
import qualified Data.Vector as V

import Graphos.Domain.Types
import Graphos.Domain.Community.Composition
  ( CommunityComposition(..), CompositionMap, mixedRatioOf, isDocLikeFileType, isOtherFileType )
import Graphos.Domain.Graph (Graph(..), neighbors, gNodes, gEdges, subgraph)

data Resolution = Resolution
  { resGamma         :: Double
  , resMinSize       :: Int
  , resMergeInto     :: MergeStrategy
  , resMaxIterations :: Int
  } deriving (Eq, Show)

data MergeStrategy
  = MergeToNeighbor
  | MergeToLargest
  deriving (Eq, Show)

defaultResolution :: Resolution
defaultResolution = Resolution
  { resGamma     = 1.0
  , resMinSize   = 3
  , resMergeInto = MergeToNeighbor
  , resMaxIterations = 50
  }

-- | One-line description of an effective resolution, logged at INFO before
-- clustering so a run documents the value in use (resolution-guidance).
--
-- The direction matches the gain in 'bestCommunityFor'
-- (@sigma_in/m - gamma*sigma_tot*k_i/(2m^2)@): a larger gamma weighs the null
-- model more, so higher gamma gives more, smaller communities and lower gamma
-- fewer, larger ones. No gamma splits a densely-connected subgraph; the
-- post-Leiden community-size cap does.
resolutionEcho :: Double -> String
resolutionEcho gamma =
  "  Leiden resolution (gamma): " ++ show gamma ++ " (" ++ direction ++ ")"
  where
    base = resGamma defaultResolution
    direction
      | gamma > base = "above default " ++ show base ++ ": expect more, smaller communities"
      | gamma < base = "below default " ++ show base ++ ": expect fewer, larger communities"
      | otherwise    = "default; higher = more, smaller communities, lower = fewer, larger"

detectCommunities :: Graph -> CommunityMap
detectCommunities g = detectCommunitiesWithResolution g defaultResolution

-- | Detect communities with a fixed resolution.
--
-- Deterministic function of its arguments: for a fixed graph and resolution it
-- always returns the same @CommunityMap@, and — because every internal step
-- orders nodes, neighbours, and community ids canonically ('Data.Map'\/'Data.Set'
-- keys and 'IntMap' keys) — the same graph produced by any order of a consistent
-- merge yields identical community labels per node. This is the graph\/community
-- half of view-permutation invariance (theorem T3) and INV-DETERMINISTIC-CLUSTER
-- in the @merge-cluster-determinism-graph-half@ change design.
--
-- Community detection always runs on the undirected projection of the graph
-- ('undirectedView'): modularity is defined over undirected adjacency, and on
-- a directed graph the forward-only 'neighbors' left every sink node (a
-- function, an import, a type with no outgoing edge) without neighbours, so
-- Leiden could not place it and 'mergeSmallCommunities' fell back to the
-- largest community — snowballing most of a @--directed@ code graph into one
-- community.
detectCommunitiesWithResolution :: Graph -> Resolution -> CommunityMap
detectCommunitiesWithResolution g0 res =
  let g = undirectedView g0
      raw = leidenPhase g res
  in mergeSmallCommunities g res raw

-- | Leiden started from a seed partition instead of singletons, then the same
-- small-community merge as 'detectCommunitiesWithResolution'
-- (community-shape-control D5). Used to warm-start the Step 5 re-cluster of a
-- large graph from its shaped Step 4 partition. Nodes absent from the seed
-- start in a community of their own. Deterministic: the seed's community ids
-- are compressed in ascending order and the output is labelled by internal
-- index, as in 'leidenStateToCommunityMap'.
detectCommunitiesSeeded :: Graph -> Resolution -> CommunityMap -> CommunityMap
detectCommunitiesSeeded g0 res seed
  | Map.null (gNodes g) = Map.empty
  | otherwise =
      let st0     = buildLeidenStateSeeded g res seed
          maxIter = if resMaxIterations res > 0 then resMaxIterations res else 50
      in mergeSmallCommunities g res (leidenStateToCommunityMap (leidenLoop st0 maxIter))
  where
    g = undirectedView g0

-- ───────────────────────────────────────────────
-- Post-Leiden community size cap
--
-- Leiden (default resolution) can place a densely self-referential subgraph
-- into a single community regardless of the resolution setting. 'capCommunitySizes'
-- is a deterministic post-pass that splits any community larger than
-- @maxCommunityFraction@ of the total node count into sub-communities each at
-- or below that cap. It never changes a community that already fits.
--
-- Split children receive fresh 'CommunityId's strictly above every existing id
-- (assigned by a monotonically increasing counter), so they can never collide
-- with a kept community. Coverage is preserved: every input node appears in
-- exactly one output community.

-- | Largest community the cap permits, derived from the fraction. Bounded to a
-- minimum of one so a degenerate fraction still yields a sane chunk size.
capCountFromFraction :: Double -> Int -> Int
capCountFromFraction frac totalNodes = max 1 (floor (frac * fromIntegral totalNodes))

-- | Split any community exceeding the cap into sub-communities each at or below
-- the cap. Pure and deterministic: a no-op when no community is oversized.
capCommunitySizes :: Graph -> CommunityMap -> Double -> CommunityMap
capCommunitySizes g commMap frac =
  let totalNodes = Map.size (gNodes g)
      capCount   = capCountFromFraction frac totalNodes
      startId    = 1 + if Map.null commMap then 0 else maximum (Map.keys commMap)
  in if Map.null commMap || capCount >= totalNodes
       then commMap
       else worker startId capCount maxSplitDepth g commMap

-- | Report every community that currently exceeds the cap, as
-- @(community id, member count)@ pairs in ascending id order. The caller logs
-- these as WARNINGs before splitting; this function performs no IO.
oversizedCommunities :: Graph -> CommunityMap -> Double -> [(CommunityId, Int)]
oversizedCommunities g commMap frac =
  let capCount = capCountFromFraction frac (Map.size (gNodes g))
  in [ (cid, length members)
     | (cid, members) <- Map.toList commMap
     , length members > capCount ]

-- Max Leiden re-clustering attempts before the last-resort chunk fallback kicks
-- in. Combined with the strictly-decreasing member count on every productive
-- recursion, this bounds the recursion and guarantees termination.
maxSplitDepth :: Int
maxSplitDepth = 64

-- | Recursive driver: partition into kept (≤ cap) and oversized (> cap), then
-- split each oversized one. Fresh ids flow through the @nextId@ accumulator so
-- every batch lands above all previously assigned ids.
worker :: Int -> Int -> Int -> Graph -> CommunityMap -> CommunityMap
worker nextId capCount depth g0 commMap =
  let big   = Map.filter (\m -> length m > capCount) commMap
      small = Map.filter (\m -> length m <= capCount) commMap
  in if Map.null big
       then small
       else
         let (splitMap, _) =
               foldl' (\(!acc, !n) (_, members) ->
                         let (childMap, n') = splitCommunity capCount n depth g0 members
                         in (Map.union acc childMap, n'))
                     (Map.empty, nextId)
                     (Map.toList big)
         in Map.union small splitMap

-- | Split a single oversized community into pieces each at or below the cap,
-- re-running Leiden on the induced subgraph at an escalated resolution. Falls
-- back to contiguous chunking when recursion is exhausted. Returns the pieces
-- (with fresh ids) and the next free id.
splitCommunity :: Int -> Int -> Int -> Graph -> [NodeId] -> (CommunityMap, Int)
splitCommunity capCount nextId depth g0 members =
  let gSub = subgraph g0 (Set.fromList members)
  in if depth <= 0
       then lastResort capCount nextId members
       else
         let cand     = detectCommunitiesWithResolution gSub (escalatedResolution depth)
             remapped = renameIds nextId cand
             stillBig = [ (cid, ms) | (cid, ms) <- Map.toList remapped
                                     , length ms > capCount ]
         in if null stillBig
              then (remapped, nextFreeId remapped)
              else
                let keepPart = Map.filter (\m -> length m <= capCount) remapped
                    (recMap, nextId') =
                      foldl' (\(!acc, !n) (_, ms) ->
                                let (childMap, n') = splitCommunity capCount n (depth - 1) g0 ms
                                in (Map.union acc childMap, n'))
                             (Map.empty, nextFreeId remapped)
                             stillBig
                in (Map.union keepPart recMap, nextId')

-- | Last-resort fallback: cut the members into contiguous pieces of @capCount@
-- nodes each. Never recurses, so it always terminates.
lastResort :: Int -> Int -> [NodeId] -> (CommunityMap, Int)
lastResort capCount start members =
  let chunks = chunksOf capCount (sort members)
  in (Map.fromList [ (start + i, chunk)
                    | (i, chunk) <- zip [0 ..] chunks ]
     , start + length chunks)

-- | Escalate resolution on the induced subgraph: higher gamma drives finer
-- partitioning, resMinSize = 1 lets tiny blobs break apart. Depth-graded but
-- capped so the value stays reasonable.
escalatedResolution :: Int -> Resolution
escalatedResolution depth =
  defaultResolution { resGamma = escal, resMinSize = 1 }
  where
    base  = resGamma defaultResolution
    escal = min (8.0 * base) (base * (2 ^ min depth 3))

-- | Renumber a 'CommunityMap' onto dense fresh ids starting at @start@, in
-- canonical (ascending original id) order. A deterministic bijection.
renameIds :: Int -> CommunityMap -> CommunityMap
renameIds start cm =
  Map.fromList [ (start + i, members)
               | (i, (_, members)) <- zip [0 ..] (Map.toList cm) ]

-- | First id strictly above every key in the map. Assumes a non-empty map.
nextFreeId :: CommunityMap -> Int
nextFreeId cm = 1 + maximum (Map.keys cm)

-- | Split a list into contiguous chunks of @n@ elements. Requires @n >= 1@.
chunksOf :: Int -> [a] -> [[a]]
chunksOf _   [] = []
chunksOf n xs | n <= 0 = [xs]
chunksOf n xs = take n xs : chunksOf n (drop n xs)

-- | The undirected projection of a graph for community detection: the same
-- nodes and edges, with 'neighbors' answering both directions. 'gAdjBack' is
-- maintained for directed graphs too, so this is a flag flip, not a rebuild.
undirectedView :: Graph -> Graph
undirectedView g = g { gDirected = False }

buildReverseIndex :: CommunityMap -> Map NodeId CommunityId
buildReverseIndex commMap = Map.fromList
  [(nid, cid) | (cid, members) <- Map.toList commMap, nid <- members]

communityOf :: NodeId -> Map NodeId CommunityId -> Maybe CommunityId
communityOf nid reverseIdx = Map.lookup nid reverseIdx

data CommunityStats = CommunityStats
  { csSigmaIn  :: !(Map CommunityId Double)
  , csSigmaTot :: !(Map CommunityId Double)
  , csDegrees  :: !(Map NodeId Double)
  , csM        :: !Double
  }

computeCommunityStats :: Graph -> Map NodeId CommunityId -> CommunityStats
computeCommunityStats g assign =
  let pairs = supportPairs g
      -- Degrees, m, σ_tot and σ_in all come from the one list of support
      -- pairs, so they agree whatever 'gDirected' says and however many
      -- orientations of a pair 'gEdges' stores (modularity-undirected-view D1).
      degrees = Map.unionWith (+)
        (Map.map (const 0.0) (gNodes g))
        (Map.fromListWith (+) (concat [ [(u, 1.0), (v, 1.0)] | (u, v) <- pairs ]))
      m = fromIntegral (length pairs)
      sigmaTot = Map.fromListWith (+)
        [ (Map.findWithDefault 0 nid assign, Map.findWithDefault 0.0 nid degrees)
        | nid <- Map.keys (gNodes g)
        ]
      internalContribs = [ (cu, 2.0)
                         | (u, v) <- pairs
                         , let cu = Map.findWithDefault 0 u assign
                         , cu == Map.findWithDefault 0 v assign
                         ]
      sigmaIn = Map.fromListWith (+) internalContribs
  in CommunityStats { csSigmaIn = sigmaIn, csSigmaTot = sigmaTot, csDegrees = degrees, csM = m }

-- | The simple undirected support graph of @g@ as a list of pairs: every
-- unordered @{u, v}@ with @u /= v@ and both endpoints in 'gNodes' that some
-- edge of 'gEdges' joins, in either direction, listed once as @(min, max)@ in
-- ascending order (modularity-undirected-view D2; the Lean
-- @UndirectedScoring.supportPairs@ / @toEdgeGraph@). Edge direction and stored
-- orientation duplicates do not change it.
supportPairs :: Graph -> [(NodeId, NodeId)]
supportPairs g = Set.toAscList $ Set.fromList
  [ (min u v, max u v)
  | (u, v) <- Map.keys (gEdges g)
  , u /= v
  , Map.member u (gNodes g), Map.member v (gNodes g)
  ]

-- | Auditable global modularity @Q@ at resolution @γ = 1@ (Newshyld 2004,
-- /Modularity and community structure in networks/, Eq. 1).
--
-- This is a pure projection over the aggregates already produced by
-- 'computeCommunityStats' (@csSigmaIn@ / @csSigmaTot@ / @csM@); it never
-- re-scans the edge list on the hot path, so its cost is @O(C)@ beyond the
-- single @O(N + E_s)@ pass in 'computeCommunityStats'.
--
-- On the unweighted support graph @G_s@:
--
-- > Q = Σ_c [ σ_in(c)/(2m) − (σ_tot(c)/(2m))² ]
--
-- where @σ_in(c)@ is twice the number of internal edges of community @c@,
-- @σ_tot(c)@ is the sum of node degrees in @c@, and @m@ is the number of
-- edges. The second term is the /square/ of @σ_tot(c)/(2m)@ (per Newshyld),
-- not @σ_tot(c)@ itself.
--
-- The fold runs over the partition's @CommunityId@s in ascending @Data.Map@
-- order (INV-Q4): @Double@ addition is not associative, so a fixed order
-- makes @Q@ a deterministic pure function of @(g, cm)@.
--
-- When the graph has no edges (@m == 0@) the quantity is pinned to @0.0@ —
-- both terms vanish by convention and this avoids division by zero, mirroring
-- 'bestCommunityFor''s @m <= 0@ guard.
modularity :: Graph -> CommunityMap -> Double
modularity g cm =
  let stats   = computeCommunityStats g (buildReverseIndex cm)
      twoM    = 2.0 * csM stats
      acc q cid =
        let si = Map.findWithDefault 0.0 cid (csSigmaIn stats)
            st = Map.findWithDefault 0.0 cid (csSigmaTot stats)
        in q + si / twoM - (st / twoM) * (st / twoM)
  in if csM stats == 0.0
       then 0.0
       else foldl' acc 0.0 (Map.keys cm)

-- | Numeric signal-strength carried by an edge's @edgeConfidence@ (AVI-535 §1.2).
getConfidence :: Confidence -> Double
getConfidence (Confidence w) = w

-- | Total undirected confidence mass @m_w = Σ_e getConfidence(edgeConfidence e)@
-- of @g@ (each stored edge counted once; AVI-535 §1.2).
weightedEdgeMass :: Graph -> Double
weightedEdgeMass g = sum [getConfidence (edgeConfidence e) | e <- Map.elems (gEdges g)]

-- | Weighted degree of each node: the sum of incident confidence weights on the
-- undirected support graph (every edge contributes to both endpoints; AVI-535 §1.2).
nodeWeightedDegrees :: Graph -> Map NodeId Double
nodeWeightedDegrees g =
  let mk e = Map.insertWith (+) (edgeSource e) (getConfidence (edgeConfidence e))
          . Map.insertWith (+) (edgeTarget e) (getConfidence (edgeConfidence e))
  in foldr mk Map.empty (Map.elems (gEdges g))

-- | Precomputed weighted adjacency over @gEdges@, built once so the whole
-- weighted-modularity / cohesion family stays @O(N + E)@ instead of rescanning
-- @gEdges@ per community/member (AVI-535 §6).
--
-- @waFwd@ indexes incident edge records by source, @waBwd@ by target, and
-- @waDeg@ is the per-node weighted degree (delegated to 'nodeWeightedDegrees').
-- Building it costs @O(E)@; each community/member lookup then walks only that
-- member's own incident edges (@O(deg)@), so a whole partition is @O(N + E)@.
data WeightedAdj = WeightedAdj
  { waFwd   :: !(Map NodeId [(NodeId, Double)])
  , waBwd   :: !(Map NodeId [(NodeId, Double)])
  , waDeg   :: !(Map NodeId Double)
  }

-- | One-pass weighted adjacency: per-source and per-target neighbour lists.
-- @waDeg@ reuses 'nodeWeightedDegrees' so there is a single source of truth for
-- the per-node weighted degree.
buildWeightedAdj :: Graph -> WeightedAdj
buildWeightedAdj g =
  let fwdBwd = foldr (\e acc ->
                        let w  = getConfidence (edgeConfidence e)
                            s  = edgeSource e
                            t  = edgeTarget e
                        in ( Map.insertWith (++) s [(t, w)] (fst acc)
                           , Map.insertWith (++) t [(s, w)] (snd acc)))
                       (Map.empty, Map.empty) (Map.elems (gEdges g))
  in WeightedAdj
       { waFwd = fst fwdBwd
       , waBwd = snd fwdBwd
       , waDeg = nodeWeightedDegrees g }

-- | Internal undirected confidence mass of a node set (half of @σ_in^w(c)@,
-- AVI-535 §1.3): the sum of @getConfidence(edgeConfidence e)@ over edge records
-- whose both endpoints are members.
--
-- Walks only the incident edges of the members via @waFwd@ — every record is
-- reached exactly once, through its source endpoint — so a whole partition is
-- @O(N + E)@ total instead of a per-community @O(E)@ rescan of @gEdges@.
internalWeight :: WeightedAdj -> [NodeId] -> Double
internalWeight wa members =
  let memberSet = Set.fromList members
  in sum [ w
         | s <- members
         , (t, w) <- Map.findWithDefault [] s (waFwd wa)
         , t `Set.member` memberSet ]

-- | Weighted-modularity contribution of a single community at resolution @γ@
-- (AVI-535 §1.5, (*)). With @μ = m_w@ and @γ = 1@ this is
-- > σ_in^w / (2 m_w) − σ_tot^w² / (2 m_w)²
-- where @w_in(c)@ is the internal confidence mass (half of @σ_in^w(c)@) and
-- @w_tot(c)@ is the weighted total-degree of the members. Shares one
-- 'buildWeightedAdj' view across communities, so the partition stays @O(N + E)@.
communityQuality :: WeightedAdj -> Double -> [NodeId] -> Double
communityQuality wa μ members =
  let wIn  = internalWeight wa members
      wTot = sum [Map.findWithDefault 0.0 m (waDeg wa) | m <- members]
  in wIn / μ - (wTot / (2 * μ)) * (wTot / (2 * μ))

-- | Weighted cohesion score @C(S)@ (AVI-535 §1.6).
--
-- The mean over members of the internal incident confidence weight divided by
-- the total incident confidence weight:
-- > C(S) = (1 / |S|) · Σ_{i ∈ S} in_w(i) / d_w(i)
-- where @in_w(i)@ is the confidence weight of edges from @i@ to other members
-- of @S@ and @d_w(i)@ is the weighted degree of @i@. A member with @d_w(i) = 0@
-- contributes @0@; a singleton (or empty) community is defined to be @0@.
--
-- Built from a single 'buildWeightedAdj' view so a whole partition stays
-- @O(N + E)@, and folded in sorted member-id order so the value is independent
-- of input order — the weighted cohesion metric must be deterministic regardless
-- of how the candidate partition is enumerated (AVI-535 §6, INV-CONSTR).
cohesionWeighted :: Graph -> [NodeId] -> Double
cohesionWeighted g members =
  let wa = buildWeightedAdj g
      memberSet = Set.fromList members
      deg = waDeg wa
      inW i =
        let fwd = Map.findWithDefault [] i (waFwd wa)
            bwd = Map.findWithDefault [] i (waBwd wa)
        in sum [ w | (t, w) <- fwd, t /= i, t `Set.member` memberSet ]
           + sum [ w | (s, w) <- bwd, s /= i, s `Set.member` memberSet ]
      term i = case Map.lookup i deg of
                 Just d | d > 0 -> inW i / d
                 _              -> 0.0
  in case members of
        _ : _ -> sum (map term (sortOn id members)) / fromIntegral (length members)
        []    -> 0.0

-- | Per-community statistics for the weighted modularity pipeline
-- (AVI-535 §6.1, §6.3, §7). Records the internal undirected weight, the
-- undirected pair count @n_S·(n_S−1)@, and the weighted cohesion score C(S).
data CommunityStatsWeighted = CommunityStatsWeighted
  { cswId               :: !CommunityId
  , cswMembers          :: !([NodeId])
  , cswInternalWeight   :: !Double
  , cswUndirectedPairs  :: !Int
  , cswCohesion         :: !Double
  } deriving (Eq, Show)

-- | Compute per-community statistics for every community in @commMap@. Builds
-- one shared 'buildWeightedAdj' view so the whole pass is @O(N + E)@ rather
-- than rescanning @gEdges@ per community.
computeCommunityStatsWeighted :: CommunityMap -> Graph -> [CommunityStatsWeighted]
computeCommunityStatsWeighted commMap g =
  let wa = buildWeightedAdj g
  in map
       (\(cid, members) ->
          let n = length members
          in CommunityStatsWeighted
               { cswId               = cid
               , cswMembers          = members
               , cswInternalWeight   = internalWeight wa members
               , cswUndirectedPairs  = if n <= 1 then 0 else n * (n - 1)
               , cswCohesion         = cohesionWeighted g members
             })
       (Map.toList commMap)

-- | Weighted modularity @Q_w@ for a partition (AVI-535 §1.5, (*)).
--
-- Sums the per-community contribution of 'communityQuality' at resolution
-- @γ = 1@ over the configuration null model: @Σ_c [σ_in^w / (2 m_w) −
-- σ_tot^w² / (2 m_w)²]@, where @m_w@ is the total confidence mass of 'g'. This
-- matches the scale of 'modularity' so it reduces to the auditable unweighted
-- @Q@ when every edge carries equal confidence (AVI-535 §2.2). A graph with no
-- edges, or a singleton partition, is defined to be @0@. Builds one shared
-- 'buildWeightedAdj' view so the sum stays @O(N + E)@.
weightedModularity :: Graph -> CommunityMap -> Double
weightedModularity g commMap =
  let wa = buildWeightedAdj g
      μ  = weightedEdgeMass g
  in if μ <= 0 || Map.null commMap
        then 0.0
        else sum [communityQuality wa μ members | (_, members) <- Map.toList commMap]

-- | Marginal weighted-modularity score of moving @nodeId@ into community
-- @members@ (AVI-535 §8). Returns a non-positive value when the move does not
-- increase weighted modularity, when it is blocked by the maximum-size
-- constraint (§8), or when @members@ is empty (the membership constraint,
-- §6.1). Builds one shared 'buildWeightedAdj' view so the four community
-- evaluations share one adjacency pass.
candidateScore :: Graph -> CommunityMap -> NodeId -> [NodeId] -> Double
candidateScore g commMap nid members =
  let μ      = weightedEdgeMass g
      wa     = buildWeightedAdj g
      maxN   = max 1 (Map.size (gNodes g))
      revIdx = buildReverseIndex commMap
      curComm = maybe (-1) id (communityOf nid revIdx)
      curM    = Map.findWithDefault [] curComm commMap
      curMX   = [m | m <- curM, m /= nid]
  in if length members <= 0 || length members >= maxN
       then 0.0
       else
         let qAdd   = communityQuality wa μ (members ++ [nid])
             qBase  = communityQuality wa μ members
             qCur   = communityQuality wa μ curM
             qDrop  = communityQuality wa μ curMX
         in (qAdd - qBase) + (qDrop - qCur)

-- | Best community for a node under the weighted modularity objective
-- (AVI-535 §8).
--
-- Considers only candidate communities that contain at least one neighbour of
-- @nodeId@ (the neighbourhood constraint) and excludes the node's own community
-- (a move there is a no-op); returns the pair @(communityId, score)@ when the
-- best move strictly increases weighted modularity, or @Nothing@ otherwise.
bestCommunityWeighted :: CommunityMap -> Graph -> NodeId -> Maybe (CommunityId, Double)
bestCommunityWeighted commMap g nid =
  let revIdx     = buildReverseIndex commMap
      neighbours = Set.elems (neighbors g nid)
      candComms  = Set.fromList [c | n <- neighbours, Just c <- [communityOf n revIdx]]
      curComm    = communityOf nid revIdx
      candidates = [ (cid, members)
                   | (cid, members) <- Map.toList commMap
                   , Set.member cid candComms
                   , maybe True (\c' -> cid /= c') curComm ]
      scored     = [ (cid, candidateScore g commMap nid members)
                   | (cid, members) <- candidates ]
  in if null scored
       then Nothing
       else case maximumBySnd scored of
              (cid, score) | score > 0 -> Just (cid, score)
              _                        -> Nothing

-- | One Leiden local-moving pass applied to a starting partition.
--
-- Used by the auditable-modularity monotonicity invariant (INV-Q3): applying
-- a single pass to any starting assignment never decreases @Q@. The pass is
-- seeded from the input partition (via 'buildLeidenStateSeeded') so that it
-- genuinely starts from that assignment rather than from all-singletons. Only
-- one pass runs — community refinement and size-merging are intentionally
-- skipped, since those steps may decrease @Q@ (INV-Q3 constrains the local
-- move step alone). The returned @CommunityMap@ uses internal Leiden indices
-- as community labels; @modularity@ is partition-only, so those labels do not
-- affect the resulting @Q@ (INV-Q2).
localMovesFrom :: Graph -> CommunityMap -> CommunityMap
localMovesFrom g cm =
  let st0 = buildLeidenStateSeeded g defaultResolution cm
  in leidenStateToCommunityMap (fst (localMovingPass st0))

-- ───────────────────────────────────────────────
-- Optimized Leiden algorithm using Int-indexed vectors
-- ───────────────────────────────────────────────

-- The adjacency is held once, as a CSR ('lsAdj' sliced by 'lsOffset'); there
-- is no per-node vector-of-vectors copy of it (community-shape-control D9).
data LeidenState = LeidenState
  { lsNodeIds   :: !(V.Vector NodeId)
  , lsAdj        :: !(VU.Vector Int)
  , lsOffset     :: !(VU.Vector Int)
  , lsDegrees    :: !(VU.Vector Double)
  , lsAssignment :: !(VU.Vector Int)
  , lsSigmaTot   :: !(IntMap Double)
  , lsM          :: !Double
  , lsGamma      :: !Double
  , lsN          :: !Int
  }

-- | Fully forcing instance: unboxed vectors are in normal form at WHNF; the
-- node-id vector and the sigma-tot IntMap are forced structurally so
-- that 'deepseq' between Leiden iterations genuinely clears thunks.
instance NFData LeidenState where
  rnf st =
    rnf (lsNodeIds st) `seq`
    lsAdj st `seq`
    lsOffset st `seq`
    lsDegrees st `seq`
    lsAssignment st `seq`
    rnf (lsSigmaTot st) `seq`
    lsM st `seq`
    lsGamma st `seq`
    lsN st `seq`
    ()

-- | Shared Leiden construction: node ids, adjacency CSR, and per-node degrees.
-- Independent of the initial assignment so both the all-singletons entry point
-- ('buildLeidenState') and the seeded entry point ('buildLeidenStateSeeded')
-- share a single adjacency/degree computation.
leidenCore
  :: Graph
  -> Resolution
  -> ( Int
       , V.Vector NodeId
       , VU.Vector Int
       , VU.Vector Int
       , VU.Vector Double
       , Double)
leidenCore g _res =
  let nodeIds    = V.fromList (Map.keys (gNodes g))
      n          = V.length nodeIds
      nidToIdx   = Map.fromList (zip (V.toList nodeIds) [0::Int ..])
      degrees    = VU.generate n $ \i ->
        fromIntegral (Set.size (neighbors g (nodeIds V.! i)))
      m          = VU.sum degrees / 2.0
      perNodeNbs = [ let nbs = neighbors g (nodeIds V.! i)
                         idxs = [case Map.lookup nb nidToIdx of
                                    Just idx -> idx
                                    Nothing  -> i
                                | nb <- Set.toList nbs]
                      in idxs
                    | i <- [0..n-1] ]
      adj        = VU.fromList (concat perNodeNbs)
      offset     = VU.fromList (scanl (+) 0 (map length perNodeNbs))
  in ( n, nodeIds, adj, offset, degrees, m )

buildLeidenState :: Graph -> Resolution -> LeidenState
buildLeidenState g res =
  let ( n, nodeIds, adj, offset, degrees, m ) = leidenCore g res
  in LeidenState
        { lsNodeIds   = nodeIds
        , lsAdj        = adj
        , lsOffset     = offset
        , lsDegrees    = degrees
        , lsAssignment = VU.generate n id
        , lsSigmaTot   = IntMap.fromListWith (+)
            [ (i, degrees VU.! i) | i <- [0..n-1] ]
        , lsM          = m
        , lsGamma      = resGamma res
        , lsN          = n
        }

-- | Seeded Leiden construction: same adjacency/degree as 'buildLeidenState',
-- but the initial assignment vector and its @σ_tot@ totals are derived from a
-- supplied partition so that a local-moving pass starts from that partition.
-- The distinct community labels of @cm@ are compressed to contiguous indices
-- via ascending @Data.Map@ order, which keeps the seeding deterministic. A
-- node the partition does not cover starts alone, in an index above every
-- compressed community index, so it never joins a seed community by accident.
buildLeidenStateSeeded :: Graph -> Resolution -> CommunityMap -> LeidenState
buildLeidenStateSeeded g res cm =
  let ( n, nodeIds, adj, offset, degrees, m ) = leidenCore g res
      revIdx   = buildReverseIndex cm
      cidToIdx = Map.fromList (zip (Map.keys cm) [0::Int ..])
      fresh    = Map.size cm
      assign0 = VU.generate n $ \i ->
                case Map.lookup (nodeIds V.! i) revIdx of
                  Just cid -> cidToIdx Map.! cid
                  Nothing  -> fresh + i
      sigTot0  = IntMap.fromListWith (+)
        [ (assign0 VU.! i, degrees VU.! i) | i <- [0..n-1] ]
  in LeidenState
        { lsNodeIds   = nodeIds
        , lsAdj        = adj
        , lsOffset     = offset
        , lsDegrees    = degrees
        , lsAssignment = assign0
        , lsSigmaTot   = sigTot0
        , lsM          = m
        , lsGamma      = resGamma res
        , lsN          = n
        }

-- | One local-moving pass over all nodes.
-- The assignment vector is thawed once, mutated in place per move (O(1) per
-- move instead of a full-vector copy), and frozen at the end. Visit order and
-- move decisions are identical to the previous immutable implementation.
localMovingPass :: LeidenState -> (LeidenState, Int)
localMovingPass st0 = runST $ do
  massign <- VU.thaw (lsAssignment st0)
  (moved, sigTotFinal) <- localMovingLoop massign st0
  assign' <- VU.unsafeFreeze massign
  pure (st0 { lsAssignment = assign', lsSigmaTot = sigTotFinal }, moved)

-- | Visit every node once, moving it to the best neighboring community.
-- Reads and writes go through the mutable assignment vector so that earlier
-- moves in the same pass are observed (Leiden semantics), at O(1) per move.
localMovingLoop :: forall s. VUM.MVector s Int -> LeidenState -> ST s (Int, IntMap Double)
localMovingLoop massign st0 = loop 0 0 (lsSigmaTot st0)
  where
    n     = lsN st0
    m     = lsM st0
    gamma = lsGamma st0
    loop :: Int -> Int -> IntMap Double -> ST s (Int, IntMap Double)
    loop !i !moved !sigTot
      | i >= n = pure (moved, sigTot)
       | otherwise = do
           currentComm <- VUM.unsafeRead massign i
           let ki  = lsDegrees st0 VU.! i
               off = lsOffset st0 VU.! i
               len = (lsOffset st0 VU.! (i + 1)) - off
               nbs = VU.slice off len (lsAdj st0)
           commOfNb <- VU.mapM (VUM.unsafeRead massign) nbs
           let countMap = VU.foldl' (\acc c -> IntMap.insertWith ((+) :: Int -> Int -> Int) c 1 acc) IntMap.empty commOfNb
               neighborComms = nubInt (VU.toList commOfNb)
               bestComm = bestCommunityFor m gamma sigTot ki currentComm countMap neighborComms
           if bestComm /= currentComm
             then do
               VUM.unsafeWrite massign i bestComm
               let edgesToOld = IntMap.findWithDefault 0 currentComm countMap
                   edgesToNew = IntMap.findWithDefault 0 bestComm countMap
                   oldST = IntMap.findWithDefault 0.0 currentComm sigTot
                   newST = IntMap.findWithDefault 0.0 bestComm sigTot
                   !sigTot' = IntMap.insert currentComm (oldST - ki + fromIntegral edgesToOld) $
                              IntMap.insert bestComm (newST + ki - fromIntegral edgesToNew) sigTot
               loop (i + 1) (moved + 1) sigTot'
             else loop (i + 1) moved sigTot

nubInt :: [Int] -> [Int]
nubInt = go IntMap.empty
  where
    go _ []     = []
    go !seen (x:xs) = if IntMap.member x seen then go seen xs else x : go (IntMap.insert x () seen) xs

-- | Pure modularity-gain decision: pick the best community for a node given
-- precomputed neighbor communities. Identical scoring to the previous
-- implementation; the assignment vector is no longer consulted directly
-- because callers precompute @commOfNb@ from the mutable vector.
--
-- Ties in modularity gain are broken canonically by 'maximumBySnd': the
-- smallest community index among the maximum-gain candidates, independent of
-- neighbor-traversal order. This pins cluster determinism (INV-DETERMINISTIC
-- CLUSTER) so the result cannot silently change if adjacency is ever stored
-- in an unordered structure (e.g. a 'HashMap' instead of a sorted 'Map').
bestCommunityFor :: Double -> Double -> IntMap Double -> Double -> Int -> IntMap Int -> [Int] -> Int
bestCommunityFor m gamma sigmaTotMap ki currentComm countMap comms =
  -- Edge case: graph with no edges (m = 0) -> stay in current community
  if m <= 0
  then currentComm
  else
    let twoM2 = 2.0 * m * m
        deltaQ targetComm =
          let sigmaTot = IntMap.findWithDefault 0.0 targetComm sigmaTotMap
              sigmaIn   = fromIntegral (IntMap.findWithDefault 0 targetComm countMap)
          in sigmaIn / m - gamma * (sigmaTot * ki) / twoM2
        scores = [(c, deltaQ c) | c <- comms]
    in case scores of
         [] -> currentComm
         _  -> let (bestC, bestScore) = maximumBySnd scores
               in if bestScore > 0 then bestC else currentComm


refineCommunitiesOpt :: LeidenState -> LeidenState
refineCommunitiesOpt st =
  let assign  = lsAssignment st
      n       = lsN st
  -- Edge case: empty or single-node graph → no refinement needed
  in if n == 0
     then st
     else
        let maxCid  = VU.maximum assign
            commMembers = IntMap.fromListWith (++) [(assign VU.! i, [i]) | i <- [0..n-1]]
            -- Reassignments for one community are applied in a single batched
            -- update (one vector copy per split community) instead of one full
            -- copy per reassigned node. Decision order and results are
            -- unchanged: each node belongs to exactly one community, and the
            -- accumulator still reflects all earlier communities' splits.
            (assign', _nextCid) = IntMap.foldlWithKey' (\(acc, cid) _ members ->
              let wellConnected = [i | i <- members
                                     , cohesionToCommunityIdx st acc i (acc VU.! i) > 0.5]
              in if length wellConnected < length members `div` 2
                 then (VU.unsafeUpd acc [(i, cid) | i <- wellConnected], cid + 1)
                 else (acc, cid)
              ) (assign, maxCid + 1) commMembers
        in st { lsAssignment = assign' }

cohesionToCommunityIdx :: LeidenState -> VU.Vector Int -> Int -> Int -> Double
cohesionToCommunityIdx st assign i cid =
  let off = lsOffset st VU.! i
      len = (lsOffset st VU.! (i + 1)) - off
      nbs = VU.slice off len (lsAdj st)
      sameCommunity = VU.foldl' (\acc nb -> if (assign VU.! nb) == cid then acc + 1 else acc) (0 :: Int) nbs
      totalNbs = max 1 (VU.length nbs)
  in fromIntegral sameCommunity / fromIntegral totalNbs

leidenPhase :: Graph -> Resolution -> CommunityMap
-- | Run the Leiden local-moving pass to a fixed point and map the resulting
-- assignment to a community map.
--
-- Deterministic given the graph: 'buildLeidenState' assigns node indices via
-- sorted 'Data.Map' keys and neighbour order via sorted 'Data.Set' listing, the
-- local-moving pass visits nodes in index order, and 'leidenStateToCommunityMap'
-- sorts community ids. The loop is strictly bounded by @resMaxIterations@ and
-- stops early when a pass performs no move, so every input resolves to exactly
-- one assignment vector.
leidenPhase g res =
  -- Edge case: empty graph (no nodes) → no communities
  if Map.null (gNodes g)
  then Map.empty
  else
    let st0     = buildLeidenState g res
        maxIter = if resMaxIterations res > 0 then resMaxIterations res else 50
        finalSt = leidenLoop st0 maxIter
    in leidenStateToCommunityMap finalSt

leidenLoop :: LeidenState -> Int -> LeidenState
leidenLoop st0 maxIter = go st0 maxIter (lsAssignment st0)
  where
    go :: LeidenState -> Int -> VU.Vector Int -> LeidenState
    go !st 0 _prev = st
    go !st remaining !prevAssign =
      let (st', moved) = localMovingPass st
      in if moved == 0
         then st'
         else let st'' = refineCommunitiesOpt st'
              in st'' `deepseq`
                 if lsAssignment st'' == prevAssign
                 then st''
                 else go st'' (remaining - 1) (lsAssignment st'')

leidenStateToCommunityMap :: LeidenState -> CommunityMap
-- | Map a Leiden assignment to a community map. Community ids are assigned by
-- ascending internal index ('IntMap.toList'), so identical assignments always
-- produce identical cid-labelled maps — no relabelling depending on traversal
-- order.
leidenStateToCommunityMap st =
  let assign  = lsAssignment st
      n       = lsN st
      nodeIds = lsNodeIds st
      grouped = IntMap.fromListWith (++) [(assign VU.! i, [nodeIds V.! i]) | i <- [0..n-1]]
  in Map.fromList [(cid, members) | (cid, members) <- IntMap.toList grouped]

countMoves :: Map NodeId CommunityId -> Map NodeId CommunityId -> Int
countMoves old new = Map.size $ Map.filter id $ Map.intersectionWith (/=) old new

-- | Merge communities below the minimum size into a neighboring (or largest)
-- community.
--
-- The node→community reverse index is built once and updated incrementally per
-- merge (only the moved members change), instead of being rebuilt for every
-- small community. Members are looked up from the CURRENT map at merge time —
-- this fixes a bug where a small community that had received members from an
-- earlier merge was later merged using its stale initial member list, silently
-- dropping the received nodes from the result.
mergeSmallCommunities :: Graph -> Resolution -> CommunityMap -> CommunityMap
mergeSmallCommunities g res commMap =
  let minSize = resMinSize res
      strategy = resMergeInto res
      smallCids = [cid | (cid, members) <- Map.toList commMap
                       , length members < minSize]
  in if null smallCids
     then commMap
     else
       let revIdx0 = buildReverseIndex commMap
           step (!acc, !revIdx) cid = mergeOne g strategy acc revIdx minSize cid
       in fst (foldlStrict' step (commMap, revIdx0) smallCids)

-- | Merge one small community into its target, updating the reverse index for
-- the moved members. Skips communities that grew to the minimum size through
-- earlier merges (they are no longer small).
mergeOne :: Graph -> MergeStrategy -> CommunityMap -> Map NodeId CommunityId -> Int -> CommunityId
         -> (CommunityMap, Map NodeId CommunityId)
mergeOne g strategy allComms revIdx minSize smallCid =
  case Map.lookup smallCid allComms of
    Nothing -> (allComms, revIdx)
    Just members
      | length members >= minSize -> (allComms, revIdx)
      | otherwise ->
          let targetCid = case strategy of
                MergeToLargest  -> largestCommunity allComms smallCid
                MergeToNeighbor -> bestNeighborCommunity g revIdx allComms members smallCid
              withoutSmall = Map.delete smallCid allComms
          in case Map.lookup targetCid withoutSmall of
               Just targetMembers ->
                 ( Map.insert targetCid (targetMembers ++ members) withoutSmall
                 , foldl' (\ri nid -> Map.insert nid targetCid ri) revIdx members
                 )
               Nothing -> (allComms, revIdx)

largestCommunity :: CommunityMap -> CommunityId -> CommunityId
largestCommunity commMap exclude =
  let candidates = [(cid, length members) | (cid, members) <- Map.toList commMap
                                           , cid /= exclude]
  in case sortOn (\(_, n) -> negate n) candidates of
       ((cid, _):_) -> cid
       []           -> exclude

-- | Pick the neighboring community with the most edges to the small
-- community's members, using the maintained reverse index (no rebuild).
bestNeighborCommunity :: Graph -> Map NodeId CommunityId -> CommunityMap -> [NodeId] -> CommunityId -> CommunityId
bestNeighborCommunity g reverseIdx commMap smallMembers excludeCid =
  let edgeCounts = Map.fromListWith (+)
        [ (targetCid, 1 :: Int)
        | nid <- smallMembers
        , nb <- Set.toList (neighbors g nid)
        , Just targetCid <- [Map.lookup nb reverseIdx]
        , targetCid /= excludeCid
        ]
      best = case sortOn (\(_, n) -> negate n) (Map.toList edgeCounts) of
               ((cid, _):_) -> cid
               []           -> largestCommunity commMap excludeCid
  in best

cohesionScore :: Graph -> [NodeId] -> Double
cohesionScore g members
  | length members <= 1 = 1.0  -- singleton is trivially cohesive
  | otherwise =
      let memberSet = Set.fromList members
          adjFwd = gAdjFwd g
          adjBwd = gAdjBack g
          directed = gDirected g
          internalEdges = length [1 :: Int | nid <- members
                                  , let nbs = if directed
                                              then Map.findWithDefault Set.empty nid adjFwd
                                              else Set.union
                                                     (Map.findWithDefault Set.empty nid adjFwd)
                                                     (Map.findWithDefault Set.empty nid adjBwd)
                                  , n <- Set.toList nbs
                                  , n `Set.member` memberSet
                                  , nid < n]
          totalPossible = max 1 (length members * (length members - 1) `div` 2)
      in fromIntegral internalEdges / fromIntegral totalPossible

scoreAllCohesion :: Graph -> CommunityMap -> CohesionMap
scoreAllCohesion g commMap
  | Map.null commMap = Map.empty
  | otherwise = fmap (cohesionScore g) commMap

-- | Greatest score (second element) wins; ties broken by the smallest key
-- (first element).
--
-- Order-independent: the result does not depend on input ordering, so the
-- argmax move-delta choice in 'bestCommunityFor' is canonical even when the
-- neighbor communities arrive from an unordered traversal. The previous
-- strict-@>@ fold kept the first element among ties, which made the tie-break
-- implicitly depend on neighbor-list order and turned nondeterministic if
-- adjacency were ever represented unsorted.
maximumBySnd :: Ord a => Ord b => [(b, a)] -> (b, a)
maximumBySnd [] = error "maximumBySnd: empty list — this should never happen (all communities have at least one neighbor)"
maximumBySnd xs =
  let bestScore = maximum [s | (_, s) <- xs]
  in minimum [(k, s) | (k, s) <- xs, s == bestScore]

foldlStrict' :: (a -> b -> a) -> a -> [b] -> a
foldlStrict' _f z []     = z
foldlStrict' f z (x:xs) = let !z' = f z x in foldlStrict' f z' xs

-- ───────────────────────────────────────────────
-- Representative node selection (for sub-graph Neo4j push)
-- ───────────────────────────────────────────────

selectRepresentatives
  :: Graph
  -> CommunityMap
  -> Int
  -> [NodeId]
  -> Map CommunityId [NodeId]
selectRepresentatives g commMap topN artPoints =
  let reverseIdx  = buildReverseIndex commMap
      artCommMap  = Map.fromListWith (++)
        [ (case Map.lookup nid reverseIdx of
             Just cid -> cid
             Nothing  -> -1, [nid])
        | nid <- artPoints
        , Map.member nid reverseIdx
        ]
  in Map.mapWithKey (\cid members ->
        let sortedByDegree = sortOn (\nid -> negate (fromIntegral (Set.size (neighbors g nid)) :: Double)) members
            topNodes = take topN sortedByDegree
            artForComm = Map.findWithDefault [] cid artCommMap
            merged = Set.toList (Set.fromList (topNodes ++ artForComm))
       in merged
    ) commMap

filterEdgesByNodeSet
  :: Set.Set NodeId
  -> Map (NodeId, NodeId) Edge
  -> Map (NodeId, NodeId) Edge
filterEdgesByNodeSet nodeSet edges =
  Map.filterWithKey (\(src, tgt) _ -> src `Set.member` nodeSet && tgt `Set.member` nodeSet) edges

-- ───────────────────────────────────────────────
-- Community composition metadata
-- ───────────────────────────────────────────────

-- | Compute composition metadata for every community in the graph.
-- O(N+E) aggregation: one pass over members + one pass over local edges.
computeCompositions :: Graph -> CommunityMap -> Map CommunityId CommunityComposition
computeCompositions graph commMap =
  let nodeMap = gNodes graph
      lookupNode nid = Map.lookup nid nodeMap
      count p members = length [() | nid <- members, Just n <- [lookupNode nid], p (nodeFileType n)]
      dominant members = mostFrequent [k | nid <- members, Just n <- [lookupNode nid], Just k <- [nodeKind n]]
      crossEdges = codeDocRefEdgesPerCommunity graph commMap
  in Map.mapWithKey (\cid members ->
        let codeCount = count (== CodeFile) members
            docCount  = count isDocLikeFileType members
        in CommunityComposition
             { ccCodeCount    = codeCount
             , ccDocCount     = docCount
             , ccOtherCount   = count isOtherFileType members
             , ccDominantKind = fmap toText (dominant members)
             , ccMixedRatio   = mixedRatioOf codeCount docCount
             , ccCodeDocEdges = Map.findWithDefault 0 cid crossEdges
             }
        ) commMap

-- | The most frequent element; ties go to the smallest element so the result
-- is deterministic. 'Nothing' on an empty list.
mostFrequent :: Ord a => [a] -> Maybe a
mostFrequent xs =
  case sortOn (\(k, n) -> (negate n, k)) (Map.toList freq) of
    ((k, _):_) -> Just k
    []         -> Nothing
  where freq = Map.fromListWith (+) [(x, 1 :: Int) | x <- xs]

-- | Per community, the number of 'References' edges whose two endpoints are
-- both members and whose endpoints cross 'CodeFile' and a doc-like file type.
-- One pass over the edges against a node-to-community index: O(N + E).
codeDocRefEdgesPerCommunity :: Graph -> CommunityMap -> Map CommunityId Int
codeDocRefEdgesPerCommunity graph commMap =
  let commOf = buildReverseIndex commMap
      fileTypeOf nid = nodeFileType <$> Map.lookup nid (gNodes graph)
      isCode = (== CodeFile)
      crossType fs ft = (isCode fs && isDocLikeFileType ft) || (isDocLikeFileType fs && isCode ft)
  in Map.fromListWith (+)
       [ (cs, 1)
       | e <- Map.elems (gEdges graph)
       , edgeRelation e == References
       , Just cs <- [Map.lookup (edgeSource e) commOf]
       , Just ct <- [Map.lookup (edgeTarget e) commOf]
       , cs == ct
       , Just fs <- [fileTypeOf (edgeSource e)]
       , Just ft <- [fileTypeOf (edgeTarget e)]
       , crossType fs ft
       ]
