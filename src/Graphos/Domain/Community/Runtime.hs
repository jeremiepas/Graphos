{-# LANGUAGE StrictData #-}
-- | Community membership of nodes created at runtime (mcp-graph-mutation-tools
-- D2, D3): a pure neighbour-majority rule that keeps the community map of a
-- live graph a partition of its code nodes between two full re-clusters.
--
-- * A created node joins the community holding the largest summed edge
--   weight among its neighbours (edges in both directions), ties to the
--   lower community id.
-- * A created node with no neighbour in any code community gets a fresh
--   community, numbered above every existing id and never community 0 (the
--   conversation community, 'chatCommunityId').
-- * Only neighbours in the code graph count, so conversation nodes are
--   never candidates. A pipeline partition numbers code communities from 0,
--   so community 0 can also hold code nodes: a node whose neighbours are
--   mostly those joins community 0, like its neighbours.
-- * A node alone in a community created this way is re-assigned by the same
--   rule once it has a neighbour in another code community, and its
--   singleton community disappears.
-- * Deleted nodes leave their community; an emptied community is removed.
module Graphos.Domain.Community.Runtime
  ( RuntimeAssignment(..)
  , assignRuntimeNodes
  , neighbourCommunity
  , pruneCommunities
  , freshCommunityId
  , stampCommunities
  ) where

import Data.Bits ((.|.))

import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (Down(..))
import Data.Set (Set)
import qualified Data.Set as Set

import Graphos.Domain.Types (NodeId, CommunityId, CommunityMap, Edge(..), Node(..))
import Graphos.Domain.Types.Node (bitNodeCommunityId)
import Graphos.Domain.Graph (Graph(..))
import Graphos.Domain.Context (chatCommunityId)

-- | The community map after placing runtime nodes.
data RuntimeAssignment = RuntimeAssignment
  { raCommunities :: CommunityMap
    -- ^ The updated map
  , raRuntime     :: Set CommunityId
    -- ^ Communities created at runtime (fresh singletons and what joined
    -- them) that still exist
  , raAssigned    :: Map NodeId CommunityId
    -- ^ Every node placed or moved by this call, with its community
  , raFresh       :: Set CommunityId
    -- ^ Communities created by this call
  } deriving (Eq, Show)

-- | Remove deleted node ids from every community and drop the communities
-- they empty.
pruneCommunities :: Set NodeId -> CommunityMap -> CommunityMap
pruneCommunities deleted
  | Set.null deleted = id
  | otherwise = Map.filter (not . null) . Map.map (filter (`Set.notMember` deleted))

-- | A community id above every id of the map and never community 0.
freshCommunityId :: CommunityMap -> CommunityId
freshCommunityId comm = case Map.lookupMax comm of
  Just (c, _) -> max (chatCommunityId + 1) (c + 1)
  Nothing     -> chatCommunityId + 1

-- | The community of a node by neighbour majority: summed 'edgeWeight' of
-- its edges in both directions, per neighbour community, the largest wins
-- and ties go to the lower id. Neighbours are nodes of the code graph @g@,
-- so a conversation is never one; the node's own community (@except@) is
-- not a candidate. 'Nothing' when no neighbour has a community.
neighbourCommunity :: Graph -> Map NodeId CommunityId -> Maybe CommunityId -> NodeId -> Maybe CommunityId
neighbourCommunity g nodeComm except n =
  let adj m = Map.findWithDefault Set.empty n m
      nbrs = Set.delete n (adj (gAdjFwd g) `Set.union` adj (gAdjBack g))
      weightTo m = maybe 0 edgeWeight (Map.lookup (n, m) (gEdges g))
                 + maybe 0 edgeWeight (Map.lookup (m, n) (gEdges g))
      perComm = Map.fromListWith (+)
        [ (c, weightTo m)
        | m <- Set.toList nbrs
        , Just c <- [Map.lookup m nodeComm]
        , Just c /= except ]
  in case sortOn (\(c, w) -> (Down w, c)) (Map.toList perComm) of
       ((c, _) : _) -> Just c
       []           -> Nothing

-- | Place the created nodes and re-evaluate the runtime singletons over the
-- (already pruned) community map of graph @g@. Runtime singletons are
-- re-evaluated first, so a singleton that gained an edge in this mutation
-- moves before the created nodes look at it. Created nodes are placed in
-- rounds: every node with a neighbour in a community joins it; when no
-- remaining node can be placed, the lowest remaining id opens a fresh
-- community, and its created neighbours join it in the next round. Ids
-- absent from @g@ or already in a community are left alone.
assignRuntimeNodes :: Graph -> Set CommunityId -> [NodeId] -> CommunityMap -> RuntimeAssignment
assignRuntimeNodes g runtime0 created comm0 =
  let st0 = St comm0 (index comm0) (Set.intersection runtime0 (Map.keysSet comm0)) Map.empty Set.empty
      st1 = foldl' reevaluate st0 (Set.toAscList (stRuntime st0))
      pending = Set.toAscList (Set.fromList
                  [ n | n <- created, Map.member n (gNodes g), not (Map.member n (stNodeComm st1)) ])
      st2 = place st1 pending
  in RuntimeAssignment (stComm st2) (stRuntime st2) (stAssigned st2) (stFresh st2)
  where
    index comm = Map.fromListWith min [ (nid, cid) | (cid, nids) <- Map.toList comm, nid <- nids ]

    reevaluate st c = case Map.lookup c (stComm st) of
      Just [n] | Just c' <- neighbourCommunity g (stNodeComm st) (Just c) n ->
        st { stComm = Map.adjust (++ [n]) c' (Map.delete c (stComm st))
           , stNodeComm = Map.insert n c' (stNodeComm st)
           , stRuntime = Set.delete c (stRuntime st)
           , stAssigned = Map.insert n c' (stAssigned st)
           , stFresh = Set.delete c (stFresh st) }
      _ -> st

    place st [] = st
    place st pending@(p : rest) =
      let decided = [ (n, c) | n <- pending, Just c <- [neighbourCommunity g (stNodeComm st) Nothing n] ]
      in case decided of
           [] -> let c = freshCommunityId (stComm st)
                 in place (join st p c) { stRuntime = Set.insert c (stRuntime st)
                                        , stFresh = Set.insert c (stFresh st) } rest
           _  -> let st' = foldl' (\s (n, c) -> join s n c) st decided
                     done = Set.fromList (map fst decided)
                 in place st' (filter (`Set.notMember` done) pending)

    join st n c = st { stComm = Map.insertWith (flip (++)) c [n] (stComm st)
                     , stNodeComm = Map.insert n c (stNodeComm st)
                     , stAssigned = Map.insert n c (stAssigned st) }

-- | Write each listed node's community into its record ('nodeCommunityId',
-- read by Cypher's @n.community@, @get_node@ and the exports), leaving
-- unlisted nodes and ids absent from the graph alone.
stampCommunities :: Map NodeId CommunityId -> Graph -> Graph
stampCommunities nodeComm g
  | Map.null nodeComm = g
  | otherwise = g { gNodes = Map.mergeWithKey (\_ n c -> Just (stamp c n)) id (const Map.empty)
                                              (gNodes g) nodeComm }
  where
    stamp c n
      | nodeCommunityId n == Just c = n
      | otherwise = n { nodeCommunityId = Just c
                      , nodePresentBits = nodePresentBits n .|. bitNodeCommunityId }

-- | Assignment state: map, node index, runtime ids, placements, fresh ids.
data St = St
  { stComm     :: CommunityMap
  , stNodeComm :: Map NodeId CommunityId
  , stRuntime  :: Set CommunityId
  , stAssigned :: Map NodeId CommunityId
  , stFresh    :: Set CommunityId
  }
