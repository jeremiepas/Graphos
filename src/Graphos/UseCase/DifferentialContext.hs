-- | Differential context selection (differential-context-selection, issue
-- #12): what a client already received from @select_context@ in its session,
-- and the subtraction that leaves only what it has not.
--
-- Selection itself is untouched (design D2): the normal strategy runs, then
-- 'differentialContext' removes every node and edge the client already
-- holds. The result is therefore always a subset of the normal selection.
--
-- The record of what was sent ('SentContext') keeps the /value/ of each node
-- and edge it holds, not only its key. A node or edge counts as known only
-- while its current value equals the one sent: a node whose properties a
-- mutation changed, or a node deleted and re-created, is new to the client
-- and is sent again. 'pruneSent' drops every entry that no longer matches a
-- graph, so the record never outgrows the graph it describes; 'recordSent'
-- records only entries that still match the current graph, so a selection
-- made on a snapshot a concurrent mutation has since replaced never records
-- stale values.
--
-- All functions are pure (no IO).
module Graphos.UseCase.DifferentialContext
  ( -- * What a session already received
    SentContext
  , emptySent
  , sentNodeIds
  , sentNodeCount
  , sentEdgeCount
  , recordSent
  , pruneSent
  , isKnownNode
  , isKnownEdge
    -- * Differential selection
  , Differential(..)
  , differentialContext
  , selectContextDifferential
  ) where

import Data.List (sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)

import Graphos.Domain.Context (ContextBudget, SelectedContext(..), SelectionStrategy(..))
import Graphos.Domain.Graph (Graph, gNodes, gEdges)
import Graphos.Domain.Types (NodeId, CommunityId, CommunityMap, Node, Edge(..), Analysis)
import Graphos.UseCase.SelectContext (selectContextWithHistory, prepareSelection, selectionNodeCommunity)

-- ───────────────────────────────────────────────
-- Sent context
-- ───────────────────────────────────────────────

-- | The nodes and edges a session already received, each with the value it
-- was sent with. Edges are keyed like the graph's edges, by
-- @(source, target)@.
data SentContext = SentContext
  { scSentNodes :: !(Map NodeId Node)
  , scSentEdges :: !(Map (NodeId, NodeId) Edge)
  } deriving (Eq, Show)

-- | Nothing sent yet (a new session, or after @reset@).
emptySent :: SentContext
emptySent = SentContext Map.empty Map.empty

-- | The ids of the nodes sent, ascending.
sentNodeIds :: SentContext -> [NodeId]
sentNodeIds = Map.keys . scSentNodes

sentNodeCount :: SentContext -> Int
sentNodeCount = Map.size . scSentNodes

sentEdgeCount :: SentContext -> Int
sentEdgeCount = Map.size . scSentEdges

-- | Add the nodes and edges a call returned. Only those whose value equals
-- the one in @current@ (the graph as it is now) are recorded: a node a
-- mutation changed or deleted after the selection read its snapshot was
-- sent with a value the graph no longer has, and must not count as known.
recordSent :: Graph -> [(NodeId, Node)] -> [Edge] -> SentContext -> SentContext
recordSent current nodes edges (SentContext ns es) =
  SentContext
    (Map.union (Map.fromList [ (nid, n) | (nid, n) <- nodes, Map.lookup nid curNodes == Just n ]) ns)
    (Map.union (Map.fromList [ (k, e) | e <- edges, let k = edgeKey e, Map.lookup k curEdges == Just e ]) es)
  where
    curNodes = gNodes current
    curEdges = gEdges current

-- | Keep only the entries whose value still equals the graph's: nodes and
-- edges a mutation deleted or changed are forgotten, so they are sent again
-- (a node deleted and re-created is new to the client). The result never
-- holds more nodes or edges than the graph.
pruneSent :: Graph -> SentContext -> SentContext
pruneSent g (SentContext ns es) =
  SentContext
    (Map.filterWithKey (\nid n -> Map.lookup nid (gNodes g) == Just n) ns)
    (Map.filterWithKey (\k e -> Map.lookup k (gEdges g) == Just e) es)

-- | Whether a node, with this value, was already sent.
isKnownNode :: SentContext -> NodeId -> Node -> Bool
isKnownNode s nid n = Map.lookup nid (scSentNodes s) == Just n

-- | Whether an edge, with this value, was already sent.
isKnownEdge :: SentContext -> Edge -> Bool
isKnownEdge s e = Map.lookup (edgeKey e) (scSentEdges s) == Just e

edgeKey :: Edge -> (NodeId, NodeId)
edgeKey e = (edgeSource e, edgeTarget e)

-- ───────────────────────────────────────────────
-- Differential selection
-- ───────────────────────────────────────────────

-- | A differential result: the reduced context and what was left out.
data Differential = Differential
  { dfContext            :: SelectedContext
    -- ^ The normal selection minus known nodes and edges, strategy 'DifferentialContext'
  , dfOmitted            :: [NodeId]
    -- ^ Selected nodes skipped as already sent, in selection order
  , dfOmittedByCommunity :: Map CommunityId [NodeId]
    -- ^ The skipped nodes listed in a community, grouped by it
  , dfOmittedEdges       :: Int
    -- ^ Selected edges skipped as already sent
  } deriving (Eq, Show)

-- | Subtract what a session already received from a normal selection
-- (design D2). Every known node and known edge is removed; communities are
-- kept only when one of their members remains, bridge nodes only when not
-- already sent, hub nodes only when still selected. The strategy becomes
-- 'DifferentialContext'; the budget and match score are kept. The removed
-- nodes are grouped by the community the given node → community map names
-- for them (nodes in no community are counted in 'dfOmitted' only).
--
-- With 'emptySent' the nodes and edges are exactly those of the input.
differentialContext :: SentContext -> Map NodeId CommunityId -> SelectedContext -> Differential
differentialContext sent nodeComm sc =
  let (known, fresh) = partitionKnown (scNodes sc)
      freshSet = Set.fromList (map fst fresh)
      (knownEdges, freshEdges) = foldr (\e (k, f) -> if isKnownEdge sent e then (k + 1, f) else (k, e : f))
                                       (0 :: Int, []) (scEdges sc)
      keptComms = Map.filter (any (`Set.member` freshSet)) (scCommunities sc)
      omittedIds = map fst known
      byComm = Map.map sort $ Map.fromListWith (++)
                 [ (cid, [nid]) | nid <- omittedIds, Just cid <- [Map.lookup nid nodeComm] ]
  in Differential
       { dfContext = sc
           { scNodes = fresh
           , scEdges = freshEdges
           , scCommunities = keptComms
           , scCommunityLabels = Map.restrictKeys (scCommunityLabels sc) (Map.keysSet keptComms)
           , scBridgeNodes = filter (not . knownId) (scBridgeNodes sc)
           , scGodNodes = filter ((`Set.member` freshSet) . fst) (scGodNodes sc)
           , scStrategy = DifferentialContext
           }
       , dfOmitted = omittedIds
       , dfOmittedByCommunity = byComm
       , dfOmittedEdges = knownEdges
       }
  where
    partitionKnown = foldr step ([], [])
    step p@(nid, n) (k, f)
      | isKnownNode sent nid n = (p : k, f)
      | otherwise = (k, p : f)
    knownSet :: Set NodeId
    knownSet = Map.keysSet (scSentNodes sent)
    knownId nid = Set.member nid knownSet

-- | 'selectContextWithHistory' followed by 'differentialContext': the
-- graph-taking form of differential selection (the MCP server subtracts
-- from its prepared selection instead).
selectContextDifferential :: SentContext -> Bool -> Graph -> CommunityMap -> Analysis -> Text -> ContextBudget
                          -> Differential
selectContextDifferential sent includeHistory g commMap analysis query budget =
  differentialContext sent (selectionNodeCommunity (prepareSelection g commMap analysis))
    (selectContextWithHistory includeHistory g commMap analysis query budget)
