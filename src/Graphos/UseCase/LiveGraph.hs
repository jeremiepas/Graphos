{-# LANGUAGE StrictData #-}
-- | The live graph state of a long-running server (mcp-mutable-graph-state):
-- one immutable value holding the code graph, every structure derived from
-- it, and the session's conversation overlay. A mutation produces a whole new
-- value ('refreshDerived', 'addConversationLive'), so a reader holding one
-- value always sees a graph and an index, FGL cache, community map and
-- analysis that agree with each other.
--
-- The overlay carries the reverse index node → conversations
-- (conversation-reverse-index), and 'lgDiscussed' derives from it the
-- discussed-node data of history-aware selection: both follow every
-- producer ('mkLiveGraph', 'addConversationLive', 'restoreConversations'
-- rebuild or extend them; 'refreshDerived' keeps them, since a code-graph
-- mutation does not change what conversations referenced).
module Graphos.UseCase.LiveGraph
  ( LiveGraph(..)
  , mkLiveGraph
  , refreshDerived
  , addConversationLive
  , restoreConversations
  , RestoreSummary(..)
  , isStructuralMutation
  , nodeCommunityIndex
  , discussedBoost
  ) where

import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Time (UTCTime)

import Graphos.Domain.Types (NodeId, CommunityId, CommunityMap, CohesionMap, Analysis(..))
import Graphos.Domain.Graph (Graph, gNodes)
import Graphos.Domain.Graph.Index (GraphIndex, buildIndexWithLabels)
import Graphos.Domain.Graph.Analysis (CachedFGL, toCachedFGL)
import Graphos.Domain.Graph.Mutation (MutationSummary(..))
import Graphos.Domain.Analysis (analyze)
import Graphos.Domain.Context (ConversationNode(..), chatCommunityId)
import Graphos.Domain.Config.Temporal (HistoryBoostConfig)
import Graphos.UseCase.SelectContext
  ( SelectionContext, DiscussedBoost(..), analysisBridges, prepareSelection, withSelectionCommunities )
import Graphos.UseCase.Conversation (ConversationOverlay(..), emptyOverlay, addConversationToState, addConversationsToState, historyView, discussedTimes)

-- | One consistent snapshot of the server's graph state.
data LiveGraph = LiveGraph
  { lgGraph           :: Graph                        -- ^ The code graph (no conversations)
  , lgIndex           :: GraphIndex                   -- ^ Lookup index of 'lgGraph'
  , lgCachedFGL       :: CachedFGL                    -- ^ Traversal cache of 'lgGraph'
  , lgCommunities     :: CommunityMap                 -- ^ Communities, chat community 0 included
  , lgCommunityLabels :: Map.Map CommunityId Text     -- ^ Labels fed to the index
  , lgCohesion        :: CohesionMap
  , lgAnalysis        :: Analysis                     -- ^ Analysis of 'lgGraph'
  , lgNodeComm        :: Map.Map NodeId CommunityId   -- ^ Node → community (lowest id wins)
  , lgBridges         :: Set NodeId                   -- ^ Bridge nodes (generated ones left out)
  , lgOverlay         :: ConversationOverlay          -- ^ Conversations recorded this session
  , lgHistory         :: Graph                        -- ^ 'lgGraph' plus the overlay
  , lgVersion         :: Int                          -- ^ Number of mutations applied
  , lgSelection       :: SelectionContext
    -- ^ Prepared context selection over 'lgGraph' (context-selection-performance);
    -- its derived structures are built on first use and shared by every call
  , lgHistorySelection :: SelectionContext
    -- ^ Prepared context selection over 'lgHistory'. Rebuilt wherever
    -- 'lgGraph', 'lgHistory', 'lgCommunities' or 'lgAnalysis' change
  , lgDiscussed       :: ~(Map.Map NodeId [Maybe UTCTime])
    -- ^ @'discussedTimes' 'lgOverlay'@ (conversation-reverse-index): per node
    -- referenced by a conversation, the capture times of the conversations
    -- referencing it. Built on first history-aware selection after the
    -- overlay changed
  }

-- | The discussed-node boost of history-aware selection over this state.
discussedBoost :: HistoryBoostConfig -> LiveGraph -> DiscussedBoost
discussedBoost cfg lg = DiscussedBoost cfg (lgDiscussed lg)

-- | A live state from a loaded graph and its precomputed structures.
mkLiveGraph :: Graph -> GraphIndex -> CachedFGL -> CommunityMap -> Map.Map CommunityId Text
            -> CohesionMap -> Analysis -> LiveGraph
mkLiveGraph g idx cfg commMap labels cohesion analysis = LiveGraph
  { lgGraph = g, lgIndex = idx, lgCachedFGL = cfg, lgCommunities = commMap
  , lgCommunityLabels = labels, lgCohesion = cohesion, lgAnalysis = analysis
  , lgNodeComm = nodeCommunityIndex commMap
  , lgBridges = Set.fromList (analysisBridges g analysis)
  , lgOverlay = emptyOverlay, lgHistory = g, lgVersion = 0
  , lgSelection = selection
    -- The history view is the code graph until a conversation is recorded
  , lgHistorySelection = selection
  , lgDiscussed = Map.empty }
  where
    selection = prepareSelection g commMap analysis

-- | Node → community; the lowest community id wins when a node is listed twice.
nodeCommunityIndex :: CommunityMap -> Map.Map NodeId CommunityId
nodeCommunityIndex commMap =
  Map.fromListWith min [ (nid, cid) | (cid, nids) <- Map.toList commMap, nid <- nids ]

-- | Whether a Cypher mutation changed nodes or relationships (as opposed to
-- properties only).
isStructuralMutation :: MutationSummary -> Bool
isStructuralMutation s =
  any (> 0) [ msNodesCreated s, msRelsCreated s, msRelsUpserted s
            , msNodesDeleted s, msRelsDeleted s ]

-- | The state after the code graph became @g'@ (mcp-mutable-graph-state D3).
-- The index is always rebuilt (labels may have changed). On a structural
-- change (@structural = True@) the FGL cache and the analysis are rebuilt as
-- well and node ids deleted from the graph are pruned from every community;
-- a property-only change keeps them. The history view is re-derived over the
-- new graph, and the version is bumped. The overlay, its reverse index and
-- 'lgDiscussed' are kept: they record what conversations referenced, so a
-- node deleted here keeps its discussions (it simply cannot be selected) and
-- a node re-created later is boosted and looked up again.
refreshDerived :: Bool -> Graph -> LiveGraph -> LiveGraph
refreshDerived structural g' lg =
  let deleted = Map.keysSet (gNodes (lgGraph lg)) `Set.difference` Map.keysSet (gNodes g')
      commMap' | Set.null deleted = lgCommunities lg
               | otherwise = Map.map (filter (`Set.notMember` deleted)) (lgCommunities lg)
      (cfg', analysis')
        | structural = (toCachedFGL g', analyze g' commMap' (lgCohesion lg))
        | otherwise  = (lgCachedFGL lg, (lgAnalysis lg) { analysisCommunities = commMap' })
      selection' = prepareSelection g' commMap' analysis'
  in lg { lgGraph = g'
        , lgIndex = buildIndexWithLabels g' commMap' (lgCommunityLabels lg)
        , lgCachedFGL = cfg'
        , lgCommunities = commMap'
        , lgAnalysis = analysis'
        , lgNodeComm = if Set.null deleted then lgNodeComm lg else nodeCommunityIndex commMap'
        , lgBridges = Set.fromList (analysisBridges g' analysis')
        , lgHistory = history'
        , lgVersion = lgVersion lg + 1
        , lgSelection = selection'
          -- Without conversations the history view is the code graph
          -- ('historyView' returns it unchanged): share its context
        , lgHistorySelection = if Map.null (coNodes (lgOverlay lg))
                                 then selection'
                                 else prepareSelection history' commMap' analysis'
        }
  where
    history' = historyView g' (lgOverlay lg)

-- | The state after a conversation was recorded: the overlay, community 0
-- and the history view change; the code graph and everything derived from
-- it do not (mcp-mutable-graph-state D2).
addConversationLive :: ConversationNode -> LiveGraph -> LiveGraph
addConversationLive conv lg =
  let (overlay', commMap') = addConversationToState conv (lgOverlay lg) (lgCommunities lg)
      analysis' = (lgAnalysis lg) { analysisCommunities = commMap' }
      history' = historyView (lgGraph lg) overlay'
  in lg { lgOverlay = overlay'
        , lgCommunities = commMap'
        , lgAnalysis = analysis'
        , lgNodeComm = Map.insertWith min (convId conv) chatCommunityId (lgNodeComm lg)
        , lgHistory = history'
        , lgVersion = lgVersion lg + 1
          -- The code graph is unchanged: keep its labels, timestamps and adjacency
        , lgSelection = withSelectionCommunities commMap' analysis' (lgSelection lg)
        , lgHistorySelection = prepareSelection history' commMap' analysis'
        , lgDiscussed = discussedTimes overlay'
        }

-- | What 'restoreConversations' did.
data RestoreSummary = RestoreSummary
  { rsRestored     :: Int  -- ^ Conversations added to the overlay
  , rsDroppedEdges :: Int  -- ^ References to node ids absent from the graph (no edge in the history view)
  } deriving (Eq, Show)

-- | The state with conversations from earlier sessions restored into the
-- overlay and community 0 (mcp-conversation-persistence): the same record as
-- a conversation added this session, its relevant-node list unchanged. As on
-- the in-session path, 'historyView' leaves out the edges to node ids absent
-- from the graph, so a node re-created later regains its edge; those
-- dangling references are only counted. The code graph and everything
-- derived from it are untouched, and so is the version: a restored state is
-- the session's initial state.
restoreConversations :: [ConversationNode] -> LiveGraph -> (LiveGraph, RestoreSummary)
restoreConversations convs lg =
  let convIds = Set.fromList (map convId convs)
      known nid = Map.member nid (gNodes (lgGraph lg)) || Set.member nid convIds
      dangling = length [ () | c <- convs, nid <- convRelevantNodes c, not (known nid) ]
      (overlay', commMap') = addConversationsToState convs (lgOverlay lg) (lgCommunities lg)
      analysis' = (lgAnalysis lg) { analysisCommunities = commMap' }
      history' = historyView (lgGraph lg) overlay'
      lg' | null convs = lg
          | otherwise = lg
              { lgOverlay = overlay'
              , lgCommunities = commMap'
              , lgAnalysis = analysis'
              , lgNodeComm = foldl (\m c -> Map.insertWith min (convId c) chatCommunityId m)
                                   (lgNodeComm lg) convs
              , lgHistory = history'
                -- The selection contexts follow the restored state, as in
                -- 'addConversationLive' (context-selection-performance).
              , lgSelection = withSelectionCommunities commMap' analysis' (lgSelection lg)
              , lgHistorySelection = prepareSelection history' commMap' analysis'
              , lgDiscussed = discussedTimes overlay'
              }
  in (lg', RestoreSummary { rsRestored = Map.size (coConversations overlay')
                                         - Map.size (coConversations (lgOverlay lg))
                          , rsDroppedEdges = dangling })
