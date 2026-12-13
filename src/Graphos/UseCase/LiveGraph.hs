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
--
-- The community map stays a partition of the code nodes across mutations
-- (mcp-graph-mutation-tools): 'refreshDerived' places every node created at
-- runtime by neighbour majority ("Graphos.Domain.Community.Runtime"),
-- re-evaluates runtime singletons and drops emptied communities, and
-- 'applyPartition' swaps in a full re-cluster with community 0 carried over.
module Graphos.UseCase.LiveGraph
  ( LiveGraph(..)
  , mkLiveGraph
  , refreshDerived
  , addConversationLive
  , restoreConversations
  , RestoreSummary(..)
  , applyPartition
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
import Graphos.Domain.Community.Runtime
  ( RuntimeAssignment(..), assignRuntimeNodes, pruneCommunities, stampCommunities )
import Graphos.Domain.Graph.Index (GraphIndex, buildIndexWithLabels)
import Graphos.Domain.Graph.Analysis (CachedFGL, toCachedFGL)
import Graphos.Domain.Graph.Mutation (MutationSummary(..))
import Graphos.Domain.Analysis (analyze, reanalyzeCommunities)
import Graphos.Domain.Context (ConversationNode(..), chatCommunityId)
import Graphos.Domain.Config.Temporal (HistoryBoostConfig)
import Graphos.UseCase.SelectContext
  ( SelectionContext, DiscussedBoost(..), analysisBridges, prepareSelection, withSelectionCommunities )
import Graphos.UseCase.Conversation (ConversationOverlay(..), emptyOverlay, LegacyRemap(..), remapLegacyReferences, addConversationToState, addConversationsToState, historyView, discussedTimes)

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
  , lgStructuralVersion :: Int
    -- ^ Number of structural mutations applied (nodes or relationships
    -- created or deleted): tells a background re-cluster how many
    -- mutations its snapshot missed
  , lgRuntimeCommunities :: Set CommunityId
    -- ^ Communities opened for nodes created at runtime (fresh ids, never
    -- 0) that still exist; a lone member of one is re-assigned once it
    -- gains a neighbour in another community
  , lgReclusters      :: Int
    -- ^ Number of re-cluster partitions applied ('applyPartition'); while
    -- 0, the communities are the loaded ones plus runtime assignments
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

-- | A live state from a loaded graph and its precomputed structures. Every
-- node listed in a community carries that community in its record
-- ('stampCommunities'), so @n.community@ and @get_node@ agree with
-- 'lgCommunities' (mcp-graph-mutation-tools).
mkLiveGraph :: Graph -> GraphIndex -> CachedFGL -> CommunityMap -> Map.Map CommunityId Text
            -> CohesionMap -> Analysis -> LiveGraph
mkLiveGraph g0 idx cfg commMap labels cohesion analysis = LiveGraph
  { lgGraph = g, lgIndex = idx, lgCachedFGL = cfg, lgCommunities = commMap
  , lgCommunityLabels = labels, lgCohesion = cohesion, lgAnalysis = analysis
  , lgNodeComm = nodeCommunityIndex commMap
  , lgBridges = Set.fromList (analysisBridges g analysis)
  , lgOverlay = emptyOverlay, lgHistory = g, lgVersion = 0
  , lgStructuralVersion = 0, lgRuntimeCommunities = Set.empty, lgReclusters = 0
  , lgSelection = selection
    -- The history view is the code graph until a conversation is recorded
  , lgHistorySelection = selection
  , lgDiscussed = Map.empty }
  where
    g = stampCommunities (nodeCommunityIndex commMap) g0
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
-- well and the structural version is bumped; a property-only change keeps
-- them. The community map follows the node set (mcp-graph-mutation-tools):
-- node ids deleted from the graph leave their community and an emptied
-- community is removed, every node created since @lg@ joins a community by
-- neighbour majority (a fresh one, never 0, when it has no neighbour in
-- one), and a lone node of a runtime community moves once it has a
-- neighbour elsewhere; every node placed or moved has its record stamped
-- with its community. A fresh community starts with cohesion 1.0. The
-- history view is re-derived over the new graph, and the version is bumped.
-- The overlay, its reverse index and 'lgDiscussed' are kept: they record
-- what conversations referenced, so a node deleted here keeps its
-- discussions (it simply cannot be selected) and a node re-created later is
-- boosted and looked up again.
refreshDerived :: Bool -> Graph -> LiveGraph -> LiveGraph
refreshDerived structural gMutated lg =
  let oldIds = Map.keysSet (gNodes (lgGraph lg))
      newIds = Map.keysSet (gNodes gMutated)
      deleted = oldIds `Set.difference` newIds
      created = Set.toAscList (newIds `Set.difference` oldIds)
      ra = assignRuntimeNodes gMutated (lgRuntimeCommunities lg) created
                              (pruneCommunities deleted (lgCommunities lg))
      g' = stampCommunities (raAssigned ra) gMutated
      commMap' = raCommunities ra
      communitiesChanged = not (Set.null deleted) || not (Map.null (raAssigned ra))
      cohesion'
        | communitiesChanged =
            Map.union (Map.fromSet (const 1.0) (raFresh ra))
                      (Map.restrictKeys (lgCohesion lg) (Map.keysSet commMap'))
        | otherwise = lgCohesion lg
      (cfg', analysis')
        | structural = (toCachedFGL g', analyze g' commMap' cohesion')
        | otherwise  = (lgCachedFGL lg, (lgAnalysis lg) { analysisCommunities = commMap' })
      selection' = prepareSelection g' commMap' analysis'
      history' = historyView g' (lgOverlay lg)
  in lg { lgGraph = g'
        , lgIndex = buildIndexWithLabels g' commMap' (lgCommunityLabels lg)
        , lgCachedFGL = cfg'
        , lgCommunities = commMap'
        , lgCohesion = cohesion'
        , lgAnalysis = analysis'
        , lgNodeComm = if communitiesChanged then nodeCommunityIndex commMap' else lgNodeComm lg
        , lgBridges = Set.fromList (analysisBridges g' analysis')
        , lgHistory = history'
        , lgVersion = lgVersion lg + 1
        , lgStructuralVersion = lgStructuralVersion lg + (if structural then 1 else 0)
        , lgRuntimeCommunities = raRuntime ra
        , lgSelection = selection'
          -- Without conversations the history view is the code graph
          -- ('historyView' returns it unchanged): share its context
        , lgHistorySelection = if Map.null (coNodes (lgOverlay lg))
                                 then selection'
                                 else prepareSelection history' commMap' analysis'
        }

-- | The state with a new partition of the code graph, computed by a full
-- re-cluster of an earlier snapshot of 'lgGraph' (mcp-graph-mutation-tools
-- D4). Only nodes of the current code graph are taken from @comm@ (nodes
-- deleted since the snapshot drop out, emptied communities with them), and
-- its communities are renumbered from 1 in id order, so no code node lands
-- in community 0. Nodes created since the snapshot are placed by the
-- runtime rule ('assignRuntimeNodes'), so a re-cluster overtaken by
-- mutations still publishes a partition of the current graph. Community 0
-- keeps its non-code members (the conversations), its cohesion and its
-- label; every other label is dropped (a re-clustered community has the
-- default label). Every node record is stamped with its new community.
-- The graph structure is unchanged, so the FGL cache and the
-- structure-only analysis are kept ('reanalyzeCommunities'): no FGL
-- conversion or Tarjan search runs. The overlay and the versions are
-- unchanged: a re-cluster is not a mutation.
applyPartition :: CommunityMap -> CohesionMap -> LiveGraph -> LiveGraph
applyPartition comm cohesion lg =
  let g0 = lgGraph lg
      code = gNodes g0
      codeComms = [ (c, ms) | (c, ms0) <- Map.toList comm
                            , let ms = filter (`Map.member` code) ms0, not (null ms) ]
      renumbered = zip [chatCommunityId + 1 ..] codeComms
      chat = filter (not . (`Map.member` code)) (Map.findWithDefault [] chatCommunityId (lgCommunities lg))
      partitioned = (if null chat then id else Map.insert chatCommunityId chat)
                      (Map.fromList [ (c', ms) | (c', (_, ms)) <- renumbered ])
      placed = Set.fromList (concatMap snd codeComms)
      missing = [ n | n <- Map.keys code, Set.notMember n placed ]
      ra = assignRuntimeNodes g0 Set.empty missing partitioned
      commMap' = raCommunities ra
      keep0 = Map.filterWithKey (\k _ -> k == chatCommunityId && not (null chat))
      cohesion' = Map.unions
        [ keep0 (lgCohesion lg)
        , Map.fromList [ (c', v) | (c', (c, _)) <- renumbered, Just v <- [Map.lookup c cohesion] ]
        , Map.fromSet (const 1.0) (raFresh ra) ]
      labels' = keep0 (lgCommunityLabels lg)
      nodeComm' = nodeCommunityIndex commMap'
      g = stampCommunities nodeComm' g0
      analysis' = reanalyzeCommunities g commMap' cohesion' (lgAnalysis lg)
      selection' = prepareSelection g commMap' analysis'
      history' = historyView g (lgOverlay lg)
  in lg { lgGraph = g
        , lgIndex = buildIndexWithLabels g commMap' labels'
        , lgCommunities = commMap'
        , lgCommunityLabels = labels'
        , lgCohesion = cohesion'
        , lgAnalysis = analysis'
        , lgNodeComm = nodeComm'
        , lgBridges = Set.fromList (analysisBridges g analysis')
        , lgHistory = history'
        , lgRuntimeCommunities = raRuntime ra
        , lgReclusters = lgReclusters lg + 1
          -- Node records changed (their community): prepare both contexts
          -- again; their derived structures are built on first use
        , lgSelection = selection'
        , lgHistorySelection = if Map.null (coNodes (lgOverlay lg))
                                 then selection'
                                 else prepareSelection history' commMap' analysis'
        }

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
  , rsRemappedLinks :: Int  -- ^ Old-scheme references pointed at the current node id (#362)
  , rsUnresolvedLegacyLinks :: Int  -- ^ Old-scheme references with no single current match, left as they are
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
restoreConversations convs0 lg =
  let -- References saved under the 16-bit id scheme are pointed at the
      -- current node when exactly one matches (#362); in memory only.
      (convs, legacy) = remapLegacyReferences
                          (Map.keysSet (gNodes (lgGraph lg)) `Set.union` Set.fromList (map convId convs0))
                          convs0
      convIds = Set.fromList (map convId convs)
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
                          , rsDroppedEdges = dangling
                          , rsRemappedLinks = lrRemapped legacy
                          , rsUnresolvedLegacyLinks = lrUnresolved legacy })
