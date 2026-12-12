{-# LANGUAGE StrictData #-}
-- | The live graph state of a long-running server (mcp-mutable-graph-state):
-- one immutable value holding the code graph, every structure derived from
-- it, and the session's conversation overlay. A mutation produces a whole new
-- value ('refreshDerived', 'addConversationLive'), so a reader holding one
-- value always sees a graph and an index, FGL cache, community map and
-- analysis that agree with each other.
module Graphos.UseCase.LiveGraph
  ( LiveGraph(..)
  , mkLiveGraph
  , refreshDerived
  , addConversationLive
  , restoreConversations
  , RestoreSummary(..)
  , isStructuralMutation
  , nodeCommunityIndex
  ) where

import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)

import Graphos.Domain.Types (NodeId, CommunityId, CommunityMap, CohesionMap, Analysis(..))
import Graphos.Domain.Graph (Graph, gNodes)
import Graphos.Domain.Graph.Index (GraphIndex, buildIndexWithLabels)
import Graphos.Domain.Graph.Analysis (CachedFGL, toCachedFGL)
import Graphos.Domain.Graph.Mutation (MutationSummary(..))
import Graphos.Domain.Analysis (analyze)
import Graphos.Domain.Context (ConversationNode(..), chatCommunityId)
import Graphos.UseCase.SelectContext (analysisBridges)
import Graphos.UseCase.Conversation (ConversationOverlay(..), emptyOverlay, addConversationToState, addConversationsToState, historyView)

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
  }

-- | A live state from a loaded graph and its precomputed structures.
mkLiveGraph :: Graph -> GraphIndex -> CachedFGL -> CommunityMap -> Map.Map CommunityId Text
            -> CohesionMap -> Analysis -> LiveGraph
mkLiveGraph g idx cfg commMap labels cohesion analysis = LiveGraph
  { lgGraph = g, lgIndex = idx, lgCachedFGL = cfg, lgCommunities = commMap
  , lgCommunityLabels = labels, lgCohesion = cohesion, lgAnalysis = analysis
  , lgNodeComm = nodeCommunityIndex commMap
  , lgBridges = Set.fromList (analysisBridges g analysis)
  , lgOverlay = emptyOverlay, lgHistory = g, lgVersion = 0 }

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
-- new graph, and the version is bumped.
refreshDerived :: Bool -> Graph -> LiveGraph -> LiveGraph
refreshDerived structural g' lg =
  let deleted = Map.keysSet (gNodes (lgGraph lg)) `Set.difference` Map.keysSet (gNodes g')
      commMap' | Set.null deleted = lgCommunities lg
               | otherwise = Map.map (filter (`Set.notMember` deleted)) (lgCommunities lg)
      (cfg', analysis')
        | structural = (toCachedFGL g', analyze g' commMap' (lgCohesion lg))
        | otherwise  = (lgCachedFGL lg, (lgAnalysis lg) { analysisCommunities = commMap' })
  in lg { lgGraph = g'
        , lgIndex = buildIndexWithLabels g' commMap' (lgCommunityLabels lg)
        , lgCachedFGL = cfg'
        , lgCommunities = commMap'
        , lgAnalysis = analysis'
        , lgNodeComm = if Set.null deleted then lgNodeComm lg else nodeCommunityIndex commMap'
        , lgBridges = Set.fromList (analysisBridges g' analysis')
        , lgHistory = historyView g' (lgOverlay lg)
        , lgVersion = lgVersion lg + 1
        }

-- | The state after a conversation was recorded: the overlay, community 0
-- and the history view change; the code graph and everything derived from
-- it do not (mcp-mutable-graph-state D2).
addConversationLive :: ConversationNode -> LiveGraph -> LiveGraph
addConversationLive conv lg =
  let (overlay', commMap') = addConversationToState conv (lgOverlay lg) (lgCommunities lg)
  in lg { lgOverlay = overlay'
        , lgCommunities = commMap'
        , lgAnalysis = (lgAnalysis lg) { analysisCommunities = commMap' }
        , lgNodeComm = Map.insertWith min (convId conv) chatCommunityId (lgNodeComm lg)
        , lgHistory = historyView (lgGraph lg) overlay'
        , lgVersion = lgVersion lg + 1
        }

-- | What 'restoreConversations' did.
data RestoreSummary = RestoreSummary
  { rsRestored     :: Int  -- ^ Conversations added to the overlay
  , rsDroppedEdges :: Int  -- ^ References to node ids absent from the graph
  } deriving (Eq, Show)

-- | The state with conversations from earlier sessions restored into the
-- overlay and community 0 (mcp-conversation-persistence): the same record as
-- a conversation added this session. A reference to a node id that is
-- neither in the code graph nor a restored conversation is dropped (the
-- graph was re-extracted since) and counted; the conversation itself is
-- kept. The code graph and everything derived from it are untouched, and so
-- is the version: a restored state is the session's initial state.
restoreConversations :: [ConversationNode] -> LiveGraph -> (LiveGraph, RestoreSummary)
restoreConversations convs lg =
  let known nid = Map.member nid (gNodes (lgGraph lg)) || Set.member nid convIds
      convIds = Set.fromList (map convId convs)
      prune c = c { convRelevantNodes = filter known (convRelevantNodes c) }
      pruned = map prune convs
      dropped = sum [ length (convRelevantNodes c) - length (convRelevantNodes p)
                    | (c, p) <- zip convs pruned ]
      (overlay', commMap') =
        addConversationsToState pruned (lgOverlay lg) (lgCommunities lg)
      lg' | null convs = lg
          | otherwise = lg
              { lgOverlay = overlay'
              , lgCommunities = commMap'
              , lgAnalysis = (lgAnalysis lg) { analysisCommunities = commMap' }
              , lgNodeComm = foldl (\m c -> Map.insertWith min (convId c) chatCommunityId m)
                                   (lgNodeComm lg) pruned
              , lgHistory = historyView (lgGraph lg) overlay'
              }
  in (lg', RestoreSummary { rsRestored = Map.size (coConversations overlay')
                                         - Map.size (coConversations (lgOverlay lg))
                          , rsDroppedEdges = dropped })
