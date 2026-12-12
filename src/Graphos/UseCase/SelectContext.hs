-- | Context selection engine — pure functions that select relevant subgraphs
-- for LLM consumption based on query terms and token budgets.
--
-- Strategies:
-- 1. Community-aware: find matching node → include its community + bridge nodes
-- 2. Relevance-weighted BFS: score nodes by query relevance, BFS within budget
-- 3. Path-based: find shortest path between two concepts, include path + neighbors
--
-- Recency weighting (temporal-context-scoring): the @...At@ entry points take
-- a 'Recency' — a 'TemporalConfig' and an explicit reference time — and
-- multiply the relevance of every node carrying a capture timestamp by its
-- recency boost ('Graphos.UseCase.Temporal'). Undated nodes keep a factor of
-- exactly 1.0, so code-only selection is unchanged; the entry points without
-- @At@ select with 'NoRecency'.
--
-- Discussed-node boost (conversation-reverse-index): with history included,
-- 'selectContextClassifiedWith' also multiplies the relevance of every node
-- referenced by past conversations by
-- @min cap (1 + weight * S)@, @S@ the sum of those conversations' recency
-- boosts ('discussedFactor'). The boost is an argument, not part of the
-- 'SelectionContext': a prepared context stays a function of its graph,
-- communities and analysis, and history-excluded selection never sees it.
--
-- Prepared selection (context-selection-performance): everything selection
-- reads that does not depend on the query — lowercased labels, capture
-- timestamps, node → community maps, bridges, community representatives, an
-- index-based adjacency for shortest paths — lives in a 'SelectionContext', built once per
-- graph state ('prepareSelection') and shared by every call. A call then
-- costs one pass over the precomputed labels plus work proportional to the
-- candidates it ranks, never a whole-graph rebuild. The graph-taking entry
-- points prepare a context per call and return exactly what they returned
-- before; the MCP server keeps a prepared context in its live state.
--
-- All functions are pure (no IO).
module Graphos.UseCase.SelectContext
  ( selectContext
  , selectContextWithHistory
  , selectContextWithHistoryAt
  , selectContextBounded
  , selectContextBoundedAt
    -- * Prepared selection
  , SelectionContext
  , prepareSelection
  , withSelectionCommunities
  , selectionGraph
  , selectionCommunities
  , selectionNodeCommunity
  , selectionShortestPath
  , selectContextPrepared
  , selectContextClassified
  , selectContextClassifiedWith
  , classifyComplexityPrepared
    -- * Recency
  , Recency(..)
  , recencyFactor
    -- * Discussed-node boost (conversation-reverse-index)
  , DiscussedBoost(..)
  , noDiscussedBoost
  , discussedFactor
    -- * Building blocks
  , classifyComplexity
  , computeBudget
  , relevanceScore
  , selectCommunityAware
  , selectRelevanceWeighted
  , selectPathBased
  , selectArchitectural
  , getNodeData
  , filterChatCommunity
  , analysisBridges
  ) where

import Control.Monad (foldM)
import Control.Monad.ST (ST, runST)
import Data.Containers.ListUtils (nubOrd)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Short (fromText, toText)
import Data.Ord (Down(..))
import Data.Time (UTCTime)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import qualified Data.Vector.Unboxed.Mutable as VUM

import Graphos.Domain.Types
  ( NodeId, Node(..), Edge(..), Confidence(..)
  , CommunityId, CommunityMap, FileType(..), Analysis(..), GodNode(..)
  )
import Graphos.Domain.Types.Node (nodeExtraCapturedAt)
import Graphos.Domain.Graph
  ( Graph, gNodes, gEdges, gDirected, neighbors, degree
  , isGeneratedOrVendoredNode
  )
import Graphos.Domain.Graph.Bounded (Capped(..), capList, boundedExpand)
import Graphos.Domain.Config.Temporal (TemporalConfig, HistoryBoostConfig(..), defaultHistoryBoostConfig)
import Graphos.UseCase.Temporal (nodeRecencyFactor, recencyBoost, ageHours, parseCaptureTimestamp)
import Graphos.Domain.Context
  ( QueryComplexity(..), ContextBudget(..), SelectedContext(..)
  , SelectionStrategy(..), budgetForComplexity, emptySelectedContext
  , chatCommunityId
  )

-- ───────────────────────────────────────────────
-- Main entry point
-- ───────────────────────────────────────────────

-- | Select context from a graph based on a query and budget.
-- Automatically classifies query complexity and chooses the best strategy.
-- Excludes chat history community (community 0) by default.
selectContext :: Graph -> CommunityMap -> Analysis -> Text -> ContextBudget -> SelectedContext
selectContext = selectContextWithHistory False

-- | Like selectContext but optionally includes chat history community.
--   When includeHistory is True, chat history nodes may appear in results.
selectContextWithHistory :: Bool -> Graph -> CommunityMap -> Analysis -> Text -> ContextBudget -> SelectedContext
selectContextWithHistory = selectContextWithHistoryAt NoRecency

-- | 'selectContextWithHistory' with recency weighting: dated nodes'
-- relevance is multiplied by their recency boost at the given reference time.
selectContextWithHistoryAt :: Recency -> Bool -> Graph -> CommunityMap -> Analysis -> Text -> ContextBudget
                           -> SelectedContext
selectContextWithHistoryAt recency includeHistory g commMap analysis query budget =
  fst (selectContextBoundedAt recency maxBound includeHistory g commMap analysis query budget)

-- | 'selectContextWithHistory' under a node expansion cap
-- (mcp-request-resilience): every strategy expands at most @cap@ candidate
-- nodes (community members, BFS neighbourhood, path neighbours, community
-- representatives) before ranking them, so a hub or a mega-community costs
-- bounded work. Returns the selection and how many candidate nodes the cap
-- left out (0 when nothing was cut).
selectContextBounded :: Int -> Bool -> Graph -> CommunityMap -> Analysis -> Text -> ContextBudget
                     -> (SelectedContext, Int)
selectContextBounded = selectContextBoundedAt NoRecency

-- | 'selectContextBounded' with recency weighting (temporal-context-scoring).
-- Every strategy multiplies a node's relevance by @'recencyFactor' recency g@;
-- with 'NoRecency', or on a graph without timestamps, the factor is 1.0 for
-- every node and the selection equals 'selectContextBounded'.
--
-- Prepares a 'SelectionContext' for this one call; a caller selecting
-- repeatedly over the same graph should prepare once and use
-- 'selectContextPrepared'.
selectContextBoundedAt :: Recency -> Int -> Bool -> Graph -> CommunityMap -> Analysis -> Text -> ContextBudget
                       -> (SelectedContext, Int)
selectContextBoundedAt recency cap includeHistory g commMap analysis =
  selectContextPrepared recency cap includeHistory (prepareSelection g commMap analysis)

-- | 'selectContextBoundedAt' over a prepared context: classify the query,
-- then run the strategy of its complexity class.
selectContextPrepared :: Recency -> Int -> Bool -> SelectionContext -> Text -> ContextBudget
                      -> (SelectedContext, Int)
selectContextPrepared recency cap includeHistory sctx query budget =
  snd (selectContextClassified recency cap includeHistory sctx query (const budget))

-- | Classify the query and select under the budget its class gets, matching
-- labels once for both (the MCP handler's path: classification picks the
-- budget, selection uses it).
selectContextClassified :: Recency -> Int -> Bool -> SelectionContext -> Text
                        -> (QueryComplexity -> ContextBudget)
                        -> (QueryComplexity, (SelectedContext, Int))
selectContextClassified = selectContextClassifiedWith noDiscussedBoost

-- | 'selectContextClassified' with a discussed-node boost, applied only
-- when history is included (@includeHistory = True@): a node's relevance
-- factor is its recency factor times its 'discussedFactor'. Without history,
-- or with 'noDiscussedBoost', the result equals 'selectContextClassified'.
selectContextClassifiedWith :: DiscussedBoost -> Recency -> Int -> Bool -> SelectionContext -> Text
                            -> (QueryComplexity -> ContextBudget)
                            -> (QueryComplexity, (SelectedContext, Int))
selectContextClassifiedWith boost recency cap includeHistory sctx query budgetFor =
  let q = prepareQuery sctx query
      complexity = classifyPrepared q
      budget = budgetFor complexity
      view = selectionView includeHistory sctx
      factor
        | includeHistory && not (Map.null (dbTimes boost)) = \nid ->
            preparedFactor recency sctx nid
              * maybe 1.0 (discussedFactor (dbConfig boost) recency) (Map.lookup nid (dbTimes boost))
        | otherwise = preparedFactor recency sctx
      result = case complexity of
        Focused       -> communityAware factor cap sctx view q budget
        ModuleLevel   -> communityAware factor cap sctx view q budget
        CrossModule   -> pathBased factor cap sctx view q budget
        Architectural -> architectural factor cap sctx view budget
        Exploratory   -> relevanceWeighted factor cap sctx view q budget
  in (complexity, result)

-- | Whether, and at which reference time, selection weights dated nodes by
-- recency.
data Recency
  = NoRecency                         -- ^ No weighting: every factor is 1.0
  | RecencyAt TemporalConfig UTCTime  -- ^ Weighting with this config at this reference time
  deriving (Eq, Show)

-- | The discussion history weighting history-aware selection: per node
-- referenced by past conversations, the capture times of those
-- conversations ('Nothing' when a timestamp does not parse).
data DiscussedBoost = DiscussedBoost
  { dbConfig :: HistoryBoostConfig
  , dbTimes  :: Map NodeId [Maybe UTCTime]
  } deriving (Eq, Show)

-- | No discussed node: every discussed factor is 1.0.
noDiscussedBoost :: DiscussedBoost
noDiscussedBoost = DiscussedBoost defaultHistoryBoostConfig Map.empty

-- | The discussed-node factor of a node referenced by conversations captured
-- at the given times: @min cap (1 + weight * S)@, @S@ the sum of their
-- recency boosts at the reference time. A conversation whose timestamp does
-- not parse, or any conversation under 'NoRecency', counts 1.0 (as an
-- undated node's recency factor). No conversation gives exactly 1.0.
discussedFactor :: HistoryBoostConfig -> Recency -> [Maybe UTCTime] -> Double
discussedFactor _ _ [] = 1.0
discussedFactor cfg recency times =
  min (hbCap cfg) (1 + hbWeight cfg * sum (map boostOf times))
  where
    boostOf (Just t) | RecencyAt tcfg now <- recency = recencyBoost tcfg (ageHours now t)
    boostOf _ = 1.0

-- | The relevance multiplier of a node: its recency boost when it is in the
-- graph and carries a parsable capture timestamp, exactly 1.0 otherwise.
recencyFactor :: Recency -> Graph -> NodeId -> Double
recencyFactor NoRecency _ _ = 1.0
recencyFactor (RecencyAt cfg now) g nid =
  maybe 1.0 (nodeRecencyFactor cfg now) (Map.lookup nid (gNodes g))

-- | 'recencyFactor' from the prepared capture timestamps: the same value,
-- without re-reading and re-parsing a node's timestamp per call.
preparedFactor :: Recency -> SelectionContext -> NodeId -> Double
preparedFactor NoRecency _ _ = 1.0
preparedFactor (RecencyAt cfg now) sctx nid =
  maybe 1.0 (recencyBoost cfg . ageHours now) (Map.lookup nid (scxCapturedAt sctx))

-- | Remove the chat history community (community 0) from a CommunityMap.
--   Use this to prevent chat nodes from polluting code-based context selection.
filterChatCommunity :: CommunityMap -> CommunityMap
filterChatCommunity = Map.delete chatCommunityId

-- ───────────────────────────────────────────────
-- Prepared selection context
-- ───────────────────────────────────────────────

-- | Everything selection reads that does not depend on the query, derived
-- once from a graph, its communities (chat community 0 included) and its
-- analysis. Every derived field is lazy: it is built on first use and then
-- shared by every call on the same context, so a field no strategy needs
-- costs nothing.
data SelectionContext = SelectionContext
  { scxGraph        :: Graph
  , scxCommunities  :: CommunityMap
  , scxAnalysis     :: Analysis
  , scxSucc         :: V.Vector (VU.Vector Int)
    -- ^ Successors of each node (by position in 'gNodes'), ascending: the
    -- adjacency 'Graphos.Domain.Graph.Analysis.toCachedFGL' builds from
    -- 'gEdges' (both directions on an undirected graph), for shortest paths
  , scxLabels       :: Map NodeId Text
    -- ^ Lowercased node labels, in node id order
  , scxCapturedAt   :: Map NodeId UTCTime
    -- ^ Parsed capture timestamps of the dated nodes
  , scxBridges      :: [NodeId]
    -- ^ 'analysisBridges' (ascending, generated/vendored nodes left out)
  , scxBridgeSet    :: Set NodeId
  , scxNodeComms    :: Map NodeId (Set CommunityId)
    -- ^ Every community listing a node
  , scxAll          :: CommunityView
    -- ^ Community-derived data with the chat community (include_history)
  , scxCode         :: CommunityView
    -- ^ The same without the chat community (the default)
  }

-- | Community-derived data for one community map (with or without the chat
-- community).
data CommunityView = CommunityView
  { cvCommunities :: CommunityMap
  , cvNodeComm    :: Map NodeId CommunityId
    -- ^ Node → community; a node listed in several communities maps to the
    -- last one in key order
  , cvLabels      :: Map CommunityId Text
    -- ^ The placeholder label of every community
  , cvArchCands   :: [NodeId]
    -- ^ Architectural candidates: top god nodes, top bridges and one
    -- representative per community, deduplicated in ascending id order
  , cvChat        :: Bool
    -- ^ Whether the chat community is part of the view
  }

-- | Prepare a selection context. Nothing is computed until a call needs it.
prepareSelection :: Graph -> CommunityMap -> Analysis -> SelectionContext
prepareSelection g commMap analysis =
  withSelectionCommunities commMap analysis SelectionContext
    { scxGraph = g
    , scxCommunities = commMap
    , scxAnalysis = analysis
    , scxSucc = successorTable g
    , scxLabels = Map.map (T.toLower . toText . nodeLabel) (gNodes g)
    , scxCapturedAt = Map.mapMaybe (\n -> nodeExtraCapturedAt n >>= parseCaptureTimestamp) (gNodes g)
    , scxBridges = []
    , scxBridgeSet = Set.empty
    , scxNodeComms = Map.empty
    , scxAll = emptyView
    , scxCode = emptyView
    }
  where
    emptyView = CommunityView Map.empty Map.empty Map.empty [] False

-- | The same context over new communities and analysis of the same graph:
-- graph-derived data (labels, timestamps, adjacency) is kept, community- and
-- analysis-derived data is rebuilt (lazily).
withSelectionCommunities :: CommunityMap -> Analysis -> SelectionContext -> SelectionContext
withSelectionCommunities commMap analysis sctx =
  let g = scxGraph sctx
      bridges = analysisBridges g analysis
      reps = communityRepresentatives g commMap
      godIds = map gnId (take 10 (analysisGodNodes analysis))
      mkView chat cm reps' = CommunityView
        { cvCommunities = cm
        , cvNodeComm = nodeCommunityMap cm
        , cvLabels = Map.mapWithKey (\cid _ -> communityLabel cid) cm
        , cvArchCands = Set.toList (Set.fromList (godIds ++ take 10 bridges ++ reps'))
        , cvChat = chat
        }
  in sctx
       { scxCommunities = commMap
       , scxAnalysis = analysis
       , scxBridges = bridges
       , scxBridgeSet = Set.fromList bridges
       , scxNodeComms = Map.fromListWith Set.union
           [ (nid, Set.singleton cid) | (cid, nids) <- Map.toList commMap, nid <- nids ]
       , scxAll = mkView True commMap (map snd reps)
       , scxCode = mkView False (filterChatCommunity commMap)
                     [ r | (cid, r) <- reps, cid /= chatCommunityId ]
       }

-- | The graph a context selects from.
selectionGraph :: SelectionContext -> Graph
selectionGraph = scxGraph

-- | The communities of a context, chat community included.
selectionCommunities :: SelectionContext -> CommunityMap
selectionCommunities = scxCommunities

-- | Node → community over every community (chat included); a node listed in
-- several communities maps to the last one in key order.
selectionNodeCommunity :: SelectionContext -> Map NodeId CommunityId
selectionNodeCommunity = cvNodeComm . scxAll

selectionView :: Bool -> SelectionContext -> CommunityView
selectionView includeHistory sctx = if includeHistory then scxAll sctx else scxCode sctx

-- | The communities of a view listing a node, ascending.
communitiesOf :: SelectionContext -> CommunityView -> NodeId -> [CommunityId]
communitiesOf sctx view nid =
  [ cid | cid <- maybe [] Set.toAscList (Map.lookup nid (scxNodeComms sctx))
        , cvChat view || cid /= chatCommunityId ]

-- | Per community (ascending id), its highest-degree member, the first in
-- stored order on ties; empty communities have none.
communityRepresentatives :: Graph -> CommunityMap -> [(CommunityId, NodeId)]
communityRepresentatives g commMap =
  [ (cid, best) | (cid, m : ms) <- Map.toList commMap
                , let best = fst (foldl' pick (m, degree g m) ms) ]
  where
    pick (b, d) x = let dx = degree g x in if dx > d then (x, dx) else (b, d)

communityLabel :: CommunityId -> Text
communityLabel cid = T.pack ("Community " ++ show cid)

-- ───────────────────────────────────────────────
-- Query complexity classification
-- ───────────────────────────────────────────────

-- | A query with its terms and the nodes whose label matches at least one
-- term (ascending id, with the number of matching terms).
data PreparedQuery = PreparedQuery
  { pqText    :: Text
  , pqTerms   :: [Text]
  , pqMatches :: [(NodeId, Int)]
  }

queryTerms :: Text -> [Text]
queryTerms query = filter ((> 2) . T.length) (T.words (T.toLower query))

prepareQuery :: SelectionContext -> Text -> PreparedQuery
prepareQuery sctx query =
  let terms = queryTerms query
  in PreparedQuery
       { pqText = query
       , pqTerms = terms
       , pqMatches = [ (nid, m) | (nid, lbl) <- Map.toList (scxLabels sctx)
                                , let m = countMatches terms lbl, m > 0 ]
       }

-- | Classify a query's complexity based on heuristic analysis.
--   - Few matches, specific terms → Focused
--   - Multiple matches in one area → ModuleLevel
--   - Terms spanning different areas → CrossModule
--   - "overview"/"architecture"/"how does X work" → Architectural
--   - Broad/vague → Exploratory
classifyComplexity :: Text -> Graph -> QueryComplexity
classifyComplexity query g =
  let terms = queryTerms query
      matchCount = length [ () | n <- Map.elems (gNodes g)
                               , any (`T.isInfixOf` T.toLower (toText (nodeLabel n))) terms ]
  in classifyCounts query terms matchCount

-- | 'classifyComplexity' over a prepared context's lowercased labels.
classifyComplexityPrepared :: Text -> SelectionContext -> QueryComplexity
classifyComplexityPrepared query sctx = classifyPrepared (prepareQuery sctx query)

classifyPrepared :: PreparedQuery -> QueryComplexity
classifyPrepared q = classifyCounts (pqText q) (pqTerms q) (length (pqMatches q))

classifyCounts :: Text -> [Text] -> Int -> QueryComplexity
classifyCounts query terms matchCount =
  let lower = T.toLower query
      -- Check for architectural keywords
      archKeywords = ["overview", "architecture", "structure", "how does"
                     , "how do", "explain", "describe", "design", "module"]
      isArchitectural = any (`T.isInfixOf` lower) archKeywords
      -- Check if matches span multiple communities (using matchCount)
      isBroad = matchCount > 15 || length terms > 5
  in case () of
       _ | isArchitectural -> Architectural
         | length terms <= 1 && matchCount <= 3 -> Focused
         | matchCount <= 10 -> ModuleLevel
         | isBroad          -> Exploratory
         | otherwise        -> CrossModule

-- | Compute budget for a given complexity level.
-- Delegates to Domain.Context.budgetForComplexity.
computeBudget :: QueryComplexity -> Int -> ContextBudget
computeBudget = budgetForComplexity

-- | The bridge (articulation) nodes, in ascending id order, read from the
-- precomputed 'analysisArticulation' instead of a per-call Tarjan pass over
-- the whole graph (mcp-request-resilience). Generated/vendored nodes are
-- left out, as 'Graphos.Domain.Graph.articulationPoints' does.
analysisBridges :: Graph -> Analysis -> [NodeId]
analysisBridges g analysis =
  [ b | b <- Set.toAscList (Set.fromList (analysisArticulation analysis))
      , maybe True (not . isGeneratedOrVendoredNode) (Map.lookup b (gNodes g)) ]

-- | The edges of one source node, in key order: @gEdges@ is keyed by
-- @(source, target)@, so they are a contiguous key range (O(log E + k)).
outgoingEdges :: Graph -> NodeId -> Map (NodeId, NodeId) Edge
outgoingEdges g nid =
  Map.takeWhileAntitone ((== nid) . fst) (Map.dropWhileAntitone ((< nid) . fst) (gEdges g))

-- | Edges whose both endpoints are in the selected set, in key order: the
-- outgoing key range of each selected source, ascending (the order of a
-- scan of the whole edge map, at the cost of the selected nodes' edges).
edgesWithin :: Graph -> Set NodeId -> [Edge]
edgesWithin g selectedSet =
  [ e | s <- Set.toAscList selectedSet
      , ((_, t), e) <- Map.toAscList (outgoingEdges g s)
      , t `Set.member` selectedSet ]

-- | The nodes of a selection with their data, in selection order.
selectedNodes :: Graph -> [NodeId] -> [(NodeId, Node)]
selectedNodes g nids = [ (nid, n) | nid <- nids, Just n <- [Map.lookup nid (gNodes g)] ]

-- | The god nodes of the analysis that are in the selection.
selectedGods :: Analysis -> Set NodeId -> [(NodeId, Int)]
selectedGods analysis selectedSet =
  [ (gnId gn, gnEdges gn) | gn <- analysisGodNodes analysis, gnId gn `Set.member` selectedSet ]

-- | The communities (and their labels) of a view holding a selected node.
selectedCommunities :: CommunityView -> [NodeId] -> (CommunityMap, Map CommunityId Text)
selectedCommunities view nids =
  let relCommIds = nubOrd [ cid | nid <- nids, Just cid <- [Map.lookup nid (cvNodeComm view)] ]
      relCommSet = Set.fromList relCommIds
  in ( Map.restrictKeys (cvCommunities view) relCommSet
     , Map.fromList [ (cid, communityLabel cid) | cid <- relCommIds ] )

-- ───────────────────────────────────────────────
-- Strategy 1: Community-aware selection
-- ───────────────────────────────────────────────

-- | Select context by finding the best matching node, including its community,
-- bridge nodes connecting to adjacent communities, and hub nodes.
selectCommunityAware :: Graph -> CommunityMap -> Analysis -> Text -> ContextBudget -> SelectedContext
selectCommunityAware g commMap analysis query budget =
  let sctx = prepareSelection g commMap analysis
  in fst (communityAware (const 1.0) maxBound sctx (scxAll sctx) (prepareQuery sctx query) budget)

communityAware :: (NodeId -> Double) -> Int -> SelectionContext -> CommunityView -> PreparedQuery -> ContextBudget
               -> (SelectedContext, Int)
communityAware factor cap sctx view q budget =
  let g = scxGraph sctx
      analysis = scxAnalysis sctx
      commMap = cvCommunities view
      terms = pqTerms q
      -- Find best matching nodes (match score weighted by recency)
      scored = rankMatches factor q
      startNodes = take 5 [nid | (nid, _) <- scored]
  in case startNodes of
       [] -> (emptySelectedContext budget, 0)
       (best:_) ->
         let -- The communities listing the best match
              commIds = communitiesOf sctx view best
              -- Get members of those communities
              commMembers = nubOrd $ concat [Map.findWithDefault [] cid commMap | cid <- commIds]
              memberSet = Set.fromList commMembers
              -- Bridges inside the relevant communities (a bridge in one of
              -- commIds is by definition one of their members)
              relevantBridges = Set.toAscList (Set.intersection (scxBridgeSet sctx) memberSet)
              -- Candidate pool under the expansion cap: the best match first,
              -- then the community members in stored order (no unconditional
              -- god-node force-inclusion). A best match listed in no
              -- community at all (e.g. a node created by cypher_mutate) is
              -- selected alone rather than yielding an empty selection; one
              -- listed only in a community the view leaves out (the chat
              -- community without history) still selects nothing.
              unlisted = Map.notMember best (scxNodeComms sctx)
              pool = capList cap (if null commMembers && not unlisted then [] else nubOrd (best : commMembers))
              -- Apply node budget (ties keep ascending id order)
              nodesInBudget = take (cbMaxNodes budget)
                            $ sortOn (\nid -> Down $ relevanceIn sctx terms nid * factor nid)
                            $ Set.toAscList (Set.fromList (cappedItems pool))
              selectedSet = Set.fromList nodesInBudget
              edgesInBudget = take (cbMaxEdges budget) (edgesWithin g selectedSet)
              commIdSet = Set.fromList commIds
          in ( SelectedContext
                { scNodes           = selectedNodes g nodesInBudget
                , scEdges           = edgesInBudget
                , scCommunities     = Map.restrictKeys commMap commIdSet
                , scCommunityLabels = Map.fromList [ (cid, communityLabel cid) | cid <- commIds]
                , scBridgeNodes     = relevantBridges
                , scGodNodes        = selectedGods analysis selectedSet
                , scStrategy        = CommunityAware
                , scBudget          = budget
                , scMatchScore      = fromIntegral $ sum [s | (_, s) <- take 3 scored]
                }
             , cappedOmitted pool )

-- ───────────────────────────────────────────────
-- Strategy 2: Relevance-weighted BFS
-- ───────────────────────────────────────────────

-- | Select context by scoring nodes on relevance and doing BFS within budget.
selectRelevanceWeighted :: Graph -> CommunityMap -> Analysis -> Text -> ContextBudget -> SelectedContext
selectRelevanceWeighted g commMap analysis query budget =
  let sctx = prepareSelection g commMap analysis
  in fst (relevanceWeighted (const 1.0) maxBound sctx (scxAll sctx) (prepareQuery sctx query) budget)

relevanceWeighted :: (NodeId -> Double) -> Int -> SelectionContext -> CommunityView -> PreparedQuery -> ContextBudget
                  -> (SelectedContext, Int)
relevanceWeighted factor cap sctx view q budget =
  let g = scxGraph sctx
      terms = pqTerms q
      -- Find matching start nodes (the match score is already known)
      scored = sortOn (\(_, s) -> Down s)
                [ (nid, relevanceWithMatch g nid m * factor nid) | (nid, m) <- pqMatches q ]
      startNodes = take 3 [nid | (nid, _) <- scored]
      -- BFS from the start nodes, collect nodes within depth limit
      bfsDepth = case cbComplexity budget of
        Focused       -> 2
        ModuleLevel   -> 3
        CrossModule   -> 4
        Architectural -> 3
        Exploratory   -> 3
      visited = boundedExpand cap bfsDepth g startNodes
      -- Score all visited nodes by relevance (ties keep ascending id order)
      scoredNodes = sortOn (\(_, s) -> Down s)
                     [(nid, relevanceIn sctx terms nid * factor nid)
                     | nid <- Set.toAscList (Set.fromList (cappedItems visited))]
      -- Take top-N within node budget
      nodesInBudget = take (cbMaxNodes budget) [nid | (nid, _) <- scoredNodes]
      selectedSet = Set.fromList nodesInBudget
      edgesInBudget = take (cbMaxEdges budget) (edgesWithin g selectedSet)
      -- Find relevant communities
      (relComms, relLabels) = selectedCommunities view nodesInBudget
  in ( SelectedContext
        { scNodes           = selectedNodes g nodesInBudget
        , scEdges           = edgesInBudget
        , scCommunities     = relComms
        , scCommunityLabels = relLabels
        , scBridgeNodes     = filter (`Set.member` scxBridgeSet sctx) nodesInBudget
        , scGodNodes        = selectedGods (scxAnalysis sctx) selectedSet
        , scStrategy        = RelevanceWeightedBFS
        , scBudget          = budget
        , scMatchScore      = sum [s | (_, s) <- take 3 scoredNodes]
        }
     , cappedOmitted visited )

-- ───────────────────────────────────────────────
-- Strategy 3: Path-based selection
-- ───────────────────────────────────────────────

-- | Select context by finding the shortest path between two concepts
-- and including all nodes along the path plus their immediate neighbors.
selectPathBased :: Graph -> CommunityMap -> Analysis -> Text -> ContextBudget -> SelectedContext
selectPathBased g commMap analysis query budget =
  let sctx = prepareSelection g commMap analysis
  in fst (pathBased (const 1.0) maxBound sctx (scxAll sctx) (prepareQuery sctx query) budget)

pathBased :: (NodeId -> Double) -> Int -> SelectionContext -> CommunityView -> PreparedQuery -> ContextBudget
          -> (SelectedContext, Int)
pathBased factor cap sctx view q budget =
  let g = scxGraph sctx
      terms = pqTerms q
      -- Find best matching nodes (we need at least 2 for a path)
      scored = rankMatches factor q
      startNodes = [nid | (nid, _) <- take 5 scored]
  in case startNodes of
       [] -> (emptySelectedContext budget, 0)
       [_] -> -- Only one match, fall back to community-aware
         communityAware factor cap sctx view q budget
       (from:to:_) -> -- Path between top 2 matches
          case selectionShortestPath sctx from to of
            Nothing -> communityAware factor cap sctx view q budget
            Just path ->
              let -- The path, then the immediate neighbours of its nodes,
                  -- under the expansion cap
                  candidates = capList cap $ nubOrd $
                    path ++ concat [Set.toAscList (neighbors g nid) | nid <- path]
                  -- Score by relevance (ties keep ascending id order) and
                  -- take within budget
                  scoredNodes = sortOn (\nid -> Down $ relevanceIn sctx terms nid * factor nid)
                                (Set.toAscList (Set.fromList (cappedItems candidates)))
                  nodesInBudget = take (cbMaxNodes budget) scoredNodes
                  selectedSet = Set.fromList nodesInBudget
                  edgesInBudget = take (cbMaxEdges budget) (edgesWithin g selectedSet)
                  -- Find relevant communities
                  (relComms, relLabels) = selectedCommunities view nodesInBudget
              in ( SelectedContext
                    { scNodes           = selectedNodes g nodesInBudget
                    , scEdges           = edgesInBudget
                    , scCommunities     = relComms
                    , scCommunityLabels = relLabels
                    , scBridgeNodes     = filter (`Set.member` scxBridgeSet sctx) path
                    , scGodNodes        = selectedGods (scxAnalysis sctx) selectedSet
                    , scStrategy        = PathBased
                    , scBudget          = budget
                    , scMatchScore      = fromIntegral $ sum [s | (_, s) <- take 3 scored]
                    }
                 , cappedOmitted candidates )

-- ───────────────────────────────────────────────
-- Strategy 4: Architectural overview
-- ───────────────────────────────────────────────

-- | Select context for architectural understanding.
-- Focuses on god nodes, bridge nodes, and community structure.
selectArchitectural :: Graph -> CommunityMap -> Analysis -> ContextBudget -> SelectedContext
selectArchitectural g commMap analysis budget =
  let sctx = prepareSelection g commMap analysis
  in fst (architectural (const 1.0) maxBound sctx (scxAll sctx) budget)

architectural :: (NodeId -> Double) -> Int -> SelectionContext -> CommunityView -> ContextBudget
              -> (SelectedContext, Int)
architectural factor cap sctx view budget =
  let g = scxGraph sctx
      analysis = scxAnalysis sctx
      -- Key architectural nodes: god nodes + articulation points
      godIds = map gnId (take 10 (analysisGodNodes analysis))
      bridges = take 10 (scxBridges sctx)
      -- God nodes, bridges and one representative node per community
      -- (highest degree), prepared once; combined under the expansion cap
      candidates = capList cap (cvArchCands view)
      -- Recency only reorders dated candidates (a stable sort: with every
      -- factor 1.0 the order is unchanged)
      nodesInBudget = take (cbMaxNodes budget)
                    $ sortOn (Down . factor) (cappedItems candidates)
      edgesInBudget = take (cbMaxEdges budget) (edgesWithin g (Set.fromList nodesInBudget))
  in ( SelectedContext
        { scNodes           = selectedNodes g nodesInBudget
        , scEdges           = edgesInBudget
          -- All communities are relevant for architectural view
        , scCommunities     = cvCommunities view
        , scCommunityLabels = cvLabels view
        , scBridgeNodes     = bridges
        , scGodNodes         = [(gnId gn, gnEdges gn) | gn <- take 10 (analysisGodNodes analysis)]
        , scStrategy        = CommunityAware
        , scBudget          = budget
        , scMatchScore      = fromIntegral (length godIds + length bridges)
        }
     , cappedOmitted candidates )

-- ───────────────────────────────────────────────
-- Shortest path
-- ───────────────────────────────────────────────

-- | Successor lists by node position in 'gNodes' (ascending id), each
-- ascending and without duplicates, built from 'gEdges' exactly as
-- 'Graphos.Domain.Graph.Analysis.toCachedFGL' embeds them: every edge, plus
-- its reverse on an undirected graph.
successorTable :: Graph -> V.Vector (VU.Vector Int)
successorTable g =
  let nodes = gNodes g
      n = Map.size nodes
      idx nid = Map.lookupIndex nid nodes
      arcs = [ arc
             | (s, t) <- Map.keys (gEdges g)
             , Just i <- [idx s], Just j <- [idx t]
             , arc <- if gDirected g || i == j then [(i, j)] else [(i, j), (j, i)] ]
  in V.map (VU.fromList . Set.toAscList . Set.fromList)
       (V.accum (flip (:)) (V.replicate n []) arcs)

-- | The shortest path between two nodes, as
-- 'Graphos.Domain.Graph.shortestPath' returns it (fgl's @esp@ over
-- 'toCachedFGL'): a breadth-first search from @from@ that visits successors
-- in ascending id order, where a node's predecessor on the path is the first
-- visited node that reaches it. Runs over the prepared successor table with
-- an unboxed visited array instead of converting the graph to FGL and
-- decomposing it node by node.
selectionShortestPath :: SelectionContext -> NodeId -> NodeId -> Maybe [NodeId]
selectionShortestPath sctx from to =
  let nodes = gNodes (scxGraph sctx)
  in case (Map.lookupIndex from nodes, Map.lookupIndex to nodes) of
       (Just s, Just t)
         | s == t -> Just [from]
         | otherwise ->
             fmap (map (fst . (`Map.elemAt` nodes))) (bfsPath (scxSucc sctx) s t)
       _ -> Nothing

-- | Breadth-first path from @s@ to @t@ (@s /= t@) over a successor table.
bfsPath :: V.Vector (VU.Vector Int) -> Int -> Int -> Maybe [Int]
bfsPath succs s t = runST $ do
  parent <- VUM.replicate (V.length succs) (-1)
  VUM.write parent s s
  found <- search parent [s] []
  if found then Just <$> walk parent t [] else pure Nothing
  where
    -- Level by level: the current frontier in visiting order, the next
    -- level accumulated in reverse.
    search :: VUM.MVector st Int -> [Int] -> [Int] -> ST st Bool
    search _ [] [] = pure False
    search parent [] next = search parent (reverse next) []
    search parent (u : frontier) next = do
      (hit, next') <- foldM (visit parent u) (False, next) (VU.toList (succs V.! u))
      if hit then pure True else search parent frontier next'
    visit parent u (hit, next) v
      | hit = pure (True, next)
      | otherwise = do
          p <- VUM.read parent v
          if p /= -1
            then pure (False, next)
            else do
              VUM.write parent v u
              pure (v == t, v : next)
    walk parent v acc
      | v == s = pure (s : acc)
      | otherwise = do
          p <- VUM.read parent v
          walk parent p (v : acc)

-- ───────────────────────────────────────────────
-- Scoring helpers
-- ───────────────────────────────────────────────

-- | Score a node's relevance to the query terms.
-- Considers: label match, community membership, confidence, degree, bridge/god status.
relevanceScore :: NodeId -> Graph -> [Text] -> Double
relevanceScore nid g terms = relevanceWithMatch g nid (matchScore (getNodeData nid g) terms)

-- | 'relevanceScore' reading the prepared lowercased label (a node missing
-- from the graph scores as 'getNodeData''s @unknown@ placeholder).
relevanceIn :: SelectionContext -> [Text] -> NodeId -> Double
relevanceIn sctx terms nid =
  relevanceWithMatch (scxGraph sctx) nid
    (countMatches terms (Map.findWithDefault "unknown" nid (scxLabels sctx)))

-- | Relevance from a known label match score: the match score, a boost for
-- high-degree nodes and half the confidence of each outgoing edge.
relevanceWithMatch :: Graph -> NodeId -> Int -> Double
relevanceWithMatch g nid m =
  let nodeLabelScore = fromIntegral m
      -- Boost for high-degree nodes
      degBoost = if degree g nid > 10 then 1.0 else 0.0
      -- Boost for edges with high confidence (outgoing edges only)
      edgeBoost = sum [let Confidence d = edgeConfidence e in d * 0.5
                      | e <- Map.elems (outgoingEdges g nid)]
  in nodeLabelScore + degBoost + edgeBoost

-- | Nodes whose label matches at least one term, best first by match score
-- times recency factor (ties keep ascending id order), each with its raw
-- match score. With every factor 1.0 the order is that of the raw score.
rankMatches :: (NodeId -> Double) -> PreparedQuery -> [(NodeId, Int)]
rankMatches factor q =
  [ (nid, m)
  | (nid, m, _) <- sortOn (\(_, _, w) -> Down w)
                     [ (nid', m', fromIntegral m' * factor nid') | (nid', m') <- pqMatches q ]
  ]

-- | Score a node's label against query terms (integer version for sorting)
matchScore :: Node -> [Text] -> Int
matchScore node terms = countMatches terms (T.toLower (toText (nodeLabel node)))

-- | How many terms occur in a lowercased label.
countMatches :: [Text] -> Text -> Int
countMatches terms lower = length (filter (`T.isInfixOf` lower) terms)

-- | Get node data by NodeId, defaulting to unknown
getNodeData :: NodeId -> Graph -> Node
getNodeData nid g = Map.findWithDefault unknownNode nid (gNodes g)
  where
    unknownNode = Node
      { nodeId           = nid
      , nodeLabel        = fromText "unknown"
      , nodeFileType     = CodeFile
      , nodeSourceFile   = fromText ""
      , nodeSource       = Nothing
      , nodeLineStart    = Nothing
      , nodeCommunityId  = Nothing
      , nodeDegree       = Nothing
      , nodeIsBridge     = Nothing
      , nodeExtra        = Nothing
      , nodeLineEnd      = Nothing
      , nodeKind         = Nothing
      , nodeSignature    = Nothing
      , nodePresentBits  = 0
      }

-- | Build a reverse map: NodeId → CommunityId (a node listed in several
-- communities maps to the last one in key order)
nodeCommunityMap :: CommunityMap -> Map NodeId CommunityId
nodeCommunityMap commMap = Map.fromList [(nid, cid) | (cid, nids) <- Map.toList commMap, nid <- nids]
