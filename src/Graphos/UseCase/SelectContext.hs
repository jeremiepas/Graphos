-- | Context selection engine — pure functions that select relevant subgraphs
-- for LLM consumption based on query terms and token budgets.
--
-- Strategies:
-- 1. Community-aware: find matching node → include its community + bridge nodes
-- 2. Relevance-weighted BFS: score nodes by query relevance, BFS within budget
-- 3. Path-based: find shortest path between two concepts, include path + neighbors
--
-- All functions are pure (no IO).
module Graphos.UseCase.SelectContext
  ( selectContext
  , selectContextWithHistory
  , selectContextBounded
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

import Data.Containers.ListUtils (nubOrd)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Short (fromText, toText)
import Data.Ord (Down(..))

import Graphos.Domain.Types
  ( NodeId, Node(..), Edge(..), Confidence(..)
  , CommunityId, CommunityMap, FileType(..), Analysis(..), GodNode(..)
  )
import Graphos.Domain.Graph
  ( Graph, gNodes, gEdges, neighbors, degree, shortestPath
  , isGeneratedOrVendoredNode
  )
import Graphos.Domain.Graph.Bounded (Capped(..), capList, boundedExpand)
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
selectContextWithHistory includeHistory g commMap analysis query budget =
  fst (selectContextBounded maxBound includeHistory g commMap analysis query budget)

-- | 'selectContextWithHistory' under a node expansion cap
-- (mcp-request-resilience): every strategy expands at most @cap@ candidate
-- nodes (community members, BFS neighbourhood, path neighbours, community
-- representatives) before ranking them, so a hub or a mega-community costs
-- bounded work. Returns the selection and how many candidate nodes the cap
-- left out (0 when nothing was cut).
selectContextBounded :: Int -> Bool -> Graph -> CommunityMap -> Analysis -> Text -> ContextBudget
                     -> (SelectedContext, Int)
selectContextBounded cap includeHistory g commMap analysis query budget =
  let effectiveCommMap = if includeHistory then commMap else filterChatCommunity commMap
  in case classifyComplexity query g of
     Focused ->
       communityAware cap g effectiveCommMap analysis query budget
     ModuleLevel ->
       communityAware cap g effectiveCommMap analysis query budget
     CrossModule ->
       pathBased cap g effectiveCommMap analysis query budget
     Architectural ->
       architectural cap g effectiveCommMap analysis budget
     Exploratory ->
       relevanceWeighted cap g effectiveCommMap analysis query budget

-- | Remove the chat history community (community 0) from a CommunityMap.
--   Use this to prevent chat nodes from polluting code-based context selection.
filterChatCommunity :: CommunityMap -> CommunityMap
filterChatCommunity = Map.delete chatCommunityId

-- ───────────────────────────────────────────────
-- Query complexity classification
-- ───────────────────────────────────────────────

-- | Classify a query's complexity based on heuristic analysis.
--   - Few matches, specific terms → Focused
--   - Multiple matches in one area → ModuleLevel
--   - Terms spanning different areas → CrossModule
--   - "overview"/"architecture"/"how does X work" → Architectural
--   - Broad/vague → Exploratory
classifyComplexity :: Text -> Graph -> QueryComplexity
classifyComplexity query g =
  let terms = filter ((> 2) . T.length) (T.words (T.toLower query))
      lower = T.toLower query
      -- Count matching nodes
      matches = [nid | (nid, n) <- Map.toList (gNodes g)
                       , any (`T.isInfixOf` T.toLower (toText (nodeLabel n))) terms]
      matchCount = length matches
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

-- | Edges whose both endpoints are in the selected set, in key order.
edgesWithin :: Graph -> Set.Set NodeId -> [Edge]
edgesWithin g selectedSet =
  [ e | ((s, t), e) <- Map.toList (gEdges g)
      , s `Set.member` selectedSet
      , t `Set.member` selectedSet ]

-- ───────────────────────────────────────────────
-- Strategy 1: Community-aware selection
-- ───────────────────────────────────────────────

-- | Select context by finding the best matching node, including its community,
-- bridge nodes connecting to adjacent communities, and hub nodes.
selectCommunityAware :: Graph -> CommunityMap -> Analysis -> Text -> ContextBudget -> SelectedContext
selectCommunityAware g commMap analysis query budget =
  fst (communityAware maxBound g commMap analysis query budget)

communityAware :: Int -> Graph -> CommunityMap -> Analysis -> Text -> ContextBudget -> (SelectedContext, Int)
communityAware cap g commMap analysis query budget =
  let terms = filter ((> 2) . T.length) (T.words (T.toLower query))
      -- Find best matching nodes
      scored = sortOn (\(_, s) -> Down s)
                [(nid, matchScore n terms) | (nid, n) <- Map.toList (gNodes g), matchScore n terms > 0]
      startNodes = take 5 [nid | (nid, _) <- scored]
  in case startNodes of
       [] -> (emptySelectedContext budget, 0)
       (best:_) ->
         let -- Find which community this node belongs to
              commIds = [cid | (cid, members) <- Map.toList commMap
                             , best `elem` members]
              -- Get members of those communities
              commMembers = nubOrd $ concat [Map.findWithDefault [] cid commMap | cid <- commIds]
              memberSet = Set.fromList commMembers
              -- Bridges inside the relevant communities (a bridge in one of
              -- commIds is by definition one of their members)
              relevantBridges = filter (`Set.member` memberSet) (analysisBridges g analysis)
              -- Candidate pool under the expansion cap: the best match first,
              -- then the community members in stored order (no unconditional
              -- god-node force-inclusion)
              pool = capList cap (if null commMembers then [] else nubOrd (best : commMembers))
              -- Apply node budget (ties keep ascending id order)
              nodesInBudget = take (cbMaxNodes budget)
                            $ sortOn (\nid -> Down $ relevanceScore nid g terms)
                            $ Set.toAscList (Set.fromList (cappedItems pool))
              selectedSet = Set.fromList nodesInBudget
              edgesInBudget = take (cbMaxEdges budget) (edgesWithin g selectedSet)
              commIdSet = Set.fromList commIds
          in ( SelectedContext
                { scNodes           = [(nid, n) | nid <- nodesInBudget
                                                , Just n <- [Map.lookup nid (gNodes g)]]
                , scEdges           = edgesInBudget
                , scCommunities     = Map.filterWithKey (\cid _ -> cid `Set.member` commIdSet) commMap
                , scCommunityLabels = Map.fromList [ (cid, T.pack ("Community " ++ show cid))
                                                  | cid <- commIds]
                , scBridgeNodes     = relevantBridges
                , scGodNodes        = [(gnId gn, gnEdges gn) | gn <- analysisGodNodes analysis
                                                             , gnId gn `Set.member` selectedSet]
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
  fst (relevanceWeighted maxBound g commMap analysis query budget)

relevanceWeighted :: Int -> Graph -> CommunityMap -> Analysis -> Text -> ContextBudget -> (SelectedContext, Int)
relevanceWeighted cap g commMap analysis query budget =
  let terms = filter ((> 2) . T.length) (T.words (T.toLower query))
      -- Find matching start nodes
      scored = sortOn (\(_, s) -> Down s)
                [(nid, relevanceScore nid g terms) | (nid, n) <- Map.toList (gNodes g)
                                                  , matchScore n terms > 0]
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
                     [(nid, relevanceScore nid g terms)
                     | nid <- Set.toAscList (Set.fromList (cappedItems visited))]
      -- Take top-N within node budget
      nodesInBudget = take (cbMaxNodes budget) [nid | (nid, _) <- scoredNodes]
      selectedSet = Set.fromList nodesInBudget
      edgesInBudget = take (cbMaxEdges budget) (edgesWithin g selectedSet)
      -- Find relevant communities
      nodeCommMap = nodeCommunityMap commMap
      relCommIds = nubOrd [cid | nid <- nodesInBudget
                               , Just cid <- [Map.lookup nid nodeCommMap]]
      relCommSet = Set.fromList relCommIds
      bridgeSet = Set.fromList (analysisBridges g analysis)
  in ( SelectedContext
        { scNodes           = [(nid, n) | nid <- nodesInBudget
                                          , Just n <- [Map.lookup nid (gNodes g)]]
        , scEdges           = edgesInBudget
        , scCommunities     = Map.filterWithKey (\cid _ -> cid `Set.member` relCommSet) commMap
        , scCommunityLabels = Map.fromList [(cid, T.pack ("Community " ++ show cid)) | cid <- relCommIds]
        , scBridgeNodes     = filter (`Set.member` bridgeSet) nodesInBudget
        , scGodNodes        = [(gnId gn, gnEdges gn) | gn <- analysisGodNodes analysis
                                                       , gnId gn `Set.member` selectedSet]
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
  fst (pathBased maxBound g commMap analysis query budget)

pathBased :: Int -> Graph -> CommunityMap -> Analysis -> Text -> ContextBudget -> (SelectedContext, Int)
pathBased cap g commMap analysis query budget =
  let terms = filter ((> 2) . T.length) (T.words (T.toLower query))
      -- Find best matching nodes (we need at least 2 for a path)
      scored = sortOn (\(_, s) -> Down s)
                [(nid, matchScore n terms) | (nid, n) <- Map.toList (gNodes g), matchScore n terms > 0]
      startNodes = [nid | (nid, _) <- take 5 scored]
  in case startNodes of
       [] -> (emptySelectedContext budget, 0)
       [_] -> -- Only one match, fall back to community-aware
         communityAware cap g commMap analysis query budget
       (from:to:_) -> -- Path between top 2 matches
          case shortestPath g from to of
            Nothing -> communityAware cap g commMap analysis query budget
            Just path ->
              let -- The path, then the immediate neighbours of its nodes,
                  -- under the expansion cap
                  candidates = capList cap $ nubOrd $
                    path ++ concat [Set.toAscList (neighbors g nid) | nid <- path]
                  -- Score by relevance (ties keep ascending id order) and
                  -- take within budget
                  scoredNodes = sortOn (\nid -> Down $ relevanceScore nid g terms)
                                (Set.toAscList (Set.fromList (cappedItems candidates)))
                  nodesInBudget = take (cbMaxNodes budget) scoredNodes
                  selectedSet = Set.fromList nodesInBudget
                  edgesInBudget = take (cbMaxEdges budget) (edgesWithin g selectedSet)
                  -- Find relevant communities
                  nodeCommMap' = nodeCommunityMap commMap
                  relCommIds = nubOrd [cid | nid <- nodesInBudget
                                           , Just cid <- [Map.lookup nid nodeCommMap']]
                  relCommSet = Set.fromList relCommIds
                  bridgeSet = Set.fromList (analysisBridges g analysis)
              in ( SelectedContext
                    { scNodes           = [(nid, n) | nid <- nodesInBudget
                                                     , Just n <- [Map.lookup nid (gNodes g)]]
                    , scEdges           = edgesInBudget
                    , scCommunities     = Map.filterWithKey (\cid _ -> cid `Set.member` relCommSet) commMap
                    , scCommunityLabels = Map.fromList [(cid, T.pack ("Community " ++ show cid)) | cid <- relCommIds]
                    , scBridgeNodes     = filter (`Set.member` bridgeSet) path
                    , scGodNodes        = [(gnId gn, gnEdges gn) | gn <- analysisGodNodes analysis
                                                                   , gnId gn `Set.member` selectedSet]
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
  fst (architectural maxBound g commMap analysis budget)

architectural :: Int -> Graph -> CommunityMap -> Analysis -> ContextBudget -> (SelectedContext, Int)
architectural cap g commMap analysis budget =
  let -- Key architectural nodes: god nodes + articulation points
      godIds = map gnId (take 10 (analysisGodNodes analysis))
      bridges = take 10 (analysisBridges g analysis)
      -- One representative node per community (highest degree)
      commReps = concatMap (take 1 . sortOn (\nid -> Down $ degree g nid))
                  [members | (_, members) <- Map.toList commMap]
      -- Combine all under the expansion cap, prioritize within budget
      candidates = capList cap (Set.toList (Set.fromList (godIds ++ bridges ++ commReps)))
      nodesInBudget = take (cbMaxNodes budget) (cappedItems candidates)
      edgesInBudget = take (cbMaxEdges budget) (edgesWithin g (Set.fromList nodesInBudget))
      -- All communities are relevant for architectural view
      commLabels = Map.fromList [(cid, T.pack ("Community " ++ show cid))
                                | cid <- Map.keys commMap]
  in ( SelectedContext
        { scNodes           = [(nid, n) | nid <- nodesInBudget
                                         , Just n <- [Map.lookup nid (gNodes g)]]
        , scEdges           = edgesInBudget
        , scCommunities     = commMap
        , scCommunityLabels = commLabels
        , scBridgeNodes     = bridges
        , scGodNodes         = [(gnId gn, gnEdges gn) | gn <- take 10 (analysisGodNodes analysis)]
        , scStrategy        = CommunityAware
        , scBudget          = budget
        , scMatchScore      = fromIntegral (length godIds + length bridges)
        }
     , cappedOmitted candidates )

-- ───────────────────────────────────────────────
-- Scoring helpers
-- ───────────────────────────────────────────────

-- | Score a node's relevance to the query terms.
-- Considers: label match, community membership, confidence, degree, bridge/god status.
relevanceScore :: NodeId -> Graph -> [Text] -> Double
relevanceScore nid g terms =
  let nodeLabelScore = fromIntegral $ matchScore (getNodeData nid g) terms
      -- Boost for high-degree nodes
      degBoost = if degree g nid > 10 then 1.0 else 0.0
      -- Boost for edges with high confidence
      -- Outgoing edges only: gEdges is keyed by (source, target), so the
      -- edges of one source are a contiguous key range (O(log E + k), not a
      -- scan of every edge per scored node)
      outgoing = Map.takeWhileAntitone ((== nid) . fst)
               $ Map.dropWhileAntitone ((< nid) . fst) (gEdges g)
      edgeBoost = sum [let Confidence d = edgeConfidence e in d * 0.5
                      | e <- Map.elems outgoing]
  in nodeLabelScore + degBoost + edgeBoost

-- | Score a node's label against query terms (integer version for sorting)
matchScore :: Node -> [Text] -> Int
matchScore node terms =
  let lower = T.toLower (toText (nodeLabel node))
  in sum [1 | t <- terms, T.isInfixOf t lower]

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

-- | Build a reverse map: NodeId → CommunityId
nodeCommunityMap :: CommunityMap -> Map NodeId CommunityId
nodeCommunityMap commMap = Map.fromList [(nid, cid) | (cid, nids) <- Map.toList commMap, nid <- nids]
