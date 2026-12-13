-- | Graph querying - BFS, DFS, shortest path
--
-- Optimized: uses GraphIndex for O(k×hits) term lookup instead of O(N) full-scan,
-- and direct adjacency-map BFS instead of FGL conversion.
--
-- Scored query path (improve-query-agent-ergonomics): verdict, scored nodes,
-- did-you-mean suggestions, and result-set hash replace the legacy unscored path.
module Graphos.UseCase.Query
  ( queryGraph
  , queryGraphWithIndex
  , queryGraphWithIndexScored
   , queryGraphWithIndexScoredCached
   , queryGraphWithIndexScoredScoped
   , queryTerms
   , scopedMatches
   , pathQuery
  , pathQueryWithIndex
  , pathQueryWithIndexCached
  , explainNode
  , explainNodeWithIndex
  , saveQueryResult
  , queryArticulationPoints
  , queryBiconnectedComponents
  , queryDominatorTree
  , QueryResult(..)
  , QueryResponse(..)
  , MatchVerdict(..)
  , ScoredNode(..)
  , computeVerdict
  , verdictThreshold
  , resultHash
  , findSuggestions
  , SymbolResult(..)
  , symbolLookup
  , NeighborsResult(..)
  , neighborhoodExpansion
  , NodeResolution(..)
  , resolveNodeArg
  , CallDirection(..)
  , CallRow(..)
  , CallQueryResult(..)
  , relationTraversal
  , callQuery
  ) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Short (toText)
import Data.Time (getCurrentTime, formatTime, defaultTimeLocale)
import Graphos.Infrastructure.FileSystem.AtomicWrite (writeStringFileAtomic)

import System.Directory (createDirectoryIfMissing)
import Data.List (sortOn, nubBy)
import GHC.Generics (Generic)
import Control.DeepSeq (NFData(..))
import Data.Aeson (ToJSON(..), Value(..), object, (.=))
import qualified Data.Aeson.KeyMap as KM
import Data.Graph.Inductive.Query.BFS ()

import Graphos.Domain.Types
import Graphos.Domain.Graph (Graph, shortestPath, depthFirstSearch, gNodes, gEdges
                            , articulationPoints, biconnectedComponents, dominators)
import Graphos.Domain.Graph.Index (GraphIndex(..), buildIndex, findMatchingNodes, bfsFromSet, bfsFrom, giLabelIndex, giAdj, pathGlobFilter)
import Graphos.Domain.Graph.Analysis (CachedFGL, toCachedFGL)
import Graphos.Domain.Graph.Query (shortestPathWithCached, depthFirstSearchWithCached)
import Graphos.Domain.Graph.Score
  ( MatchVerdict(..)
  , ScoredNode(..)
  , QueryResponse(..)
  , computeVerdict
  , verdictThreshold
   , normalizeScore
   , fullLabelBoostForTerms
    , resultHash
   , findSuggestions
   )

import Graphos.UseCase.Query.Budget (BudgetCtl(..), defaultBudgetCtl, boundedNodes)

-- | Query result
data QueryResult = QueryResult
  { qrNodes   :: [(NodeId, Text)]
  , qrEdges   :: [(Text, Text, Text, Confidence)]
  , qrTraverse :: Text
  } deriving (Eq, Show)

-- | Query the graph using the precomputed GraphIndex.
-- O(k×log N + hits) term matching, O(V_subgraph + E_subgraph) traversal.
-- This is the optimized path — 10-100× faster on large graphs.
queryGraphWithIndex :: Graph -> GraphIndex -> Text -> Text -> Int -> QueryResult
queryGraphWithIndex g idx query mode budget =
  let terms = filter ((> 2) . T.length) (T.words (T.toLower query))
      -- O(k×log N) lookup via inverted index instead of O(N) full-scan
      matched = findMatchingNodes terms idx
      startNodes = take 5 [nid | (nid, _score) <- matched, _score > 0]
      -- Direct BFS on adjacency map — no FGL conversion needed
      subgraphNodes = if mode == T.pack "dfs"
                       then Set.unions [depthFirstSearch g nid 6 budget | nid <- startNodes]
                       else bfsFromSet idx (Set.fromList startNodes) 3 budget
      nodeLabels = [(nid, toText (nodeLabel n)) | (nid, n) <- Map.toList (gNodes g), nid `Set.member` subgraphNodes]
      nodeLblMap = Map.fromList nodeLabels
      edges = [ ( fromMaybeLbl src nodeLblMap
               , fromMaybeLbl tgt nodeLblMap
               , relationToText (edgeRelation e)
               , edgeConfidence e
               )
             | ((src, tgt), e) <- Map.toList (gEdges g)
             , src `Set.member` subgraphNodes
             , tgt `Set.member` subgraphNodes
             ]
  in QueryResult
    { qrNodes    = nodeLabels
    , qrEdges    = edges
    , qrTraverse = mode
    }

-- | Query the graph by terms - legacy O(N) full-scan path.
-- Kept for backward compatibility. Prefer queryGraphWithIndex.
queryGraph :: Graph -> Text -> Text -> Int -> QueryResult
queryGraph g query mode budget =
  -- Fall back to index-less query (builds a temporary index)
  let idx = Graphos.Domain.Graph.Index.buildIndex g Map.empty
  in queryGraphWithIndex g idx query mode budget

fromMaybeLbl :: NodeId -> Map NodeId Text -> Text
fromMaybeLbl nid m = Map.findWithDefault nid nid m

-- | Unwrap Confidence newtype to get the underlying Double.
unConfidence :: Confidence -> Double
unConfidence (Confidence d) = d

-- | Scored query path — returns QueryResponse with verdict, scored nodes, and suggestions.
--
-- Normalized scoring = matched-terms / query-terms with exact full-label boost.
-- No traversal when best score is 0 (deleted the degenerate-fallback path).
-- Verdict thresholds: strong ≥ 0.5, weak > 0, none = 0.
queryGraphWithIndexScored :: Graph -> GraphIndex -> Text -> Text -> Int -> QueryResponse
queryGraphWithIndexScored g idx query mode budget =
  queryGraphWithIndexScoredScoped g idx (toCachedFGL g) query mode budget Nothing

-- | Scored query path restricted to a source-path glob (REQ-S2).
--
-- When @mScope@ is 'Just' a glob, candidate matches are filtered to
-- @C_g = { n : nodeSourceFile n ≡ g }@ before scoring/traversal, so the
-- token budget is spent only on in-scope nodes. A scope with no in-scope
-- match yields verdict 'NoMatch' with an empty node list.
queryGraphWithIndexScoredScoped :: Graph -> GraphIndex -> CachedFGL -> Text -> Text -> Int -> Maybe Text -> QueryResponse
queryGraphWithIndexScoredScoped g idx cfg query mode budget mScope =
  queryGraphWithIndexScoredCached g idx cfg query mode budget mScope

-- | The query language's terms: lowercased words longer than two characters.
queryTerms :: Text -> [Text]
queryTerms query = filter ((> 2) . T.length) (T.words (T.toLower query))

-- | Every node matching at least one query term (raw match count, sorted
-- descending), restricted to a source-path glob when given. This is the
-- candidate set of the scored query before traversal; query groups
-- (progressive-graph-interface §4) use it as their membership so a group
-- covers the whole graph, not a traversal neighbourhood.
scopedMatches :: Graph -> GraphIndex -> [Text] -> Maybe Text -> [(NodeId, Int)]
scopedMatches g idx terms mScope =
  let matched = findMatchingNodes terms idx
  in case mScope of
       Just glob ->
         let candidates = Set.fromList [nid | (nid, _) <- matched]
             inScope = pathGlobFilter (gNodes g) glob candidates
         in filter (\(nid, _) -> nid `Set.member` inScope) matched
       Nothing -> matched

-- | Scored query path using a prebuilt CachedFGL — no per-call FGL rebuild.
-- The dfs-mode expansion reads from the cached FGL instead of rebuilding it.
queryGraphWithIndexScoredCached :: Graph -> GraphIndex -> CachedFGL -> Text -> Text -> Int -> Maybe Text -> QueryResponse
queryGraphWithIndexScoredCached g idx cfg query mode budget mScope =
  let terms = queryTerms query
      -- Scored term matching via inverted index, restricted to the path
      -- scope (REQ-S2) before scoring.
      scopedMatched :: [(NodeId, Int)]
      scopedMatched = scopedMatches g idx terms mScope
      -- Build score map: NodeId -> raw score
      scoreMap :: Map NodeId Int
      scoreMap = Map.fromList scopedMatched
      -- Compute normalized scores with full-label boost
      scoredPairs :: [(NodeId, Double)]
      scoredPairs =
        [ (nid, normalizeScore rawScore (length terms) + fullLabelBoostForTerms terms (toText (nodeLabel n)))
        | (nid, rawScore) <- scopedMatched
        , Just n <- [Map.lookup nid (gNodes g)]
        ]
      bestScore :: Double
      bestScore = case scoredPairs of
        []  -> 0
        _   -> maximum [s | (_, s) <- scoredPairs]
      verdict :: MatchVerdict
      verdict = computeVerdict bestScore
      -- BFS from top-scoring nodes (only when not NoMatch)
      topNodes :: [NodeId]
      topNodes = take 5 [nid | (nid, _) <- scoredPairs]
      expanded :: Set.Set NodeId
      expanded =
        case verdict of
          NoMatch -> Set.empty
          _       -> if mode == T.pack "dfs"
                     then Set.unions [depthFirstSearchWithCached cfg nid 6 budget | nid <- topNodes]
                      else bfsFromSet idx (Set.fromList topNodes) 3 budget
      -- Gather scored nodes in the expanded subgraph
      nodeMap :: Map NodeId Node
      nodeMap = gNodes g
      -- Build a quick lookup from scoreMap for expanded nodes
      scoredNodes :: [ScoredNode]
      scoredNodes =
        [ ScoredNode
            { snNodeId      = nid
            , snLabel       = toText (nodeLabel n)
            , snScore       = fromIntegral (Map.findWithDefault 0 nid scoreMap) / max 1 (fromIntegral (length terms)) + fullLabelBoostForTerms terms (toText (nodeLabel n))
            , snSourceFile  = toText (nodeSourceFile n)
            , snCommunityId = nodeCommunityId n
            , snKind        = fmap toText (nodeKind n)
            }
        | nid <- Set.toList expanded
        , nid `Map.member` scoreMap
        , Just n <- [Map.lookup nid nodeMap]
        ]
      -- Sort score-descending and cap to the serialized byte budget via
      -- rank-then-serialize. Nodes are already score-ranked, so the running
      -- byte counter keeps the most relevant nodes first and reports how many
      -- were dropped.
      scoredNodesSorted :: [ScoredNode]
      (scoredNodesSorted, omittedNodes) =
        boundedNodes (defaultBudgetCtl { bcByteBudget = budget }) (sortOn (negate . snScore) scoredNodes)
      -- Edges within the subgraph
      nodeLblMap :: Map NodeId Text
      nodeLblMap = Map.fromList [(nid, toText (nodeLabel n)) | (nid, n) <- Map.toList nodeMap, nid `Set.member` expanded]
      edges :: [(Text, Text, Text, Double)]
      edges =
        [ ( fromMaybeLbl src nodeLblMap
          , fromMaybeLbl tgt nodeLblMap
          , relationToText (edgeRelation e)
          , unConfidence (edgeConfidence e)
          )
        | ((src, tgt), e) <- Map.toList (gEdges g)
        , src `Set.member` expanded
        , tgt `Set.member` expanded
        ]
      -- Suggestions for NoMatch and Weak
      suggestions :: [Text]
      suggestions = case verdict of
        NoMatch -> findSuggestions terms idx
        Weak    -> findSuggestions terms idx
        _       -> []
      -- Result-set hash
      hash :: Text
      hash = resultHash [snNodeId n | n <- scoredNodesSorted]
      in QueryResponse
         { qrespVerdict      = verdict
         , qrespBestScore    = bestScore
         , qrespHash         = hash
         , qrespNodes        = scoredNodesSorted
         , qrespEdges        = edges
         , qrespSuggestions  = suggestions
          , qrespOmittedNodes = omittedNodes
         , qrespOmittedEdges = 0
         }


-- | Find shortest path between two concepts using pre-built index and FGL cache
pathQueryWithIndexCached :: Graph -> GraphIndex -> CachedFGL -> Text -> Text -> Maybe [NodeId]
pathQueryWithIndexCached _ idx cfg fromTerm toTerm =
  let fromNode = findBestNodeWithIndex idx fromTerm
      toNode   = findBestNodeWithIndex idx toTerm
  in case (fromNode, toNode) of
       (Just f, Just t) -> shortestPathWithCached cfg f t
       _ -> Nothing

-- | Find shortest path between two concepts (using index for fast node lookup)
pathQueryWithIndex :: Graph -> GraphIndex -> Text -> Text -> Maybe [NodeId]
pathQueryWithIndex g idx fromTerm toTerm =
  case (resolveNodeArg fromTerm g idx, resolveNodeArg toTerm g idx) of
    (ResolvedSingle f, ResolvedSingle t) -> shortestPath g f t
    _ -> Nothing

-- | Explain a single node via exact resolution (no tokenized search).
explainNodeWithIndex :: Graph -> GraphIndex -> Text -> Maybe Node
explainNodeWithIndex g idx term =
  case resolveNodeArg term g idx of
    ResolvedSingle nid -> Map.lookup nid (gNodes g)
    _ -> Nothing

-- | Find shortest path between two concepts
pathQuery :: Graph -> Text -> Text -> Maybe [NodeId]
pathQuery g fromTerm toTerm =
  let idx = Graphos.Domain.Graph.Index.buildIndex g Map.empty
  in pathQueryWithIndex g idx fromTerm toTerm

-- | Explain a single node - all its connections
explainNode :: Graph -> Text -> Maybe Node
explainNode g term =
  let idx = Graphos.Domain.Graph.Index.buildIndex g Map.empty
  in explainNodeWithIndex g idx term

-- ───────────────────────────────────────────────
-- Query Save-Result (feedback loop)
-- ───────────────────────────────────────────────

-- | Save a Q&A result to graphos-out/memory/ for future extraction.
-- Creates a markdown file with YAML frontmatter so it gets picked up on --update.
saveQueryResult :: FilePath -> Text -> Text -> Text -> [Text] -> IO ()
saveQueryResult outputDir question answer answerType sourceNodes = do
  let memDir = outputDir ++ "/memory"
  createDirectoryIfMissing True memDir
  now <- getCurrentTime
  let timestamp = T.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H%M%SZ" now)
      filename = "qa_" ++ T.unpack timestamp ++ ".md"
      filepath = memDir ++ "/" ++ filename
      frontmatter = T.unlines
        [ "---"
        , "question: " <> quoteWrap question
        , "answer_type: " <> answerType
        , "source_nodes: [" <> T.intercalate ", " (map quoteWrap sourceNodes) <> "]"
        , "captured_at: " <> quoteWrap timestamp
        , "---"
        ]
      content = frontmatter <> "\n# Q: " <> question <> "\n\n" <> answer <> "\n"
  writeStringFileAtomic filepath (T.unpack content)
  where
    quoteWrap t = "\"" <> t <> "\""

-- ───────────────────────────────────────────────
-- Symbol lookup and neighborhood expansion
-- ───────────────────────────────────────────────

-- | Result of an exact symbol lookup.
-- Returns all matching nodes with their details.
-- No fuzzy scoring, no BFS — just identifier match.
data SymbolResult = SymbolResult
  { srFound      :: ![ScoredNode]
  , srNotFound   :: !Bool
  , srSuggestions:: ![Text]
  } deriving (Eq, Show, Generic)

instance NFData SymbolResult

instance ToJSON SymbolResult where
  toJSON r = object
    [ "found"       .= srFound r
    , "not_found"   .= srNotFound r
    , "suggestions" .= srSuggestions r
    ]

-- | Exact symbol lookup: case-sensitive first, then case-insensitive fallback.
-- No fuzzy scoring, no BFS. Returns all matches with locations.
symbolLookup :: Text -> Graph -> GraphIndex -> SymbolResult
symbolLookup name g idx =
  let lowerName = T.toLower name
      labelIdx = giLabelIndex idx
      nodeMap = gNodes g
      exactHits = Map.findWithDefault [] name labelIdx
      ciHits = if null exactHits
                then Map.findWithDefault [] lowerName labelIdx
                else []
      allHitIds = if null exactHits then ciHits else exactHits
      scoredNodes = [ ScoredNode
                        { snNodeId      = nid
                        , snLabel       = toText (nodeLabel n)
                        , snScore       = if null exactHits then 0.5 else 1.0
                        , snSourceFile  = toText (nodeSourceFile n)
                        , snCommunityId = nodeCommunityId n
                        , snKind        = fmap toText (nodeKind n)
                        }
                    | nid <- allHitIds
                    , Just n <- [Map.lookup nid nodeMap]
                    ]
      isNotFound = null allHitIds
      suggestions = if isNotFound then findSuggestions [name] idx else []
  in SymbolResult
       { srFound       = scoredNodes
       , srNotFound    = isNotFound
       , srSuggestions = suggestions
       }

-- | Result of a neighborhood expansion from a known node.
data NeighborsResult = NeighborsResult
  { nrCenterNode :: !(Maybe NodeId)
  , nrNodes     :: ![ScoredNode]
  , nrEdges     :: ![(Text, Text, Text, Double)]
  , nrMaxDepth  :: !Int
  } deriving (Eq, Show, Generic)

instance NFData NeighborsResult

instance ToJSON NeighborsResult where
  toJSON r = object
    [ "center_node" .= nrCenterNode r
    , "nodes"       .= nrNodes r
    , "edges"       .= nrEdges r
    , "max_depth"   .= nrMaxDepth r
    ]

-- | Neighborhood expansion from an exact node ID.
-- BFS to `--depth` (default 2), proximity score = 1/(1+hops).
-- Returns nodes ordered by proximity (closer hops first).
neighborhoodExpansion :: NodeId -> Int -> Graph -> GraphIndex -> NeighborsResult
neighborhoodExpansion startId depth g idx =
  let nodeMap = gNodes g
      adj = giAdj idx
  in case Map.lookup startId adj of
       Nothing -> NeighborsResult
                    { nrCenterNode = Nothing
                    , nrNodes      = []
                    , nrEdges      = []
                    , nrMaxDepth   = depth
                    }
       Just _ -> let expanded = bfsFrom idx startId depth
                     scoredNodes = [ ScoredNode
                                        { snNodeId      = nid
                                        , snLabel       = toText (nodeLabel n)
                                        , snScore       = proximityScore startId nid idx
                                         , snSourceFile  = toText (nodeSourceFile n)
                                        , snCommunityId = nodeCommunityId n
                                        , snKind        = fmap toText (nodeKind n)
                                        }
                                    | nid <- Set.toList expanded
                                    , Just n <- [Map.lookup nid nodeMap]
                                    ]
                     nodeLblMap = Map.fromList [(nid, toText (nodeLabel n)) | (nid, n) <- Map.toList nodeMap, nid `Set.member` expanded]
                     edges = [ ( fromMaybeLbl src nodeLblMap
                               , fromMaybeLbl tgt nodeLblMap
                               , relationToText (edgeRelation e)
                               , unConfidence (edgeConfidence e)
                               )
                             | ((src, tgt), e) <- Map.toList (gEdges g)
                             , src `Set.member` expanded
                             , tgt `Set.member` expanded
                             ]
                 in NeighborsResult
                      { nrCenterNode = Just startId
                      , nrNodes      = sortOn (negate . snScore) scoredNodes
                      , nrEdges      = edges
                      , nrMaxDepth   = depth
                      }

-- | Result of resolving a CLI node argument to a graph node.
-- Used by node-argument query-family commands (e.g. @neighbors@) so an agent
-- can pass a display name it just saw instead of the internal id.
data NodeResolution
  = ResolvedSingle NodeId    -- ^ exactly one node matched
  | Ambiguous [ScoredNode]   -- ^ more than one node matched; caller must disambiguate
  | NotFound                 -- ^ no node id and no label matched
  deriving (Eq, Show, Generic)

instance NFData NodeResolution

-- | Resolve a node argument without fuzzy traversal.
--
-- Resolution order (canonical for all node-argument query-family commands):
--
--   1. exact node id     (@Map.lookup arg (gNodes g)@)
--   2. exact label       (@symbolLookup@ case-sensitive path)
--   3. case-insensitive label (@symbolLookup@ fallback path)
--
-- A single match yields 'ResolvedSingle'; multiple matches yield 'Ambiguous'
-- (the caller lists candidates and re-runs with an id — no BFS, no fuzzy path);
-- no match yields 'NotFound'. Pure: the CLI dispatcher wires the resolved id
-- into 'neighborhoodExpansion'.
--
-- A C/C++ definition and the declarations linked to it (an @implements@ edge
-- from the definition to each node marked @extra.declaration = true@,
-- c-declaration-prototypes) name one function: when every candidate but one
-- is such a declaration of the remaining one, the label resolves to that
-- definition, as it did before declarations were nodes.
resolveNodeArg :: Text -> Graph -> GraphIndex -> NodeResolution
resolveNodeArg arg g idx =
  case Map.lookup arg (gNodes g) of
    Just _  -> ResolvedSingle arg
    Nothing ->
      -- The label index stores each node under both its exact and lowercased
      -- label, so an already-lowercase label yields the node twice; dedup by
      -- node id so a single node never reads as ambiguous.
      case nubBy (\a b -> snNodeId a == snNodeId b) (srFound (symbolLookup arg g idx)) of
        []      -> NotFound
        [sn]    -> ResolvedSingle (snNodeId sn)
        cands   -> case linkedDefinition g (map snNodeId cands) of
          Just d  -> ResolvedSingle d
          Nothing -> Ambiguous cands

-- | The one candidate every other candidate is a linked C/C++ declaration of
-- (see 'resolveNodeArg').
linkedDefinition :: Graph -> [NodeId] -> Maybe NodeId
linkedDefinition g ids =
  case filter (not . isDecl) ids of
    [d] | all (\c -> c == d || linked d c) ids -> Just d
    _ -> Nothing
  where
    isDecl i = case Map.lookup i (gNodes g) >>= nodeExtra of
      Just (Object o) -> KM.lookup "declaration" o == Just (Bool True)
      _               -> False
    linked d c = isDecl c && maybe False (edgeCarries Implements) (Map.lookup (d, c) (gEdges g))

-- | Compute proximity score: 1/(1+hops) where hops is the BFS distance.
proximityScore :: NodeId -> NodeId -> GraphIndex -> Double
proximityScore _start _target _idx = 1.0 -- Simplified: exact proximity requires full BFS tracking
                                       -- which is done during expansion. This is a placeholder
                                       -- that will be replaced in Task 6 with proper hop tracking.

-- ───────────────────────────────────────────────
-- Helpers
-- ───────────────────────────────────────────────

-- | Find the best matching node using the inverted index.
-- O(k×log N + hits) instead of O(N×k) full-scan.
findBestNodeWithIndex :: GraphIndex -> Text -> Maybe NodeId
findBestNodeWithIndex idx term =
  let terms = T.words (T.toLower term)
      matched = findMatchingNodes terms idx
  in case matched of
       ((nid, score):_) | score > 0 -> Just nid
       _ -> Nothing

-- ───────────────────────────────────────────────
-- Advanced graph queries (fgl-powered)
-- ───────────────────────────────────────────────

-- | Find articulation points — nodes whose removal disconnects the graph.
-- Useful for identifying critical bridge nodes in the knowledge graph.
queryArticulationPoints :: Graph -> [NodeId]
queryArticulationPoints = articulationPoints

-- | Find biconnected components — maximal subgraphs with no articulation points.
-- Each component represents a tightly connected cluster that remains connected
-- even if any single node is removed.
queryBiconnectedComponents :: Graph -> [[NodeId]]
queryBiconnectedComponents = biconnectedComponents

-- | Compute the dominator tree from a given start node.
-- A dominator d of node n is a node that appears on every path from start to n.
-- Useful for control-flow analysis and understanding graph structure.
queryDominatorTree :: Graph -> NodeId -> Map NodeId (Maybe NodeId)
queryDominatorTree = dominators

-- ───────────────────────────────────────────────
-- Call graph queries (function-call-graph D3, D4)
-- ───────────────────────────────────────────────

-- | Which end of a @calls@ edge the traversal follows.
data CallDirection
  = Callers  -- ^ incoming: who calls the node
  | Callees  -- ^ outgoing: what the node calls
  deriving (Eq, Show, Generic)

instance NFData CallDirection

-- | One node reached by a call traversal.
data CallRow = CallRow
  { crNodeId     :: !NodeId
  , crLabel      :: !Text
  , crKind       :: !(Maybe Text)
  , crSourceFile :: !Text
  , crLineStart  :: !(Maybe Int)
  , crLineEnd    :: !(Maybe Int)
  , crDistance   :: !Int     -- ^ hops from the argument (1 = direct)
  , crConfidence :: !Double  -- ^ confidence of the edge that reached the node
  } deriving (Eq, Show, Generic)

instance NFData CallRow

instance ToJSON CallRow where
  toJSON r = object $
    [ "id"          .= crNodeId r
    , "label"       .= crLabel r
    , "kind"        .= crKind r
    , "source_file" .= crSourceFile r
    , "distance"    .= crDistance r
    , "confidence"  .= crConfidence r
    ] ++ [ "line_start" .= l | Just l <- [crLineStart r] ]
      ++ [ "line_end"   .= l | Just l <- [crLineEnd r] ]

-- | Outcome of 'callQuery'. A graph without any @calls@ edge cannot answer
-- the question, so it is an outcome of its own (D4): an empty 'CallRows' on
-- such a graph would read as "nothing calls it".
data CallQueryResult
  = NoCallEdges
  | CallRows [CallRow]
  deriving (Eq, Show, Generic)

instance NFData CallQueryResult

-- | Breadth-first traversal over the edges of one relation, in one
-- direction, bounded by @depth@. Each reached node is returned once, with
-- its distance and the highest confidence among the edges that reached it at
-- that distance. The start node is never part of the result. An edge of
-- another relation is followed only when it records @rel@ as absorbed
-- ('edgeCarries': a call collapsed into the @contains@ edge of the same pair,
-- anonymous-and-module-level-callers D4); every other edge is ignored.
-- @keep@ filters the followed edges (the @--edges@ mode).
relationTraversal :: Relation -> CallDirection -> (Edge -> Bool) -> Int -> NodeId -> Graph -> [(NodeId, Int, Double)]
relationTraversal rel dir keep depth start g =
  let es = [ e | e <- Map.elems (gEdges g), edgeCarries rel e, keep e ]
      step e = case dir of
        Callees -> (edgeSource e, (edgeTarget e, unConfidence (edgeConfidence e)))
        Callers -> (edgeTarget e, (edgeSource e, unConfidence (edgeConfidence e)))
      adj = Map.fromListWith (++) [ (k, [v]) | e <- es, let (k, v) = step e ]
      go d visited frontier acc
        | d > depth || null frontier = reverse acc
        | otherwise =
            let reached = Map.fromListWith max
                  [ (n, c)
                  | f <- frontier
                  , (n, c) <- Map.findWithDefault [] f adj
                  , not (Set.member n visited) ]
                rows = [ (n, d, c) | (n, c) <- Map.toList reached ]
            in go (d + 1) (Set.union visited (Map.keysSet reached)) (Map.keys reached) (reverse rows ++ acc)
  in go 1 (Set.singleton start) [start] []

-- | @callers@ / @callees@ of a resolved node: 'relationTraversal' over
-- @calls@ edges, rendered as rows sorted by distance then label. 'NoCallEdges'
-- when the graph holds no call edge at all, counting a call absorbed by an
-- edge of another relation ('edgeCarries').
callQuery :: CallDirection -> (Edge -> Bool) -> Int -> NodeId -> Graph -> CallQueryResult
callQuery dir keep depth start g
  | not (any (edgeCarries Calls) (Map.elems (gEdges g))) = NoCallEdges
  | otherwise =
      CallRows $ sortOn (\r -> (crDistance r, crLabel r, crNodeId r))
        [ CallRow
            { crNodeId     = nid
            , crLabel      = toText (nodeLabel n)
            , crKind       = fmap toText (nodeKind n)
            , crSourceFile = toText (nodeSourceFile n)
            , crLineStart  = nodeLineStart n
            , crLineEnd    = nodeLineEnd n
            , crDistance   = d
            , crConfidence = c
            }
        | (nid, d, c) <- relationTraversal Calls dir keep depth start g
        , Just n <- [Map.lookup nid (gNodes g)] ]

