{-# LANGUAGE StrictData #-}
-- | Research view use case: multi-query union + induced subgraph extraction.
--
-- `buildResearchViewWith` runs the scored query path for each input term
-- (with the same refinement the @query --json@ path applies), folds the
-- matched nodes into a deduplicated map carrying per-term discovery
-- attribution, optionally expands the union with `--subgraph` seed terms, and
-- induces (and refines) the subgraph over the resulting node set.
--
-- The CLI (@graphos research --json@) and the HTTP port
-- (@GET /api/research@) both go through 'researchFromLoad', so the two
-- surfaces produce the same document for the same inputs (only
-- @metadata.generated_at@ differs between two runs).
module Graphos.UseCase.Query.Research
  ( -- * Options
    ResearchOptions(..)
  , defaultResearchOptions
  , defaultExpansionCap

    -- * Building a view
  , buildResearchView
  , buildResearchViewWith
  , buildResearchViewIO
  , researchFromLoad
  , researchFromLoadIO
  , expandWithSeeds
  , expandWithSeedsCapped

    -- * Term handling
  , normaliseTerms
  , parseTermsFileContent
  ) where

import Control.Applicative ((<|>))
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Short (fromText, toText)
import Data.Time (UTCTime(..), Day(ModifiedJulianDay), getCurrentTime)

import Graphos.Domain.Types
  ( NodeId, Node(..)
  , Edge(..)
  , relationToText
  , CommunityId, CommunityMap
  )
import Graphos.Domain.Community (CommunityComposition(..))
import Graphos.Domain.Query.Research
import Graphos.Domain.Graph.Core (Graph(..), gHash, gNodes, gEdges)
import Graphos.Domain.Graph.Analysis (CachedFGL, toCachedFGL)
import Graphos.Domain.Graph.Query (degree)
import Graphos.Domain.Graph.Index (GraphIndex(..), communityOfNode, communityMembers)
import Graphos.UseCase.Load (LoadResult(..))
import Graphos.UseCase.Query
  ( queryGraphWithIndexScoredCached
  , QueryResponse(..)
  , ScoredNode(..)
  )
import Graphos.UseCase.Query.Refine
  ( EdgeMode(..)
  , RefineConfig(..)
  , refineEdges
  , refineResponse
  , elideLabel
  )

-- ---------------------------------------------------------------------------
-- Options
-- ---------------------------------------------------------------------------

-- | Knobs shared by the CLI and the HTTP port. Each per-term query runs with
-- exactly these settings, so a single-term research view has the same node
-- set as @graphos query TERM --json@ with the same flags.
data ResearchOptions = ResearchOptions
  { roBudget       :: !Int          -- ^ per-term token budget (@--budget@)
  , roEdgeMode     :: !EdgeMode     -- ^ @--edges semantic|all@
  , roLabelWidth   :: !Int          -- ^ label elision width (@--label-width@)
  , roMaxNodes     :: !(Maybe Int)  -- ^ per-term node cap (@--max-nodes@)
  , roScope        :: !(Maybe Text) -- ^ source-path glob (@--path@)
  , roExpansionCap :: !Int          -- ^ max nodes added by @--subgraph@ expansion
  } deriving (Eq, Show)

-- | Maximum number of nodes the 1-hop @--subgraph@ expansion may add. Bounds
-- the work of a single research request on hub-heavy graphs.
defaultExpansionCap :: Int
defaultExpansionCap = 10000

-- | Defaults matching the query family: budget 2000, semantic edges, label
-- width 120, no node cap, no path scope.
defaultResearchOptions :: ResearchOptions
defaultResearchOptions = ResearchOptions
  { roBudget       = 2000
  , roEdgeMode     = Semantic
  , roLabelWidth   = 120
  , roMaxNodes     = Nothing
  , roScope        = Nothing
  , roExpansionCap = defaultExpansionCap
  }

-- ---------------------------------------------------------------------------
-- Building
-- ---------------------------------------------------------------------------

-- | Convenience entry point with default options (kept for callers that only
-- choose the edge mode).
buildResearchView
  :: Graph
  -> GraphIndex
  -> CommunityMap
  -> Map CommunityId CommunityComposition
  -> [Text]              -- ^ query terms
  -> [Text]              -- ^ seed terms (--subgraph), may be empty
  -> Maybe EdgeMode      -- ^ edge refinement mode (default: semantic)
  -> ResearchView
buildResearchView g idx commMap comps terms seeds mbMode =
  buildResearchViewWith
    defaultResearchOptions { roEdgeMode = maybe Semantic id mbMode }
    g idx (toCachedFGL g) commMap Map.empty comps terms seeds

-- | Build a research view from a loaded graph. Compositions come from the
-- graph file: a legacy graph without @compositions@ yields
-- @composition: null@ for every community.
researchFromLoad :: ResearchOptions -> LoadResult -> [Text] -> [Text] -> ResearchView
researchFromLoad opts lr =
  buildResearchViewWith opts
    (lrGraph lr) (lrIndex lr) (lrCachedFGL lr)
    (lrCommunities lr) (lrCommunityLabels lr)
    (maybe Map.empty id (lrCompositions lr))

-- | 'researchFromLoad' stamped with the current time.
researchFromLoadIO :: ResearchOptions -> LoadResult -> [Text] -> [Text] -> IO ResearchView
researchFromLoadIO opts lr terms seeds = stamp (researchFromLoad opts lr terms seeds)

-- | Build the research view for a set of query terms.
--
-- Pure: @metadata.generated_at@ is the Unix epoch; use 'buildResearchViewIO'
-- or 'researchFromLoadIO' for a real timestamp.
buildResearchViewWith
  :: ResearchOptions
  -> Graph
  -> GraphIndex
  -> CachedFGL
  -> CommunityMap
  -> Map Int Text                          -- ^ community labels
  -> Map CommunityId CommunityComposition  -- ^ empty for a legacy graph
  -> [Text]                                -- ^ query terms (normalised)
  -> [Text]                                -- ^ seed terms (--subgraph)
  -> ResearchView
buildResearchViewWith opts g idx fgl commMap labels comps terms0 seeds0 =
  let terms = normaliseTerms terms0
      seeds = normaliseTerms seeds0
      allNodes = gNodes g

      perTerm :: [(Text, [ScoredNode])]
      perTerm = [ (t, qrespNodes (runTermQuery opts g idx fgl t)) | t <- terms ]

      attributed :: Map NodeId ResearchNode
      attributed = foldQueryResponses allNodes perTerm

      unionIds :: Set NodeId
      unionIds = Map.keysSet attributed

      -- Seed expansion is additive: it only ever grows the original union.
      expandedIds :: Set NodeId
      expandedIds
        | null seeds = unionIds
        | otherwise  = expandWithSeedsCapped opts g idx fgl unionIds seeds

      -- Attributed nodes keep their discovery info; nodes added by the seed
      -- expansion get an unattributed entry. Ids absent from the graph (never
      -- produced by the index, but guarded anyway) are dropped.
      finalNodes :: [ResearchNode]
      finalNodes =
        [ rn
        | nid <- Set.toList expandedIds
        , Just rn <- [Map.lookup nid attributed <|> (unattributedNode <$> Map.lookup nid allNodes)]
        ]

      withCommunity :: ResearchNode -> ResearchNode
      withCommunity rn =
        let n = rnNode rn
            cid = communityOfNode (nodeId n) idx <|> nodeCommunityId n
            lbl = elideLabel (roLabelWidth opts) (toText (nodeLabel n))
         in rn { rnNode = n { nodeCommunityId = cid, nodeLabel = fromText lbl } }

      filledNodes :: [ResearchNode]
      filledNodes = map (withCommunity . fillScores terms) finalNodes

      finalIds :: Set NodeId
      finalIds = Set.fromList (map (nodeId . rnNode) filledNodes)

      induced :: [Edge]
      induced = inducedEdges (roEdgeMode opts) g finalIds (Map.elems (gEdges g))

      commIds :: [CommunityId]
      commIds = Set.toList (Set.fromList
        [ cid | n <- filledNodes, Just cid <- [nodeCommunityId (rnNode n)] ])

      commMapOut :: Map CommunityId ResearchCommunity
      commMapOut = Map.fromList
        [ (cid, ResearchCommunity
              { rcLabel       = Just (Map.findWithDefault (T.pack ("Community " ++ show cid)) cid labels)
              , rcComposition = Map.lookup cid comps
              , rcMemberCount = length (communityMembers cid commMap)
              })
        | cid <- commIds ]

      termIdx :: Map Text Int
      termIdx = Map.fromList (zip terms [0 :: Int ..])

      -- Order: by first discovering term (input order), then best score
      -- descending, then id; unattributed (seed-expansion) nodes last.
      sortedNodes :: [ResearchNode]
      sortedNodes = sortOn rankOf filledNodes
        where
          rankOf n = case rnDiscoveredBy n of
            t:_ -> (False, Map.findWithDefault (length terms) t termIdx, negate (rnBestScore n), nodeId (rnNode n))
            []  -> (True, length terms, 0, nodeId (rnNode n))

   in ResearchView
        { rvTerms       = terms
        , rvNodes       = sortedNodes
        , rvEdges       = induced
        , rvCommunities = commMapOut
        , rvMetadata    = ResearchMetadata
            { rmGeneratedAt = utctEpoch
            , rmGraphHash   = gHash g
            , rmNodeCount   = length sortedNodes
            , rmEdgeCount   = length induced
            }
        }

-- | Run one term through the scored query path with the same refinement and
-- node cap as @graphos query TERM --json@.
runTermQuery :: ResearchOptions -> Graph -> GraphIndex -> CachedFGL -> Text -> QueryResponse
runTermQuery opts g idx fgl term =
  let resp0 = queryGraphWithIndexScoredCached g idx fgl term (T.pack "bfs") (roBudget opts) (roScope opts)
      resp1 = case roMaxNodes opts of
        Just n | n > 0 -> resp0 { qrespNodes = take n (qrespNodes resp0) }
        _              -> resp0
      cfg = RefineConfig { rcEdgeMode = roEdgeMode opts, rcLabelWidth = roLabelWidth opts }
   in refineResponse cfg (gNodes g) resp1

-- | Edges of the graph with both endpoints in the node set. In semantic mode
-- trivia-target @contains@ edges and self-edges are dropped (the same rules
-- the query family applies); @all@ keeps every induced edge.
--
-- 'refineEdges' consults the target's degree for its long-leaf-label rule;
-- loaded nodes carry no stored degree, so it is computed from the graph's
-- adjacency here. Without it every @contains@ edge would be dropped.
inducedEdges :: EdgeMode -> Graph -> Set NodeId -> [Edge] -> [Edge]
inducedEdges mode g ids = filter keep
  where
    keep e =
      edgeSource e `Set.member` ids
        && edgeTarget e `Set.member` ids
        && semanticOk e
    semanticOk e = case mode of
      All      -> True
      Semantic ->
        edgeSource e /= edgeTarget e
          && not (null (refineEdges Semantic (targetWithDegree (edgeTarget e))
                          [(edgeSource e, edgeTarget e, relationToText (edgeRelation e), edgeWeight e)]))
    targetWithDegree tgt = case Map.lookup tgt (gNodes g) of
      Nothing -> Map.empty
      Just n  -> Map.singleton tgt n { nodeDegree = nodeDegree n <|> Just (degree g tgt) }

unattributedNode :: Node -> ResearchNode
unattributedNode n = ResearchNode
  { rnNode = n
  , rnDiscoveredBy = []
  , rnBestScore = 0
  , rnScores = []
  }

-- | Augment a node's scores with every input term, using score 0 for any term
-- whose query did not return the node.
fillScores :: [Text] -> ResearchNode -> ResearchNode
fillScores allTerms rn =
  let existing = Map.fromList (rnScores rn)
   in rn { rnScores = [ (t, Map.findWithDefault 0 t existing) | t <- allTerms ] }

utctEpoch :: UTCTime
utctEpoch = UTCTime (ModifiedJulianDay (40587 :: Integer)) 0

-- | Fold per-term query responses (in input order) into a ResearchNode map.
--
-- A node matched by several terms accumulates every term in
-- `rnDiscoveredBy` (input order) and `rnScores`, and keeps the maximum score
-- as `rnBestScore`. The node record is the original from the graph.
foldQueryResponses :: Map NodeId Node -> [(Text, [ScoredNode])] -> Map NodeId ResearchNode
foldQueryResponses allNodes = foldl' addTerm Map.empty
  where
    addTerm acc (term, sns) = foldl' (addOne term) acc sns
    addOne term acc sn = case Map.lookup (snNodeId sn) allNodes of
      Nothing -> acc
      Just n  -> Map.alter (Just . merge term (snScore sn) n) (snNodeId sn) acc
    merge term s n Nothing = ResearchNode
      { rnNode = n, rnDiscoveredBy = [term], rnBestScore = s, rnScores = [(term, s)] }
    merge term s _ (Just rn)
      | term `elem` rnDiscoveredBy rn =
          -- Same term twice in one response: keep the higher score.
          rn { rnScores = [ (t, if t == term then max s' s else s') | (t, s') <- rnScores rn ]
             , rnBestScore = max (rnBestScore rn) s }
      | otherwise =
          rn { rnDiscoveredBy = rnDiscoveredBy rn ++ [term]
             , rnScores = rnScores rn ++ [(term, s)]
             , rnBestScore = max (rnBestScore rn) s }

-- | IO wrapper that attaches the real `getCurrentTime` timestamp.
buildResearchViewIO
  :: Graph
  -> GraphIndex
  -> CommunityMap
  -> Map CommunityId CommunityComposition
  -> [Text]
  -> [Text]
  -> Maybe EdgeMode
  -> IO ResearchView
buildResearchViewIO g idx commMap comps terms seeds mbMode =
  stamp (buildResearchView g idx commMap comps terms seeds mbMode)

stamp :: ResearchView -> IO ResearchView
stamp rv = do
  t <- getCurrentTime
  pure rv { rvMetadata = (rvMetadata rv) { rmGeneratedAt = t } }

-- | Expand the union with the matches of the seed terms, then by one hop
-- (every immediate neighbour of every node), with default options.
expandWithSeeds
  :: Graph
  -> GraphIndex
  -> Set NodeId           -- ^ current union of node ids
  -> [Text]               -- ^ seed terms to expand from
  -> Set NodeId
expandWithSeeds g idx =
  expandWithSeedsCapped defaultResearchOptions g idx (toCachedFGL g)

-- | Seed expansion bounded by 'roExpansionCap': the union and the seed
-- matches are always kept; at most @roExpansionCap@ neighbour nodes are
-- added, visiting frontier nodes and their neighbours in id order so the
-- result is deterministic. Additive: never removes any node.
expandWithSeedsCapped
  :: ResearchOptions
  -> Graph
  -> GraphIndex
  -> CachedFGL
  -> Set NodeId
  -> [Text]
  -> Set NodeId
expandWithSeedsCapped opts g idx fgl union seeds =
  let seedHits = Set.fromList
        [ snNodeId n
        | s <- normaliseTerms seeds
        , n <- qrespNodes (runTermQuery opts g idx fgl s)
        , Map.member (snNodeId n) (gNodes g)
        ]
      matched = Set.union union seedHits
      neighbours =
        [ m
        | nid <- Set.toList matched
        , m <- Set.toList (Map.findWithDefault Set.empty nid (giAdj idx))
        , not (Set.member m matched)
        ]
      added = takeDistinct (max 0 (roExpansionCap opts)) neighbours
   in Set.union matched added

-- | First @k@ distinct elements of a list, as a set.
takeDistinct :: Ord a => Int -> [a] -> Set a
takeDistinct k = go Set.empty
  where
    go acc [] = acc
    go acc (x:xs)
      | Set.size acc >= k = acc
      | otherwise         = go (Set.insert x acc) xs

-- ---------------------------------------------------------------------------
-- Terms
-- ---------------------------------------------------------------------------

-- | Strip whitespace, drop empty terms and duplicates, keep first-seen order.
normaliseTerms :: [Text] -> [Text]
normaliseTerms = go Set.empty . map T.strip
  where
    go _ [] = []
    go seen (t:ts)
      | T.null t || Set.member t seen = go seen ts
      | otherwise = t : go (Set.insert t seen) ts

-- | Parse a @--terms-file@: one term per line, blank lines and lines starting
-- with @#@ ignored, surrounding whitespace stripped.
parseTermsFileContent :: Text -> [Text]
parseTermsFileContent =
  filter (\t -> not (T.null t) && not ("#" `T.isPrefixOf` t)) . map T.strip . T.lines
