-- | Core graph type and construction operations.
-- Pure functions over the domain types.
--
-- StrictData prevents thunk buildup in graph fields (gNodes, gEdges, gAdjFwd, gAdjBack)
-- which hold the entire knowledge graph. On 100k+ node graphs, lazy fields
-- would create 3-4× memory overhead from unevaluated thunks.
{-# LANGUAGE StrictData #-}
module Graphos.Domain.Graph.Core
  ( -- * Types
    Graph( Graph, gNodes, gEdges, gAdjFwd, gAdjBack, gDirected, gCompositions, gHash, gEmbeddings, gEmbeddingsPath )

    -- * Construction
  , buildGraph
  , buildGraphWithStats
  , buildGraphStats
  , buildGraphCounts
  , edgeDropCounts
  , unknownEndpointDropCount
  , duplicateKeyDropCount
  , mergeExtractions
  , mergeGraphs
  , addEdges

    -- * Hashing
  , computeGraphHash

    -- * Analysis helpers
  , isFileNode
  , isConceptNode
  , isGeneratedOrVendoredNode
  , makeStubNode
  , makeFileLevelNode
  ) where

import Control.DeepSeq (NFData(..))
import Data.Aeson (ToJSON(..), FromJSON(..), object, (.=), (.:), (.:?), withObject)
import Data.Bits (xor, shiftR, (.&.))
import Data.Maybe (isJust, isNothing)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Graphos.Domain.Graph.DirHash (directoryHashOfFile)
import Data.Text.Short (fromText, toText)
import Data.Word (Word32)
import GHC.Float (castDoubleToWord64)
import qualified Data.Vector.Unboxed as VU

import Graphos.Domain.Types
import Graphos.Domain.Community.Composition (CompositionMap)

-- ───────────────────────────────────────────────
-- Internal graph representation
-- ───────────────────────────────────────────────

-- | Adjacency-list graph with node and edge attributes
data Graph = Graph
  { gNodes         :: Map NodeId Node
  , gEdges         :: Map (NodeId, NodeId) Edge
  , gAdjFwd        :: Map NodeId (Set NodeId)   -- forward adjacency
  , gAdjBack       :: Map NodeId (Set NodeId)   -- backward adjacency (for undirected queries)
  , gDirected      :: Bool
  , gCompositions  :: Maybe CompositionMap      -- per-community composition metadata (Nothing on legacy graphs)
  , gHash          :: !Text                     -- deterministic hash over graph structure
  , gEmbeddings    :: Maybe (Map NodeId (VU.Vector Double))  -- node embeddings (transient; loaded from sidecar)
  , gEmbeddingsPath :: Maybe FilePath          -- pointer to embeddings.json sidecar
  } deriving (Eq, Show)

-- | Force full evaluation of a Graph to WHNF + all nested structures.
-- Essential for preventing thunk accumulation during Leiden iterations.
instance NFData Graph where
  rnf Graph{} = ()

instance ToJSON Graph where
  toJSON g = object $
    [ "nodes"      .= gNodes g
    , "edges"      .= gEdges g
    , "adj_fwd"    .= gAdjFwd g
    , "adj_back"   .= gAdjBack g
    , "directed"   .= gDirected g
    , "hash"       .= gHash g
    ]
    ++ case gCompositions g of
         Just cs -> [ "compositions" .= cs ]
         Nothing -> []
    ++ case gEmbeddingsPath g of
         Just p  -> [ "embeddings_path" .= p ]
         Nothing -> []

instance FromJSON Graph where
  parseJSON = withObject "Graph" $ \v -> Graph
    <$> v .: "nodes"
    <*> v .: "edges"
    <*> v .: "adj_fwd"
    <*> v .: "adj_back"
    <*> v .: "directed"
    <*> v .:? "compositions"   -- absent on legacy graphs
    <*> v .: "hash"
    <*> pure (Nothing :: Maybe (Map NodeId (VU.Vector Double)))
     <*> v .:? "embeddings_path"

-- ───────────────────────────────────────────────
-- Construction
-- ───────────────────────────────────────────────

-- | Count of edges dropped while building a graph:
--   * @unknownEndpointDrops@ — edges whose source or target is not a node in the
--     extraction (including the distinct dangling-endpoint count); self-edges are
--     reported separately by their own drop path.
--   * @duplicateKeyDrops@ — edges collapsed because they shared a @(source,target)@
--     key in the @(source,target)@-keyed edge map.
-- | Build a graph from an Extraction result, also reporting how many edges were
-- dropped for unknown endpoints and collapsed for duplicate (source,target) keys.
--
-- Dangling edges (referencing nodes not in extractionNodes) are dropped,
-- self-edges (edgeSource e == edgeTarget e) are dropped as well, and duplicate
-- (source,target) edges are collapsed to one ('keepStronger'). This keeps the support
-- graph G_s irreflexive, satisfying the Phase 1 SupportGraph contract (adj v v
-- == False) and the Lean seam NoSelfLoops (AVI-1324).
buildGraphWithStats :: Bool -> Extraction -> (Graph, (Int, Int))
buildGraphWithStats directed extraction =
  let nodes = extNodes extraction
      edgeList = Map.elems (extEdges extraction)
      unknownDropCount = length [ e | e <- edgeList
                                   , not (Map.member (edgeSource e) nodes
                                         && Map.member (edgeTarget e) nodes) ]
      validEdges = [ e | e <- edgeList
                       , edgeSource e /= edgeTarget e
                       , Map.member (edgeSource e) nodes
                       , Map.member (edgeTarget e) nodes ]
      candidateMap = Map.fromListWith keepStronger [ ((edgeSource e, edgeTarget e), e) | e <- validEdges ]
      duplicateDropCount = length validEdges - Map.size candidateMap
      edgeMap = candidateMap
      fwdAdj = Map.fromListWith Set.union
          [ (edgeSource e, Set.singleton (edgeTarget e)) | e <- Map.elems edgeMap ]
      bwdAdj = if directed
          then Map.fromListWith Set.union
            [ (edgeTarget e, Set.singleton (edgeSource e)) | e <- Map.elems edgeMap ]
          else Map.fromListWith Set.union
            [ (edgeTarget e, Set.singleton (edgeSource e)) | e <- Map.elems edgeMap ]
              <> fwdAdj
  in ( Graph
        { gNodes         = nodes
        , gEdges         = edgeMap
        , gAdjFwd        = fwdAdj
        , gAdjBack       = bwdAdj
        , gDirected      = directed
        , gCompositions  = Nothing
        , gHash          = computeGraphHash nodes edgeMap
        , gEmbeddings    = Nothing
        , gEmbeddingsPath = Nothing
        }
    , (unknownDropCount, duplicateDropCount) )

-- | Build a graph from an Extraction result
-- Dangling edges (referencing nodes not in extractionNodes) are silently dropped,
-- and self-edges (edgeSource e == edgeTarget e) are dropped as well. This keeps the
-- support graph G_s irreflexive, satisfying the Phase 1 SupportGraph contract
-- (adj v v == False) and the Lean seam NoSelfLoops (AVI-1324).
buildGraph :: Bool -> Extraction -> Graph
buildGraph directed extraction = fst (buildGraphWithStats directed extraction)

-- | Of two edges sharing a @(source,target)@ key, the one the graph keeps: the
-- more structural relation ('relationPrecedence'), then the larger 'EdgeId'
-- (the former last-wins order). A module's @imports@ edge is therefore never
-- shadowed by a @calls@ edge bound through the same import, so an import chain
-- stays a path of @imports@ hops (lean/ReviewGraph.lean @chain_lifts@).
--
-- A dropped @calls@ edge is recorded on the kept edge ('absorbEdge',
-- anonymous-and-module-level-callers D4): a module-level call to a function
-- of the same file shares its pair with the module's @contains@ edge, and
-- would otherwise vanish from the call graph.
keepStronger :: Edge -> Edge -> Edge
keepStronger new old
  | rank new < rank old = absorbEdge new old
  | rank new > rank old = absorbEdge old new
  | edgeId new >= edgeId old = absorbEdge new old
  | otherwise = absorbEdge old new
  where rank = relationPrecedence . edgeRelation

-- | Rank of a relation when two edges collapse onto one key (lower wins):
-- structure, then declared dependencies, then usage, then documentation and
-- spec links, then inference.
relationPrecedence :: Relation -> Int
relationPrecedence r = case r of
  Contains      -> 0
  Imports       -> 1
  Extends       -> 2
  Implements    -> 3
  Calls         -> 4
  References    -> 5
  Tests         -> 6
  Maps          -> 7
  Documents     -> 8
  Refines       -> 9
  Satisfies     -> 10
  Constrains    -> 11
  ConflictsWith -> 12
  Supersedes    -> 13
  DependsOn     -> 14
  Inferred      -> 15

-- | Convenience accessors for the edge-drop counts.
buildGraphStats :: Bool -> Extraction -> (Int, Int)
buildGraphStats directed = snd . buildGraphWithStats directed

buildGraphCounts :: Bool -> Extraction -> (Int, Int)
buildGraphCounts = buildGraphStats

edgeDropCounts :: Extraction -> (Int, Int)
edgeDropCounts = buildGraphStats False

unknownEndpointDropCount :: Extraction -> Int
unknownEndpointDropCount = fst . edgeDropCounts

duplicateKeyDropCount :: Extraction -> Int
duplicateKeyDropCount = snd . edgeDropCounts

-- | Merge two extractions (dedup nodes by id, combine edges)
--
-- Uses Map-based union for O(n₁ + n₂) deduplication instead of
-- list-based O(n₁ × n₂) rebuild. Critical for large codebases
-- where foldr mergeExtractions over 1000+ files causes OOM.
mergeExtractions :: Extraction -> Extraction -> Extraction
mergeExtractions a b =
  let mergedNodes = Map.unionWith preferDeclared (extNodes a) (extNodes b)
      mergedEdges = extEdges a `Map.union` extEdges b
  in Extraction
    { extractionNodes = mergedNodes
    , extractionEdges = mergedEdges
    , extractionErrors = extractionErrors a ++ extractionErrors b
    , extractionPendingCalls = extractionPendingCalls a ++ extractionPendingCalls b
    }

-- | On an id present in both extractions, keep the left node unless only the
-- right one is a declaration (has a line span). An importer emits a
-- placeholder for its import target under the target file's module-node id,
-- with no line span; whichever file merged first used to win, so a real
-- module node could be replaced by the placeholder (27 of 161 files of
-- solario-core `src/cli`). For consistent extractions (equal nodes on shared
-- ids) this is the plain left-biased union.
preferDeclared :: Node -> Node -> Node
preferDeclared l r
  | isNothing (nodeLineStart l), isJust (nodeLineStart r) = r
  | otherwise = l

-- | Merge two graphs (old graph takes precedence for overlapping nodes;
-- the new graph's exclusive keys are unioned in). `Data.Map.union` / `<>`
-- keeps the left operand.
-- Dangling edges are removed to keep adjacency lists consistent.
--
-- The 'gDirected' flag is pinned by a canonical, order-independent rule: the
-- result is directed iff either input view is directed. This makes the merge
-- content-confluent (AVI-658, M1 — design.md §3 theorem T1): for consistent
-- views the result is identical up to NodeId+weight iso regardless of operand
-- order, because node maps ('Map.union'), edge maps (filtered 'Map.union'),
-- 'adjFwd'/'adjBack' ('Set.union' over the shared edge set) and
-- 'computeGraphHash' (sorted keys) are each order-independent, so the formerly
-- operand-order-dependent 'gDirected' field was the sole blocker.
--
-- Caveat: 'gEmbeddingsPath' still follows the 'old' operand. It is transient
-- sidecar metadata excluded from the content-confluence iso notion and left
-- unchanged here (out of scope for M1).
mergeGraphs :: Graph -> Graph -> Graph
mergeGraphs old new =
  let directed = gDirected old || gDirected new -- canonical: directed iff any input view is directed (order-independent)
      mergedNodes = gNodes old <> gNodes new
      -- The old edge of a shared pair is kept, recording a call the new one
      -- carried ('absorbEdge', anonymous-and-module-level-callers D4).
      mergedEdges = Map.filterWithKey (\(src, tgt) _ -> Map.member src mergedNodes && Map.member tgt mergedNodes)
                      (Map.unionWith absorbEdge (gEdges old) (gEdges new))
      -- Rebuild adjacency from the merged edges using the exact buildGraph
      -- construction, so a folded incremental merge is structurally identical
      -- to a full build over the same edges (AVI-559 / G2 confluence) while
      -- staying order-independent (AVI-658 / M1 content-confluence).
      fwdAdj        = Map.fromListWith Set.union
          [(edgeSource e, Set.singleton (edgeTarget e)) | e <- Map.elems mergedEdges]
      reverseParts  = Map.fromListWith Set.union
          [(edgeTarget e, Set.singleton (edgeSource e)) | e <- Map.elems mergedEdges]
      mergedFwd     = fwdAdj
      mergedBwd     = if directed then reverseParts else reverseParts <> fwdAdj
      mergedEmbs  = case (gEmbeddings old, gEmbeddings new) of
                      (Just a, Just b) -> Just (Map.union a b)
                      (Just a, Nothing) -> Just a
                      (Nothing, Just b) -> Just b
                      (Nothing, Nothing) -> Nothing
    in Graph
     { gNodes         = mergedNodes
     , gEdges         = mergedEdges
     , gAdjFwd        = mergedFwd
     , gAdjBack       = mergedBwd
     , gDirected      = directed
     , gCompositions  = Nothing
     , gHash          = computeGraphHash mergedNodes mergedEdges
     , gEmbeddings    = mergedEmbs
     , gEmbeddingsPath = gEmbeddingsPath old
     }

-- | Add edges to an existing graph without creating a new Graph.
-- Updates gEdges, gAdjFwd, and gAdjBack in place (via immutable Map updates).
-- Preserves all other graph fields including embeddings and compositions.
-- For undirected graphs, each edge updates both forward and backward adjacency
-- in both directions. For directed graphs, source→target in fwd and target→source in back.
-- Dangling edges (source or target not in gNodes) are silently dropped.
addEdges :: Graph -> [Edge] -> Graph
addEdges graph edges =
  let nodes = gNodes graph
      existingEdges = gEdges graph
      directed = gDirected graph
      -- Filter out dangling edges
      validEdges = [e | e <- edges
                      , Map.member (edgeSource e) nodes
                      , Map.member (edgeTarget e) nodes]
      -- Merge edge map
      newEdgeMap = existingEdges `Map.union` Map.fromList [((edgeSource e, edgeTarget e), e) | e <- validEdges]
      -- Update forward adjacency: source -> target
      fwdUpdates = Map.fromListWith Set.union
        [(edgeSource e, Set.singleton (edgeTarget e)) | e <- validEdges]
      -- Update backward adjacency: target -> source
      bwdUpdates = Map.fromListWith Set.union
        [(edgeTarget e, Set.singleton (edgeSource e)) | e <- validEdges]
      -- For undirected graphs, also add reverse adjacency
      -- Merge per-node neighbour sets ('Map.unionWith'), never 'Map.union':
      -- the left-biased union kept a node's existing set and silently dropped
      -- every added edge incident to a node that already had neighbours, so
      -- inferred edges were invisible to clustering and traversal.
      merge = Map.unionWith Set.union
      (fwdAdj, bwdAdj) = if directed
        then (merge (gAdjFwd graph) fwdUpdates, merge (gAdjBack graph) bwdUpdates)
        else let revFwd = Map.fromListWith Set.union [(edgeTarget e, Set.singleton (edgeSource e)) | e <- validEdges]
                 revBwd = Map.fromListWith Set.union [(edgeSource e, Set.singleton (edgeTarget e)) | e <- validEdges]
             in (merge (gAdjFwd graph) (fwdUpdates `merge` revFwd)
                , merge (gAdjBack graph) (bwdUpdates `merge` revBwd))
      newHash = computeGraphHash nodes newEdgeMap
  in graph
    { gEdges    = newEdgeMap
    , gAdjFwd   = fwdAdj
    , gAdjBack  = bwdAdj
    , gHash     = newHash
    }

-- ───────────────────────────────────────────────
-- Analysis helpers
-- ───────────────────────────────────────────────

-- | Create a stub node for a file path when no real extraction is available.
-- Pure helper shared across extractors (UseCase and Infrastructure).
makeStubNode :: FilePath -> Node
makeStubNode filePath =
  let name = T.pack $ takeWhile (/= '.') $ reverse $ takeWhile (/= '/') $ reverse filePath
      dirHash = directoryHashOfFile filePath
      nodeId' = dirHash <> T.pack "_" <> name
   in Node
     { nodeId           = nodeId'
     , nodeLabel        = fromText name
     , nodeFileType     = CodeFile
      , nodeSourceFile   = fromText (T.pack filePath)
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

-- | The single node of a file-level format (office-and-xml-extraction): kind
-- @File@, labelled with the file name (extension kept), @source_file@ set to
-- the path. The id carries the extension so @pom.xml@ never collides with a
-- stub or module node of @pom.java@ in the same directory.
-- The directory part is the shared 64-bit 'directoryHash' (issue #362), so
-- same-named files (@strings.xml@, @pom.xml@) in different directories keep
-- distinct ids.
makeFileLevelNode :: FilePath -> Node
makeFileLevelNode filePath =
  let fileName = T.pack $ reverse $ takeWhile (/= '/') $ reverse filePath
      dirHash = directoryHashOfFile filePath
   in (makeStubNode filePath)
     { nodeId           = dirHash <> T.pack "_file_" <> fileName
     , nodeLabel        = fromText fileName
     , nodeKind         = Just (fromText (T.pack "File"))
     , nodePresentBits  = bitNodeKind
     }

-- | Check if a node is a file-level hub (synthetic AST node)
isFileNode :: Graph -> Node -> Bool
isFileNode g n =
  let label = toText (nodeLabel n)
      srcFile = toText (nodeSourceFile n)
      nid = nodeId n
      fwd = Map.findWithDefault Set.empty nid (gAdjFwd g)
      bwd = Map.findWithDefault Set.empty nid (gAdjBack g)
      deg = Set.size $ if gDirected g then fwd else fwd `Set.union` bwd
  in -- Method stub: starts with '.' and ends with ')'
     (not (T.null label) && T.singleton (T.head label) == "." && T.last label == ')')
     -- Low-degree function stub
     || (not (T.null label) && T.last label == ')' && deg <= 1)
     -- Label matches source filename
     || (not (T.null srcFile) && not (T.null label) && label == T.pack (takeFileName (T.unpack srcFile)))
  where
    takeFileName path = case T.breakOnEnd "/" (T.pack path) of
      (_, "") -> path
      (_, name) -> T.unpack $ T.dropWhile (== '/') name

-- | Check if a node is a concept node (injected semantic annotation)
isConceptNode :: Node -> Bool
isConceptNode n =
  let src = toText (nodeSourceFile n)
  in T.null src || (T.null $ T.takeWhileEnd (/= '.') src)

-- | Check if a node is generated / vendored / minified (injected by the
-- collapse detection pass). Such synthetic nodes carry the "Collapsed" kind
-- marker set by 'collapsedNode'; they are excluded from god-node and bridge
-- centrality so injected markers never dominate the structural analysis.
isGeneratedOrVendoredNode :: Node -> Bool
isGeneratedOrVendoredNode n = fmap toText (nodeKind n) == Just "Collapsed"

-- | Deterministic hash over everything a slice response serves, so any
-- mutation a client could see changes it (#371): per node (in id order) its
-- id, label, kind, community, file type, source file, start line and bridge
-- flag; per edge (in endpoint order) its endpoints, relation and weight.
-- Fields not served by a slice (signature, extra properties, degree cache)
-- are left out, so editing them does not invalidate clients' caches.
-- Uses FNV-1a 32-bit over the fields with separator bytes, returned as
-- 8-char hex — same scheme as resultHash in Score.hs. One pass over the
-- nodes and edges, no intermediate strings beyond the small numeric fields.
computeGraphHash :: Map NodeId Node -> Map (NodeId, NodeId) Edge -> Text
computeGraphHash nodes edges =
  let afterNodes = Map.foldlWithKey' hashNode fnvOffset32 nodes
      afterEdges = Map.foldlWithKey' hashEdge (fnvChar afterNodes '\x1e') edges
  in T.pack (printf32 afterEdges)
  where
    fnvOffset32 :: Word32
    fnvOffset32 = 2166136261

    fnvChar :: Word32 -> Char -> Word32
    fnvChar h c = (h `xor` fromIntegral (fromEnum c)) * 16777619

    -- A field followed by a unit separator, so adjacent fields cannot shift
    -- characters into one another.
    field :: Word32 -> Text -> Word32
    field h t = fnvChar (T.foldl' fnvChar h t) '\x1f'

    showField :: Show a => Word32 -> a -> Word32
    showField h = field h . T.pack . show

    optField :: Word32 -> Maybe Text -> Word32
    optField h = maybe (fnvChar h '\x1d') (\t -> field (fnvChar h '+') t)

    hashNode :: Word32 -> NodeId -> Node -> Word32
    hashNode h nid n =
      let h1 = field h nid
          h2 = field h1 (toText (nodeLabel n))
          h3 = optField h2 (toText <$> nodeKind n)
          h4 = optField h3 (T.pack . show <$> nodeCommunityId n)
          h5 = showField h4 (nodeFileType n)
          h6 = field h5 (toText (nodeSourceFile n))
          h7 = optField h6 (T.pack . show <$> nodeLineStart n)
          h8 = optField h7 (T.pack . show <$> nodeIsBridge n)
      in fnvChar h8 '\x1e'

    hashEdge :: Word32 -> (NodeId, NodeId) -> Edge -> Word32
    hashEdge h (a, b) e =
      let h1 = field (field h a) b
          h2 = field h1 (relationToText (edgeRelation e))
          h3 = weightField h2 (edgeWeight e)
      in fnvChar h3 '\x1e'

    -- The weight's IEEE-754 bits, eight bytes little end first. @-0.0@ is
    -- folded into @0.0@ (they compare equal and @-0.0@ reloads as @0.0@).
    weightField :: Word32 -> Double -> Word32
    weightField h w =
      let bits = castDoubleToWord64 (if w == 0 then 0 else w)
          byte :: Int -> Word32
          byte k = fromIntegral ((bits `shiftR` (8 * k)) .&. 0xFF)
          step acc k = (acc `xor` byte k) * 16777619
      in fnvChar (foldl' step h [0 .. 7]) '\x1f'

    printf32 :: Word32 -> String
    printf32 w =
      let hexDigits = "0123456789abcdef"
          toHex d = hexDigits !! d
          d0 = fromIntegral ((w `shiftR` 28) .&. 0xF)
          d1 = fromIntegral ((w `shiftR` 24) .&. 0xF)
          d2 = fromIntegral ((w `shiftR` 20) .&. 0xF)
          d3 = fromIntegral ((w `shiftR` 16) .&. 0xF)
          d4 = fromIntegral ((w `shiftR` 12) .&. 0xF)
          d5 = fromIntegral ((w `shiftR`  8) .&. 0xF)
          d6 = fromIntegral ((w `shiftR`  4) .&. 0xF)
          d7 = fromIntegral ( w         .&. 0xF)
      in [toHex d0, toHex d1, toHex d2, toHex d3, toHex d4, toHex d5, toHex d6, toHex d7]