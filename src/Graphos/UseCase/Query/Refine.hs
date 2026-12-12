{-# LANGUAGE StrictData #-}
module Graphos.UseCase.Query.Refine
  ( -- * Types
    EdgeMode(..)
  , RefineConfig(..)
  , defaultRefineConfig

    -- * Refining
  , refineEdges
  , collapseSelfEdges
  , dedupDeclarations
  , elideLabel
  , refineNodes
  , refineResponse
  , keepSemanticEdge
  , isNoiseContainsTarget

    -- * Explorer filters (explorer-queries)
  , ExplorerFilter(..)
  , emptyExplorerFilter
  , isExplorerFilterActive
  , ExplorerFilterOpts(..)
  , emptyExplorerFilterOpts
  , resolveExplorerFilter
  , fileTypeNames
  , parseFileTypeName
  , explorerNodeKeep
  , mixedOnlyWarning
  , filterScoredSubgraph
  , applyExplorerFilter
  ) where

import Data.Char (isSpace)
import Data.List (sortOn, uncons)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Short (toText)

import Graphos.Domain.Types (NodeId, Node(..), FileType(..))
import Graphos.Domain.Graph.Score (ScoredNode(..), QueryResponse(..), resultHash)
import Graphos.Domain.Graph.Index (GraphIndex, communityOfNode)
import Graphos.Domain.Community.Composition (CommunityComposition(..), CompositionMap)

data EdgeMode = Semantic | All
  deriving (Eq, Show, Read)

data RefineConfig = RefineConfig
  { rcEdgeMode   :: !EdgeMode
  , rcLabelWidth :: !Int
  } deriving (Eq, Show)

defaultRefineConfig :: RefineConfig
defaultRefineConfig = RefineConfig
  { rcEdgeMode   = Semantic
  , rcLabelWidth = 120
  }

-- | Trivia tokens: labels that are noise when appearing as Contains-edge targets.
triviaTokens :: Set Text
triviaTokens = Set.fromList
  [ "undefined", "unknown", "null"
  , "void", "unit", "never", "any", "object"
  , "promise", "result", "option", "either"
  , "true", "false", "none", "some"
  ]

-- | Check if a label is trivia.
isTrivia :: Text -> Bool
isTrivia label =
  let lower = T.toLower (T.strip label)
  in lower `Set.member` triviaTokens
     || (T.length lower <= 3 && not (T.null lower))

-- | Check if a label is a single-token type parameter (e.g. "T", "A").
isSingleTokenTypeParam :: Text -> Bool
isSingleTokenTypeParam label =
  let trimmed = T.strip label
  in T.length trimmed == 1 || (T.length trimmed <= 3 && T.all (\c -> c >= 'A' && c <= 'Z') trimmed)

-- | Filter edges based on EdgeMode.
-- In Semantic mode, drops Contains edges whose target label is trivia
-- or whose target is a leaf with degree 1 and label length > 200.
refineEdges :: EdgeMode
            -> Map NodeId Node
            -> [(Text, Text, Text, Double)]
            -> [(Text, Text, Text, Double)]
refineEdges All _ edges = edges
refineEdges Semantic nodeMap edges = filter (keepSemanticEdge nodeMap) edges

-- | The 'Semantic' edge predicate of 'refineEdges': a @contains@ edge is kept
-- unless its target label is trivia, a single-token type parameter, or a long
-- leaf; every other relation is kept.
keepSemanticEdge :: Map NodeId Node -> (Text, Text, Text, Double) -> Bool
keepSemanticEdge nodeMap (_src, tgt, rel, _conf) =
  case rel of
    "contains" ->
      let tgtNode = Map.lookup tgt nodeMap
          tgtLabel = maybe tgt (toText . nodeLabel) tgtNode
          pass = not (isTrivia tgtLabel || isSingleTokenTypeParam tgtLabel)
          check = maybe True (\n -> maybe False (\d -> d > 1 || T.length (toText (nodeLabel n)) <= 200) (nodeDegree n)) tgtNode
      in pass && check
    _ -> True

-- | Collapse self-edges: remove edges where source == target.
collapseSelfEdges :: [(Text, Text, Text, Double)] -> [(Text, Text, Text, Double)]
collapseSelfEdges = filter (\(src, tgt, _, _) -> src /= tgt)

-- | Strip common declaration prefixes from a label, returning the base name.
stripDeclarationPrefix :: Text -> Text
stripDeclarationPrefix label =
  let prefixes = [ "export const ", "export let ", "export var ", "export function "
                 , "export class ", "export interface ", "export type ", "export enum "
                 , "const ", "let ", "var ", "function ", "class ", "interface "
                 , "type ", "enum ", "public ", "private ", "protected ", "static "
                 , "async ", "abstract ", "readonly "
                 ]
  in foldl (\acc prefix ->
              if prefix `T.isPrefixOf` T.toLower label
              then T.drop (T.length prefix) label
              else acc
           ) label prefixes

-- | Group key for deduplication: (sourceFile, lineStart, strippedLabel).
type DedupKey = (Text, Maybe Int, Text)

-- | Deduplicate nodes whose labels differ only by declaration prefix,
-- given that they share the same source file and line.
-- Merged nodes keep the shortest label and union their edges.
dedupDeclarations :: Map NodeId Node
                  -> [ScoredNode]
                  -> [(Text, Text, Text, Double)]
                  -> ([ScoredNode], [(Text, Text, Text, Double)])
dedupDeclarations nodeMap nodes edges =
  let grouped :: Map DedupKey [ScoredNode]
      grouped = Map.fromListWith (++) [(dedupKeyOf n, [n]) | n <- nodes]
      (mergedNodes, mergeMap) = mergeGroups grouped
      remapEdge (src, tgt, rel, conf) =
        let newSrc = Map.findWithDefault src src mergeMap
            newTgt = Map.findWithDefault tgt tgt mergeMap
        in (newSrc, newTgt, rel, conf)
      newEdges = map remapEdge edges
  in (mergedNodes, newEdges)
  where
    dedupKeyOf n = case Map.lookup (snNodeId n) nodeMap of
      Just orig -> (snSourceFile n, nodeLineStart orig, T.toLower (stripDeclarationPrefix (snLabel n)))
      Nothing   -> (snSourceFile n, Nothing, T.toLower (stripDeclarationPrefix (snLabel n)))
    mergeGroups groups = foldl mergeGroup ([], Map.empty) (Map.toList groups)
    mergeGroup (accNodes, accMap) (_, [])      = (accNodes, accMap)
    mergeGroup (accNodes, accMap) (_, [single]) = (single : accNodes, accMap)
    mergeGroup (accNodes, accMap) (_, dupes@(_:_:_)) =
      let sorted = sortOn (T.length . snLabel) dupes
          rep = case uncons sorted of Just (r, _) -> r; Nothing -> error "impossible: dupes is non-empty"
          repId = snNodeId rep
          ids = map snNodeId dupes
          newMap = foldl (\m nid -> Map.insert nid repId m) accMap ids
      in (rep : accNodes, newMap)

-- | Elide a label at a word boundary, keeping it under the given width.
-- If the label exceeds the width, truncate at the last word boundary before
-- the limit and append "…".
elideLabel :: Int -> Text -> Text
elideLabel width label
  | T.length label <= width = label
  | otherwise =
      let prefix = T.take (max 1 (width - 1)) label
          trimmed = T.dropWhileEnd isSpace prefix
          (beforeLastWord, _) = T.breakOnEnd " " (T.init trimmed)
          result = if T.null beforeLastWord || T.length beforeLastWord < 2
                   then T.take width label <> "…"
                   else T.stripEnd beforeLastWord <> "…"
      in result

-- | Refine scored nodes: apply label elision.
refineNodes :: Int -> [ScoredNode] -> [ScoredNode]
refineNodes labelWidth nodes = map elideNodeLabel nodes
  where
    elideNodeLabel n = n { snLabel = elideLabel labelWidth (snLabel n) }

-- | Full refine pipeline for a QueryResponse.
-- Applies: edge filtering, self-edge collapse, declaration dedup, label elision.
refineResponse :: RefineConfig
               -> Map NodeId Node
               -> QueryResponse
               -> QueryResponse
refineResponse cfg nodeMap resp =
  let edgeMode = rcEdgeMode cfg
      labelWidth = rcLabelWidth cfg
      edges1 = refineEdges edgeMode nodeMap (qrespEdges resp)
      edges2 = collapseSelfEdges edges1
      (dedupedNodes, edges3) = dedupDeclarations nodeMap (qrespNodes resp) edges2
      finalNodes = refineNodes labelWidth dedupedNodes
  in resp { qrespNodes = finalNodes, qrespEdges = edges3 }

-- | Whether a node is noise as the target of a @contains@ edge, by the
-- documented 'Semantic' rule: a trivia label, a single-token type parameter,
-- or a degree-1 leaf with a label over 200 characters. A node without a
-- recorded degree is not treated as a leaf. Used by @around@, whose subject is
-- never noise (see "Graphos.UseCase.Query.Explorer").
isNoiseContainsTarget :: Node -> Bool
isNoiseContainsTarget n =
  let label = toText (nodeLabel n)
  in isTrivia label || isSingleTokenTypeParam label
     || (nodeDegree n == Just 1 && T.length label > 200)

-- ───────────────────────────────────────────────
-- Explorer filters (explorer-queries)
-- ───────────────────────────────────────────────

-- | Post-filter applied to a query-family result set. It narrows which nodes
-- are returned and never changes the query algorithm.
data ExplorerFilter = ExplorerFilter
  { efFiletype  :: !(Maybe FileType)  -- ^ keep only nodes of this file type
  , efKind      :: !(Maybe Text)      -- ^ keep only nodes whose @kind@ is exactly this
  , efMixedOnly :: !Bool              -- ^ drop nodes of communities with @mixed_ratio == 0@
  } deriving (Eq, Show)

-- | The identity filter.
emptyExplorerFilter :: ExplorerFilter
emptyExplorerFilter = ExplorerFilter
  { efFiletype  = Nothing
  , efKind      = Nothing
  , efMixedOnly = False
  }

-- | Whether the filter narrows anything at all.
isExplorerFilterActive :: ExplorerFilter -> Bool
isExplorerFilterActive ef = ef /= emptyExplorerFilter

-- | The filter flags as typed on the command line, before the
-- @--code-only@ / @--doc-only@ shorthands are reconciled with @--filetype@.
data ExplorerFilterOpts = ExplorerFilterOpts
  { efoFiletype  :: !(Maybe FileType)
  , efoKind      :: !(Maybe Text)
  , efoMixedOnly :: !Bool
  , efoCodeOnly  :: !Bool
  , efoDocOnly   :: !Bool
  } deriving (Eq, Show)

-- | No filter flag given.
emptyExplorerFilterOpts :: ExplorerFilterOpts
emptyExplorerFilterOpts = ExplorerFilterOpts Nothing Nothing False False False

-- | Reconcile the shorthands with @--filetype@. @--code-only@ is
-- @--filetype code@ and @--doc-only@ is @--filetype doc@; contradictory
-- combinations are an error naming both flags. A shorthand repeated by the
-- matching @--filetype@ is accepted.
resolveExplorerFilter :: ExplorerFilterOpts -> Either Text ExplorerFilter
resolveExplorerFilter o = do
  ft <- case (efoCodeOnly o, efoDocOnly o, efoFiletype o) of
    (True, True, _)               -> Left "--code-only conflicts with --doc-only"
    (True, False, Nothing)        -> Right (Just CodeFile)
    (True, False, Just CodeFile)  -> Right (Just CodeFile)
    (True, False, Just other)     -> Left ("--code-only conflicts with --filetype " <> fileTypeName other)
    (False, True, Nothing)        -> Right (Just DocFile)
    (False, True, Just DocFile)   -> Right (Just DocFile)
    (False, True, Just other)     -> Left ("--doc-only conflicts with --filetype " <> fileTypeName other)
    (False, False, mft)           -> Right mft
  let kind = case fmap T.strip (efoKind o) of
        Just k | not (T.null k) -> Just k
        _                       -> Nothing
  pure ExplorerFilter { efFiletype = ft, efKind = kind, efMixedOnly = efoMixedOnly o }

-- | The file-type names accepted by @--filetype@, as @graph.json@ spells them.
fileTypeNames :: [(Text, FileType)]
fileTypeNames =
  [ ("code", CodeFile), ("doc", DocFile), ("paper", PaperFile), ("image", ImageFile)
  , ("video", VideoFile), ("audio", AudioFile), ("office", OfficeFile) ]

-- | Parse a @--filetype@ value (case-insensitive).
parseFileTypeName :: Text -> Maybe FileType
parseFileTypeName t = lookup (T.toLower (T.strip t)) fileTypeNames

fileTypeName :: FileType -> Text
fileTypeName ft = case [ n | (n, f) <- fileTypeNames, f == ft ] of
  (n:_) -> n
  []    -> T.pack (show ft)

-- | Whether a node passes the filter. @--mixed-only@ keeps a node whose
-- community is unknown or has no composition (no drop on missing data), and is
-- a no-op when the composition map is empty (legacy graph).
explorerNodeKeep :: ExplorerFilter -> GraphIndex -> CompositionMap -> Node -> Bool
explorerNodeKeep ef idx comps n = filetypeOk && kindOk && mixedOk
  where
    filetypeOk = maybe True (== nodeFileType n) (efFiletype ef)
    kindOk = case efKind ef of
      Nothing -> True
      Just k  -> fmap toText (nodeKind n) == Just k
    mixedOk
      | not (efMixedOnly ef) || Map.null comps = True
      | otherwise =
          case maybe (nodeCommunityId n) Just (communityOfNode (nodeId n) idx) of
            Nothing  -> True
            Just cid -> maybe True ((> 0) . ccMixedRatio) (Map.lookup cid comps)

-- | The warning owed when @--mixed-only@ cannot filter (no compositions).
mixedOnlyWarning :: ExplorerFilter -> CompositionMap -> Maybe Text
mixedOnlyWarning ef comps
  | efMixedOnly ef && Map.null comps =
      Just "--mixed-only ignored: no community compositions available (legacy graph)"
  | otherwise = Nothing

-- | Drop the scored nodes failing @keep@, then every edge with an endpoint on
-- a dropped node. Result edges name their endpoints by label (and, in some
-- paths, by id), so an endpoint is matched against both; a key shared with a
-- kept node is never treated as dropped.
filterScoredSubgraph
  :: Map NodeId Node
  -> (ScoredNode -> Bool)
  -> [ScoredNode]
  -> [(Text, Text, Text, Double)]
  -> ([ScoredNode], [(Text, Text, Text, Double)])
filterScoredSubgraph nodeMap keep nodes edges =
  let (kept, dropped) = foldr (\sn (k, d) -> if keep sn then (sn : k, d) else (k, sn : d)) ([], []) nodes
      keysOf sn = Set.fromList (snNodeId sn : snLabel sn : maybe [] (\n -> [toText (nodeLabel n)]) (Map.lookup (snNodeId sn) nodeMap))
      keptKeys = Set.unions (map keysOf kept)
      droppedKeys = Set.unions (map keysOf dropped) `Set.difference` keptKeys
      touches (src, tgt, _, _) = src `Set.member` droppedKeys || tgt `Set.member` droppedKeys
  in if null dropped then (nodes, edges) else (kept, filter (not . touches) edges)

-- | Apply an 'ExplorerFilter' to a scored 'QueryResponse': nodes failing the
-- filter are dropped, with the edges touching them, and the result-set hash is
-- recomputed over the remaining nodes. The empty filter is the identity.
-- Applied before 'refineResponse', while node labels are still unelided.
applyExplorerFilter
  :: ExplorerFilter
  -> Map NodeId Node
  -> GraphIndex
  -> CompositionMap
  -> QueryResponse
  -> QueryResponse
applyExplorerFilter ef nodeMap idx comps resp
  | not (isExplorerFilterActive ef) = resp
  | otherwise =
      let keep sn = maybe False (explorerNodeKeep ef idx comps) (Map.lookup (snNodeId sn) nodeMap)
          (nodes, edges) = filterScoredSubgraph nodeMap keep (qrespNodes resp) (qrespEdges resp)
      in resp { qrespNodes = nodes
              , qrespEdges = edges
              , qrespHash  = resultHash (map snNodeId nodes)
              }
