-- | Pure two-graph comparison.
--
-- 'graphDiff' (added/removed nodes and edges) is unchanged; 'changedNodes'
-- extends it with the id-intersection whose content differs, and
-- 'graphDiffWithChanges' bundles both for the @graphos diff@ command
-- (consumable-graph-outputs, graph-diff-cli).
module Graphos.Domain.Graph.Diff
  ( graphDiff
    -- * Changed-node detection
  , ChangedField(..)
  , changedFieldName
  , NodeChange(..)
  , nodeChangedFields
  , changedNodes
  , FullDiff(..)
  , graphDiffWithChanges
  ) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)

import Graphos.Domain.Types
import Graphos.Domain.Graph.Core (Graph(..))

graphDiff :: Graph -> Graph -> GraphDiff
graphDiff old new =
  let addedNodes = gNodes new `Map.difference` gNodes old
      removedNodes = gNodes old `Map.difference` gNodes new
      addedEdgePairs = gEdges new `Map.difference` gEdges old
      removedEdgePairs = gEdges old `Map.difference` gEdges new
      toEdgeMap m = Map.fromList [(edgeId e, e) | e <- Map.elems m]
  in GraphDiff
    { diffAddedNodes   = addedNodes
    , diffRemovedNodes  = removedNodes
    , diffAddedEdges   = toEdgeMap addedEdgePairs
    , diffRemovedEdges  = toEdgeMap removedEdgePairs
    }

-- | The node fields whose difference makes a shared id a /changed/ symbol.
data ChangedField
  = LabelChanged
  | KindChanged
  | SignatureChanged
  | SpanChanged       -- ^ line start or line end moved
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Stable lower-case name used by the report renderers.
changedFieldName :: ChangedField -> Text
changedFieldName LabelChanged     = "label"
changedFieldName KindChanged      = "kind"
changedFieldName SignatureChanged = "signature"
changedFieldName SpanChanged      = "span"

-- | A node present in both graphs with differing content.
data NodeChange = NodeChange
  { ncOld    :: Node
  , ncNew    :: Node
  , ncFields :: [ChangedField]   -- ^ non-empty, in 'ChangedField' order
  } deriving (Eq, Show)

-- | The fields that differ between two versions of a node (empty = unchanged).
nodeChangedFields :: Node -> Node -> [ChangedField]
nodeChangedFields o n =
  [ f | (f, differs) <-
          [ (LabelChanged,     nodeLabel o /= nodeLabel n)
          , (KindChanged,      nodeKind o /= nodeKind n)
          , (SignatureChanged, nodeSignature o /= nodeSignature n)
          , (SpanChanged,      nodeLineStart o /= nodeLineStart n
                                 || nodeLineEnd o /= nodeLineEnd n)
          ]
      , differs ]

-- | Nodes whose id exists in both graphs but whose label, kind, signature or
-- span differs. One pass over the id-intersection: O(n + m).
changedNodes :: Graph -> Graph -> Map NodeId NodeChange
changedNodes old new =
  Map.mapMaybe id $ Map.intersectionWith classify (gNodes old) (gNodes new)
  where
    classify o n = case nodeChangedFields o n of
      [] -> Nothing
      fs -> Just (NodeChange o n fs)

-- | 'graphDiff' plus the changed-node map.
data FullDiff = FullDiff
  { fullBase    :: GraphDiff
  , fullChanged :: Map NodeId NodeChange
  } deriving (Eq, Show)

graphDiffWithChanges :: Graph -> Graph -> FullDiff
graphDiffWithChanges old new = FullDiff (graphDiff old new) (changedNodes old new)
