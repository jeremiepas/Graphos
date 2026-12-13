-- | Label types of the fgl (Functional Graph Library) view of a Graphos graph,
-- and accessors over them.
--
-- The conversion itself is 'Graphos.Domain.Graph.Analysis.toCachedFGL', which
-- numbers nodes sequentially through a Map and is therefore bijective. The
-- former hash-keyed adapter (@nidToInt@, @toFGL@, @fromFGL@) was removed
-- (#375): its base-31 hash let distinct ids collide, and fgl's @mkGraph@
-- silently merged the colliding nodes.
--
-- IMPORTANT: This module must NOT import Graphos.Domain.Graph to avoid
-- cyclic dependencies.

module Graphos.Domain.Graph.FGL
  ( -- * Type aliases for clarity
    FGLNodeLabel
  , FGLEdgeLabel
  , FGLGraph
  
    -- * Helper functions
  , fglNodeId
  , fglNodeData
  , fglEdgeRelation
  , fglEdgeConfidence
  , fglEdgeData
  ) where

import Data.Graph.Inductive.PatriciaTree (Gr)

import Graphos.Domain.Types (NodeId, Node, Edge, Relation, Confidence)

-- | Node label in fgl representation: (NodeId, Node)
type FGLNodeLabel = (NodeId, Node)

-- | Edge label in fgl representation: (Relation, Confidence, Edge)
type FGLEdgeLabel = (Relation, Confidence, Edge)

-- | The fgl graph type specialized to our labels
type FGLGraph = Gr FGLNodeLabel FGLEdgeLabel

-- | Extract NodeId from fgl node label
fglNodeId :: FGLNodeLabel -> NodeId
fglNodeId (nid, _) = nid

-- | Extract Node data from fgl node label
fglNodeData :: FGLNodeLabel -> Node
fglNodeData (_, n) = n

-- | Extract Relation from fgl edge label
fglEdgeRelation :: FGLEdgeLabel -> Relation
fglEdgeRelation (rel, _, _) = rel

-- | Extract Confidence from fgl edge label
fglEdgeConfidence :: FGLEdgeLabel -> Confidence
fglEdgeConfidence (_, conf, _) = conf

-- | Extract full Edge data from fgl edge label
fglEdgeData :: FGLEdgeLabel -> Edge
fglEdgeData (_, _, e) = e