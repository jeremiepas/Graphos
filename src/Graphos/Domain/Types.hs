-- | Core domain types for Graphos (re-export hub).
-- All types are defined in focused sub-modules; this module re-exports
-- everything for backward compatibility.
module Graphos.Domain.Types
  (     -- * Node types
    NodeId
  , Node(..)
  , FileType(..)
  , bitNodeLineStart, bitNodeLineEnd, bitNodeSignature
  , bitNodeCommunityId, bitNodeKind, bitNodeDegree
  , bitNodeIsBridge, bitNodeExtra, bitNodeSource
  , computePresentBits
  , isFieldPresent, setFieldPresent, clearFieldPresent

    -- * Edge types
  , EdgeId(..)
  , Edge(..)
  , Relation(..)
  , relationToText
  , textToRelation
  , Confidence(..)
  , alsoRelations
  , edgeCarries
  , absorbEdge


    -- * graph.json contract
  , graphFileSchemaVersion
  , graphFileTopLevelKeys
  , graphFileRequiredKeys

    -- * JGF document contract
  , module Graphos.Domain.Types.JGF

    -- * Extraction types
  , Extraction(..)
  , ExtractionError(..)
  , PendingCall(..)
  , PendingScope(..)
  , emptyExtraction
  , extractionFromLists
  , extNodes
  , extEdges

      -- * Graph types
    , LabeledGraph
    , NullModel(..)


    -- * Community types
  , CommunityId
  , CommunityMap
  , CohesionMap

    -- * Push mode types
  , PushMode(..)

    -- * Analysis types
  , Analysis(..)
  , ClusterQuality(..)
  , ClusterEvalRow(..)
  , ClusterEvalReport(..)
  , BunchRunInfo(..)
  , HierarchyLevel(..)
  , CommunityHierarchy(..)
  , HierarchyRun(..)
  , BunchSkip(..)
  , GodNode(..)
  , SurprisingConnection(..)
  , SuggestedQuestion(..)
  , GraphDiff(..)
  , CommunityAggregate(..)

    -- * Hyperedge types (legacy)
  , Hyperedge(..)

      -- * Detection types
  , Detection(..)
  , FileClass(..)
  , isSourceClass
  , ExclusionCounts(..)
  , emptyExclusionCounts
  , FileCategory(..)

    -- * Ingest types
  , IngestResult(..)
  , IngestEmbedding(..)
  , emptyIngestEmbedding
  , IngestIndex(..)
  , emptyIngestIndex
  , addToIndex
  , lookupEmbedding
  , mergeIndex
  , lookupIndex
  , isFileUpToDate
  , indexSize

    -- * Configuration
  , PipelineConfig(..)
  , EdgeDensity(..)
  , defaultConfig
  , GraphosConfig(..)
  , CacheConfig(..)
  , defaultGraphosConfig
  , Neo4jConfig(..)
  , defaultNeo4jConfig
  , MemgraphConfig(..)
  , defaultMemgraphConfig
  , LabelingConfig(..)
  , defaultLabelingConfig
  , ObservabilityConfig(..)
  , defaultObservabilityConfig
  , mergeGraphosConfig
  , mergeObservabilityConfig
  , ExtractorMode(..)
  , ExtractorConfig(..)
  , defaultExtractors
  , Granularity(..)
  , defaultGranularity
  , EmbeddingConfig(..)
  , defaultEmbeddingConfig
  , VisionConfig(..)
  , defaultVisionConfig
  , Bytes
  , MemInfo(..)
  , MemoryBudgetSetting(..)
  , MemoryConfig(..)
  , defaultMemoryConfig
  , deriveBudget

    -- * Incremental writer handle
  , IncrementalWriter(..)
  ) where

import Graphos.Domain.Types.Node
  ( NodeId, Node(..), FileType(..)
  , bitNodeLineStart, bitNodeLineEnd, bitNodeSignature
  , bitNodeCommunityId, bitNodeKind, bitNodeDegree
  , bitNodeIsBridge, bitNodeExtra, bitNodeSource
  , computePresentBits
  , isFieldPresent, setFieldPresent, clearFieldPresent
  )
import Graphos.Domain.Types.Writer (IncrementalWriter(..))
import Graphos.Domain.Types.Edge (EdgeId(..), Edge(..), Relation(..), relationToText, textToRelation, Confidence(..), alsoRelations, edgeCarries, absorbEdge)
import Graphos.Domain.Types.GraphFile (graphFileSchemaVersion, graphFileTopLevelKeys, graphFileRequiredKeys)
import Graphos.Domain.Types.JGF
import Graphos.Domain.Types.Graph (Extraction(..), ExtractionError(..), PendingCall(..), PendingScope(..), emptyExtraction, extractionFromLists, extNodes, extEdges, LabeledGraph, CommunityId, CommunityMap, CohesionMap, NullModel(..), PushMode(..), GraphDiff(..), Hyperedge(..))
import Graphos.Domain.Types.Pipeline (PipelineConfig(..), EdgeDensity(..), defaultConfig, Detection(..), FileClass(..), isSourceClass, ExclusionCounts(..), emptyExclusionCounts, FileCategory(..))
import Graphos.Domain.Types.Analysis (Analysis(..), ClusterQuality(..), ClusterEvalRow(..), ClusterEvalReport(..), BunchSkip(..), BunchRunInfo(..), HierarchyLevel(..), CommunityHierarchy(..), HierarchyRun(..), GodNode(..), SurprisingConnection(..), SuggestedQuestion(..), CommunityAggregate(..))
import Graphos.Domain.Types.Ingest (IngestResult(..), IngestEmbedding(..), emptyIngestEmbedding, IngestIndex(..), emptyIngestIndex, addToIndex, lookupEmbedding, mergeIndex, lookupIndex, indexSize, isFileUpToDate)
import Graphos.Domain.Config (GraphosConfig(..), defaultGraphosConfig, CacheConfig(..), Neo4jConfig(..), defaultNeo4jConfig, MemgraphConfig(..), defaultMemgraphConfig, LabelingConfig(..), defaultLabelingConfig, ObservabilityConfig(..), defaultObservabilityConfig, mergeGraphosConfig, mergeObservabilityConfig, ExtractorMode(..), ExtractorConfig(..), defaultExtractors, Granularity(..), defaultGranularity, EmbeddingConfig(..), defaultEmbeddingConfig, VisionConfig(..), defaultVisionConfig, Bytes, MemInfo(..), MemoryBudgetSetting(..), MemoryConfig(..), defaultMemoryConfig, deriveBudget)
