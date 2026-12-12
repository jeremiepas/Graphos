-- | Domain configuration types for Graphos.
-- Re-export module — all types are defined in focused sub-modules.
-- Pure data types — no IO. Config file loading lives in Infrastructure.
module Graphos.Domain.Config
  ( -- * Extractor mode
    ExtractorMode(..)
  , ExtractorConfig(..)
  , defaultExtractors
  , builtInExtractorGrammars

    -- * Extraction granularity
  , Granularity(..)
  , defaultGranularity

    -- * PDF extraction modes
  , PdfExtractionMode(..)
  , defaultPdfExtractionMode

    -- * LSP configuration
  , LSPServerConfig(..)
  , CallHierarchyMode(..)
  , callHierarchyModeFromText
  , lspCallHierarchyMode
  , lspServer
  , defaultLSPServers
  , defaultLanguageIds

    -- * File extension configuration
  , FileExtensionConfig(..)
  , defaultFileExtensions

     -- * Neo4j configuration
  , Neo4jConfig(..)
  , defaultNeo4jConfig

     -- * Memgraph configuration
  , MemgraphConfig(..)
  , defaultMemgraphConfig

     -- * LLM labeling configuration
  , LabelingConfig(..)
  , defaultLabelingConfig

     -- * Observability configuration
  , ObservabilityConfig(..)
  , defaultObservabilityConfig
  , OtelConfig(..)
  , defaultOtelConfig

      -- * Embedding configuration
  , EmbeddingConfig(..)
  , defaultEmbeddingConfig
  , validateEmbeddingConfig

      -- * Semantic edge inference configuration
  , SemanticEdgesConfig(..)
  , defaultSemanticEdgesConfig
  , defaultPathExtensions

     -- * Vision configuration
  , VisionConfig(..)
  , defaultVisionConfig

      -- * Top-level configuration
  , GraphosConfig(..)
  , defaultGraphosConfig

     -- * Ingest configuration
  , IngestConfig(..)
  , IngestUrlConfig(..)
  , IngestCategoryConfig(..)
  , IngestCategories(..)
  , FileEntry(..)
  , defaultIngestConfig

     -- * Memory budget policy
  , Bytes
  , MemInfo(..)
  , Verdict(..)
  , MemoryBudgetSetting(..)
  , MemoryConfig(..)
  , defaultMemoryConfig
  , memorySafetyReserve
  , memoryBudgetFloor
  , memoryBudgetCeiling
  , deriveBudget
  , preFlightVerdict
  , projectedEmbeddingBytes
  , parseByteSize
  , formatBytes

     -- * Config merging
  , mergeGraphosConfig
  , mergeGraphosConfigPresent
  , egressSections
  , mergeObservabilityConfig

     -- * Multi-source configuration
  , SourceConfig(..)
  , mkSourceConfig
  , validSources

     -- * Content-cache policy
  , CacheConfig(..)
  , defaultCacheConfig

     -- * MCP per-request limits
  , MCPConfig(..)
  , defaultMCPConfig
  , mergeMCPConfig
  , validateMCPConfig

     -- * Recency weighting (temporal-context-scoring)
  , TemporalConfig(..)
  , defaultTemporalConfig
  , validateTemporalConfig

     -- * Discussed-node boost (conversation-reverse-index)
  , HistoryBoostConfig(..)
  , defaultHistoryBoostConfig
  , validateHistoryBoostConfig
     -- * Hybrid node search weights (semantic-node-search)
  , SemanticSearchConfig(..)
  , defaultSemanticSearchConfig
  , validateSemanticSearchConfig

     -- * Conversation summaries (conversation-summarization)
  , SummarizationConfig(..)
  , defaultSummarizationConfig
  , summarizationEnabled
  , summarizationProviders
  , validateSummarizationConfig

     -- * Declarative import resolution
  , ResolveKind(..)
  , ResolveConfig(..)
  , defaultResolveConfigs

     -- * Schema validation (extractors/resolve)
  , configSectionErrors
  , lspSectionErrors
  , validateLSPServerEntry
  , validateExtractorEntry
  , validateResolveEntry

     -- * Output directory resolution
  , defaultOutputDirName
  , resolveOutputDir
  , effectiveOutputDir
  ) where

import Graphos.Domain.Config.Cache
import Graphos.Domain.Config.Core
import Graphos.Domain.Config.Extraction
import Graphos.Domain.Config.Export
import Graphos.Domain.Config.Ingest
import Graphos.Domain.Config.Memory
import Graphos.Domain.Config.MCP
import Graphos.Domain.Config.Observability
import Graphos.Domain.Config.Output
import Graphos.Domain.Config.Resolve
import Graphos.Domain.Config.Validation
import Graphos.Domain.Config.Source
import Graphos.Domain.Config.Temporal
import Graphos.Domain.Config.SemanticSearch
import Graphos.Domain.Config.Summarization
import Graphos.Domain.Config.Vision