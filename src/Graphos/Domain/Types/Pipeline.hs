-- | Pipeline configuration and detection types.
-- Pure data types with no IO dependencies.
module Graphos.Domain.Types.Pipeline
  ( -- * Configuration
    PipelineConfig(..)
  , EdgeDensity(..)
  , Neo4jPushMode(..)
  , Neo4jStreamingConfig(..)
  , MemgraphPushMode(..)
  , defaultConfig

    -- * CLI token vocabularies (cli-enum-flag-vocabulary D2)
  , edgeDensityTokens
  , edgeDensityAliases
  , neo4jPushModeTokens
  , neo4jPushModeAliases
  , memgraphPushModeTokens
  , memgraphPushModeAliases

    -- * Checkpoint & resume
  , PipelineStep(..)
  , PipelineCheckpoint(..)

    -- * Pipeline state (spec-compliant names)
  , PipelineState(..)
  , PipelineStage
  , initialPipelineState
  , advanceStage
  , checkpointPath

      -- * Detection types
    , Detection(..)
    , FileClass(..)
   , FileMeta(..)
   , isSourceClass
   , ExclusionCounts(..)
   , emptyExclusionCounts
   , FileCategory(..)
   ) where

import Data.Aeson (ToJSON(..), FromJSON(..), object, (.=), (.:), withObject, withText)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Control.DeepSeq (NFData(..))
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Conc (numCapabilities)
import GHC.Generics (Generic)

import Graphos.Domain.Config (GraphosConfig, defaultGraphosConfig, Granularity, OtelConfig(..), defaultOtelConfig, IngestConfig, defaultIngestConfig)
import Graphos.Domain.Config.Detection (DetectionMode(..))
import Graphos.Domain.HtmlMode (HtmlExportMode(..), defaultHtmlEmbedThreshold)
import Graphos.Domain.Config.Clustering (ClusteringOverrides, noClusteringOverrides)
import Graphos.Infrastructure.FileSystem.Ignore (AnnotatedPattern)

-- | Pipeline configuration
data PipelineConfig = PipelineConfig
  { cfgInputPath    :: FilePath
  , cfgOutputDir    :: FilePath
  , cfgDirected     :: Bool
  , cfgDeepMode    :: Bool
  , cfgNoViz        :: Bool
  , cfgUpdate       :: Bool
  , cfgClusterOnly  :: Bool
  , cfgNoCluster    :: Bool          -- ^ Skip clustering entirely (--no-cluster)
  , cfgFresh        :: Bool          -- ^ Force full extraction, ignoring any existing checkpoint (--fresh / --no-checkpoint)
  , cfgLabel        :: Bool          -- ^ Use LLM to label communities (--label)
  , cfgObsidian     :: Bool
  , cfgObsidianDir  :: Maybe FilePath
  , cfgNeo4j        :: Bool
  , cfgNeo4jPush    :: Maybe Text  -- URI
  , cfgNeo4jPushMode :: Neo4jPushMode  -- ^ how much data to push to Neo4j (default: SubgraphPush for >10k nodes)
  , cfgNeo4jSubgraphSize :: Int   -- ^ representatives per community for subgraph mode (default: 7)
  , cfgMCP          :: Maybe FilePath
  , cfgSVG          :: Bool
  , cfgGraphML      :: Bool
  , cfgWatch        :: Bool
  , cfgWiki         :: Bool
  , cfgVerbose      :: Bool  -- ^ --verbose: show DEBUG level logs
  , cfgDebug        :: Bool  -- ^ --debug: show TRACE level logs + internal details
  , cfgEdgeDensity  :: EdgeDensity  -- ^ how many inferred edges to add
  , cfgResolution   :: Maybe Double -- ^ --resolution: Leiden gamma, higher = more, smaller communities; 'Nothing' = auto-tuned by graph size (community-detection)
  , cfgMinCommSize  :: Maybe Int    -- ^ --min-comm-size: minimum community size; 'Nothing' = auto-tuned by graph size
  , cfgMaxLeidenIterations :: Maybe Int -- ^ --max-leiden-iterations: 'Nothing' = auto-tuned by graph size
  , cfgThreads      :: Int          -- ^ number of parallel extraction threads (default: numCapabilities)
  , cfgCommunityGraph :: Bool      -- ^ export community-level graph JSON for LLM navigation
  , cfgGraphosConfig :: GraphosConfig  -- ^ LSP servers, language IDs, file extensions (config-driven)
  , cfgNeo4jStreaming :: Maybe Neo4jStreamingConfig  -- ^ Push nodes to Neo4j during extraction (streaming)
  , cfgMemgraph      :: Bool          -- ^ Export Cypher for Memgraph (--memgraph)
  , cfgMemgraphPush  :: Maybe Text   -- ^ Push to Memgraph at Bolt URI (--memgraph-push)
  , cfgMemgraphPushMode :: MemgraphPushMode
  , cfgMemgraphSubgraphSize :: Int
  , cfgMetricsPort   :: Maybe Int                   -- ^ Prometheus metrics server port (e.g. Just 9190)
  , cfgOtelEnabled   :: Bool                         -- ^ Enable OTLP export (--otel flag)
  , cfgOtelConfig     :: OtelConfig                   -- ^ OpenTelemetry configuration
  , cfgDebugTraceDir  :: Maybe FilePath               -- ^ Directory for debug trace JSONL files
  , cfgEmbed          :: Bool                          -- ^ Enable embedding generation for ingested files (--embed)
  , cfgOtelShutdownTimeout :: Int                      -- ^ OTel shutdown timeout in seconds (--otel-shutdown-timeout, default: 10)
  , cfgVision         :: Bool                          -- ^ Enable vision analysis (--vision)
  , cfgNoObservability :: Bool                         -- ^ Disable all observability (--no-observability)
  , cfgGranularity    :: Maybe Granularity             -- ^ CLI granularity override (--granularity)
  , cfgIngest         :: IngestConfig                  -- ^ Single-file ingest configuration
  , cfgTimeout        :: Maybe Int                     -- ^ Pipeline timeout in seconds (Nothing = unlimited)
  , cfgNoSemanticEdges    :: Bool                      -- ^ Disable semantic code↔doc edge inference (--no-semantic-edges)
  , cfgForceSemanticEdges :: Bool                      -- ^ Force semantic inference, bypass scale cap + auto-skip (--force-semantic-edges)
   , cfgIgnorePatterns     :: [AnnotatedPattern]        -- ^ CLI-provided --ignore patterns merged with .gitignore/.graphosignore
  , cfgRtsProfile         :: Bool                      -- ^ Enable RTS profiling output (+RTS -s -h) (--rts-profile)
  , cfgMaxHeap            :: Maybe Int                 -- ^ Max heap size in MB (+RTS -M <size>) (--max-heap)
     , cfgLspConcurrency     :: Int                       -- ^ Max concurrent LSP server processes (--lsp-concurrency)
     , cfgStrictGraph        :: Bool                      -- ^ Fail-fast on corrupt graph.json at startup (default: True; --no-strict-graph disables)
      -- ^ AVI-534 SG-1: cap on sampled betweenness sources (default 500).
     , cfgMaxSampledSources  :: Int
      -- ^ AVI-534 SG-2: node count above which exact O(N·M) all-pairs
      -- betweenness is bypassed in favour of the sampled estimator (default 10000).
     , cfgExactBetweennessNodeCap :: Int
     , cfgDetectionMode      :: Maybe DetectionMode       -- ^ CLI --detect-mode override (exclude|collapse|off)
     , cfgDetectDisabled     :: Bool                      -- ^ --no-detect: force detection off
     , cfgMinifiedThreshold  :: Maybe Int                 -- ^ CLI --minified-threshold override
     , cfgFailOnLowMemory    :: Bool                      -- ^ --fail-on-low-memory: abort (instead of warn) when available memory is below the budget
     , cfgNoMemoryBudget     :: Bool                      -- ^ --no-memory-budget: opt out of the derived default heap budget (uncapped run + WARN)
     , cfgActiveBudgetBytes  :: Maybe Integer             -- ^ Active RTS heap budget in bytes (set by Main after budget establishment; not a CLI flag)
, cfgMaxCommunityFraction :: Double                  -- ^ Effective post-Leiden community-size cap as a fraction of total nodes (resolved from config + CLI; only used when cfgCommunityCapEnabled)
, cfgCommunityCapEnabled  :: Bool                    -- ^ Effective switch: apply the post-Leiden community-size cap (--no-community-cap disables it)
, cfgMaxCommunityFractionOverride :: Maybe Double     -- ^ CLI --max-community-fraction override (Nothing = unset; config file wins). Resolved by Main into cfgMaxCommunityFraction
, cfgCommunityCapDisabled   :: Bool                    -- ^ CLI --no-community-cap flag (default False). Combined with config-file enable in Main
, cfgCountTargetOverride    :: Maybe Int               -- ^ CLI --community-count-target override of clustering.count_target (community-shape-control D7); resolved by Main
, cfgCommunityMergeDisabled :: Bool                    -- ^ CLI --no-community-merge flag: no merge-to-target in the shape post-pass; resolved by Main
, cfgSeededReclusterDisabled :: Bool                   -- ^ CLI --no-seeded-recluster flag: Step 5 of a 100k+ graph re-clusters from singletons; resolved by Main
, cfgClusteringOverrides    :: ClusteringOverrides     -- ^ CLI --cluster-algorithm / --seed / --bunch-* overrides; Main applies them to gcClustering
, cfgAllowCommandExtractors :: Bool                    -- ^ allow external command extractors (custom-extractors 3.4).
                                                       --   CLI default: True; library default ('defaultConfig'): False.
, cfgHtmlMode               :: HtmlExportMode          -- ^ --html-mode auto|embedded|remote (progressive-graph-interface §3)
, cfgHtmlEmbedThreshold     :: Int                     -- ^ --html-embed-threshold: estimated payload bytes above which auto mode emits a remote document
, cfgScriptExtensions       :: Map FilePath String     -- ^ effective extension of the extensionless files detected by shebang
                                                       --   (shell-script-extraction D2); set by the extract stage from 'detectionScriptExtensions', not a CLI flag
, cfgAllowLspFallback       :: Bool                    -- ^ --allow-lsp-fallback: exit 0 instead of 3 when every code file fell back from LSP (lsp-unusable-server)
     } deriving (Eq, Show)

-- | Edge density level for inference
-- Controls how aggressively the pipeline infers additional edges between nodes.
data EdgeDensity
  = Sparse    -- ^ No inferred edges, only extracted ones
  | Normal    -- ^ Community bridge edges + transitive deps (default)
  | Dense     -- ^ All inferred edges: bridges + transitive + shared context
  | Maximum   -- ^ Dense + lower thresholds for shared context
  deriving (Eq, Show, Read)

-- | Neo4j push mode — controls how much data is pushed to Neo4j.
--   FullPush pushes all nodes, edges, communities, and BELONGS_TO relationships.
--   SubgraphPush pushes communities + representative sub-graphs per community.
--   CommunityPush pushes communities + inter-community edges only (fastest).
data Neo4jPushMode
  = FullPush         -- ^ All nodes + edges + communities (current behavior)
  | SubgraphPush     -- ^ Communities + representative sub-graphs per community
  | CommunityPush    -- ^ Communities + inter-community edges only
  deriving (Eq, Show, Read)

-- | Memgraph push mode — mirrors Neo4jPushMode for Memgraph.
data MemgraphPushMode
  = MemgraphFull
  | MemgraphSubgraph
  | MemgraphCommunity
  deriving (Eq, Show, Read)

-- | Documented token vocabulary of 'EdgeDensity', in help order
-- (cli-enum-flag-vocabulary D2). The CLI reader, its metavar and its help
-- text are all derived from this table.
edgeDensityTokens :: [(String, EdgeDensity)]
edgeDensityTokens =
  [("sparse", Sparse), ("normal", Normal), ("dense", Dense), ("maximum", Maximum)]

-- | Constructor spellings once required by @option auto@: still accepted,
-- never printed.
edgeDensityAliases :: [(String, EdgeDensity)]
edgeDensityAliases =
  [("Sparse", Sparse), ("Normal", Normal), ("Dense", Dense), ("Maximum", Maximum)]

-- | Documented token vocabulary of 'Neo4jPushMode', matching its JSON
-- instances and spec @12-neo4j-push@.
neo4jPushModeTokens :: [(String, Neo4jPushMode)]
neo4jPushModeTokens =
  [("full", FullPush), ("subgraph", SubgraphPush), ("community", CommunityPush)]

-- | Constructor spellings of 'Neo4jPushMode', accepted as silent aliases.
neo4jPushModeAliases :: [(String, Neo4jPushMode)]
neo4jPushModeAliases =
  [("FullPush", FullPush), ("SubgraphPush", SubgraphPush), ("CommunityPush", CommunityPush)]

-- | Documented token vocabulary of 'MemgraphPushMode' — the same tokens as
-- Neo4j's.
memgraphPushModeTokens :: [(String, MemgraphPushMode)]
memgraphPushModeTokens =
  [("full", MemgraphFull), ("subgraph", MemgraphSubgraph), ("community", MemgraphCommunity)]

-- | Constructor spellings of 'MemgraphPushMode', accepted as silent aliases.
memgraphPushModeAliases :: [(String, MemgraphPushMode)]
memgraphPushModeAliases =
  [("MemgraphFull", MemgraphFull), ("MemgraphSubgraph", MemgraphSubgraph), ("MemgraphCommunity", MemgraphCommunity)]

-- | Default pipeline configuration
defaultConfig :: PipelineConfig
defaultConfig = PipelineConfig
  { cfgInputPath    = "."
  , cfgOutputDir    = "graphos-out"
  , cfgDirected     = False
  , cfgDeepMode    = False
  , cfgNoViz        = False
  , cfgUpdate       = False
  , cfgClusterOnly  = False
  , cfgNoCluster    = False
  , cfgFresh        = False
  , cfgLabel        = False
  , cfgObsidian     = False
  , cfgObsidianDir  = Nothing
  , cfgNeo4j        = False
  , cfgNeo4jPush    = Nothing
  , cfgNeo4jPushMode = SubgraphPush
  , cfgNeo4jSubgraphSize = 7
  , cfgMCP          = Nothing
  , cfgSVG          = False
  , cfgGraphML      = False
  , cfgWatch        = False
  , cfgWiki         = False
  , cfgVerbose      = False
  , cfgDebug        = False
  , cfgEdgeDensity  = Normal
  , cfgResolution   = Nothing
  , cfgMinCommSize  = Nothing
  , cfgMaxLeidenIterations = Nothing
  , cfgThreads      = numCapabilities
  , cfgCommunityGraph = False
  , cfgGraphosConfig = defaultGraphosConfig
  , cfgNeo4jStreaming = Nothing
  , cfgMemgraph      = False
  , cfgMemgraphPush  = Nothing
  , cfgMemgraphPushMode = MemgraphSubgraph
  , cfgMemgraphSubgraphSize = 7
  , cfgMetricsPort   = Nothing
  , cfgOtelEnabled   = False
  , cfgOtelConfig     = defaultOtelConfig
  , cfgDebugTraceDir  = Nothing
  , cfgEmbed          = False
  , cfgOtelShutdownTimeout = 10
  , cfgVision         = False
  , cfgNoObservability = False
  , cfgGranularity    = Nothing
  , cfgIngest         = defaultIngestConfig
  , cfgTimeout        = Nothing
  , cfgNoSemanticEdges    = False
  , cfgForceSemanticEdges = False
  , cfgIgnorePatterns     = []
  , cfgRtsProfile         = False
  , cfgMaxHeap            = Nothing
    , cfgLspConcurrency     = 2
     , cfgStrictGraph        = True
     , cfgMaxSampledSources  = 500
     , cfgExactBetweennessNodeCap = 10000
     , cfgDetectionMode      = Nothing
    , cfgDetectDisabled     = False
    , cfgMinifiedThreshold  = Nothing
    , cfgFailOnLowMemory    = False
    , cfgNoMemoryBudget     = False
    , cfgActiveBudgetBytes  = Nothing
, cfgMaxCommunityFraction = 0.05
, cfgCommunityCapEnabled = True
, cfgMaxCommunityFractionOverride = Nothing
, cfgCommunityCapDisabled = False
, cfgCountTargetOverride = Nothing
, cfgCommunityMergeDisabled = False
, cfgSeededReclusterDisabled = False
, cfgClusteringOverrides = noClusteringOverrides
, cfgAllowCommandExtractors = False
, cfgHtmlMode = HtmlModeEmbedded
, cfgHtmlEmbedThreshold = defaultHtmlEmbedThreshold
, cfgScriptExtensions = Map.empty
, cfgAllowLspFallback = False
    }

-- | Neo4j streaming push configuration — pushed node-by-node during extraction.
-- When provided, each file's extraction is pushed to Neo4j immediately
-- using MERGE (idempotent), giving real-time visibility in the graph database.
data Neo4jStreamingConfig = Neo4jStreamingConfig
  { neo4jsUri      :: Text  -- ^ Neo4j HTTP URI (e.g. "http://localhost:7474")
  , neo4jsUser     :: Text  -- ^ Username
  , neo4jsPassword :: Text  -- ^ Password
  } deriving (Eq, Show)

-- | Per-class exclusion counts from the detect stage.
-- Lets missing files be explained without re-running the scan.
data ExclusionCounts = ExclusionCounts
  { excRootAnchored     :: !Int  -- ^ pruned by root-anchored build-output rule
  , excDepthIndependent :: !Int  -- ^ pruned by depth-independent tooling rule
  , excGitignore        :: !Int  -- ^ pruned by a .gitignore pattern
  , excGraphosignore    :: !Int  -- ^ pruned by a .graphosignore pattern
  , excUnexplained      :: !Int  -- ^ pruned by an unknown mechanism
  , excIgnoredFiles     :: !Int  -- ^ candidate files excluded by an ignore pattern
  } deriving (Eq, Show)

-- | A zero-filled exclusion counts record.
emptyExclusionCounts :: ExclusionCounts
emptyExclusionCounts = ExclusionCounts 0 0 0 0 0 0

-- | File detection result
data Detection = Detection
  { detectionTotalFiles       :: Int
  , detectionTotalWords       :: Int
  , detectionNeedsGraph       :: Bool
  , detectionWarning          :: Maybe Text
  , detectionFiles            :: Map FileCategory [FilePath]
  , detectionClassification   :: Map FileClass [FilePath]
  , detectionExclusions       :: ExclusionCounts
  , detectionScriptExtensions :: Map FilePath String
    -- ^ effective extension of each extensionless file detected by its
    -- shebang (@nvm-exec@ -> @.sh@), shell-script-extraction D1
  } deriving (Eq, Show)

-- | Pipeline steps for checkpoint tracking
data PipelineStep
  = StepDetect
  | StepExtract
  | StepBuild
  | StepCluster
  | StepAnalyze
  | StepReport
  | StepExport
  deriving (Eq, Show, Read, Generic)

instance NFData PipelineStep

instance ToJSON PipelineStep where
  toJSON StepDetect  = "detect"
  toJSON StepExtract = "extract"
  toJSON StepBuild   = "build"
  toJSON StepCluster = "cluster"
  toJSON StepAnalyze = "analyze"
  toJSON StepReport  = "report"
  toJSON StepExport  = "export"

instance FromJSON PipelineStep where
  parseJSON = withText "PipelineStep" $ \t -> case t of
    "detect"  -> pure StepDetect
    "extract" -> pure StepExtract
    "build"   -> pure StepBuild
    "cluster" -> pure StepCluster
    "analyze" -> pure StepAnalyze
    "report"  -> pure StepReport
    "export"  -> pure StepExport
    _         -> fail $ "Unknown pipeline step: " ++ T.unpack t

-- | Pipeline checkpoint for resuming after failure.
-- Tracks which files have been extracted and pushed to Neo4j,
-- and which pipeline step we're on, so we can restart from that point.
data PipelineCheckpoint = PipelineCheckpoint
  { chkPipelineId    :: Text            -- ^ Unique ID for this pipeline run (timestamp-based)
  , chkCurrentStep   :: PipelineStep    -- ^ Which step we're on
  , chkCompletedSteps :: [PipelineStep]  -- ^ Steps that completed successfully
  , chkFilesExtracted :: [FilePath]      -- ^ Files already extracted
  , chkFilesPushedNeo4j :: [FilePath]   -- ^ Files whose nodes were pushed to Neo4j
  , chkStartedAt     :: Text            -- ^ ISO 8601 timestamp when pipeline started
  } deriving (Eq, Show, Generic)

instance ToJSON PipelineCheckpoint where
  toJSON chk = object
    [ "pipeline_id"        .= chkPipelineId chk
    , "current_step"       .= chkCurrentStep chk
    , "completed_steps"    .= chkCompletedSteps chk
    , "files_extracted"    .= chkFilesExtracted chk
    , "files_pushed_neo4j" .= chkFilesPushedNeo4j chk
    , "started_at"         .= chkStartedAt chk
    ]

instance FromJSON PipelineCheckpoint where
  parseJSON = withObject "PipelineCheckpoint" $ \v -> PipelineCheckpoint
    <$> v .: "pipeline_id"
    <*> v .: "current_step"
    <*> v .: "completed_steps"
    <*> v .: "files_extracted"
    <*> v .: "files_pushed_neo4j"
    <*> v .: "started_at"

-- | File categories
data FileCategory
  = CodeFiles
  | DocFiles
  | PaperFiles
  | ImageFiles
  | VideoFiles
  | OfficeFiles
  deriving (Eq, Show, Ord, Generic)

instance ToJSON FileCategory where
  toJSON CodeFiles   = "code"
  toJSON DocFiles    = "document"
  toJSON PaperFiles  = "paper"
  toJSON ImageFiles  = "image"
  toJSON VideoFiles  = "video"
  toJSON OfficeFiles = "office"

instance FromJSON FileCategory where
  parseJSON = withText "FileCategory" $ \t -> case t of
    "code"     -> pure CodeFiles
    "document" -> pure DocFiles
    "paper"    -> pure PaperFiles
    "image"    -> pure ImageFiles
    "video"    -> pure VideoFiles
    "office"   -> pure OfficeFiles
    _          -> fail $ "Unknown file category: " ++ T.unpack t

-- | Classification of a file by provenance, used to exclude generated,
-- vendored and minified code from extraction. Only 'Source' files are
-- extracted; every other value is flagged so downstream stages can treat it
-- accordingly.
data FileClass
  = Source        -- ^ human-authored source; extracted normally
  | Generated     -- ^ auto-generated (a generator header signature is present)
  | Vendored      -- ^ third-party code under a known vendored directory
  | Minified      -- ^ single oversized line (minified / bundled asset)
  deriving (Eq, Show, Ord, Generic)

instance NFData FileClass

instance ToJSON FileClass where
  toJSON Source     = "source"
  toJSON Generated  = "generated"
  toJSON Vendored   = "vendored"
  toJSON Minified   = "minified"

instance FromJSON FileClass where
  parseJSON = withText "FileClass" $ \t -> case t of
    "source"     -> pure Source
    "generated"  -> pure Generated
    "vendored"   -> pure Vendored
    "minified"   -> pure Minified
    _            -> fail $ "Unknown file class: " ++ T.unpack t

-- | A read-only view of a file used by the classifier: its path, the leading
-- content window (first 'dcLeadingLines' lines), and the longest line length.
data FileMeta
  = FileMeta
    { metaPath         :: FilePath     -- ^ path used for vendored-segment matching
    , metaLeadingLines :: [Text]       -- ^ first up to dcLeadingLines lines
    , metaMaxLineLen   :: Int          -- ^ length of the longest line, in characters
    } deriving (Eq, Show, Generic)

instance NFData FileMeta

-- | A file reaches extraction only when classified 'Source'.
isSourceClass :: FileClass -> Bool
isSourceClass Source = True
isSourceClass _      = False

-- | Seven-stage pipeline state
-- Tracks completion of: Detect → Extract → Build → Cluster → Infer → Analyze → Export
type PipelineStage = PipelineStep

data PipelineState = PipelineState
  { psCompletedStages :: [PipelineStage]
  , psCurrentStage    :: Maybe PipelineStage
  } deriving (Eq, Show, Generic)

instance NFData PipelineState

-- | Initial empty pipeline state
initialPipelineState :: PipelineState
initialPipelineState = PipelineState
  { psCompletedStages = []
  , psCurrentStage = Nothing
  }

-- | Advance pipeline to next stage
advanceStage :: PipelineStage -> PipelineState -> PipelineState
advanceStage stage state = PipelineState
  { psCompletedStages = psCompletedStages state ++ [stage]
  , psCurrentStage = Just stage
  }

-- | Default checkpoint path
checkpointPath :: Text
checkpointPath = "graphos-out/checkpoint.json"