{-# LANGUAGE StrictData #-}
module Graphos.CLI.Parser
  ( -- * Command type
    Command(..)
  , ViewSubcommand(..)
  , ViewDiffTarget(..)
  , LandscapeOpts(..)
  , ClusterEvalOpts(..)
    -- * Parsers
  , pipelineOpts
  , queryOpts
  , researchOpts
  , ResearchArgs(..)
  , symbolsOpts
  , neighborsOpts
  , callersOpts
  , calleesOpts
  , pathOpts
  , explainOpts
  , aroundOpts
  , clusterOpts
  , cypherOpts
  , commonQueryOptsP
  , explorerFilterOptsP
  , withExplorerFilter
  , serveOpts
  , pushOpts
  , pushMemgraphOpts
  , mergeOpts
  , ingestOpts
  , subgraphOpts
  , viewOpts
  , SubgraphArgs(..)
  , diffOpts
  , DiffArgs(..)
  , migrateGraphOpts
  , commandOpts
  , subcommandNames
  , granularityReader
    -- * Enum flag registry (cli-enum-flag-vocabulary D6)
  , enumFlagRegistry
  , edgeDensityFlag
  , neo4jPushModeFlag
  , memgraphPushModeFlag
  , clusteringOverridesOpts
  , landscapeOpts
  , clusterEvalOptsP
    -- * Install-skill target
  , InstallSkillTarget(..)
    -- * Command reference rendering
  , renderCommandReference
  ) where

import qualified Data.Map.Strict as Map
import Options.Applicative
import Data.Text (Text)
import Data.Char (toLower)
import GHC.Conc (numCapabilities)
import Text.Read (readMaybe)
import Graphos.CLI.Readers
import Graphos.Domain.Types (PipelineConfig(..), EdgeDensity(..))
import Graphos.Domain.Types.Pipeline
  ( Neo4jPushMode(..), MemgraphPushMode(..)
  , edgeDensityTokens, edgeDensityAliases
  , neo4jPushModeTokens, neo4jPushModeAliases
  , memgraphPushModeTokens, memgraphPushModeAliases )
import Graphos.UseCase.Query.Refine (EdgeMode(..), ExplorerFilter, ExplorerFilterOpts(..), fileTypeNames, resolveExplorerFilter)
import System.Exit (exitWith, ExitCode(..))
import System.IO (hPutStrLn, stderr)
import Graphos.Domain.Types (FileType)
import Graphos.UseCase.Query.Render (CommonQueryOpts(..), CypherFormat(..))
import Graphos.UseCase.Scaffold (InstallSkillTarget(..))
import Graphos.UseCase.OpenSpecView.Changes (ChangeStatus, allChangeStatuses, changeStatusName)
import Graphos.UseCase.OpenSpecView.Artifacts (ArtifactDepth(..), artifactDepthName)
import Graphos.UseCase.OpenSpecView.Dashboard (defaultStaleDays)
import Graphos.Domain.Config (Granularity(..), defaultGraphosConfig, defaultIngestConfig)
import Graphos.Domain.Config.Detection (DetectionMode(..))
import Graphos.Domain.HtmlMode (HtmlExportMode(..), defaultHtmlEmbedThreshold)
import Graphos.Domain.Config.Clustering
  ( ClusteringOverrides(..)
  , ClusteringAlgorithmName(..)
  , LinkageName(..)
  , DistanceName(..)
  , renderAlgorithmName
  , renderLinkageName
  , renderDistanceName
  , defaultAnnealing
  , BunchLevels(..)
  , parseBunchLevels
  )
import Graphos.Domain.Community.Landscape (RandomGraphSpec, parseRandomGraphSpec)
import qualified Data.Text as T
import Graphos.Infrastructure.Observability.SDK (OtelConfig(..), defaultOtelConfig)
import Graphos.Infrastructure.FileSystem.Ignore (AnnotatedPattern(..), parsePattern)

data Command
  = Run PipelineConfig
  | QueryCmd Text Text CommonQueryOpts ExplorerFilterOpts
  | CypherCmd Text Bool (Maybe CypherFormat) CommonQueryOpts
  | ResearchCmd ResearchArgs CommonQueryOpts
  | PathCmd Text Text CommonQueryOpts ExplorerFilterOpts
  | ExplainCmd Text CommonQueryOpts ExplorerFilterOpts
  | SymbolsCmd Text CommonQueryOpts ExplorerFilterOpts
  | NeighborsCmd Text Int CommonQueryOpts ExplorerFilterOpts
  | AroundCmd Text Int CommonQueryOpts ExplorerFilterOpts  -- ^ a node's structural neighbourhood in one document (explorer-queries)
  | ClusterCmd Int CommonQueryOpts ExplorerFilterOpts      -- ^ one community in detail (explorer-queries)
  | CallersCmd Text Int CommonQueryOpts   -- ^ who calls NODE, through `calls` edges (function-call-graph)
  | CalleesCmd Text Int CommonQueryOpts   -- ^ what NODE calls, through `calls` edges (function-call-graph)
  | SourceCmd Text FilePath Int CommonQueryOpts
  | PushCmd FilePath String String String Neo4jPushMode Int
  | PushMemgraphCmd FilePath String String String MemgraphPushMode Int
  | MergeCmd FilePath FilePath FilePath EdgeDensity Double Int Int Bool Bool
   | IngestCmd FilePath (Maybe Bool) FilePath Bool
  | SubgraphCmd SubgraphArgs
  | DiffCmd DiffArgs
  | SpeccheckCmd FilePath Bool Bool [Text] Bool (Maybe FilePath) Bool
  | IntentcheckCmd FilePath FilePath [Text] Bool
  | ImpactCmd FilePath FilePath [Text] (Maybe Text) (Maybe Text) Bool Bool
  | ViewCmd ViewSubcommand
  | ClusterEvalLandscapeCmd LandscapeOpts
  | ClusterEvalScoreCmd ClusterEvalOpts
  | ClusterEvalCompareCmd ClusterEvalOpts
  | ClusterEvalSweepCmd ClusterEvalOpts
  | LServers
 | Serve FilePath (Maybe FilePath) FilePath Int Bool Bool String

  | MigrateGraphCmd FilePath (Maybe FilePath)

  | Init (Maybe String)
  | InstallSkill InstallSkillTarget
  deriving (Show, Eq)

-- | Subcommands for the OpenSpec view (openspec change @openspec-view@).
data ViewSubcommand
  = ViewChanges FilePath [ChangeStatus] Bool Bool
    -- ^ changes root, status filter (empty: all), include archived, JSON
  | ViewArtifacts FilePath String ArtifactDepth
    -- ^ changes root, change directory or name, depth
  | ViewDiff ViewDiffTarget Bool
    -- ^ what to diff, strict (exit 1 on a structural mismatch)
  | ViewDashboard FilePath Int
    -- ^ changes root, staleness threshold in days
  deriving (Show, Eq)

-- | The specs @graphos view diff@ compares.
data ViewDiffTarget
  = DiffFiles FilePath FilePath
    -- ^ a delta spec file and a main spec file
  | DiffChange FilePath String FilePath
    -- ^ changes root, change directory or name, main specs root
  deriving (Show, Eq)

pipelineOpts :: Parser PipelineConfig
pipelineOpts = PipelineConfig
  <$> argument str (metavar "PATH" <> value "." <> help "Input directory (default: .)")
  <*> strOption (long "output" <> short 'o' <> value "graphos-out" <> help "Output directory")
  <*> switch (long "directed" <> help "Build directed graph")
  <*> switch (long "deep" <> help "Deep extraction mode")
  <*> switch (long "no-viz" <> help "Skip HTML visualization")
  <*> switch (long "update" <> help "Incremental update")
  <*> switch (long "cluster-only" <> help "Rerun clustering only (loads nodes+edges from checkpoint)")
  <*> switch (long "no-cluster" <> help "Skip clustering entirely")
  <*> (switch (long "fresh" <> help "Force full extraction, ignoring any existing checkpoint")
       <|> switch (long "no-checkpoint" <> help "Alias for --fresh: ignore any existing checkpoint and re-extract"))
  <*> switch (long "label" <> help "Use LLM to label communities (requires --neo4j or graphos.yaml config)")
  <*> switch (long "obsidian" <> help "Generate Obsidian vault")
  <*> optional (strOption (long "obsidian-dir" <> help "Obsidian vault output directory"))
  <*> switch (long "neo4j" <> help "Generate Cypher for Neo4j")
  <*> optional (strOption (long "neo4j-push" <> help "Push to Neo4j at URI"))
  <*> enumFlagOption neo4jPushModeFlag (value SubgraphPush <> help ("Neo4j push mode: " ++ enumHelp neo4jPushModeFlag ++ " (default: subgraph)"))
  <*> option (boundedIntReader "--neo4j-subgraph-size" 1 maxBound) (long "neo4j-subgraph-size" <> metavar "N" <> value 7 <> help "Representatives per community for subgraph mode (default: 7)")
  <*> optional (strOption (long "mcp" <> metavar "GRAPH_JSON" <> help "Start MCP server with graph file"))
  <*> switch (long "svg" <> help "Export SVG")
  <*> switch (long "graphml" <> help "Export GraphML")
  <*> switch (long "watch" <> help "Watch for file changes")
  <*> switch (long "wiki" <> help "Build agent-crawlable wiki")
  <*> switch (long "verbose" <> short 'v' <> help "Verbose output: show DEBUG level logs")
  <*> switch (long "debug" <> help "Debug output: show TRACE level logs + internal details")
  <*> enumFlagOption edgeDensityFlag (value Normal <> help ("Edge density: " ++ enumHelp edgeDensityFlag ++ " (default: normal)"))
  <*> optional (option (boundedDoubleReader "--resolution" 0 (1/0)) (long "resolution" <> metavar "FLOAT" <> help "Leiden resolution (gamma): higher = more, smaller communities; lower = fewer, larger (default: auto by graph size: 1.0 below 1k nodes, 0.8 below 10k, 0.5 below 100k, 0.4 from 100k). No value splits a densely-connected subgraph: use --max-community-fraction (the post-Leiden size cap) for that"))
   <*> optional (option (boundedIntReader "--min-comm-size" 1 maxBound) (long "min-comm-size" <> metavar "N" <> help "Minimum community size; smaller get merged (default: auto by graph size: 3, 5, 10, 15)"))
   <*> optional (option (boundedIntReader "--max-leiden-iterations" 1 maxBound) (long "max-leiden-iterations" <> metavar "N" <> help "Max Leiden iterations (default: auto by graph size: 50, 30, 20, 12)"))
    <*> option (boundedIntReader "--threads" 1 maxBound) (long "threads" <> short 'j' <> metavar "N" <> value (fromIntegral numCapabilities) <> help "Number of parallel extraction threads (default: numCapabilities)")
   <*> switch (long "community-graph" <> help "Export community-level graph JSON for LLM navigation")
    <*> pure defaultGraphosConfig
    <*> pure Nothing
    <*> switch (long "memgraph" <> help "Generate Cypher for Memgraph")
    <*> optional (strOption (long "memgraph-push" <> help "Push to Memgraph at Bolt URI"))
    <*> enumFlagOption memgraphPushModeFlag (value MemgraphSubgraph <> help ("Memgraph push mode: " ++ enumHelp memgraphPushModeFlag ++ " (default: subgraph)"))
    <*> option (boundedIntReader "--memgraph-subgraph-size" 1 maxBound) (long "memgraph-subgraph-size" <> metavar "N" <> value 7 <> help "Representatives per community for Memgraph subgraph mode (default: 7)")
    <*> optional (option (boundedIntReader "--metrics" 1 65535) (long "metrics" <> metavar "PORT" <> help "Start Prometheus metrics server on given port (e.g. 9190)"))
    <*> switch (long "otel" <> help "Enable OpenTelemetry trace/metric export via OTLP")
    <*> fmap (\ep -> case ep of Nothing -> defaultOtelConfig; Just e -> defaultOtelConfig { otelEndpoint = e, otelLogsEndpoint = e ++ "/v1/logs" })
             (optional (strOption (long "otel-endpoint" <> help "OTLP endpoint base (default: http://localhost:4318)")))
    <*> optional (strOption (long "debug-trace" <> help "Directory for debug trace JSONL files"))
    <*> switch (long "embed" <> help "Generate embeddings for ingested files via local Ollama")
    <*> option (boundedIntReader "--otel-shutdown-timeout" 1 maxBound) (long "otel-shutdown-timeout" <> metavar "SECONDS" <> value 10 <> help "OTel shutdown timeout in seconds (default: 10)")
    <*> switch (long "vision" <> help "Enable image analysis via vision LLM")
     <*> switch (long "no-observability" <> help "Disable all observability (no tracing, metrics, or log shipping)")
       <*> optional (enumFlagOption granularityFlag (help ("Extraction granularity: " ++ enumHelp granularityFlag ++ " (default: function; overrides config)")))
       <*> pure defaultIngestConfig
       <*> optional (option (boundedIntReader "--timeout" 1 maxBound) (long "timeout" <> metavar "SECONDS" <> help "Pipeline timeout in seconds (e.g. 300)"))
        <*> switch (long "no-semantic-edges" <> help "Disable semantic code↔doc edge inference (literal-name only)")
         <*> switch (long "force-semantic-edges" <> help "Force semantic inference, bypassing scale cap and single-corpus auto-skip")
          <*> (map (\s -> AnnotatedPattern (parsePattern s) False 3) <$> many (strOption (long "ignore" <> metavar "GLOB" <> help "Additional gitignore-style ignore pattern (can be specified multiple times)")))
         <*> switch (long "rts-profile" <> help "Enable RTS profiling output (GC stats, heap profile) (--rts-profile)")
          <*> optional (option (eitherReader heapSizeReader) (long "max-heap" <> metavar "SIZE" <> help "Maximum heap size (e.g. 1G, 512M, 2048) (--max-heap)"))
          <*> option (boundedIntReader "--lsp-concurrency" 1 maxBound) (long "lsp-concurrency" <> metavar "N" <> value 2 <> help "Maximum concurrent LSP server processes (default: 2)")
      <*> fmap not (switch (long "no-strict-graph" <> help "Disable strict startup graph validation (tolerant load on corrupt graph.json)"))
      <*> option (boundedIntReader "--max-sampled-sources" 1 maxBound) (long "max-sampled-sources" <> metavar "N" <> value 500 <> help "AVI-534 SG-1: max sampled sources for edge betweenness (default: 500)")
      <*> option (boundedIntReader "--exact-betweenness-node-cap" 1 maxBound) (long "exact-betweenness-node-cap" <> metavar "N" <> value 10000 <> help "AVI-534 SG-2: node count above which exact all-pairs betweenness is bypassed for the sampled estimator (default: 10000)")
      <*> optional (enumFlagOption detectModeFlag (help ("Generated/vendored/minified detection mode: " ++ enumHelp detectModeFlag ++ " (default: exclude)")))
      <*> switch (long "no-detect" <> help "Disable generated/vendored/minified detection (equivalent to --detect-mode off)")
      <*> optional (option (boundedIntReader "--minified-threshold" 1 maxBound) (long "minified-threshold" <> metavar "N" <> help "Longest allowed line length before a file is classified as Minified (default: 5000)"))
      <*> switch (long "fail-on-low-memory" <> help "Abort before any stage (exit 1) when available memory is below the heap budget (default: warn only)")
      <*> switch (long "no-memory-budget" <> help "Disable the machine-derived default heap budget (run uncapped; --max-heap still applies when given)")
      <*> pure Nothing
      <*> pure 0.05                          -- cfgMaxCommunityFraction: placeholder; Main resolves from config+CLI
      <*> pure True                          -- cfgCommunityCapEnabled: placeholder; Main resolves from config+CLI
      <*> optional (option fractionReader (long "max-community-fraction" <> metavar "FRAC" <> help "Post-Leiden community-size cap as a fraction of total nodes (0,1]; supersedes the config file"))
      <*> switch (long "no-community-cap" <> help "Disable the post-Leiden community-size cap (keep raw Leiden communities)")
      <*> optional (option (boundedIntReader "--community-count-target" 1 maxBound) (long "community-count-target" <> metavar "N" <> help "Community-count target of the shape post-pass (default: N/1000 from 100k nodes, none below); supersedes clustering.count_target"))
      <*> switch (long "no-community-merge" <> help "Disable the merge-to-target half of the community-shape post-pass")
      <*> switch (long "no-seeded-recluster" <> help "Re-cluster Step 5 of a 100k+ node graph from singletons instead of the Step 4 partition")
      <*> clusteringOverridesOpts
      <*> flag True False (long "no-command-extractors"
             <> help "Disable external command extractors declared with `mode: command` in graphos.yaml (default: enabled)")
      <*> enumFlagOption htmlModeFlag (value HtmlModeEmbedded
             <> help ("graph.html data mode: " ++ enumHelp htmlModeFlag ++ " (default: embedded; auto embeds below --html-embed-threshold and otherwise emits a remote document, remote never embeds — both need a viewer with remote-mode support served by `graphos serve`)"))
      <*> option (boundedIntReader "--html-embed-threshold" 0 maxBound) (long "html-embed-threshold" <> metavar "BYTES" <> value defaultHtmlEmbedThreshold
             <> help "Estimated payload bytes (200 B/node + 24 B/edge) above which --html-mode auto emits a remote document (default: 33554432; ignored by the default embedded mode)")
      <*> pure Map.empty                     -- cfgScriptExtensions: set by the extract stage from detection
      <*> switch (long "allow-lsp-fallback"
             <> help "Exit 0 instead of 3 when every code file fell back from LSP to tree-sitter or stub (no server, no documentSymbol, connection failed, server died)")

-- | Build flags selecting and tuning the clustering algorithm
-- (bunch-search-based-modularization D7). Every value is optional: an
-- absent flag leaves @graphos.yaml@'s @clustering.*@ value in place.
clusteringOverridesOpts :: Parser ClusteringOverrides
clusteringOverridesOpts = ClusteringOverrides
  <$> optional (enumFlagOption clusterAlgorithmFlag (help ("Clustering algorithm: " ++ enumHelp clusterAlgorithmFlag ++ " (default: leiden; overrides clustering.algorithm)")))
  <*> optional (option (boundedIntReader "--seed" 0 maxBound) (long "seed" <> metavar "N" <> help "First seed of the Bunch population (default: 0; overrides clustering.seed)"))
  <*> optional (option (boundedIntReader "--bunch-population" 1 maxBound) (long "bunch-population" <> metavar "P" <> help "Bunch: independent searches, seeds s..s+P-1 (default: 8)"))
  <*> optional (option (boundedIntReader "--bunch-threshold" 0 100) (long "bunch-threshold" <> metavar "ETA" <> help "Bunch: hill-climbing threshold in percent, 0 = next-ascent .. 100 = steepest-ascent (default: 0)"))
  <*> optional (option annealingReader (long "bunch-sa" <> metavar "T0,ALPHA" <> help "Bunch: enable simulated annealing with initial temperature T0 and cooling rate ALPHA (e.g. 100,0.99; 'on' uses 100,0.99)"))
  <*> optional (option (boundedIntReader "--bunch-max-iterations" 1 maxBound) (long "bunch-max-iterations" <> metavar "N" <> help "Bunch: iteration cap per search (default: 10000)"))
  <*> optional (option (boundedIntReader "--bunch-max-files" 0 maxBound) (long "bunch-max-files" <> metavar "N" <> help "Bunch: hard ceiling, file count above which Leiden runs instead (default: 50000)"))
  <*> optional (option (boundedIntReader "--bunch-max-files-per-run" 2 maxBound) (long "bunch-max-files-per-run" <> metavar "N" <> help "Bunch: files per search run; larger graphs are split by directory sub-tree, then refined as a whole (default: 500)"))
  <*> switch (long "bunch-weighted" <> help "Bunch: weight the file graph by summed edge weights instead of one per file pair")
  <*> optional (enumFlagOption linkageFlag (help ("Agglomerative linkage: " ++ enumHelp linkageFlag ++ " (default: single)")))
  <*> optional (enumFlagOption distanceFlag (help ("Agglomerative distance: " ++ enumHelp distanceFlag ++ " (default: cosine)")))
  <*> optional (option (boundedIntReader "--cluster-divisor" 1 maxBound) (long "cluster-divisor" <> metavar "Q" <> help "Agglomerative cut divisor: K = ceil(F / Q) (default: 25)"))
  <*> optional (option (boundedIntReader "--agglomerative-max-files" 0 maxBound) (long "agglomerative-max-files" <> metavar "N" <> help "Agglomerative hard ceiling: file count above which Leiden runs instead (default: 10000)"))
  <*> optional (option bunchLevelsReader (long "bunch-levels" <> metavar "N|auto" <> help "Bunch: build up to N levels of clusters of clusters, or 'auto' to stop at --bunch-target-clusters (default: 1; overrides clustering.bunch.levels)"))
  <*> optional (option (boundedIntReader "--bunch-target-clusters" 1 maxBound) (long "bunch-target-clusters" <> metavar "K" <> help "Bunch: with --bunch-levels auto, stop once a level has at most K clusters (default: 8)"))
  <*> optional (option (boundedIntReader "--cluster-level" 1 maxBound) (long "cluster-level" <> metavar "L" <> help "Bunch: the hierarchy level whose clusters become the communities; the last level when L is beyond it (default: 1)"))

-- | Reader for @--bunch-levels N|auto@ (bunch-hierarchy), @N >= 1@.
bunchLevelsReader :: ReadM BunchLevels
bunchLevelsReader = eitherReader $ \s -> case parseBunchLevels s of
  Right (BunchLevelsN n) | n < 1 -> Left ("--bunch-levels out of range [1,∞] or auto: " ++ s)
  r -> r

-- | Reader for @--bunch-sa T0,ALPHA@ (or @on@ for the paper's 100,0.99).
annealingReader :: ReadM (Double, Double)
annealingReader = eitherReader $ \s -> case map toLower s of
  "on" -> Right defaultAnnealing
  _ -> case break (== ',') s of
    (t0s, ',' : as) | Just t0 <- readMaybe t0s, Just a <- readMaybe as
                    , t0 > 0, a > 0, a < 1 -> Right (t0, a)
    _ -> Left ("--bunch-sa expects T0,ALPHA with T0 > 0 and 0 < ALPHA < 1 (e.g. 100,0.99), got: " ++ s)

-- | Options shared by @graphos clustereval score|compare|sweep@
-- (clustering-evaluation-and-selection, design D2/D5).
data ClusterEvalOpts = ClusterEvalOpts
  { ceoGraphs     :: [FilePath]   -- ^ @--graph@ (two for @compare@)
  , ceoRefGraphs  :: [FilePath]   -- ^ repeated @--ref-graph@ for multi-ref truth
  , ceoTruthDepth :: Maybe Int    -- ^ @--truth-depth@ (default 2)
  , ceoTruth      :: Maybe FilePath -- ^ @--truth FILE@ explicit ground truth
  , ceoJson       :: Bool         -- ^ @--json@
  } deriving (Show, Eq)

clusterEvalOptsP :: Parser ClusterEvalOpts
clusterEvalOptsP = ClusterEvalOpts
  <$> some (strOption (long "graph" <> metavar "GRAPH_JSON" <> help "Graph file to evaluate (repeat once for compare)"))
  <*> many (strOption (long "ref-graph" <> metavar "GRAPH_JSON" <> help "Additional graph for multi-ref directory truth (repeatable)"))
  <*> optional (option (boundedIntReader "--truth-depth" 0 maxBound) (long "truth-depth" <> metavar "N" <> help "Directory depth of the ground truth (default: 2)"))
  <*> optional (strOption (long "truth" <> metavar "FILE" <> help "Explicit JSON truth file {file: group}"))
  <*> switch (long "json" <> help "Print one JSON object on stdout")

-- | Options of @graphos clustereval landscape@ (search-landscape-evaluation).
data LandscapeOpts = LandscapeOpts
  { lsoGraph            :: FilePath
  , lsoRuns             :: Int
  , lsoSeed             :: Int
  , lsoRandomPartitions :: Int
  , lsoRandomGraph      :: Maybe RandomGraphSpec
  , lsoJson             :: Bool
  , lsoOut              :: FilePath
  , lsoThreshold        :: Int
  , lsoAnnealing        :: Maybe (Double, Double)
  , lsoMaxIterations    :: Int
  , lsoWeighted         :: Bool
  } deriving (Show, Eq)

landscapeOpts :: Parser LandscapeOpts
landscapeOpts = LandscapeOpts
  <$> strOption (long "graph" <> metavar "GRAPH_JSON" <> value "graphos-out/graph.json" <> help "graph.json to evaluate (default: graphos-out/graph.json; ignored with --random-graph)")
  <*> option (boundedIntReader "--runs" 1 maxBound) (long "runs" <> metavar "N" <> value 100 <> help "Independent Bunch searches (default: 100)")
  <*> option (boundedIntReader "--seed" 0 maxBound) (long "seed" <> metavar "S" <> value 0 <> help "First seed; run r uses S+r (default: 0)")
  <*> option (boundedIntReader "--random-partitions" 0 maxBound) (long "random-partitions" <> metavar "M" <> value 1000 <> help "Random partitions in the MQ baseline (default: 1000)")
  <*> optional (option (eitherReader (parseRandomGraphSpec . T.pack)) (long "random-graph" <> metavar "rnd:N:D|bip:N:D" <> help "Run on a seeded random control graph instead of --graph"))
  <*> switch (long "json" <> help "Print the landscape as one JSON object on stdout instead of writing landscape.json")
  <*> strOption (long "out" <> metavar "DIR" <> value "graphos-out" <> help "Directory receiving landscape.json (default: graphos-out)")
  <*> option (boundedIntReader "--bunch-threshold" 0 100) (long "bunch-threshold" <> metavar "ETA" <> value 0 <> help "Hill-climbing threshold in percent (default: 0)")
  <*> optional (option annealingReader (long "bunch-sa" <> metavar "T0,ALPHA" <> help "Enable simulated annealing (e.g. 100,0.99)"))
  <*> option (boundedIntReader "--bunch-max-iterations" 1 maxBound) (long "bunch-max-iterations" <> metavar "N" <> value 10000 <> help "Iteration cap per search (default: 10000)")
  <*> switch (long "bunch-weighted" <> help "Weight the file graph by summed edge weights")

clusterEvalOpts :: Parser Command
clusterEvalOpts = hsubparser
  ( command "landscape" (info (ClusterEvalLandscapeCmd <$> landscapeOpts) (progDesc "Run N seeded Bunch searches and report basins, edge similarity, a random baseline and the Leiden point" <> footer "Example: graphos clustereval landscape --graph graphos-out/graph.json --runs 100"))
 <> command "score" (info (ClusterEvalScoreCmd <$> clusterEvalOptsP) (progDesc "Score a graph's stored partition against directory (or explicit) ground truth" <> footer "Example: graphos clustereval score --graph graphos-out/graph.json --truth-depth 2 --json"))
 <> command "compare" (info (ClusterEvalCompareCmd <$> clusterEvalOptsP) (progDesc "Stability of two builds' partitions, both directions" <> footer "Example: graphos clustereval compare --graph a.json --graph b.json --json"))
 <> command "sweep" (info (ClusterEvalSweepCmd <$> clusterEvalOptsP) (progDesc "Rank Leiden, Bunch and the agglomerative grid by MoJoFM against the ground truth" <> footer "Example: graphos clustereval sweep --graph graphos-out/graph.json --json"))
  )


granularityReader :: ReadM Granularity
granularityReader = enumReader granularityFlag

-- * Enum-valued options (cli-enum-flag-vocabulary D1)
--
-- Every enum-valued option is built from one of these tables: the reader,
-- the metavar and the help token list all come from it.

edgeDensityFlag :: EnumFlag EdgeDensity
edgeDensityFlag = EnumFlag "--edge-density" "DENSITY" edgeDensityTokens edgeDensityAliases

neo4jPushModeFlag :: EnumFlag Neo4jPushMode
neo4jPushModeFlag = EnumFlag "--neo4j-push-mode" "MODE" neo4jPushModeTokens neo4jPushModeAliases

memgraphPushModeFlag :: EnumFlag MemgraphPushMode
memgraphPushModeFlag = EnumFlag "--memgraph-push-mode" "MODE" memgraphPushModeTokens memgraphPushModeAliases

-- | @graphos push --mode@.
pushModeFlag :: EnumFlag Neo4jPushMode
pushModeFlag = neo4jPushModeFlag { efName = "--mode" }

-- | @graphos push-memgraph --mode@.
pushMemgraphModeFlag :: EnumFlag MemgraphPushMode
pushMemgraphModeFlag = memgraphPushModeFlag { efName = "--mode" }

granularityFlag :: EnumFlag Granularity
granularityFlag = EnumFlag "--granularity" "LEVEL"
  [("fine", GranularityFine), ("function", GranularityFunction), ("file", GranularityFile)] []

detectModeFlag :: EnumFlag DetectionMode
detectModeFlag = EnumFlag "--detect-mode" "MODE"
  [("exclude", Exclude), ("collapse", Collapse), ("off", Off)] []

edgeModeFlag :: EnumFlag EdgeMode
edgeModeFlag = EnumFlag "--edges" "MODE" [("semantic", Semantic), ("all", All)] []

-- | @--edges@, shared by the query family and @research@.
edgesOption :: Parser EdgeMode
edgesOption = enumFlagOption edgeModeFlag (value Semantic <> help ("Edge mode: " ++ enumHelp edgeModeFlag ++ " (default: semantic)"))

-- | Tokens rendered by the config module, so the CLI and @graphos.yaml@
-- share one vocabulary.
clusterAlgorithmFlag :: EnumFlag ClusteringAlgorithmName
clusterAlgorithmFlag = EnumFlag "--cluster-algorithm" "ALGO"
  [(renderAlgorithmName a, a) | a <- [AlgoLeiden, AlgoBunch, AlgoAgglomerative, AlgoAuto]] []

linkageFlag :: EnumFlag LinkageName
linkageFlag = EnumFlag "--linkage" "LINKAGE"
  [(renderLinkageName l, l) | l <- [LinkageSingle, LinkageAverage, LinkageComplete]] []

distanceFlag :: EnumFlag DistanceName
distanceFlag = EnumFlag "--distance" "DISTANCE"
  [(renderDistanceName d, d) | d <- [DistanceEuclidean, DistanceManhattan, DistanceCosine]] []

installSkillTargetFlag :: EnumFlag InstallSkillTarget
installSkillTargetFlag = EnumFlag "--target" "TARGET" [("opencode", OpencodeTarget)] []

-- | @--html-mode@ (progressive-graph-interface).
htmlModeFlag :: EnumFlag HtmlExportMode
htmlModeFlag = EnumFlag "--html-mode" "MODE"
  [("embedded", HtmlModeEmbedded), ("auto", HtmlModeAuto), ("remote", HtmlModeRemote)] []

-- | @--filetype@ of the explorer filters; tokens come from the query layer's
-- own name table.
fileTypeFlag :: EnumFlag FileType
fileTypeFlag = EnumFlag "--filetype" "TYPE" [ (T.unpack n, ft) | (n, ft) <- fileTypeNames ] []

-- | @graphos cypher --format@.
cypherFormatFlag :: EnumFlag CypherFormat
cypherFormatFlag = EnumFlag "--format" "FORMAT"
  [("text", CypherText), ("json", CypherJSON), ("csv", CypherCSV), ("tsv", CypherTSV)] []

-- | @graphos view changes --status@; tokens rendered by the view module.
changeStatusFlag :: EnumFlag ChangeStatus
changeStatusFlag = EnumFlag "--status" "STATUS"
  [ (changeStatusName st, st) | st <- allChangeStatuses ] []

-- | @graphos view artifacts --depth@; tokens rendered by the view module.
artifactDepthFlag :: EnumFlag ArtifactDepth
artifactDepthFlag = EnumFlag "--depth" "DEPTH"
  [ (artifactDepthName d, d) | d <- [minBound .. maxBound] ] []

-- | Every enum-valued option of the CLI, located by subcommand path and the
-- positional arguments that command requires. @ParserSpec@ walks this list
-- to check that each option's help, metavar and reader agree (design D6).
enumFlagRegistry :: [EnumFlagEntry]
enumFlagRegistry =
  [ enumFlagEntry [] [] edgeDensityFlag
  , enumFlagEntry [] [] neo4jPushModeFlag
  , enumFlagEntry [] [] memgraphPushModeFlag
  , enumFlagEntry [] [] granularityFlag
  , enumFlagEntry [] [] detectModeFlag
  , enumFlagEntry [] [] clusterAlgorithmFlag
  , enumFlagEntry [] [] linkageFlag
  , enumFlagEntry [] [] distanceFlag
  , enumFlagEntry ["merge"] ["a.json", "b.json"] edgeDensityFlag
  , enumFlagEntry ["push"] [] pushModeFlag
  , enumFlagEntry ["push-memgraph"] [] pushMemgraphModeFlag
  , enumFlagEntry ["install-skill"] [] installSkillTargetFlag
  , enumFlagEntry [] [] htmlModeFlag
  , enumFlagEntry ["cypher"] ["MATCH (n) RETURN n"] cypherFormatFlag
  , enumFlagEntry ["view", "changes"] [] changeStatusFlag
  , enumFlagEntry ["view", "artifacts"] ["c"] artifactDepthFlag
  ] ++
  [ enumFlagEntry [cmd] args edgeModeFlag
  | (cmd, args) <-
      [ ("query", ["q"]), ("cypher", ["MATCH (n) RETURN n"]), ("path", ["a", "b"])
      , ("explain", ["n"]), ("symbols", ["n"]), ("neighbors", ["n"])
      , ("around", ["n"]), ("cluster", ["0"])
      , ("callers", ["n"]), ("callees", ["n"]), ("source", ["n"]), ("research", ["t"]) ]
  ] ++
  [ enumFlagEntry [cmd] args fileTypeFlag
  | (cmd, args) <-
      [ ("query", ["q"]), ("path", ["a", "b"]), ("explain", ["n"]), ("symbols", ["n"])
      , ("neighbors", ["n"]), ("around", ["n"]), ("cluster", ["0"]) ]
  ]

-- | Reader for the @--max-community-fraction@ fraction. Rejects non-numeric
-- input and anything outside the validated @(0,1]@ range accepted by
-- 'Graphos.Domain.Config.Clustering.validClusteringConfig'.
fractionReader :: ReadM Double
fractionReader = eitherReader $ \s ->
  case readMaybe s of
    Just v | v > 0 && v <= 1 -> Right v
           | otherwise      -> Left (unwords ["--max-community-fraction out of range (0,1]:", s])
    Nothing                -> Left (unwords ["not a valid number:", s])

heapSizeReader :: String -> Either String Int
heapSizeReader s = case span (`notElem` ['G','g','M','m']) s of
  (num, sfx@(_:_)) -> case (reads num :: [(Double, String)]) of
    [(_, "")] -> case sfx of
      'G':_ -> Right (round ((read num :: Double) * 1024))
      'g':_ -> Right (round ((read num :: Double) * 1024))
      'M':_ -> Right (round (read num :: Double))
      'm':_ -> Right (round (read num :: Double))
      _ -> Left $ "Cannot parse heap size: " ++ s
    _ -> Left $ "Cannot parse heap size: " ++ s
  _ -> case (reads s :: [(Double, String)]) of
    [(n, "")] -> Right (round (n :: Double))
    _ -> Left $ "Cannot parse heap size: " ++ s ++ ". Expected a number with optional G/M suffix (e.g. 1G, 512M, 2048)"

-- | Shared query-family flags: --graph, --budget, --json, --label-width, --edges.
-- Reused by query/path/explain/symbols/neighbors so every command in the family
-- accepts the same machine-readable flag surface (query-cli-contract).
commonQueryOptsP :: Parser CommonQueryOpts
commonQueryOptsP = CommonQueryOpts
  <$> strOption (long "graph" <> value "graphos-out/graph.json" <> help "Path to graph.json file")
  <*> option (boundedIntReader "--budget" 0 maxBound) (long "budget" <> metavar "N" <> value 2000 <> help "Token budget for output")
  <*> switch (long "json" <> help "Output as JSON")
  <*> option (boundedIntReader "--label-width" 0 maxBound) (long "label-width" <> metavar "N" <> value 120 <> help "Max label width before elision")
  <*> edgesOption
  <*> switch (long "strict-graph" <> help "Fail-fast on unknown enum values or missing top-level keys (default: tolerant)")
  <*> optional (option (boundedIntReader "--max-nodes" 0 maxBound) (long "max-nodes" <> metavar "N" <> help "Cap on returned nodes (unset or 0 = unlimited)"))
  <*> optional (option (boundedIntReader "--max-label-chars" 0 maxBound) (long "max-label-chars" <> metavar "N" <> help "Max label length before truncation (unset or 0 = default label-width)"))
  <*> optional (strOption (long "path" <> metavar "GLOB" <> help "Restrict candidate matches to source files matching this path glob (e.g. 'src/cli/**'); restricts the budget to in-scope nodes"))

queryOpts :: Parser Command
queryOpts = QueryCmd
  <$> argument str (metavar "QUESTION")
  <*> flag "bfs" "dfs" (long "dfs" <> help "Use DFS traversal instead of BFS")
  <*> commonQueryOptsP
  <*> explorerFilterOptsP

-- | Explorer filter flags (explorer-queries), accepted by every query-family
-- command: post-filters on the result set, no-ops where they do not apply.
-- The @--code-only@ / @--doc-only@ shorthands are reconciled with
-- @--filetype@ by 'Graphos.UseCase.Query.Refine.resolveExplorerFilter'.
explorerFilterOptsP :: Parser ExplorerFilterOpts
explorerFilterOptsP = ExplorerFilterOpts
  <$> optional (enumFlagOption fileTypeFlag (help ("Keep only nodes of this file type: " ++ enumHelp fileTypeFlag)))
  <*> optional (strOption (long "kind" <> metavar "KIND" <> help "Keep only nodes of this kind (e.g. function, module, section)"))
  <*> switch (long "mixed-only" <> help "Keep only nodes whose community mixes code and docs (no-op without compositions)")
  <*> switch (long "code-only" <> help "Shorthand for --filetype code")
  <*> switch (long "doc-only" <> help "Shorthand for --filetype doc")

-- | Reconcile the explorer filter flags and run the command with the
-- resolved filter; contradictory flags (@--code-only --filetype paper@) print
-- the reason on stderr and exit 2, as a usage error does. Used by every
-- query-family command in @app/Main.hs@.
withExplorerFilter :: ExplorerFilterOpts -> (ExplorerFilter -> IO ()) -> IO ()
withExplorerFilter fopts k = case resolveExplorerFilter fopts of
  Left msg -> do
    hPutStrLn stderr $ "Error: " ++ T.unpack msg
    exitWith (ExitFailure 2)
  Right ef -> k ef

cypherOpts :: Parser Command
cypherOpts = CypherCmd
  <$> argument str (metavar "QUERY")
  <*> writeFlag
  <*> optional (enumFlagOption cypherFormatFlag
        ( help $ "Output format: " ++ enumHelp cypherFormatFlag ++ "; text (the human table: summary line, two-space columns, JSON-quoted values, --budget truncation; default), json (one document: columns, rows, truncated, summary), csv (RFC 4180) or tsv (header + tab-separated plain values, \\ \\t \\n \\r escaped). --json is --format json" ))
  <*> commonQueryOptsP
  where
    writeFlag = switch
      ( long "write"
     <> help "Permit openCypher write clauses (CREATE/MERGE/SET/REMOVE/DELETE); persist graph.json when set" )

-- | Research-specific arguments; the query-family flags (@--graph@,
-- @--budget@, @--json@, @--label-width@, @--edges@, @--strict-graph@,
-- @--max-nodes@, @--max-label-chars@, @--path@) come from
-- 'commonQueryOptsP' like every other query-family command.
data ResearchArgs = ResearchArgs
  { raTerms     :: [Text]          -- ^ positional terms (one or more)
  , raSeeds     :: [Text]          -- ^ @--subgraph@ seed terms
  , raHtml      :: Bool            -- ^ @--html@ (HTML is also written when @--json@ is absent)
  , raTermsFile :: Maybe FilePath  -- ^ @--terms-file@
  , raLabel     :: Maybe Text      -- ^ @--label@ (HTML title + output filename)
  , raOutput    :: Maybe FilePath  -- ^ @--output@ (full HTML output path)
  } deriving (Eq, Show)

researchOpts :: Parser Command
researchOpts = ResearchCmd
  <$> (ResearchArgs
        <$> some (argument str (metavar "TERM..." <> help "Query terms; the view is the union of their matches"))
        <*> many (strOption (long "subgraph" <> metavar "TERM" <> help "Seed term: its matches join the union, then the union grows by one hop (repeatable)"))
        <*> switch (long "html" <> help "Write the interactive HTML view (default when --json is not given)")
        <*> optional (strOption (long "terms-file" <> metavar "PATH" <> help "File with newline-delimited query terms (appended to positional terms; blank and # lines ignored)"))
        <*> optional (strOption (long "label" <> metavar "TEXT" <> help "Title of the HTML view and suffix of its filename (default: timestamp)"))
        <*> optional (strOption (long "output" <> metavar "PATH" <> help "Write the HTML view to PATH instead of <output-dir>/research-<label>.html"))
        <* optional (strOption (long "mode" <> metavar "MODE" <> internal <> help "Deprecated no-op, accepted for compatibility") :: Parser String))
  <*> commonQueryOptsP

symbolsOpts :: Parser Command
symbolsOpts = SymbolsCmd
  <$> argument str (metavar "NAME")
  <*> commonQueryOptsP
  <*> explorerFilterOptsP

neighborsOpts :: Parser Command
neighborsOpts = NeighborsCmd
  <$> argument str (metavar "NODE")
  <*> option (boundedIntReader "--depth" 0 maxBound) (long "depth" <> metavar "N" <> value 2 <> help "BFS depth (default: 2)")
  <*> commonQueryOptsP
  <*> explorerFilterOptsP

-- | @graphos around <node>@ (explorer-queries): the node, its in- and
-- out-edges with the neighbour nodes, its community and the community's
-- bridges, in one document.
aroundOpts :: Parser Command
aroundOpts = AroundCmd
  <$> argument str (metavar "NODE")
  <*> option (boundedIntReader "--depth" 1 10) (long "depth" <> metavar "N" <> value 1 <> help "Hops to follow in each direction, 1-10 (default: 1)")
  <*> commonQueryOptsP
  <*> explorerFilterOptsP

-- | @graphos cluster <id>@ (explorer-queries): one community in detail.
clusterOpts :: Parser Command
clusterOpts = ClusterCmd
  <$> argument (boundedIntReader "ID" 0 maxBound) (metavar "ID")
  <*> commonQueryOptsP
  <*> explorerFilterOptsP

-- | @graphos callers <node>@ / @graphos callees <node>@ (function-call-graph):
-- follow `calls` edges in one direction, up to @--depth@ hops.
callersOpts :: Parser Command
callersOpts = CallersCmd
  <$> argument str (metavar "NODE")
  <*> callDepthP
  <*> commonQueryOptsP

calleesOpts :: Parser Command
calleesOpts = CalleesCmd
  <$> argument str (metavar "NODE")
  <*> callDepthP
  <*> commonQueryOptsP

-- | Help sentence on calls recorded on another edge
-- (anonymous-and-module-level-callers D4).
absorbedCallsNote :: String
absorbedCallsNote =
  "A call that shares its two ends with a contains or imports edge (a module-level call "
  ++ "to a function of the same file) is kept on that edge as extra.also_relations and "
  ++ "counts as a call here. Consumers that read only the edge relation (the Neo4j push, "
  ++ "impact analysis, Bunch clustering, report counts) do not count it; in Cypher, read "
  ++ "it from r.also_relations."

callDepthP :: Parser Int
callDepthP = option (boundedIntReader "--depth" 0 maxBound) (long "depth" <> metavar "N" <> value 1 <> help "Hops of calls edges to follow (default: 1)")

-- | @graphos source <node>@ (function-source-access): print a node's lines.
sourceOpts :: Parser Command
sourceOpts = SourceCmd
  <$> argument str (metavar "NODE")
  <*> strOption (long "root" <> metavar "DIR" <> value "." <> help "Directory the graph was built from; source paths are resolved against it (default: .)")
  <*> option (boundedIntReader "--context" 0 maxBound) (long "context" <> metavar "N" <> value 0 <> help "Lines of context before and after the node (default: 0)")
  <*> commonQueryOptsP

pathOpts :: Parser Command
pathOpts = PathCmd
  <$> argument str (metavar "FROM")
  <*> argument str (metavar "TO")
  <*> commonQueryOptsP
  <*> explorerFilterOptsP

explainOpts :: Parser Command
explainOpts = ExplainCmd
  <$> argument str (metavar "NODE")
  <*> commonQueryOptsP
  <*> explorerFilterOptsP

serveOpts :: Parser Command
serveOpts = Serve
  <$> strOption (long "dir" <> value "graphos-out" <> help "Directory to serve (default: graphos-out)")
  <*> optional (strOption (long "frontend-dir" <> metavar "DIR"
        <> help "graphos-studio frontend bundle to serve (Studio output + viewer assets; default: auto-detect graphos-studio/public or ../graphos-studio/public)"))
  <*> strOption (long "graph" <> value "graphos-out/graph.json" <> help "Path to graph.json (default: graphos-out/graph.json)")
  <*> option (boundedIntReader "--port" 1 65535) (long "port" <> short 'p' <> metavar "PORT" <> value 8080 <> help "Port to serve on (default: 8080)")
  <*> switch (long "api-only" <> help "Serve only the query API, not static files")
  <*> switch (long "no-api" <> help "Serve only static files, not the query API")
  <*> strOption (long "host" <> long "bind" <> value "127.0.0.1" <> help "Host/interface to bind (default: 127.0.0.1; use 0.0.0.0 to expose publicly)")

pushOpts :: Parser Command
pushOpts = PushCmd
  <$> strOption (long "graph" <> value "graphos-out/graph.json" <> help "Path to graph.json file")
  <*> strOption (long "uri" <> value "http://localhost:7474" <> help "Neo4j URI")
  <*> strOption (long "user" <> value "neo4j" <> help "Neo4j username")
  <*> strOption (long "password" <> value "graphos_dev" <> help "Neo4j password")
  <*> enumFlagOption pushModeFlag (value SubgraphPush <> help ("Push mode: " ++ enumHelp pushModeFlag ++ " (default: subgraph)"))
  <*> option (boundedIntReader "--subgraph-size" 1 maxBound) (long "subgraph-size" <> metavar "N" <> value 7 <> help "Representatives per community for subgraph mode")

pushMemgraphOpts :: Parser Command
pushMemgraphOpts = PushMemgraphCmd
  <$> strOption (long "graph" <> value "graphos-out/graph.json" <> help "Path to graph.json file")
  <*> strOption (long "uri" <> value "bolt://localhost:7688" <> help "Memgraph Bolt URI")
  <*> strOption (long "user" <> value "" <> help "Memgraph username (empty = no auth)")
  <*> strOption (long "password" <> value "" <> help "Memgraph password (empty = no auth)")
  <*> enumFlagOption pushMemgraphModeFlag (value MemgraphSubgraph <> help ("Push mode: " ++ enumHelp pushMemgraphModeFlag ++ " (default: subgraph)"))
  <*> option (boundedIntReader "--subgraph-size" 1 maxBound) (long "subgraph-size" <> metavar "N" <> value 7 <> help "Representatives per community for Memgraph subgraph mode")

mergeOpts :: Parser Command
mergeOpts = MergeCmd
  <$> argument str (metavar "GRAPH_A" <> help "Path to first graph.json")
  <*> argument str (metavar "GRAPH_B" <> help "Path to second graph.json")
  <*> strOption (long "output" <> short 'o' <> value "graphos-out" <> help "Output directory")
  <*> enumFlagOption edgeDensityFlag (value Normal <> help ("Edge density: " ++ enumHelp edgeDensityFlag ++ " (default: normal)"))
  <*> option (boundedDoubleReader "--resolution" 0 (1/0)) (long "resolution" <> metavar "FLOAT" <> value 1.0 <> help "Leiden resolution (gamma): higher = more, smaller communities; lower = fewer, larger (default: 1.0)")
  <*> option (boundedIntReader "--min-comm-size" 1 maxBound) (long "min-comm-size" <> metavar "N" <> value 3 <> help "Minimum community size; smaller get merged (default: 3)")
  <*> option (boundedIntReader "--max-leiden-iterations" 1 maxBound) (long "max-leiden-iterations" <> metavar "N" <> value 50 <> help "Max Leiden iterations (default: 50)")
  <*> switch (long "no-viz" <> help "Skip HTML visualization")
  <*> switch (long "verbose" <> short 'v' <> help "Verbose output: show DEBUG level logs")

ingestOpts :: Parser Command
ingestOpts = IngestCmd
  <$> argument str (metavar "FILE" <> help "Single file to ingest")
  <*> optional (flag' True (long "embed" <> help "Generate embeddings via local Ollama (nomic-embed-text)")
          <|> flag' False (long "no-embed" <> help "Disable embeddings for this ingest"))
  <*> strOption (long "output" <> short 'o' <> value "graphos-out" <> help "Output directory")
  <*> switch (long "label" <> help "Use LLM to label communities (requires graphos.yaml labeling config)")

-- | Arguments of @graphos subgraph@: seed mode (@--path@ / @--seeds@ /
-- @--seeds -@ for stdin, @--hops@) or the original @--config@ subsystem mode.
data SubgraphArgs = SubgraphArgs
  { sgGraph        :: FilePath
  , sgConfig       :: Maybe FilePath   -- ^ subsystem mode
  , sgOut          :: FilePath
  , sgBoundaryHops :: Int              -- ^ subsystem mode: hops over imports edges
  , sgNoDerive     :: Bool             -- ^ subsystem mode
  , sgPaths        :: [Text]           -- ^ seed mode: positional patterns ++ repeatable --path
  , sgSeedsFile    :: Maybe FilePath   -- ^ seed mode: --seeds FILE
  , sgHops         :: Int              -- ^ seed mode: undirected hops
  , sgGraphML      :: Bool             -- ^ also write OUT with a .graphml extension
  , sgCanvas       :: Maybe FilePath   -- ^ also write an Obsidian canvas
  } deriving (Show, Eq)

subgraphOpts :: Parser Command
subgraphOpts = fmap SubgraphCmd $ SubgraphArgs
  <$> strOption (long "graph" <> metavar "FILE" <> value "graphos-out/graph.json" <> help "Source graph.json (default: graphos-out/graph.json)")
  <*> optional (strOption (long "config" <> metavar "CONFIG" <> help "Subsystem mode: JSON config of named subsystems with path patterns (alternative to the seed forms)"))
  <*> strOption (long "out" <> short 'o' <> metavar "FILE" <> value "graphos-out/subgraph.json" <> help "Output graph.json path (default: graphos-out/subgraph.json)")
  <*> option (boundedIntReader "--boundary-hops" 0 maxBound) (long "boundary-hops" <> metavar "N" <> value 1 <> help "Subsystem mode: boundary expansion hops over imports edges (default: 1)")
  <*> switch (long "no-derive" <> help "Subsystem mode: disable deriving imports edges from Import nodes")
  <*> ((++) <$> many (argument str (metavar "PATTERN..." <> help "Seed patterns, same as --path"))
           <*> many (strOption (long "path" <> metavar "PATTERN" <> help "Seed: glob over node source_file (* within a segment, ** across segments, case-insensitive; relative patterns match at any depth, a leading / anchors at the root; a plain directory selects everything under it). Repeatable")))
  <*> optional (strOption (long "seeds" <> metavar "FILE" <> help "Seed: file of patterns, one per line, # comments ignored; - reads them from stdin"))
  <*> option (boundedIntReader "--hops" 0 maxBound) (long "hops" <> metavar "N" <> value 1 <> help "Seed mode: expand the seeds by N undirected hops over every edge (default: 1; 0 = seeds only)")
  <*> switch (long "graphml" <> help "Also write the sub-graph as GraphML next to --out (.graphml)")
  <*> optional (strOption (long "canvas" <> metavar "FILE" <> help "Also write an Obsidian .canvas: one node per file, colored by category"))

-- | Arguments of @graphos diff OLD NEW@.
data DiffArgs = DiffArgs
  { dfOld     :: FilePath
  , dfNew     :: FilePath
  , dfScope   :: [Text]
  , dfJson    :: Bool
  , dfCanvas  :: Maybe FilePath
  , dfMaxRows :: Int
  } deriving (Show, Eq)

diffOpts :: Parser Command
diffOpts = fmap DiffCmd $ DiffArgs
  <$> argument str (metavar "OLD" <> help "Old graph.json")
  <*> argument str (metavar "NEW" <> help "New graph.json")
  <*> many (strOption (long "scope" <> metavar "PATTERN" <> help "Restrict to nodes whose source_file matches this glob (same syntax as subgraph --path). Repeatable"))
  <*> switch (long "json" <> help "Emit one JSON document (summary, per-file symbols, added/removed edges) instead of markdown")
  <*> optional (strOption (long "canvas" <> metavar "FILE" <> help "Also write an Obsidian .canvas of the changed files, colored by status"))
  <*> option (boundedIntReader "--max-rows" 0 maxBound) (long "max-rows" <> metavar "N" <> value 50 <> help "Markdown: symbol rows per file before an \"and N more\" line; 0 = no cap (default: 50)")

speccheckOpts :: Parser Command
speccheckOpts = SpeccheckCmd
  <$> strOption (long "specs" <> value "openspec" <> help "OpenSpec root to verify (default: openspec; ADRs under ../docs/proposals are included automatically)")
  <*> switch (long "json" <> help "Emit a single JSON report document on stdout")
  <*> switch (long "strict-coverage" <> help "Gate on unimplemented requirements too (default: warn only)")
  <*> many (strOption (long "check" <> metavar "NAME" <> help "Restrict to one check: cycles|coverage|candidates|stale|duplicates|spof (repeatable)"))
  <*> switch (long "strict-duplicates" <> help "Gate on duplication candidates too (default: advisory)")
  <*> optional (strOption (long "graph" <> metavar "G" <> help "Load spec artifacts from a graph.json instead of parsing the openspec/ tree"))
  <*> switch (long "adjudicate" <> help "Adjudicate contradiction candidates pairwise via the configured LLM")

intentcheckOpts :: Parser Command
intentcheckOpts = IntentcheckCmd
  <$> strOption (long "specs" <> metavar "FILE" <> help "Intent-spec JSON document to verify")
  <*> strOption (long "graph" <> value "graphos-out/graph.json" <> metavar "G"
                 <> help "Graph to check (default: graphos-out/graph.json)")
  <*> many (strOption (long "probe" <> metavar "G"
                 <> help "Additional graph to run specs against (non-gating, non-triviality warning)"))
  <*> switch (long "json" <> help "Emit a single JSON report document on stdout")

impactOpts :: Parser Command
impactOpts = ImpactCmd
  <$> strOption (long "before" <> metavar "G" <> help "Before projection graph.json")
  <*> strOption (long "after" <> metavar "G" <> help "After projection graph.json")
  <*> many (strOption (long "ack" <> metavar "ID" <> help "Acknowledge a frontier node id"))
  <*> optional (strOption (long "specs" <> metavar "FILE" <> help "Intent-spec JSON document for the gate"))
  <*> optional (strOption (long "new-spec" <> metavar "NAME" <> help "Designated new spec name to check first"))
  <*> switch (long "json" <> help "Emit a single JSON report document on stdout")
  <*> switch (long "gate" <> help "Exit non-zero unless the change is admissible and all specs hold")

viewOpts :: Parser Command
viewOpts = subparser
  ( command "changes" (info (fmap ViewCmd viewChangesOpts <**> helper)
      (progDesc "List changes with status, task counts and last-modified time (most recent first)"
       <> footer "Examples: graphos view changes | graphos view changes --status in-progress --json | graphos view changes --archived"))
  <> command "artifacts" (info (fmap ViewCmd viewArtifactsOpts <**> helper)
      (progDesc "Show a change's proposal, specs, design and tasks with their status (done/pending/not-applicable)"
       <> footer "Examples: graphos view artifacts openspec-view --depth summary | graphos view artifacts openspec/changes/openspec-view --depth sections"))
  <> command "diff" (info (fmap ViewCmd viewDiffOpts <**> helper)
      (progDesc "Diff delta specs against main specs: added/modified/removed requirements and a validation section"
       <> footer "Examples: graphos view diff --change openspec-view | graphos view diff DELTA/spec.md openspec/specs/cap/spec.md --strict"))
  <> command "dashboard" (info (fmap ViewCmd viewDashboardOpts <**> helper)
      (progDesc "Aggregate dashboard: counts by status, specs, tasks, artifact completeness, per-change progress and risks"
       <> footer "Examples: graphos view dashboard | graphos view dashboard --stale-days 14"))
  )

changesRootOpt :: Parser FilePath
changesRootOpt = strOption
  (long "root" <> value "openspec/changes" <> showDefault <> metavar "ROOT"
   <> help "Directory containing change folders")

viewChangesOpts :: Parser ViewSubcommand
viewChangesOpts = ViewChanges
  <$> changesRootOpt
  <*> many (enumFlagOption changeStatusFlag
        (help ("Keep only changes with this status: " ++ enumHelp changeStatusFlag ++ " (repeatable)")))
  <*> switch (long "archived" <> help "Also list archived changes (implied by --status archived)")
  <*> switch (long "json" <> help "Emit JSON in the shape of `openspec list --json`")

viewArtifactsOpts :: Parser ViewSubcommand
viewArtifactsOpts = ViewArtifacts
  <$> changesRootOpt
  <*> argument str (metavar "CHANGE" <> help "A change directory, or a change name looked up under ROOT and ROOT/archive")
  <*> enumFlagOption artifactDepthFlag
        (value DepthFull
         <> help ("Artifact depth: " ++ enumHelp artifactDepthFlag ++ "; summary (titles and status), full (whole content, default) or sections (content by ## section)"))

viewDiffOpts :: Parser ViewSubcommand
viewDiffOpts = ViewDiff
  <$> (filesTarget <|> changeTarget)
  <*> switch (long "strict" <> help "Exit 1 when the validation section reports a structural mismatch")
  where
    filesTarget = DiffFiles
      <$> argument str (metavar "DELTA" <> help "Delta spec file (newer)")
      <*> argument str (metavar "MAIN" <> help "Main spec file (baseline)")
    changeTarget = DiffChange
      <$> changesRootOpt
      <*> strOption (long "change" <> metavar "CHANGE"
            <> help "Diff every delta spec of this change (directory or name) against the main specs")
      <*> strOption (long "specs-root" <> value "openspec/specs" <> showDefault <> metavar "DIR"
            <> help "Directory holding the main specs (<cap>/spec.md)")

viewDashboardOpts :: Parser ViewSubcommand
viewDashboardOpts = ViewDashboard
  <$> changesRootOpt
  <*> option (eitherReader positiveDays)
        (long "stale-days" <> value defaultStaleDays <> showDefault <> metavar "N"
         <> help "Flag a change not modified for N days as stale")
  where
    positiveDays s = case readMaybe s of
      Just n | n > 0 -> Right n
      _ -> Left ("--stale-days expects a positive integer, got '" ++ s ++ "'")

migrateGraphOpts :: Parser Command
migrateGraphOpts = MigrateGraphCmd
  <$> strArgument (metavar "GRAPH" <> help "Path to a graph.json in the legacy top-level format")
  <*> optional (strOption (long "output" <> short 'o' <> metavar "PATH" <> help "Output path (default: overwrite GRAPH in place)"))

-- | Every parser subcommand name, in CLI order. Kept next to 'commandOpts'
-- so the docs drift guard (tests/DocsSpec.hs) can assert that the CLI
-- reference documents the whole surface.
subcommandNames :: [Text]
subcommandNames =
  [ "query", "cypher", "path", "explain", "symbols", "neighbors", "around", "cluster", "callers", "callees", "source"
  , "push", "push-memgraph", "merge", "ingest", "subgraph", "diff", "migrate-graph"
  , "speccheck", "intentcheck", "impact", "view", "clustereval", "lservers"
  , "serve", "init", "install-skill", "research"
  ]

commandOpts :: Parser Command
commandOpts = subparser
  ( cmd "query" queryOpts "Query the knowledge graph"
      "graphos query \"how does auth work\" --budget 1500 --json"
  <> cmd "cypher" cypherOpts "Run an openCypher/GQL query (read-only unless --write)"
      "graphos cypher \"MATCH (n:Function) RETURN n.name LIMIT 5\" --format csv"
  <> cmd "path" pathOpts "Find shortest path between two nodes"
      "graphos path parseConfig runPipeline --json"
  <> cmd "explain" explainOpts "Explain a node"
      "graphos explain runPipeline"
  <> cmd "symbols" symbolsOpts "Look up an exact symbol by name"
      "graphos symbols runPipeline --json"
  <> cmd "neighbors" neighborsOpts "Expand neighborhood around a node"
      "graphos neighbors runPipeline --depth 2"
  <> cmd "around" aroundOpts "A node's in/out edges, community and bridges in one document"
      "graphos around mod_Auth --depth 2 --doc-only --json"
  <> cmd "cluster" clusterOpts "One community: composition, members by kind, bridges, code-doc references"
      "graphos cluster 12 --json"
  <> cmd "callers" callersOpts ("List the functions that call a node, through calls edges. " ++ absorbedCallsNote)
      "graphos callers verdict --depth 2"
  <> cmd "callees" calleesOpts ("List the functions a node calls, through calls edges. " ++ absorbedCallsNote)
      "graphos callees verdict --json"
  <> cmd "source" sourceOpts "Print the source lines of a node from disk"
      "graphos source lspInitialize --root . --context 2"
  <> cmd "push" pushOpts "Push graph.json to Neo4j (no extraction needed)"
      "graphos push --graph graphos-out/graph.json --uri http://localhost:7474"
  <> cmd "push-memgraph" pushMemgraphOpts "Push graph.json to Memgraph (no extraction needed)"
      "graphos push-memgraph --graph graphos-out/graph.json --uri bolt://localhost:7688"
  <> cmd "merge" mergeOpts "Merge two graph.json files into one"
      "graphos merge a/graph.json b/graph.json -o merged-out"
  <> cmd "ingest" ingestOpts "Ingest a single file into the knowledge graph (optionally with embeddings)"
      "graphos ingest docs/notes.md --no-embed"
  <> cmd "subgraph" subgraphOpts "Extract a sub-graph from a graph.json: seeds (--path, --seeds FILE, or --seeds - for stdin) expanded by --hops, or --config subsystems"
      "graphos subgraph --path \"src/domain/design/*\" --hops 1 -o plan-sub.json --canvas plan.canvas"
  <> cmd "diff" diffOpts "Compare two graph.json files: added, removed and changed symbols per file (markdown, --json or --canvas)"
      "graphos diff main/graph.json branch/graph.json --scope \"src/domain/**\" --json"
  <> cmd "migrate-graph" migrateGraphOpts "Upgrade a legacy graph.json to the JGF envelope format (in place unless --output)"
      "graphos migrate-graph graphos-out/graph.json"
  <> cmd "speccheck" speccheckOpts "Verify spec artifacts: dependency cycles, contradiction candidates, coverage, stale ADRs"
      "graphos speccheck --specs openspec --json"
  <> cmd "intentcheck" intentcheckOpts "Verify intent specs against a graph: violated spec -> non-zero exit, all pass -> zero"
      "graphos intentcheck --specs specs.json --graph graphos-out/graph.json"
  <> cmd "impact" impactOpts "Analyze change impact obligations: per-node discharge status, --gate exits non-zero unless admissible"
      "graphos impact --before before.json --after after.json --gate"
  <> cmd "view" viewOpts "View OpenSpec changes, artifacts, diffs, and dashboard"
      "graphos view dashboard"
  <> cmd "clustereval" clusterEvalOpts "Evaluate clustering: search landscape of the Bunch modularization"
      "graphos clustereval score --graph graphos-out/graph.json --json"
  <> cmd "lservers" (pure LServers) "List available LSP servers"
      "graphos lservers"
  <> cmd "serve" serveOpts "Serve HTML graph output via HTTP"
      "graphos serve --dir graphos-out --port 8080"
  <> cmd "init" initOpts "Generate a graphos.yaml config file"
      "graphos init --agents auto"
  <> cmd "install-skill" installSkillOpts "Install user-level AI assistant skills (e.g., opencode)"
      "graphos install-skill --target opencode"
  <> cmd "research" researchOpts "Multi-query knowledge research with subgraph extraction"
      "graphos research auth session --subgraph login --json"
  )
  <|> Run <$> pipelineOpts
  where
    -- Every subcommand is registered through 'cmd', so each one answers
    -- --help with its own flags and a worked example (cli-subcommand-help).
    cmd name p desc example =
      command name (info (p <**> helper) (progDesc desc <> footer ("Example: " ++ example)))

initOpts :: Parser Command
initOpts = Init <$> optional (strOption (long "agents" <> metavar "TARGETS" <> help "Scaffold agent integration files. Comma-separated targets: opencode,claude,generic. Use 'auto' to auto-detect from .opencode/ and .claude/ dirs."))

installSkillOpts :: Parser Command
installSkillOpts = InstallSkill
  <$> enumFlagOption installSkillTargetFlag
       (help ("Assistant target to install skills for. Supported: " ++ enumHelp installSkillTargetFlag ++ "."))

-- | Render a compact command/flag reference from the parser.
-- Produces a fenced code block suitable for embedding in generated docs.
renderCommandReference :: String
renderCommandReference = unlines $
  [ "```"
  , "graphos [PATH]                  Build the knowledge graph (default: .)"
  , "  --output, -o DIR              Output directory"
  , "  --directed / --deep / --no-viz / --update"
   , "  --cluster-only / --no-cluster / --fresh (--no-checkpoint)"
  , "  --community-graph / --embed / --vision / --watch"
  , "  --neo4j / --memgraph / --svg / --graphml / --wiki"
  , "  --neo4j-push-mode / --memgraph-push-mode full|subgraph|community"
  , "  --verbose, -v / --debug"
  , "  --granularity LEVEL           fine|function|file"
  , "  --threads, -j N / --edge-density sparse|normal|dense|maximum"
  , "  --resolution FLOAT / --mcp GRAPH_JSON"
  , "  --ignore GLOB                 Additional ignore pattern (repeatable)"
  , "  --cluster-algorithm leiden|bunch|agglomerative|auto / --seed N / --bunch-*"
  , ""
    , "graphos query QUESTION          Query the knowledge graph"
    , "  --dfs / --budget N / --graph FILE"
    , "  --json / --label-width N / --edges MODE"
    , "  --max-nodes N / --max-label-chars N / --path GLOB"
    , ""
  , "graphos cypher QUERY [--write]  openCypher/GQL query; --write permits/persists mutations"
  , "  --graph FILE / --budget N / --json / --format text|json|csv|tsv"
  , ""
  , "graphos path FROM TO             Shortest path between two nodes (exact resolution)"
  , "  --graph FILE / --budget N / --json"
  , "  --label-width N / --edges MODE"
  , ""
  , "graphos explain NODE            Explain a node (exact resolution)"
  , "  same options as path"
  , ""
  , "graphos symbols NAME            Look up symbol by name"
  , "  --graph FILE / --budget N / --json"
  , "  --label-width N / --edges MODE"
  , ""
  , "graphos neighbors NODE          Expand neighborhood (id or display name)"
  , "graphos callers|callees NODE    Who calls NODE / what NODE calls (calls edges)"
  , "  --depth N / --graph FILE / --budget N / --json / --label-width N / --edges MODE"
  , "NODE/FROM/TO resolve exactly: id (79588d18feba99d2_db_Function:dbGetById) or identifier (dbGetById, db.ts); repeated queries: `graphos serve`"
  , ""
  , "graphos ingest FILE             Ingest single file"
  , "  --embed / --no-embed / --output, -o DIR"
  , ""
  , "graphos subgraph [PATTERN]      Sub-graph: --path GLOB / --seeds FILE|- , --hops N, -o FILE"
  , "  --graphml / --canvas FILE / --config CONFIG / --boundary-hops N / --no-derive"
  , "graphos diff OLD NEW            Per-file symbol diff: --scope GLOB / --json / --canvas FILE"
  , ""
  , "graphos migrate-graph GRAPH      Upgrade a legacy graph.json to the JGF format"
  , "  --output, -o PATH              (default: overwrite in place)"
  , ""
  , "graphos clustereval landscape   Bunch search landscape (--graph/--runs/--random-graph/--json)"
  , ""
  , "graphos init                    Generate graphos.yaml"
  , ""
  , "graphos push|push-memgraph      Push to Neo4j / Memgraph (--mode full|subgraph|community)"
  , "graphos merge A B               Merge graph files"
  , "graphos serve [opts]            Serve HTML + query API"
  , "  --dir DIR / --graph FILE / --port N"
  , "  --api-only / --no-api"
  , "graphos lservers                List LSP servers"
  , "```"
  ]