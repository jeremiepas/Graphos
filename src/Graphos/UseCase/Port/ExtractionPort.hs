-- | Port interface for extraction operations.
-- Record-of-functions that decouples UseCase from Infrastructure.
-- Infrastructure.Wiring provides the concrete implementations.
module Graphos.UseCase.Port.ExtractionPort
  ( -- * Extraction port
    ExtractionPort(..)
    -- * External command extractor gate
  , CommandGate(..)
    -- * Opaque LSP handle
  , LSPHandle(..)
  , LSPSessionOptions(..)
  , sessionOptionsFor
  , SymbolResult(..)
  ) where

import Data.Aeson (Value)
import Data.ByteString (ByteString)
import Data.Dynamic (Dynamic)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Graphos.Domain.Types (Extraction, Node, Edge)
import Graphos.LSP.Extraction (LSPExtraction)
import Graphos.LSP.Coverage (CoverageCounts)
import Graphos.LSP.Protocol (ServerInfo)
import Graphos.Domain.Config.Extraction
  ( ExtractorConfig, Granularity, LSPServerConfig(..), CallHierarchyMode, lspCallHierarchyMode
  , lspServer )
import Graphos.Domain.Extraction (CommandOutcome, ImportContext)
import Graphos.Domain.Types.Pipeline (PipelineConfig)
import Graphos.Infrastructure.FileSystem.Ignore (AnnotatedPattern)

-- | Opaque handle to an LSP server connection.
-- Internally stores the real Infrastructure.LSP.Client as Dynamic.
-- UseCase only passes this around — never inspects it.
data LSPHandle = LSPHandle
  { lhHandle :: !Dynamic
  , lhCommand :: !String
  , lhArgs :: ![String]
  , lhRootUri :: !String
  }

-- | Everything one LSP session needs: the server, the session root and the
-- session options of its @lsp:@ entry (lsp-project-session D4).
data LSPSessionOptions = LSPSessionOptions
  { lsoCommand                 :: String
  , lsoArgs                    :: [String]
  , lsoRoot                    :: FilePath     -- ^ absolute session root
  , lsoInitializationOptions   :: Maybe Value
  , lsoTimeoutSeconds          :: Int
  , lsoCallHierarchy           :: CallHierarchyMode
  , lsoCallHierarchyMaxSymbols :: Int
  , lsoMaxRestarts             :: Int
  } deriving (Eq, Show)

-- | Session options for a resolved server command, from its @lsp:@ entry
-- (or the defaults when the extension has none).
sessionOptionsFor :: String -> [String] -> FilePath -> Maybe LSPServerConfig -> LSPSessionOptions
sessionOptionsFor cmd args root mCfg =
  let c = maybe (lspServer cmd args "plaintext") id mCfg
  in LSPSessionOptions
       { lsoCommand                 = cmd
       , lsoArgs                    = args
       , lsoRoot                    = root
       , lsoInitializationOptions   = lspInitializationOptions c
       , lsoTimeoutSeconds          = lspTimeoutSeconds c
       , lsoCallHierarchy           = lspCallHierarchyMode c
       , lsoCallHierarchyMaxSymbols = lspCallHierarchyMaxSymbols c
       , lsoMaxRestarts             = lspMaxRestarts c
       }

-- | Result of workspace symbol extraction.
data SymbolResult = SymbolResult
  { srNodes :: [Node]
  , srEdges :: [Edge]
  }

-- | Gate applied before any external command extractor is spawned
-- (custom-extractors 3.4). Carrying it as one record keeps the "disabled",
-- "sensitive" and "ignored" decisions in a single place that is evaluated
-- before 'System.Process.proc'.
data CommandGate = CommandGate
  { cgEnabled  :: Bool               -- ^ @allow_command_extractors@ (CLI default true, library default false)
  , cgRoot     :: FilePath           -- ^ scan root the ignore patterns are relative to
  , cgPatterns :: [AnnotatedPattern] -- ^ ignore patterns that also gate command extraction
  } deriving (Eq, Show)

-- | Record-of-functions port for extraction operations.
-- Provides fine-grained primitives that UseCase.Extract uses
-- to orchestrate the extraction workflow.
data ExtractionPort = ExtractionPort
  { -- LSP lifecycle
    epFindLSPServer        :: String -> IO (Maybe (String, [String]))
    -- | The @lsp:@ entry of an extension (session options), if any.
  , epLSPServerConfig      :: String -> Maybe LSPServerConfig
  , epConnectLSP           :: LSPSessionOptions -> IO (Either Text LSPHandle)
  , epDisconnectLSP        :: LSPHandle -> IO ()
  , epIsServerConnected    :: LSPHandle -> IO Bool
    -- | Exit status of the server process once it has exited.
  , epServerExitStatus     :: LSPHandle -> IO (Maybe Int)
    -- | Call hierarchy coverage counted so far in the session
    -- (lsp-call-hierarchy-coverage).
  , epCallHierarchyCoverage :: LSPHandle -> IO CoverageCounts
    -- | Whether the server advertised @documentSymbolProvider@ at
    -- @initialize@; a session without it is unusable (lsp-unusable-server).
  , epHasDocumentSymbols   :: LSPHandle -> IO Bool
    -- | The @serverInfo@ the server sent at @initialize@, if any.
  , epServerInfo           :: LSPHandle -> IO (Maybe ServerInfo)
    -- LSP extraction
    -- | One file's extraction and the reference locations still to resolve
    -- against the whole LSP pass (lsp-extraction-edges D2).
  , epExtractViaLSP        :: LSPHandle -> FilePath -> IO LSPExtraction
  , epHasWorkspaceSymbols  :: LSPHandle -> IO Bool
  , epExtractWorkspaceSymbols :: LSPHandle -> IO (Either Text (Map FilePath SymbolResult))
    -- TreeSitter extraction. The two 'Maybe FilePath' arguments are the
    -- optional runtime grammar library and optional .scm query directory
    -- (custom-extractors 4.1–4.4); 'Nothing' keeps the compiled-in binding.
    -- The 'ImportContext' carries what the per-file import resolvers need to
    -- know about the corpus (python-import-resolution D2).
  , epParseWithGrammar     :: ImportContext -> Granularity -> String -> Maybe FilePath -> Maybe FilePath
                           -> FilePath -> ByteString -> IO (Maybe Extraction)
    -- | The import context of a build, from its configuration and the code
    -- files of the corpus (paths as the extraction sees them). Computed once
    -- per build, before any file is extracted.
  , epImportContext        :: PipelineConfig -> [FilePath] -> IO ImportContext
    -- File-level extraction (delegates to sub-modules)
  , epExtractDocFile       :: FilePath -> IO Extraction
  , epExtractOfficeFile    :: PipelineConfig -> FilePath -> IO Extraction
  , epExtractPdfFile       :: PipelineConfig -> FilePath -> IO Extraction
  , epExtractHaskellStub   :: FilePath -> IO Extraction
  , epExtractImageFile     :: PipelineConfig -> FilePath -> IO Extraction
  , epExtractImageFromBytes :: PipelineConfig -> FilePath -> ByteString -> IO Extraction
    -- Office media extraction
  , epExtractMediaFile     :: FilePath -> FilePath -> IO (Either Text ByteString)
  , epDocxMediaPaths       :: FilePath -> IO [FilePath]
  , epPptxMediaPaths       :: FilePath -> IO [FilePath]
    -- Neo4j streaming
  , epPushExtractionStreaming :: PipelineConfig -> Extraction -> IO ()
    -- Config lookups
  , epLanguageServerCommands :: Map String (String, [String])
    -- | Check whether a tree-sitter grammar is available for the given language.
    -- Returns True if the port can parse this language via tree-sitter.
  , epHasTreeSitterGrammar :: String -> Bool
    -- | External command extractor (custom-extractors 3.1–3.4): run the
    -- declared argv for every file, honouring @batch@, and report one outcome
    -- per file. Never throws; gated files are reported as skipped.
  , epExtractCommandFiles :: CommandGate -> ExtractorConfig -> [FilePath] -> IO (Map FilePath CommandOutcome)
  }
