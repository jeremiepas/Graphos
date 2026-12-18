-- | Production wiring — creates AppEnv with real Infrastructure implementations.
-- This is the composition root where Infrastructure is wired into UseCase ports.
-- Main.hs calls 'productionAppEnv' and passes the result to UseCase functions.
module Graphos.Infrastructure.Wiring
  ( -- * Production wiring
    productionAppEnv
  , productionLoggingPort
  , productionObservabilityPort
  , productionFileSystemPort
  , productionExtractionPort
  , productionAppEnvWithConfig
  , productionExportPort
  , productionLLMPort
  , productionSourceReaderPort
    -- * Tree-sitter grammar bindings
  , getGrammarPtr
  , hasLinkedGrammar
  ) where

import Control.Exception (SomeException, finally, try)
import Control.Monad (void, when)
import Data.ByteString (ByteString)
import Data.Dynamic (toDyn, fromDynamic)
import Data.Maybe (fromMaybe, isJust, isNothing)
import qualified Data.ByteString as BS
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import Foreign.Ptr (Ptr)
import System.IO (hPutStrLn, stderr)


import Graphos.Domain.Types (Extraction(..), extractionFromLists)
import Graphos.Graph (makeStubNode)
import Graphos.Domain.Types.Pipeline (PipelineConfig(..), Neo4jStreamingConfig(..))
import Graphos.Domain.Config (GraphosConfig(..), Granularity(..), defaultGraphosConfig)
import Graphos.Domain.Config (ResolveConfig(..), ResolveKind(..), SourceConfig(..))
import Graphos.Domain.Extraction (ImportContext(..), emptyImportContext)
import System.FilePath (dropTrailingPathSeparator, isAbsolute, normalise, takeExtension, (</>))
import System.Directory (canonicalizePath)
import Data.List (nub, sort, stripPrefix)
import Graphos.Domain.Cobol (CobolFormat(..), FormatSetting(..), chooseFormat, corpusMajority, formatEvidence, isCobolPath, parseFormatSetting)
import Graphos.Domain.Config.Extraction (ExtractorConfig(..))
import Data.Char (toLower)

import Graphos.UseCase.AppEnv (AppEnv(..))
import Graphos.UseCase.Load (loadGraphFromFile, LoadResult(..))
import Graphos.UseCase.Port.ExtractionPort (ExtractionPort(..), CommandGate(..), LSPHandle(..), LSPSessionOptions(..), SymbolResult(..))
import qualified Graphos.UseCase.Port.ExportPort as UEP
import Graphos.UseCase.Port.FileSystemPort (FileSystemPort(..))
import Graphos.UseCase.Port.LoggingPort (LoggingPort(..))
import Graphos.UseCase.Port.ObservabilityPort (ObservabilityPort(..), StartTime(..), EndTime(..))
import Graphos.UseCase.Port.LLMPort (LLMPort(..), ImageAnalysis(..), ImageKind(..), Entity(..))

-- Infrastructure imports (only Wiring imports Infrastructure directly)
import qualified Graphos.Infrastructure.Config as Cfg
import qualified Graphos.LSP.Client as LSP
import qualified Graphos.LSP.Extraction as LSPX
import qualified Graphos.LSP.Protocol as LSPProtocol
import Graphos.Infrastructure.Extract.TreeSitter.Core (parseWithGrammar, extractedSourceFile, defaultTruncationBudget)
import Graphos.Infrastructure.Extract.TreeSitter.Convert (tsNodesToExtraction, tsNodesToExtractionWith)
import Graphos.Infrastructure.Extract.TreeSitter.Reshape (reshapeFor, isForeignDotM)
import Graphos.Infrastructure.Extract.TreeSitter.Imports (importsFor, discoverPythonContext, pythonContext, includeContext, cFamilyExtensions)
import qualified Graphos.Infrastructure.Extract.TreeSitter.RuntimeGrammar as RG
import qualified Graphos.Infrastructure.Extract.Command as Cmd
import qualified Graphos.Export.Neo4j as Neo4j
import qualified Graphos.Infrastructure.Export.HTML as ExportHTML
import qualified Graphos.Infrastructure.Export.Obsidian as ExportObsidian
import qualified Graphos.Infrastructure.Export.Report as ExportReport
import qualified Graphos.Infrastructure.Export.Memgraph as ExportMemgraph
import qualified Graphos.Infrastructure.Export.IncrementalJSON as Inc
import qualified Graphos.Infrastructure.Export.CommunityGraph as CommunityGraph
import qualified Graphos.Export.JSON as ExportJSON
import Graphos.Infrastructure.FileSystem.AtomicWrite (writeFileAtomic)
import Data.Aeson (encode)
import Graphos.Infrastructure.FileSystem.Cache
  ( loadPipelineCheckpoint, savePipelineCheckpoint, clearPipelineCheckpoint
  , loadCachedFingerprinted, saveCachedFingerprinted
  , loadLabelCache, saveLabelCache
  )
import Graphos.Infrastructure.FileSystem.Ignore (loadIgnorePatterns, ignoreMatches)
import Graphos.Infrastructure.FileSystem.OfficeConvert
  ( docxExtractMediaPaths, pptxExtractMediaPaths, extractMediaFile )
import Graphos.Infrastructure.Logging
  ( LogEnv, logInfo, logDebug, logTrace, logWarn, logError )
import Graphos.Infrastructure.Observability.SDK
  ( ObservabilityEnv(..)
  , shutdownObservability, incCounter, setGauge, observeHistogram
  , debugTraceEvent, debugTraceSpan
  )
import qualified Graphos.Infrastructure.LLM.OpenAI as OpenAI
import qualified Graphos.Infrastructure.LLM.Embedding as Emb
import qualified Graphos.Infrastructure.LLM.Vision as Vision
import Graphos.Infrastructure.Security (validateUrl)

import qualified TreeSitter.TypeScript as TSTypeScript
import qualified TreeSitter.Python as TSPython
import qualified TreeSitter.JSON as TSJSON
import qualified TreeSitter.Go as TSGo
import qualified TreeSitter.Rust as TSRust
import qualified TreeSitter.Haskell as TSHaskell
import qualified TreeSitter.Ruby as TSRuby
import qualified TreeSitter.Java as TSJava
import qualified TreeSitter.PHP as TSPhp
import qualified TreeSitter.Language as TS_LANG
import qualified Graphos.Infrastructure.Extract.Cobol as Cobol
import qualified Graphos.Infrastructure.Extract.TreeSitter.CobolGrammar as CobolGrammar
import qualified Graphos.Infrastructure.Extract.TreeSitter.Vendored as TSVendored
import qualified Graphos.Infrastructure.Extract.TreeSitter.Component as Component
import qualified Graphos.Infrastructure.Extract.TreeSitter.Shell as Shell
import qualified Graphos.Infrastructure.Extract.TreeSitter.Kotlin as Kotlin

-- UseCase imports (for delegation to sub-modules)
import Graphos.UseCase.Extract.Haskell (extractHaskellStub)
import Graphos.UseCase.Port.SourceReaderPort (SourceReaderPort(..))
import Graphos.Infrastructure.FileSystem.SourceReader (readSourceLines)
import Graphos.Infrastructure.Extract.Markdown (extractDocFile)
import Graphos.Infrastructure.Extract.Office (extractOfficeFile)
import Graphos.Infrastructure.Extract.Image (extractImageFile, extractImageFromBytes)
import qualified Graphos.UseCase.Export as UE

-- Infrastructure imports for PDF extraction
import qualified Graphos.Infrastructure.Extract.Pdf as Pdf

-- | Create a production AppEnv from a LogEnv and ObservabilityEnv.
-- Called once at startup in Main.hs. Uses default config for extraction wiring.
productionAppEnv :: LogEnv -> ObservabilityEnv -> AppEnv
productionAppEnv logEnv obsEnv = productionAppEnvWithConfig logEnv obsEnv defaultGraphosConfig

-- | Create a production AppEnv threading a 'GraphosConfig' into extraction wiring.
productionAppEnvWithConfig :: LogEnv -> ObservabilityEnv -> GraphosConfig -> AppEnv
productionAppEnvWithConfig logEnv obsEnv graphosCfg = AppEnv
  { extractionPort      = productionExtractionPort logEnv graphosCfg
  , exportPort          = productionExportPort logEnv obsEnv
  , fileSystemPort      = productionFileSystemPort
  , loggingPort         = productionLoggingPort logEnv
  , observabilityPort   = productionObservabilityPort obsEnv
  , llmPort              = productionLLMPort
  }

-- | Production logging port — delegates to Infrastructure.Logging.
productionLoggingPort :: LogEnv -> LoggingPort
productionLoggingPort env = LoggingPort
  { lpLogTrace = logTrace env
  , lpLogDebug = logDebug env
  , lpLogInfo  = logInfo env
  , lpLogWarn  = logWarn env
  , lpLogError = logError env
  }

-- | Production observability port — delegates to Infrastructure.Observability.SDK.
productionObservabilityPort :: ObservabilityEnv -> ObservabilityPort
productionObservabilityPort obsEnv = ObservabilityPort
  { opLogEnv = otelLogEnv obsEnv
  , opInitObservability = \_ _ _ -> pure ()  -- already initialized by Main
  , opShutdownObservability = shutdownObservability obsEnv
  , opIncCounter = \name delta -> incCounter (otelMetrics obsEnv) name delta
  , opSetGauge = \name val -> setGauge (otelMetrics obsEnv) name val
  , opRecordHistogram = \name val -> observeHistogram (otelMetrics obsEnv) name val
  , opTraceEvent = \name attrs -> debugTraceEvent (otelDebugTrace obsEnv) name (Map.fromList attrs)
  , opDebugTraceSpan = \name (StartTime start) (EndTime end) attrs ->
      debugTraceSpan (otelDebugTrace obsEnv) name start end attrs
  }

-- | Production file system port — delegates to Infrastructure.FileSystem.
productionFileSystemPort :: FileSystemPort
productionFileSystemPort = FileSystemPort
  { fspLoadCheckpoint     = loadPipelineCheckpoint
  , fspSaveCheckpoint     = savePipelineCheckpoint
  , fspClearCheckpoint    = clearPipelineCheckpoint
  , fspLoadIgnorePatterns = loadIgnorePatterns
  , fspShouldIgnore = ignoreMatches
  , fspLoadCachedExtraction = loadCachedFingerprinted
  , fspSaveCachedExtraction = saveCachedFingerprinted
  , fspLoadLabelCache  = loadLabelCache
  , fspSaveLabelCache  = saveLabelCache
  }

-- | Production extraction port — delegates to Infrastructure.LSP, TreeSitter, etc.
productionExtractionPort :: LogEnv -> GraphosConfig -> ExtractionPort
productionExtractionPort logEnv graphosCfg = ExtractionPort
  { epFindLSPServer = \ext -> Cfg.resolveLSPServer graphosCfg ext
  , epLSPServerConfig = \ext -> Map.lookup ext (gcLsp graphosCfg)
  , epConnectLSP = \opts -> do
      let config = LSP.LSPClientConfig
            { LSP.lspCommand              = lsoCommand opts
            , LSP.lspArgs                 = lsoArgs opts
            , LSP.lspRootUri              = lsoRoot opts
            , LSP.lspTimeout              = lsoTimeoutSeconds opts
            , LSP.lspInitOptions          = lsoInitializationOptions opts
            , LSP.lspSessionCallHierarchy = lsoCallHierarchy opts
            , LSP.lspSessionMaxSymbols    = lsoCallHierarchyMaxSymbols opts
            }
      result <- LSP.connectToLSP config
      case result of
        Right client -> pure $ Right $ LSPHandle
          { lhHandle = toDyn client
          , lhCommand = lsoCommand opts
          , lhArgs = lsoArgs opts
          , lhRootUri = lsoRoot opts
          }
        Left err -> pure $ Left err
  , epDisconnectLSP = \(LSPHandle dynHandle _ _ _) ->
      case fromDynamic dynHandle of
        Just client -> LSP.disconnectLSP client
        Nothing     -> putStrLn "[wiring] disconnectLSP: type mismatch" >> pure ()
  , epIsServerConnected = \(LSPHandle dynHandle _ _ _) ->
      case fromDynamic dynHandle of
        Just client -> LSP.isServerConnected client
        Nothing     -> pure False
  , epServerExitStatus = \(LSPHandle dynHandle _ _ _) ->
      case fromDynamic dynHandle of
        Just client -> LSP.serverExitStatus client
        Nothing     -> pure Nothing
  , epCallHierarchyCoverage = \(LSPHandle dynHandle _ _ _) ->
      case fromDynamic dynHandle of
        Just client -> LSP.callHierarchyCoverage client
        Nothing     -> pure LSP.emptyCoverageCounts
  , epHasDocumentSymbols = \(LSPHandle dynHandle _ _ _) ->
      case fromDynamic dynHandle of
        Just client -> pure $ LSPProtocol.scpDocumentSymbolProvider (LSP.lspServerCaps client)
        Nothing     -> pure False
  , epServerInfo = \(LSPHandle dynHandle _ _ _) ->
      case fromDynamic dynHandle of
        Just client -> pure (LSP.lspServerInfo client)
        Nothing     -> pure Nothing
  , epExtractViaLSP = \(LSPHandle dynHandle _ _ _) fp ->
      case fromDynamic dynHandle of
        Just client -> LSPX.extractViaLSP client fp
        Nothing     -> pure (LSPX.LSPExtraction (extractionFromLists [makeStubNode fp] []) [])
  , epHasWorkspaceSymbols = \(LSPHandle dynHandle _ _ _) ->
      case fromDynamic dynHandle of
        Just client -> pure $ LSPProtocol.scpWorkspaceSymbolProvider (LSP.lspServerCaps client)
        Nothing     -> pure False
  , epExtractWorkspaceSymbols = \(LSPHandle dynHandle _ _ _) -> do
      case fromDynamic dynHandle of
        Just client -> do
          result <- LSP.extractWorkspaceSymbols client
          case result of
            Right syms -> do
              let fileMap = LSP.workspaceSymbolsToDocumentSymbols syms
              pure $ Right $ Map.map
                (\symbols -> SymbolResult
                  { srNodes = LSP.symbolToNodes "<workspace>" symbols
                  -- nesting only: these nodes carry no file of their own,
                  -- so no Module node can hold the top-level symbols
                  , srEdges = LSP.symbolNestingEdges "<workspace>" symbols
                  }
                ) fileMap
            Left err -> pure $ Left err
        Nothing -> pure $ Left "wiring: extractWorkspaceSymbols type mismatch"
  , epParseWithGrammar = \ctx gran grammar mGrammarPath mQueries filePath content ->
      parseWithConfiguredGrammar ctx gran grammar mGrammarPath mQueries filePath content
  , epImportContext = importContextFor
  , epExtractDocFile = \filePath -> extractDocFile logEnv filePath
  , epExtractOfficeFile = \config fp -> extractOfficeFile config logEnv fp
  , epExtractPdfFile = \config fp -> Pdf.extractPdfFile logEnv config fp
  , epExtractHaskellStub = extractHaskellStub
  , epExtractImageFile = \config fp -> extractImageFile config logEnv fp
  , epExtractImageFromBytes = \config fp bytes -> extractImageFromBytes config logEnv fp bytes
  , epExtractMediaFile = extractMediaFile
  , epDocxMediaPaths = docxExtractMediaPaths
  , epPptxMediaPaths = pptxExtractMediaPaths
  , epPushExtractionStreaming = \config extraction ->
      case cfgNeo4jStreaming config of
        Nothing -> pure ()
        Just n4cfg -> do
          let nNodes = Map.size (extractionNodes extraction)
              nEdges = Map.size (extractionEdges extraction)
          when (nNodes > 0 || nEdges > 0) $ do
            (_msg, _stmts, _batches) <- Neo4j.pushFileExtraction extraction
              (neo4jsUri n4cfg) (neo4jsUser n4cfg) (neo4jsPassword n4cfg)
            pure ()
  , epLanguageServerCommands = Cfg.effectiveLSPServerCommands graphosCfg
  , epHasTreeSitterGrammar = hasLinkedGrammar
  , epExtractCommandFiles = \gate ec files ->
      Cmd.runCommandExtraction
        (Cmd.commandSpecFromConfig ec)
        (cgRoot gate)
        (cgEnabled gate)
        (cgPatterns gate)
        files
  }

-- | Production export port — delegates to Infrastructure.Export.* modules.
productionExportPort :: LogEnv -> ObservabilityEnv -> UEP.ExportPort
productionExportPort _logEnv _obsEnv =
  let ep = UEP.ExportPort
        { UEP.epExportHTML = \mode threshold g analysis mLabels aggregates hPath ->
            ExportHTML.exportHTMLWith mode threshold g analysis mLabels (map ExportHTML.convertAggregate aggregates) hPath
        , UEP.epExportObsidian = ExportObsidian.exportObsidian
        , UEP.epExportReport = ExportReport.exportReport
        , UEP.epExportClusterEval = \v path -> writeFileAtomic path (encode v)
        , UEP.epExportCypher = Neo4j.exportCypher
        , UEP.epExportMemgraphCypher = ExportMemgraph.exportMemgraphCypher
        , UEP.epPushToNeo4jFull = Neo4j.pushToNeo4jWithCommunities
        , UEP.epPushToNeo4jSubgraph = Neo4j.pushSubgraphToNeo4j
        , UEP.epPushToNeo4jCommunity = Neo4j.pushCommunityGraphToNeo4j
        , UEP.epPushToMemgraphFull = ExportMemgraph.pushToMemgraphWithCommunities
        , UEP.epPushToMemgraphSubgraph = ExportMemgraph.pushSubgraphToMemgraph
        , UEP.epPushToMemgraphCommunity = ExportMemgraph.pushCommunityGraphToMemgraph
        , UEP.epPushEdgeRepair = Neo4j.pushEdgeRepair
        , UEP.epOpenIncrementalWriter = Inc.openWriter
        , UEP.epWriteNodes = Inc.writeNodes
        , UEP.epWriteEdges = Inc.writeEdges
        , UEP.epWriteCommunities = Inc.writeCommunities
        , UEP.epWriteCohesion = Inc.writeCohesion
        , UEP.epWriteGodNodes = Inc.writeGodNodes
        , UEP.epWriteAnalysisTail = Inc.writeAnalysisTail
        , UEP.epWriteCommunityAggregates = Inc.writeCommunityAggregates
        , UEP.epWriteCompositions = Inc.writeCompositions
        , UEP.epWriteCommunityHierarchy = Inc.writeCommunityHierarchy
        , UEP.epWriteEmbeddingsPath = Inc.writeEmbeddingsPath
        , UEP.epFlushWriter = Inc.flushWriter
        , UEP.epCloseWriter = Inc.closeWriter
        , UEP.epAbortWriter = Inc.abortWriter
        , UEP.epExportCommunityGraph = CommunityGraph.exportCommunityGraph
        , UEP.epSaveCheckpoint = ExportJSON.saveCheckpoint
        , UEP.epLoadCheckpoint = loadCheckpointFromPath
        , UEP.epExportAll = \g _outputDir analysis config detection extractionErrs mLabels aggregates ->
            UE.exportAll ep g analysis config detection extractionErrs mLabels aggregates
        }
  in ep

-- | Load a checkpoint file back into a reconstructed graph, carrying the
-- recorded input-source provenance so callers can warn on an input mismatch.
loadCheckpointFromPath :: FilePath -> IO (Either Text UEP.LoadedCheckpoint)
loadCheckpointFromPath path = do
  r <- loadGraphFromFile path
  case r of
    Left t -> pure (Left t)
    Right lr -> do
      mSrc <- ExportJSON.loadCheckpointInputSource path
      pure (Right (UEP.LoadedCheckpoint (lrGraph lr) mSrc))

-- | Production LLM port — delegates to Infrastructure.LLM.*.
--
-- Embedding calls reuse the module-level shared 'Emb.embeddingManager'
-- (created lazily once per process, per design D9): no 'newManager' sits on
-- the per-call path, so consecutive batch calls reuse the same connection
-- pool.
productionLLMPort :: LLMPort
productionLLMPort = LLMPort
  { lpCallLLM = \lCfg prompt -> OpenAI.callLLM lCfg prompt
  , lpParseLabelsFromResponse = OpenAI.parseLabelsFromResponse
  , lpGenerateEmbedding = \eCfg text -> Emb.generateEmbedding eCfg text
  , lpGenerateEmbeddings = \eCfg texts -> Emb.generateEmbeddings eCfg texts
  , lpAnalyzeImage = \vCfg lCfg fp -> do
      result <- Vision.analyzeImage vCfg lCfg fp
      case result of
        Right ia -> pure $ Right $ ImageAnalysis
          { iaDescription = Vision.iaDescription ia
          , iaEntities = map convertEntity (Vision.iaEntities ia)
          , iaKind = convertImageKind (Vision.iaKind ia)
          }
        Left err -> pure $ Left err
  , lpValidateUrl = validateUrl
  , lpSummarize = OpenAI.summarizeWithLLM
  }

-- | Convert Infrastructure ImageKind to Port ImageKind.
convertImageKind :: Vision.ImageKind -> ImageKind
convertImageKind Vision.Photo      = Photo
convertImageKind Vision.Diagram    = Diagram
convertImageKind Vision.Screenshot = Screenshot
convertImageKind Vision.Resume     = Resume
convertImageKind Vision.Chart      = Chart
convertImageKind Vision.OtherKind  = OtherKind

-- | Convert Infrastructure Entity to Port Entity.
convertEntity :: Vision.Entity -> Entity
convertEntity e = Entity
  { entityLabel = Vision.entityLabel e
  , entityType  = Vision.entityType e
  }

-- | The import context of a build (python-import-resolution D2): the Python
-- source roots of a @resolve: { ".py": { kind: package, roots } }@ entry, or
-- else the roots discovered from the Python files of the corpus. A corpus
-- with no Python file and no such entry gets the empty context.
--
-- Roots and bounds are put in the path form of the extracted files: a
-- single-root build extracts @<input>/<rel>@, a @sources:@ build canonical
-- absolute paths. Configured roots are read against the input directory,
-- and an absolute one is made relative to it when the files are.
importContextFor :: PipelineConfig -> [FilePath] -> IO ImportContext
importContextFor config files = do
  absInput <- canonicalOr input
  sourceRoots <- mapM (canonicalOr . scPath) (gcSources gcfg)
  let absForm = any isAbsolute pyFiles || (null pyFiles && not (null (gcSources gcfg)))
      bounds | absForm   = nub (absInput : sourceRoots)
             | otherwise = [input]
      inForm r
        | absForm      = clean (if isAbsolute r then r else absInput </> r)
        | isAbsolute r = let n = clean r
                         in if n == absInput then input
                            else maybe n (\rel -> dropTrailingPathSeparator (input </> rel)) (stripPrefix (absInput ++ "/") n)
        | otherwise    = dropTrailingPathSeparator (input </> normalise r)
  pyCtx <- case Map.lookup ".py" (gcResolve gcfg) of
    Just rc | rcKind rc == ResolvePackage, roots@(_ : _) <- filter (not . null) (rcRoots rc) ->
      pure (pythonContext bounds True (map inForm roots) files)
    _ | not (null pyFiles) -> discoverPythonContext bounds files
      | otherwise -> pure emptyImportContext { icCorpusBounds = bounds }
  -- C/C++ include roots (tree-sitter-missing-grammars): the repository
  -- root(s) in the path form of the C/C++ files, then src/ and include/.
  let repoRoots | any isAbsolute cFiles = nub (absInput : sourceRoots)
                | otherwise             = [input]
      (incRoots, incFiles) = includeContext repoRoots cFiles
  -- COBOL (cobol-language-support): the corpus COBOL files for the COPY
  -- resolver, and the source format of each (spec rules 1-5). The majority
  -- of rule 4 is taken over the files rules 2-3 decide.
  cobolTexts <- mapM (\f -> (,) f <$> readCobolHead f) cobolFiles
  let settingOf f = fromMaybe FormatAuto $ do
        ec <- Map.lookup (map toLower (takeExtension f)) (gcExtractors gcfg)
        v <- ecSourceFormat ec
        either (const Nothing) Just (parseFormatSetting v)
      majority = corpusMajority [ formatEvidence t | (_, t) <- cobolTexts ]
      formatText CobolFree  = "free"
      formatText CobolFixed = "fixed"
      cobolFormats = Map.fromList
        [ (f, formatText (chooseFormat (settingOf f) majority t)) | (f, t) <- cobolTexts ]
  pure pyCtx { icIncludeRoots = incRoots, icIncludeFiles = incFiles
             , icCobolFiles = sort cobolFiles, icCobolFormats = cobolFormats }
  where
    gcfg = cfgGraphosConfig config
    input = dropTrailingPathSeparator (cfgInputPath config)
    pyFiles = filter (\f -> takeExtension f `elem` [".py", ".pyw"]) files
    cFiles = filter (\f -> map toLower (takeExtension f) `elem` cFamilyExtensions) files
    cobolFiles = filter isCobolPath files
    -- The first 64 KiB are enough for the 50 non-blank lines the format
    -- rules read; an unreadable file has no evidence.
    readCobolHead f = either (const T.empty) (TE.decodeUtf8With TEE.lenientDecode . BS.take 65536)
      <$> (try (BS.readFile f) :: IO (Either SomeException ByteString))
    clean = dropTrailingPathSeparator . normalise
    canonicalOr p = either (const (clean p)) id
      <$> (try (canonicalizePath p) :: IO (Either SomeException FilePath))

-- | Parse one file with either a compiled-in grammar or a user-supplied
-- runtime grammar, applying optional .scm queries and reusing the normal
-- conversion + import-edge pipeline on success (custom-extractors 4.1–4.4).
-- Any loader/ABI/query failure is reported and yields 'Nothing', which the
-- caller turns into a stub extraction rather than aborting the build.
parseWithConfiguredGrammar
  :: ImportContext -> Granularity -> String -> Maybe FilePath -> Maybe FilePath
  -> FilePath -> ByteString -> IO (Maybe Extraction)
parseWithConfiguredGrammar ctx gran grammar mGrammarPath mQueries filePath content =
  case mGrammarPath of
    Just path -> do
      loaded <- RG.loadRuntimeGrammar path
      case loaded of
        Left err -> do
          hPutStrLn stderr $ "[tree-sitter] " ++ RG.rgePath err ++ ": "
            ++ T.unpack (RG.rgeMessage err) ++ "; falling back to stub"
          pure Nothing
        Right runtime ->
          finally (parseWithLang (RG.rgLanguage runtime) mQueries)
                  (RG.unloadRuntimeGrammar runtime)
    Nothing
      -- single-file components: their <script> blocks are parsed with the
      -- TypeScript / TSX grammars (tree-sitter-missing-grammars D4)
      | grammar `elem` ["svelte", "vue"] ->
          Just <$> Component.extractComponent gran filePath content
      -- COBOL: the compiled grammar of cobol-tree-sitter-grammar (its own
      -- ABI-14 runtime, see CobolGrammar), in the variant of the source
      -- format the import context chose for the file; sites stay lexical.
      | grammar == "cobol" -> do
          let text = TE.decodeUtf8With TEE.lenientDecode content
              fmt = case Map.lookup filePath (icCobolFormats ctx) of
                Just "free"  -> CobolFree
                Just "fixed" -> CobolFixed
                _            -> chooseFormat FormatAuto Nothing text
          parsed <- CobolGrammar.parseCobol fmt content
          pure (Just (Cobol.cobolExtractionWith parsed ctx gran fmt filePath text))
      | otherwise -> case getGrammarPtr grammar of
          Nothing -> pure Nothing
          Just lang -> parseWithLang lang mQueries
  where
    warn text = hPutStrLn stderr ("[tree-sitter] " ++ T.unpack text)

    parseWithLang lang mq = do
      mQueriesLoaded <- case mq of
        Nothing -> pure Nothing
        Just dir -> do
          (queries, warnings) <- RG.loadRuntimeQueries lang dir
          mapM_ warn warnings
          pure (Just queries)
      case mQueriesLoaded of
        Nothing -> parseAndConvert lang Nothing
        Just queries ->
          finally (parseAndConvert lang (Just queries))
                  (RG.deleteRuntimeQueries queries)

    -- see 'Shell.shellParseInput': a leading `\.` would be glued to the
    -- previous command by the vendored bash grammar
    -- Kotlin through the built-in Java alias: the function declarations the
    -- Java grammar misreads are rebuilt, and the root is the file's module
    -- (kotlin-expression-body-functions, GH #384). A runtime kotlin grammar
    -- parses Kotlin itself and is left alone.
    builtinKotlin = grammar == "kotlin" && isNothing mGrammarPath
    kotlinTree | builtinKotlin = Kotlin.normalizeKotlinRoot
               | otherwise     = id

    parseInput | grammar == "bash" = Shell.shellParseInput content
               -- see 'Kotlin.kotlinParseInput': a Kotlin line end is a
               -- statement end the Java grammar needs spelled `;` (only for
               -- the built-in Java alias, not a user-supplied grammar)
               | builtinKotlin = Kotlin.kotlinParseInput content
               | otherwise         = content

    parseAndConvert lang mq = do
      result <- parseWithGrammar lang parseInput
      case fmap (reshapeFor grammar . map kotlinTree) result of
        Nothing -> pure Nothing
        -- a `.m` file that is MATLAB or Mercury: its module node only
        Just nodes
          | grammar == "objc"
          , isForeignDotM (TE.decodeUtf8With TEE.lenientDecode content) ->
              pure (Just (tsNodesToExtraction (extractedSourceFile filePath) GranularityFile
                                              defaultTruncationBudget nodes))
        Just nodes -> do
          -- Compile/apply the optional runtime queries against the same file
          -- content. Their captures are currently advisory; the conversion
          -- below still uses the shared whitelist traversal.
          case mq of
            Just queries ->
              mapM_ (\q -> void (RG.runRuntimeQuery lang content q))
                    (RG.runtimeQueryList queries)
            Nothing -> pure ()
          -- One resolution of the file's imports gives the Python import
          -- bindings the call resolution of the conversion reads (issue
          -- #361) and the import edges, which add the module nodes those
          -- calls end on.
          (bindings, addImportEdges) <- importsFor ctx grammar filePath nodes
          extraction <- addImportEdges
            (tsNodesToExtractionWith bindings (extractedSourceFile filePath) gran defaultTruncationBudget nodes)
          pure (Just extraction)

-- | Whether a grammar name has a compiled-in grammar: a language of the
-- embedded ABI 9–11 runtime ('getGrammarPtr'), or @cobol@, whose ABI-14
-- grammar is read by its own runtime ("Graphos.Infrastructure.Extract.TreeSitter.CobolGrammar")
-- and so has no 'getGrammarPtr' language.
hasLinkedGrammar :: String -> Bool
hasLinkedGrammar "cobol" = True
hasLinkedGrammar g       = isJust (getGrammarPtr g)

-- | Get the tree-sitter language pointer for a grammar name.
getGrammarPtr :: String -> Maybe (Ptr TS_LANG.Language)
getGrammarPtr "typescript"   = Just TSTypeScript.tree_sitter_typescript
-- TSX (vendored) also parses JavaScript: `.js` / `.jsx` files carry JSX, which
-- the plain TypeScript grammar turns into an ERROR root with no module node.
getGrammarPtr "tsx"          = Just TSVendored.tree_sitter_tsx
getGrammarPtr "javascript"   = Just TSVendored.tree_sitter_tsx
getGrammarPtr "python"       = Just TSPython.tree_sitter_python
getGrammarPtr "json"         = Just TSJSON.tree_sitter_json
getGrammarPtr "go"           = Just TSGo.tree_sitter_go
getGrammarPtr "rust"         = Just TSRust.tree_sitter_rust
getGrammarPtr "haskell"      = Just TSHaskell.tree_sitter_haskell
getGrammarPtr "ruby"         = Just TSRuby.tree_sitter_ruby
getGrammarPtr "java"         = Just TSJava.tree_sitter_java
getGrammarPtr "php"          = Just TSPhp.tree_sitter_php
-- Kotlin is intentionally an alias for the Java grammar: no dedicated
-- tree-sitter-kotlin Hackage package exists at ABI 9–11 and Kotlin's
-- syntax overlaps Java sufficiently for coarse extraction. This is
-- tree-sitter-only; no separate Kotlin vendoring is performed.
getGrammarPtr "kotlin"       = Just TSJava.tree_sitter_java
getGrammarPtr "perl"         = Just TSVendored.tree_sitter_perl
getGrammarPtr "csharp"       = Just TSVendored.tree_sitter_c_sharp
getGrammarPtr "c-sharp"      = Just TSVendored.tree_sitter_c_sharp
getGrammarPtr "c_sharp"      = Just TSVendored.tree_sitter_c_sharp
getGrammarPtr "cpp"          = Just TSVendored.tree_sitter_cpp
getGrammarPtr "yaml"         = Just TSVendored.tree_sitter_yaml
getGrammarPtr "sql"          = Just TSVendored.tree_sitter_sql
getGrammarPtr "c"            = Just TSVendored.tree_sitter_c
getGrammarPtr "scala"        = Just TSVendored.tree_sitter_scala
getGrammarPtr "elixir"       = Just TSVendored.tree_sitter_elixir
getGrammarPtr "bash"         = Just TSVendored.tree_sitter_bash
getGrammarPtr "hcl"          = Just TSVendored.tree_sitter_hcl
getGrammarPtr "nix"          = Just TSVendored.tree_sitter_nix
getGrammarPtr "lua"          = Just TSVendored.tree_sitter_lua
getGrammarPtr "zig"          = Just TSVendored.tree_sitter_zig
getGrammarPtr "julia"        = Just TSVendored.tree_sitter_julia
getGrammarPtr "swift"        = Just TSVendored.tree_sitter_swift
getGrammarPtr "dart"         = Just TSVendored.tree_sitter_dart
getGrammarPtr "objc"         = Just TSVendored.tree_sitter_objc
getGrammarPtr "powershell"   = Just TSVendored.tree_sitter_powershell
getGrammarPtr _              = Nothing

-- | Production source reader for @graphos source@ (function-source-access).
productionSourceReaderPort :: SourceReaderPort
productionSourceReaderPort = SourceReaderPort { srpReadLines = readSourceLines }
