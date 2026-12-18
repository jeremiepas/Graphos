-- | Core extraction orchestration — parallel extraction routing files to extractors.
module Graphos.UseCase.Extract.Core
  ( extractAll
  , extractChangedFiles
  , pushExtractionStreaming
  , partitionByExtractor
  , extractorForExt
  , commandGateFor
  , resolveGranularity
  , granularityForFile
  , granularityName
  , extractionConfigFingerprint
  , callEdgesVersion
  , declarationShapesVersion
  , cDeclarationsVersion
  , kotlinFunctionsVersion
  , relativeImportsVersion
  , fileCacheFingerprint
  , importAwareFingerprint
  , importContextDigest
  , pythonImportsVersion
  , includeAwareFingerprint
  , includeContextDigest
  , includeResolutionVersion
  , cobolAwareFingerprint
  , cobolContextDigest
  , cobolResolutionVersion
  , watchCobolCorpus
  , watchExtractionSet
  , respellWatchPaths
  , watchExtractionSets
  , watchProvenance
  , pruneMissingIncludes
  , scriptAwareFingerprint
  , watchCacheable
  , shellSourcesVersion
  , terraformModulesVersion
  , corpusDigest
  , isStubExtraction
  , stubRouteExtraction
  , StubCoverage(..)
  , stubCoverage
  , stubDominanceThreshold
  , dominantStubExt
  , stubCoverageWarning
  , concatMapM
  , chunkList
  , summariseExtractionErrors
  , extractionErrorSummaryLines
  , isolateFileExtraction
  , ImageSource(..)
  , extractImageSource
  , collectEmbeddedImages
  , collapseDetectedFiles
  , applyTaggingSources
    -- * Fallback from LSP (lsp-unusable-server)
  , lspFallbackExtraction
  , fallbackGrammarSelection
  , lspVerdictFiles
  , lspFallbackTotal
  , extractionFellBackEntirely
  ) where

import Control.Concurrent (newQSemN, waitQSemN, signalQSemN)
import Control.Concurrent.Async (concurrently, mapConcurrently, mapConcurrently_)
import Control.Exception (IOException, SomeAsyncException, SomeException, bracket_, displayException, evaluate, fromException, try, tryJust)
import Control.Monad (filterM, forM, forM_, unless, void, when)
import Data.List (nub, nubBy, sortBy, intercalate, maximumBy)
import Data.Ord (comparing)
import Data.Bits ((.|.))
import qualified Data.List as List (foldl', partition, sort, stripPrefix)
import qualified Data.Map.Strict as Map
import Data.IORef (IORef, newIORef, readIORef, atomicModifyIORef')
import qualified Data.Text as T
import Data.Text (Text)
import Data.Map (Map)
import Data.Text.Short (fromText, toText)
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Set as Set
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString as BS
import qualified Data.Text.Encoding as TE
import Text.Printf (printf)
import System.Directory (canonicalizePath, doesFileExist, makeAbsolute)
import System.FilePath (addTrailingPathSeparator, dropTrailingPathSeparator, isAbsolute, normalise, takeExtension, takeFileName, (</>))
import Data.Char (toLower)
import System.Mem (performGC)
import System.Posix.Files (FileStatus, getFileStatus, fileSize, modificationTime)

import Graphos.Domain.Config (PdfExtractionMode(..), ResolveConfig(..))
import Graphos.Domain.Types (PipelineConfig(..), Extraction(..), ExtractionError(..), emptyExtraction, extractionFromLists, Detection(..), FileCategory(..), FileClass(..), isSourceClass, ExtractorMode(..), ExtractorConfig(..), ecMode, GraphosConfig(..), gcExtractors, gcGranularity, gcVision, gcPdfExtraction, gcResolve, Granularity(..), VisionConfig(..)  , NodeId, Node(..), Edge(..), EdgeId(..), FileType(..)  , bitNodeKind, bitNodeExtra, bitNodeSource, relationToText, setFieldPresent)
import Graphos.Graph (mergeExtractions)
import Graphos.Domain.Extraction (CommandOutcome(..), ImportContext(..))
import Graphos.Domain.Cobol (isCobolPath)
import Graphos.Domain.Config.Source (SourceConfig(..))
import Graphos.UseCase.AppEnv (AppEnv(..))
import Graphos.UseCase.Port.FileSystemPort (FileSystemPort(..), AnnotatedPattern)
import Graphos.UseCase.Port.ExtractionPort (ExtractionPort(..), CommandGate(..))
import Graphos.UseCase.Port.LoggingPort (LoggingPort(..))
import Graphos.Graph (makeStubNode, makeFileLevelNode)
import Graphos.Domain.Config.Extraction (isFileLevelFile, exceedsDataFileCap, maxDataFileBytes, builtInExtractorGrammars, defaultExtractors)
import Graphos.Infrastructure.Extract.TreeSitter.Convert (makeNodeId)
import Graphos.Infrastructure.Extract.Resolve
  ( resolveExtraction, resolveOverrideWarnings, resolveTotal
  , ResolveStats(..), absAgainst )
import Graphos.Infrastructure.Extract.TreeSitter.Core (extractedSourceFile)
import Graphos.Infrastructure.Extract.TreeSitter.Imports (pythonImportCounts, saveImportContext, loadImportContext, includeCounts, cFamilyExtensions, shellExtensions, shellSourceCounts, terraformModuleCounts)
import Graphos.Infrastructure.Extract.TreeSitter.Terraform (hclParseErrorCounts)
import Graphos.Infrastructure.Extract.TreeSitter.RuntimeGrammar
  ( QueryKind(..), queryKindFile, resolveRuntimePath )
import Graphos.UseCase.Extract.Haskell (haskellDeclsVersion)
import Graphos.UseCase.Extract.LSP
  ( FileGroup, groupByLSPServer, extractGroup, LSPGroupResult(..), finishLSPPass
  , LSPFallbackPlan(..), noTotalFallback, lspFallbackFiles )
import Graphos.UseCase.Extract.TreeSitter
  ( GrammarSelection(..), extractViaTreeSitterFFI, grammarForFile
  , grammarSelectionForFile, hasRuntimeGrammar, effectiveExtension )
import Graphos.UseCase.Detect (scriptExtensionsOf)
import Data.Aeson (object, (.=))

-- | Extract entities from all detected files.
--
-- When @mProvenance@ is 'Just', this applies a multi-source tagging post-pass
-- over the merged extraction: each node whose source file was attributed to a
-- source is recomputed under that source's qualified path, tagged with its
-- source name on 'nodeSource'/'nodeSourceFile', and edges are remapped so
-- their endpoints (and ids) follow. When @mProvenance@ is 'Nothing' (the
-- single-source case) the extraction is returned unchanged, preserving prior
-- behavior byte-for-byte.
extractAll :: AppEnv -> PipelineConfig -> Detection -> Maybe (Map Text (Text, Text)) -> IO Extraction
extractAll appEnv config0 detection mProvenance = do
  -- Extensionless scripts dispatch by the extension their shebang gave them
  -- (shell-script-extraction D2).
  let config = config0 { cfgScriptExtensions =
        Map.union (detectionScriptExtensions detection) (cfgScriptExtensions config0) }
  let ep = extractionPort appEnv
      lp = loggingPort appEnv
      fsp = fileSystemPort appEnv
      logInfo  = lpLogInfo lp
      logDebug = lpLogDebug lp

  let codeFiles = Map.findWithDefault [] CodeFiles (detectionFiles detection)
      docFiles  = Map.findWithDefault [] DocFiles  (detectionFiles detection)
      officeFiles = Map.findWithDefault [] OfficeFiles (detectionFiles detection)
      imageFiles = Map.findWithDefault [] ImageFiles (detectionFiles detection)
      paperFiles = Map.findWithDefault [] PaperFiles (detectionFiles detection)
      numThreads = max 1 (cfgThreads config)
      vCfg = gcVision (cfgGraphosConfig config)

  absRoot <- canonicalizePath (cfgInputPath config)

  logInfo $ T.pack $ "  Processing " ++ show (length codeFiles) ++ " code files, " ++ show (length docFiles) ++ " doc files, " ++ show (length officeFiles) ++ " office files, " ++ show (length imageFiles) ++ " image files, " ++ show (length paperFiles) ++ " paper files"
  logInfo $ T.pack $ "  Granularity: " ++ granularityName (resolveGranularity (cfgGranularity config) (cfgGraphosConfig config) "") ++ case cfgGranularity config of
    Just _  -> " (CLI override)"
    Nothing -> ""

  let (treeSitterFiles, lspFiles, commandFiles, stubFiles) = partitionByExtractor config codeFiles

  -- Extraction cache (wire-incremental-update 4.2, D1; custom-extractors 5.4):
  -- code files consult the persistent content+config cache before any extractor
  -- runs. `--fresh` bypasses the consult (cold rebuild); misses and fresh runs
  -- still write through (cache writes remain permitted under --fresh per the
  -- spec). LSP extraction is a live-server query (not per-file deterministic
  -- across runs), so only the tree-sitter, command and stub paths participate;
  -- their results are the deterministic products the cache soundness theorem
  -- covers. A command file only reaches the cache after a /successful/
  -- invocation — failures and skips are stub-extracted but not persisted, so a
  -- transient failure cannot pin a stub into the cache.
  let cacheEnabled = not (cfgFresh config)
  fingerprint <- extractionConfigFingerprint config
  -- Corpus context of the per-file import resolvers (python-import-resolution
  -- D2), computed once from every code file, cached or not. A Python file's
  -- cache key names the roots its edges were resolved against.
  importCtx <- epImportContext ep config codeFiles
  logImportContext lp importCtx
  saveImportContext (cfgOutputDir config) importCtx
  let cacheFp = scriptAwareFingerprint (effectiveExtension config) (importContextDigest importCtx)
                (corpusDigest codeFiles)
                (cobolAwareFingerprint (cobolContextDigest importCtx)
                  (includeAwareFingerprint (includeContextDigest importCtx)
                    (importAwareFingerprint (importContextDigest importCtx) fingerprint)))
  let consultCache :: [FilePath] -> IO (Maybe ([(FilePath, Extraction)], [FilePath]))
      consultCache files
        | not cacheEnabled = pure Nothing
        | otherwise = do
            results <- forM files $ \fp -> do
              mExt <- fspLoadCachedExtraction fsp (cacheFp fp) fp (cfgOutputDir config)
              pure (fp, mExt)
            let hits = [(fp, ext) | (fp, Just ext) <- results]
                misses = [fp | (fp, Nothing) <- results]
            pure (Just (hits, misses))
  cachedTS  <- consultCache treeSitterFiles
  cachedCmd <- consultCache commandFiles
  let (cachedTSHits, treeSitterFiles') = case cachedTS of
        Just (hits, misses) -> (hits, misses)
        Nothing             -> ([], treeSitterFiles)
      (cachedCmdHits, commandFiles') = case cachedCmd of
        Just (hits, misses) -> (hits, misses)
        Nothing             -> ([], commandFiles)
  let hasSpecialHandler g = g `elem` builtInExtractorGrammars || g == "haskell"
      grammarAvailable g fp = hasSpecialHandler g || hasRuntimeGrammar config fp
        || epHasTreeSitterGrammar ep g
      missingGrammars = nubBy (\(g1, _) (g2, _) -> g1 == g2)
        $ sortBy (comparing fst)
        $ filter (\(g, fp) -> not (grammarAvailable g fp))
        $ fmap (\fp -> (grammarForFile config fp, effectiveExtension config fp)) treeSitterFiles
  unless (null missingGrammars) $
    lpLogWarn lp $ T.pack $ "  [extract] WARNING: No tree-sitter grammar binding for: "
      ++ unwords (map (\(g, ext) -> g ++ " (" ++ ext ++ ")") missingGrammars)
      ++ ". Files will use stub extraction."

  unless (null treeSitterFiles) $
    logInfo $ T.pack $ "  tree-sitter: " ++ show (length treeSitterFiles) ++ " files"
  unless (null lspFiles) $
    logInfo $ T.pack $ "  LSP: " ++ show (length lspFiles) ++ " files"
  unless (null commandFiles) $
    logInfo $ T.pack $ "  command: " ++ show (length commandFiles) ++ " files"
  mapM_ (\msg -> logInfo $ T.pack $ "  [extract] WARNING: " ++ msg)
    (stubCoverageWarning (stubCoverage (treeSitterFiles ++ lspFiles ++ commandFiles) stubFiles))

  -- Command extractors are gated before any process is spawned (custom-extractors
  -- 3.4): the scan-root ignore patterns are loaded once, only when a command file
  -- survives partitioning.
  commandIgnorePatterns <- if null commandFiles'
    then pure []
    else fspLoadIgnorePatterns fsp absRoot
  let commandGate = commandGateFor config absRoot commandIgnorePatterns
      commandGroups = commandFileGroups config commandFiles'

  let docThreads = min 8 (max 1 numThreads)

  codeNodeMapRef <- newIORef Map.empty :: IO (IORef (Map.Map NodeId Node))
  codeEdgeAccRef  <- newIORef Map.empty :: IO (IORef (Map.Map EdgeId Edge))
  docNodeMapRef  <- newIORef Map.empty :: IO (IORef (Map.Map NodeId Node))
  docEdgeAccRef   <- newIORef Map.empty :: IO (IORef (Map.Map EdgeId Edge))
  officeNodeMapRef <- newIORef Map.empty :: IO (IORef (Map.Map NodeId Node))
  officeEdgeAccRef  <- newIORef Map.empty :: IO (IORef (Map.Map EdgeId Edge))
  imageNodeMapRef <- newIORef Map.empty :: IO (IORef (Map.Map NodeId Node))
  imageEdgeAccRef  <- newIORef Map.empty :: IO (IORef (Map.Map EdgeId Edge))
  paperNodeMapRef <- newIORef Map.empty :: IO (IORef (Map.Map NodeId Node))
  paperEdgeAccRef  <- newIORef Map.empty :: IO (IORef (Map.Map EdgeId Edge))
  runningRef <- newIORef emptyExtraction :: IO (IORef Extraction)

  let totalFiles = length codeFiles + length docFiles + length officeFiles + length imageFiles + length paperFiles
  progressRef <- newIORef 0 :: IO (IORef Int)
  let logProgress :: IO ()
      logProgress = do
        n <- atomicModifyIORef' progressRef $ \c -> (c + 1, c)
        let count = n + 1
        when (totalFiles > 0 && count `mod` 50 == 0) $
          let pct = (count * 100) `div` totalFiles :: Int
          in logInfo $ T.pack $ "  [extract] Processed " ++ show count ++ "/" ++ show totalFiles ++ " files (" ++ show pct ++ "%)"

  -- Extraction threads (tree-sitter pool, doc, office, image, paper) update
  -- these refs concurrently: a plain read-then-write ('modifyIORef'') loses
  -- one thread's update when two interleave, dropping whole files from the
  -- merged extraction (pc26: up to 787 files differed between two runs).
  let atomicModify :: IORef a -> (a -> a) -> IO ()
      atomicModify ref f = atomicModifyIORef' ref (\x -> (f x, ()))

      accumulateNodes :: IORef (Map.Map NodeId Node) -> [Node] -> IO ()
      accumulateNodes ref nodes = atomicModify ref $ \acc ->
        List.foldl' (\m n -> Map.insertWith (\_old new -> new) (nodeId n) n m) acc nodes

      accumulateEdges :: IORef (Map.Map EdgeId Edge) -> [Edge] -> IO ()
      accumulateEdges ref edges = atomicModify ref $ \acc -> Map.union (Map.fromList [(edgeId e, e) | e <- edges]) acc

      accumulate :: IORef (Map.Map NodeId Node) -> IORef (Map.Map EdgeId Edge) -> Extraction -> IO ()
      accumulate nodeRef edgeRef ext = do
        accumulateNodes nodeRef (Map.elems (extractionNodes ext))
        accumulateEdges edgeRef (Map.elems (extractionEdges ext))

      mergeIntoRunning :: Extraction -> IO ()
      mergeIntoRunning ext = atomicModify runningRef $ \running -> mergeExtractions running ext

  let officeThreadCount = max 1 (min 4 numThreads)
  unless (null officeFiles) $
    logInfo $ T.pack $ "  office: " ++ show (length officeFiles) ++ " files"
  unless (null imageFiles) $
    logInfo $ T.pack $ "  image: " ++ show (length imageFiles) ++ " files" ++ (if vcEnabled vCfg then "" else " (vision disabled)")

  let imageBatchSize = max 1 (vcBatchSize vCfg)

  embeddedImagesList <- if not (null officeFiles) && vcEnabled vCfg
    then concat <$> mapM (collectEmbeddedImages ep) officeFiles
    else pure []

  unless (null embeddedImagesList) $
    logInfo $ T.pack $ "  image: " ++ show (length embeddedImagesList) ++ " embedded images from office files"

  let allImageSources = map StandaloneImage imageFiles ++ map (uncurry EmbeddedImage) embeddedImagesList

  let
    -- Accumulate, push, and persist one extraction (shared by cache hits and
    -- fresh extractions). Write-through happens for fresh extractions and for
    -- `--fresh` cold runs alike.
    produce ext = do
      epPushExtractionStreaming ep config ext
      accumulate codeNodeMapRef codeEdgeAccRef ext
      mergeIntoRunning ext

    extractTS :: FilePath -> IO ()
    extractTS fp = do
      mOversized <- oversizedDataFile fp
      case mOversized of
        Just size -> do
          -- Not cached: the cap is not part of the fingerprint.
          logInfo (oversizedDataFileMessage fp size)
          produce (extractionFromLists [makeStubNode fp] [])
        Nothing -> do
          ext <- isolateFileExtraction lp fp (T.pack (grammarForFile config fp)) $
                   extractViaTreeSitterFFI appEnv importCtx (granularityForFile config fp) (grammarSelectionForFile config fp) fp
          -- A failed extraction is never written to the cache: a transient error
          -- must not pin a stub for the content (parity with the command path).
          when (null (extractionErrors ext)) $
            fspSaveCachedExtraction fsp (cacheFp fp) fp ext (cfgOutputDir config)
          produce ext

    -- One command-mode extension at a time (a batch invocation spans only the
    -- files of one declared command). Successful outputs are cached; failures
    -- and gate skips fall back to a stub node, record the reason where it is an
    -- error, and are deliberately not written to the cache.
    runCommandGroup :: (ExtractorConfig, [FilePath]) -> IO ()
    runCommandGroup (ec, fps) = do
      outcomes <- epExtractCommandFiles ep commandGate ec fps
      forM_ fps $ \fp -> do
        handleCommandOutcome fp $ case Map.lookup fp outcomes of
          Just outcome -> outcome
          Nothing      -> CommandFailed (ExtractionError fp "command"
                            "the extractor reported no outcome for this file")
        logProgress

    handleCommandOutcome :: FilePath -> CommandOutcome -> IO ()
    handleCommandOutcome fp (CommandProduced ext) = do
      fspSaveCachedExtraction fsp (cacheFp fp) fp ext (cfgOutputDir config)
      produce ext
    handleCommandOutcome fp (CommandFailed err) = do
      lpLogWarn lp $ T.pack $ "  [command] " ++ fp ++ ": " ++ T.unpack (eeMessage err)
      produce (commandStub fp [err])
    handleCommandOutcome fp (CommandSkipped reason) = do
      logDebug $ T.pack $ "  [command] " ++ fp ++ ": skipped (" ++ T.unpack reason ++ ")"
      produce (commandStub fp [])

    commandStub fp errs =
      (extractionFromLists [makeStubNode fp] []) { extractionErrors = errs }

  void $ concurrently
    (void $ concurrently
      (do
        -- Serve cached extractions first (wire-incremental-update 4.2): no
        -- parse is invoked for them.
        mapM_ (\ext -> produce ext >> logProgress) (map snd cachedTSHits)

        let tsChunks = chunkList 500 treeSitterFiles'
        mapM_ (\chunk -> do
          if numThreads <= 1
            then mapM_ (\fp -> do
              extractTS fp
              logProgress
              ) chunk
            else do
              sem <- newQSemN numThreads
              mapM_ (\fp -> bracket_
                (waitQSemN sem 1)
                (signalQSemN sem 1)
                (do extractTS fp
                    logProgress
                )) chunk
          n <- readIORef codeNodeMapRef >>= evaluate . Map.size
          _ <- evaluate n
          performGC
          ) tsChunks

        -- Cached command extractions are served without spawning anything.
        mapM_ (\ext -> produce ext >> logProgress) (map snd cachedCmdHits)

        let commandConcurrency = max 1 (min 4 numThreads)
        if commandConcurrency <= 1
          then mapM_ runCommandGroup commandGroups
          else do
            sem <- newQSemN commandConcurrency
            mapConcurrently_ (\grp -> bracket_
              (waitQSemN sem 1)
              (signalQSemN sem 1)
              (runCommandGroup grp)) commandGroups
        performGC

        let fileGroups = groupByLSPServer (epLanguageServerCommands ep) lspFiles
            numGroups = length fileGroups
            lspConcurrency = cfgLspConcurrency config
        logInfo $ T.pack $ "  LSP server groups: " ++ show numGroups ++ " (lsp-concurrency: " ++ show lspConcurrency ++ ")"
        -- Every group is extracted before any is accumulated: the pending
        -- references of one group may point into another group's files
        -- (lsp-extraction-edges D2).
        results <- if numThreads <= 1
          then mapM (\grp -> do
            r <- extractGroupIsolated appEnv absRoot config grp
            mapM_ (\_ -> logProgress) grp
            pure r
            ) fileGroups
          else do
            sem <- newQSemN lspConcurrency
            rs <- mapConcurrently (\grp -> bracket_
              (waitQSemN sem 1)
              (signalQSemN sem 1)
              (extractGroupIsolated appEnv absRoot config grp)) fileGroups
            mapM_ (\grp -> mapM_ (\_ -> logProgress) grp) fileGroups
            pure rs
        let fallbackPlan = LSPFallbackPlan
              { lfpExtract = lspFallbackExtraction appEnv config importCtx
              , lfpIsTotal = lspFallbackTotal config codeFiles . Set.fromList }
        lspExts <- finishLSPPass appEnv fallbackPlan results
        mapM_ (\ext -> epPushExtractionStreaming ep config ext >> accumulate codeNodeMapRef codeEdgeAccRef ext >> mergeIntoRunning ext) lspExts
        performGC

        mapM_ (\fp -> do
          logDebug $ T.pack $ "  [stub] " ++ fp
          let ext = stubRouteExtraction fp
          fspSaveCachedExtraction fsp (cacheFp fp) fp ext (cfgOutputDir config)
          produce ext
          logProgress
          ) stubFiles
      )
      (do
        unless (null officeFiles) $ do
          logDebug $ T.pack $ "  [office] Starting extraction for " ++ show (length officeFiles) ++ " office files"
          if officeThreadCount <= 1
            then mapM_ (\fp -> do
              ext <- isolateFileExtraction lp fp "office" (epExtractOfficeFile ep config fp)
              epPushExtractionStreaming ep config ext
              accumulate officeNodeMapRef officeEdgeAccRef ext
              mergeIntoRunning ext
              logProgress
              ) officeFiles
            else do
              sem <- newQSemN officeThreadCount
              let chunks = chunkList 100 officeFiles
              mapM_ (\chunk -> do
                results <- mapConcurrently (\fp -> bracket_
                  (waitQSemN sem 1)
                  (signalQSemN sem 1)
                  (isolateFileExtraction lp fp "office" (epExtractOfficeFile ep config fp))) chunk
                mapM_ (\ext -> epPushExtractionStreaming ep config ext >> accumulate officeNodeMapRef officeEdgeAccRef ext >> mergeIntoRunning ext) results
                mapM_ (\_ -> logProgress) chunk
                n <- readIORef officeNodeMapRef >>= evaluate . Map.size
                _ <- evaluate n
                performGC
                ) chunks
          logDebug "  [office] Extraction complete"
       )
     )
      (void $ concurrently
        (do
          logDebug $ T.pack $ "  [doc] Starting extraction for " ++ show (length docFiles) ++ " doc files (threads: " ++ show docThreads ++ ")"
          if docThreads <= 1
            then mapM_ (\fp -> do
              ext <- isolateFileExtraction lp fp "doc" (epExtractDocFile ep fp)
              epPushExtractionStreaming ep config ext
              accumulate docNodeMapRef docEdgeAccRef ext
              mergeIntoRunning ext
              logProgress
              ) docFiles
            else do
              sem <- newQSemN docThreads
              let chunks = chunkList 500 docFiles
              mapM_ (\chunk -> do
                results <- mapConcurrently (\fp -> bracket_
                  (waitQSemN sem 1)
                  (signalQSemN sem 1)
                  (isolateFileExtraction lp fp "doc" (epExtractDocFile ep fp))) chunk
                mapM_ (\ext -> epPushExtractionStreaming ep config ext >> accumulate docNodeMapRef docEdgeAccRef ext >> mergeIntoRunning ext) results
                n <- readIORef docNodeMapRef >>= evaluate . Map.size
                _ <- evaluate n
                performGC
                ) chunks
          logDebug "  [doc] Extraction complete"
        )
       (void $ concurrently
         (do
           unless (null allImageSources) $ do
             logDebug $ T.pack $ "  [image] Starting extraction for " ++ show (length imageFiles) ++ " standalone + " ++ show (length embeddedImagesList) ++ " embedded images (batch: " ++ show imageBatchSize ++ ")"
             let imageChunks = chunkList imageBatchSize allImageSources
             mapM_ (\chunk -> do
               results <- mapM (\src -> isolateFileExtraction lp (imageSourcePath src) "image" (extractImageSource appEnv config src)) chunk
               mapM_ (\ext -> do
                 epPushExtractionStreaming ep config ext
                 accumulate imageNodeMapRef imageEdgeAccRef ext
                 mergeIntoRunning ext) results
               n <- readIORef imageNodeMapRef >>= evaluate . Map.size
               _ <- evaluate n
               performGC
               ) imageChunks
             logDebug "  [image] Extraction complete"
           unless (null allImageSources) $ do
             n <- readIORef imageNodeMapRef >>= evaluate . Map.size
             logInfo $ T.pack $ "  [image] Produced " ++ show n ++ " image nodes"
         )
          (do
            if null paperFiles
              then logDebug "  [paper] Extraction complete"
              else do
                logInfo $ T.pack $ "  [paper] Starting extraction for " ++ show (length paperFiles) ++ " paper files"
                let paperThreadCount = max 1 (min 4 numThreads)
                paperSuccessRef <- newIORef 0 :: IO (IORef Int)
                paperStubRef    <- newIORef 0 :: IO (IORef Int)
                let recordResult ext = do
                      if isStubExtraction ext
                        then atomicModify paperStubRef (+ 1)
                        else atomicModify paperSuccessRef (+ 1)
                if paperThreadCount <= 1
                  then mapM_ (\fp -> do
                    ext <- isolateFileExtraction lp fp "pdf" (epExtractPdfFile ep config fp)
                    epPushExtractionStreaming ep config ext
                    accumulate paperNodeMapRef paperEdgeAccRef ext
                    mergeIntoRunning ext
                    recordResult ext
                    ) paperFiles
                   else do
                    sem <- newQSemN paperThreadCount
                    let chunks = chunkList 50 paperFiles
                    mapM_ (\chunk -> do
                      results <- mapConcurrently (\fp -> bracket_
                        (waitQSemN sem 1)
                        (signalQSemN sem 1)
                         (do ext <- isolateFileExtraction lp fp "pdf" (epExtractPdfFile ep config fp)
                             recordResult ext
                             pure ext)) chunk
                      mapM_ (\ext -> epPushExtractionStreaming ep config ext >> accumulate paperNodeMapRef paperEdgeAccRef ext >> mergeIntoRunning ext) results
                      n <- readIORef paperNodeMapRef >>= evaluate . Map.size
                      _ <- evaluate n
                      performGC
                      ) chunks
                    _ <- readIORef paperSuccessRef
                    _ <- readIORef paperStubRef
                    pure ()
                successCount <- readIORef paperSuccessRef
                stubCount <- readIORef paperStubRef
                logInfo $ T.pack $ "  [paper] Extraction complete: " ++ show (length paperFiles) ++ " files, " ++ show successCount ++ " successful, " ++ show stubCount ++ " stubbed"
          )
       )
     )

  logDebug "  [extract] Code + doc + office + image + paper extraction complete"

  running <- readIORef runningRef
  let merged = running

  -- Declarative import resolution (custom-extractors 6.1–6.4): a config
  -- `resolve:` entry (or the built-in registration it overrides) rewrites the
  -- external placeholder targets of the merged corpus to real module nodes.
  -- Runs before multi-source tagging so the rules see the on-disk paths.
  let resolveCfg = gcResolve (cfgGraphosConfig config)
  mapM_ (\msg -> lpLogWarn lp (T.pack ("  [resolve] WARNING: " ++ msg)))
        (resolveOverrideWarnings resolveCfg)
  (resolved, resolveStats) <- resolveExtraction absRoot resolveCfg merged
  when (resolveTotal resolveStats > 0) $
    logInfo $ T.pack $ "  [resolve] " ++ show (resolveTotal resolveStats)
      ++ " import target(s) resolved (package " ++ show (rsPackage resolveStats)
      ++ ", psr4 " ++ show (rsPSR4 resolveStats)
      ++ ", module-path " ++ show (rsModulePath resolveStats)
      ++ ", path-prefix " ++ show (rsPathPrefix resolveStats) ++ "; "
      ++ show (rsDropped resolveStats) ++ " placeholder node(s) dropped)"
  logPythonImportCounts lp resolved
  logIncludeCounts lp resolved
  logShellSourceCounts lp resolved
  logTerraformModuleCounts lp resolved

  -- Cache hit/miss report (wire-incremental-update 4.3): how much of the code
  -- stage was served from the persistent extraction cache.
  let cacheHits = length cachedTSHits + length cachedCmdHits
      cacheMisses = length treeSitterFiles' + length commandFiles'
  when cacheEnabled $ unless (cacheHits == 0 && cacheMisses == 0) $
    logInfo $ T.pack $ "  [cache] reused " ++ show cacheHits ++ " file extraction(s), re-extracted "
                       ++ show cacheMisses

  logInfo $ T.pack $ "  Extracted " ++ show (Map.size (extractionNodes resolved)) ++ " nodes, " ++ show (Map.size (extractionEdges resolved)) ++ " edges"
  mapM_ (lpLogWarn lp) (extractionErrorSummaryLines (extractionErrors resolved))
  pure (applyTaggingSources mProvenance resolved)

-- | Group per-file extraction errors by extractor name, most frequent first
-- (custom-extractors 7.2). Ties are broken alphabetically so the summary is
-- stable across runs.
summariseExtractionErrors :: [ExtractionError] -> [(Text, Int)]
summariseExtractionErrors errs =
  sortBy compareCount $ Map.toList $ Map.fromListWith (+)
    [ (eeExtractor e, 1 :: Int) | e <- errs ]
  where
    compareCount (n1, c1) (n2, c2) =
      compare c2 c1 <> compare n1 n2

-- | Render the per-extractor error roll-up for the log and @GRAPH_REPORT.md@
-- (custom-extractors 7.2): one summary line naming each extractor and its
-- failure count, followed by at most five representative failures. An empty
-- list means a clean extraction, so nothing is rendered.
extractionErrorSummaryLines :: [ExtractionError] -> [Text]
extractionErrorSummaryLines [] = []
extractionErrorSummaryLines errs =
  [ "  [extract] " <> T.pack (show (length errs)) <> " file(s) recorded extraction errors ("
      <> T.intercalate ", " [ name <> ": " <> T.pack (show n)
                             | (name, n) <- summariseExtractionErrors errs ]
      <> ")"
  ] ++ map detail (take 5 errs)
    ++ [ "    … and " <> T.pack (show (length errs - 5)) <> " more"
       | length errs > 5 ]
  where
    detail e = "    " <> eeExtractor e <> " " <> T.pack (eeFile e) <> ": " <> eeMessage e

-- | Run one file's extraction in isolation: a synchronous failure becomes a
-- stub plus an 'ExtractionError' for that file, so one failing extractor can
-- never abort the build (custom-extractors 7.1, design D8). Thread
-- cancellation ('SomeAsyncException') is deliberately not caught.
isolateFileExtraction :: LoggingPort -> FilePath -> Text -> IO Extraction -> IO Extraction
isolateFileExtraction lp fp extractorName action = do
  result <- tryJust synchronousFailureText action
  case result of
    Right ext -> pure ext
    Left msg -> do
      lpLogWarn lp $ T.pack $ "  [" ++ T.unpack extractorName ++ "] " ++ fp ++ ": " ++ T.unpack msg
      pure (extractionFailure fp extractorName msg)

-- | The text of a synchronous failure, or 'Nothing' for thread cancellation.
synchronousFailureText :: SomeException -> Maybe Text
synchronousFailureText e = case fromException e :: Maybe SomeAsyncException of
  Just _  -> Nothing
  Nothing -> Just (T.pack (displayException e))

-- | A stub extraction recording one per-file failure (custom-extractors 7.1).
extractionFailure :: FilePath -> Text -> Text -> Extraction
extractionFailure fp extractorName msg =
  (extractionFromLists [makeStubNode fp] [])
    { extractionErrors = [ExtractionError fp extractorName msg] }

-- | Extract one LSP server group in isolation. A crash while serving a group
-- becomes a per-file stub with a recorded error for every file in that group,
-- so one misbehaving server cannot abort the build (custom-extractors 7.1).
extractGroupIsolated :: AppEnv -> FilePath -> PipelineConfig -> FileGroup -> IO LSPGroupResult
extractGroupIsolated appEnv absRoot config grp@(serverCmd, files) = do
  result <- tryJust synchronousFailureText (extractGroup appEnv absRoot config grp)
  case result of
    Right r  -> pure r
    Left msg -> pure (LSPGroupResult [ extractionFailure fp (T.pack serverCmd) msg | fp <- files ] [] [])

-- | The extraction of a file that fell back from LSP: what it gets when no
-- server is configured for its extension (lsp-unusable-server D2). That is
-- tree-sitter when a grammar exists for it ('fallbackGrammarSelection'),
-- otherwise a stub node. 'finishLSPPass' adds the @lsp@ error.
lspFallbackExtraction :: AppEnv -> PipelineConfig -> ImportContext -> FilePath -> IO Extraction
lspFallbackExtraction appEnv config importCtx fp = do
  let ep = extractionPort appEnv
      lp = loggingPort appEnv
      sel = fallbackGrammarSelection config fp
      g = gsGrammarName sel
      available = g `elem` builtInExtractorGrammars || g == "haskell"
        || isJust (gsGrammarPath sel) || epHasTreeSitterGrammar ep g
  if available
    then do
      lpLogDebug lp $ T.pack $ "  [lsp] " ++ fp ++ ": falling back to tree-sitter (" ++ g ++ ")"
      isolateFileExtraction lp fp (T.pack g) $
        extractViaTreeSitterFFI appEnv importCtx (granularityForFile config fp) sel fp
    else do
      lpLogDebug lp $ T.pack $ "  [lsp] " ++ fp ++ ": falling back to a stub (no grammar for " ++ g ++ ")"
      pure (extractionFromLists [makeStubNode fp] [])

-- | The grammar a file falls back to when its LSP server is unusable: the one
-- its @extractors@ entry names (or a runtime grammar it declares), else the
-- one the built-in entry of its extension names. An @extractors: { ".ts":
-- { mode: lsp } }@ entry names no grammar, and still falls back to the
-- built-in TypeScript grammar.
fallbackGrammarSelection :: PipelineConfig -> FilePath -> GrammarSelection
fallbackGrammarSelection config fp =
  let sel = grammarSelectionForFile config fp
      ext = effectiveExtension config fp
      named = Map.lookup ext (gcExtractors (cfgGraphosConfig config)) >>= ecGrammar
  in case (named, gsGrammarPath sel, Map.lookup ext defaultExtractors >>= ecGrammar) of
       (Nothing, Nothing, Just builtIn) -> sel { gsGrammarName = builtIn }
       _                                -> sel

-- | The code files the "every code file fell back" verdict counts
-- (lsp-unusable-server D3): the files routed to a structural extractor
-- (tree-sitter, LSP or command), except the data formats read as one node at
-- file granularity (@package.json@, @graphos.yaml@, …), which no LSP mode
-- would extract anyway.
lspVerdictFiles :: PipelineConfig -> [FilePath] -> [FilePath]
lspVerdictFiles config = filter counted
  where
    counted fp = case Map.lookup (effectiveExtension config fp) (gcExtractors (cfgGraphosConfig config)) of
      Just ec -> ecMode ec /= ExtractStub && ecGranularity ec /= Just GranularityFile
      Nothing -> False

-- | True when every code file of the build ('lspVerdictFiles') fell back
-- from LSP: the WARN level of the summary line, and exit code 3.
lspFallbackTotal :: PipelineConfig -> [FilePath] -> Set.Set FilePath -> Bool
lspFallbackTotal config codeFiles fellBack =
  let counted = lspVerdictFiles config codeFiles
  in not (null counted) && all (`Set.member` fellBack) counted

-- | 'lspFallbackTotal' for a whole build, from its detection and the
-- extraction 'extractAll' returned (the pipeline's exit code 3).
extractionFellBackEntirely :: PipelineConfig -> Detection -> Extraction -> Bool
extractionFellBackEntirely config0 detection extraction =
  let config = config0 { cfgScriptExtensions =
        Map.union (detectionScriptExtensions detection) (cfgScriptExtensions config0) }
      codeFiles = Map.findWithDefault [] CodeFiles (detectionFiles detection)
  in lspFallbackTotal config codeFiles (lspFallbackFiles extraction)

-- | Path an 'ImageSource' names, used for per-file error reporting.
imageSourcePath :: ImageSource -> FilePath
imageSourcePath (StandaloneImage fp) = fp
imageSourcePath (EmbeddedImage archivePath mediaPath) = archivePath ++ "/" ++ mediaPath

-- | Tag an extraction with multi-source provenance.
--
-- For every node whose 'nodeSourceFile' is a key in @prov@ (a real path ->
-- (sourceName, qualifiedPath) map), recompute its nodeId from the qualified
-- path so files with identical relative paths in different sources get
-- distinct identifiers, record the source on 'nodeSource'/'nodeSourceFile',
-- and rebuild edges so their endpoints and ids follow the resulting remap.
-- Nodes absent from @prov@ are left untouched. When @mProv@ is 'Nothing' the
-- extraction is returned unchanged, preserving single-source behavior.
applyTaggingSources
  :: Maybe (Map Text (Text, Text))
  -> Extraction
  -> Extraction
applyTaggingSources Nothing ext = ext
applyTaggingSources (Just prov) ext =
    let pairs  = map tagNode (Map.elems (extractionNodes ext))
        remap  = Map.fromList [(oldId, nodeId node) | (oldId, node) <- pairs, oldId /= nodeId node]
        nodes' = map snd pairs
        edges' = map (remapEdge remap) (Map.elems (extractionEdges ext))
    in ext { extractionNodes = Map.fromList (map (\n -> (nodeId n, n)) nodes')
           , extractionEdges = Map.fromList (map (\e -> (edgeId e, e)) edges') }
  where
    tagNode n = case Map.lookup (toText (nodeSourceFile n)) prov of
      Just (srcName, qPath) ->
        let kindText = case nodeKind n of
              Just k  -> toText k
              Nothing -> ""
            newNid = makeNodeId (extractedSourceFile (T.unpack qPath)) kindText (toText (nodeLabel n))
            tagged  = n { nodeId           = newNid
                      , nodeSource       = Just (fromText srcName)
                      , nodeSourceFile   = fromText qPath
                      , nodePresentBits  = setFieldPresent bitNodeSource (nodePresentBits n) }
        in (nodeId n, tagged)
      Nothing -> (nodeId n, n)
    remapEdge remap e =
      let s = Map.findWithDefault (edgeSource e) (edgeSource e) remap
          t = Map.findWithDefault (edgeTarget e) (edgeTarget e) remap
      in e { edgeSource = s, edgeTarget = t, edgeId = EdgeId (s <> "->" <> t <> ":" <> relationToText (edgeRelation e)) }

-- | Push a single extraction to Neo4j if streaming is configured.
pushExtractionStreaming :: ExtractionPort -> PipelineConfig -> Extraction -> IO ()
pushExtractionStreaming ep config extraction =
  epPushExtractionStreaming ep config extraction

-- | Partition code files by their configured extractor mode, in declaration
-- order: @(tree-sitter, LSP, command, stub)@.
--
-- A tree-sitter entry carrying @grammar_path@ stays on the tree-sitter route
-- (custom-extractors 5.2): dispatch, fingerprinting and caching treat it as
-- tree-sitter, and only the loader selected inside
-- 'Graphos.UseCase.Extract.TreeSitter.extractViaTreeSitterFFI' differs.
--
-- Command entries get their own route (5.1): they are no longer stubbed, and
-- 'Extract/Core.hs' runs the declared argv through the command port.
partitionByExtractor :: PipelineConfig -> [FilePath] -> ([FilePath], [FilePath], [FilePath], [FilePath])
partitionByExtractor config files = foldr go ([], [], [], []) files
  where
    go fp (ts, lsp, cmd, stub) = case extractorForExt config (effectiveExtension config fp) of
      ExtractTreeSitter -> (fp:ts, lsp, cmd, stub)
      ExtractLSP        -> (ts, fp:lsp, cmd, stub)
      ExtractCommand    -> (ts, lsp, fp:cmd, stub)
      ExtractStub       -> (ts, lsp, cmd, fp:stub)

-- | Group command-mode files by extension so each declared command gets its own
-- invocation plan: @batch@ spans the files of one extension only, and the
-- runner receives that extension's 'ExtractorConfig'.
commandFileGroups :: PipelineConfig -> [FilePath] -> [(ExtractorConfig, [FilePath])]
commandFileGroups config files =
  [ (ec, fps)
  | ext <- nub [ effectiveExtension config fp | fp <- files ]
  , Just ec <- [ Map.lookup ext (gcExtractors (cfgGraphosConfig config)) ]
  , let fps = [ fp | fp <- files, effectiveExtension config fp == ext ]
  ]

-- | Sequential concatMapM
concatMapM :: Monad m => (a -> m [b]) -> [a] -> m [b]
concatMapM f = fmap concat . mapM f

-- | Split a list into chunks of given size.
chunkList :: Int -> [a] -> [[a]]
chunkList _ [] = []
chunkList n xs = take n xs : chunkList n (drop n xs)

-- | An image source: either a standalone file path or an embedded image
data ImageSource
  = StandaloneImage FilePath
  | EmbeddedImage FilePath FilePath  -- ^ (archive path, media path within archive)
  deriving (Eq, Show)

-- | Extract an image from either a standalone file or embedded source.
extractImageSource :: AppEnv -> PipelineConfig -> ImageSource -> IO Extraction
extractImageSource appEnv config (StandaloneImage fp) =
  epExtractImageFile (extractionPort appEnv) config fp
extractImageSource appEnv config (EmbeddedImage archivePath mediaPath) = do
  let ep = extractionPort appEnv
      lp = loggingPort appEnv
  mediaResult <- epExtractMediaFile ep archivePath mediaPath
  case mediaResult of
    Left err -> do
      lpLogWarn lp $ T.pack $ "  [vision] Error extracting media " ++ mediaPath ++ " from " ++ archivePath ++ ": " ++ T.unpack err
      pure (extractionFromLists [imageStubNode mediaPath] [])
    Right bytes -> do
      let displayName = archivePath ++ "/" ++ takeFileName mediaPath
      epExtractImageFromBytes ep config displayName bytes
  where
    imageStubNode :: FilePath -> Node
    imageStubNode fp = Node
      { nodeId = T.pack fp
      , nodeLabel = fromText (T.pack (takeFileName fp))
      , nodeFileType = ImageFile
      , nodeSourceFile = fromText (T.pack fp)
      , nodeSource = Nothing
      , nodeLineStart = Nothing
      , nodeLineEnd = Nothing
      , nodeSignature = Nothing
      , nodeCommunityId = Nothing
      , nodeKind = Just (fromText "Image")
      , nodeDegree = Nothing
      , nodeIsBridge = Nothing
      , nodeExtra = Nothing
      , nodePresentBits = bitNodeKind
      }

-- | Collect embedded image paths from PPTX and DOCX office files via port.
collectEmbeddedImages :: ExtractionPort -> FilePath -> IO [(FilePath, FilePath)]
collectEmbeddedImages ep fp = do
  let ext = map toLower (takeExtension fp)
  case ext of
    ".docx" -> do
      paths <- epDocxMediaPaths ep fp
      pure [(fp, p) | p <- paths]
    ".pptx" -> do
      paths <- epPptxMediaPaths ep fp
      pure [(fp, p) | p <- paths]
    _ -> pure []

-- | Get the extractor mode for a file extension from the config.
extractorForExt :: PipelineConfig -> String -> ExtractorMode
extractorForExt config ext =
  case Map.lookup ext (gcExtractors (cfgGraphosConfig config)) of
    Just ec -> ecMode ec
    Nothing -> ExtractStub

-- | Gate for external command extractors (custom-extractors 3.4).
--
-- Combines the @allow_command_extractors@ switch (CLI default 'True', library
-- default 'False') with the ignore patterns that must also stop a command from
-- running: the patterns loaded for the scan root plus the CLI @--ignore@
-- patterns. The runner consults it /before/ spawning any process.
commandGateFor :: PipelineConfig -> FilePath -> [AnnotatedPattern] -> CommandGate
commandGateFor config root patterns = CommandGate
  { cgEnabled  = cfgAllowCommandExtractors config
  , cgRoot     = root
  , cgPatterns = patterns ++ cfgIgnorePatterns config
  }

-- | Resolve the effective granularity for a file extension.
resolveGranularity :: Maybe Granularity -> GraphosConfig -> String -> Granularity
resolveGranularity cliOverride gcfg ext =
  case cliOverride of
    Just g  -> g
    Nothing ->
      case Map.lookup ext (gcExtractors gcfg) >>= ecGranularity of
        Just g  -> g
        Nothing -> gcGranularity gcfg

-- | Resolve the effective granularity for a concrete file path.
granularityForFile :: PipelineConfig -> FilePath -> Granularity
granularityForFile config fp =
  resolveGranularity (cfgGranularity config) (cfgGraphosConfig config) (effectiveExtension config fp)

-- | Human-readable granularity name for logs.
granularityName :: Granularity -> String
granularityName GranularityFine     = "fine"
granularityName GranularityFunction = "function"
granularityName GranularityFile     = "file"

-- | Coverage summary for a 'partitionByExtractor' split of code files: how
-- many were routed to a real extractor (tree-sitter or LSP) versus fell
-- through to 'ExtractStub' because no 'defaultExtractors'/config entry
-- matched their extension, broken down by extension for the stubbed half.
-- Files of a declared file-level format ('isFileLevelFile', e.g. @.xml@) on
-- the stub route are counted as detected and in 'scFileLevel', never as
-- stubbed: their single @File@ node is the intended representation.
data StubCoverage = StubCoverage
  { scDetected     :: Int
  , scStructural   :: Int
  , scFileLevel    :: Int
  , scStubbedByExt :: [(String, Int)]
  } deriving (Eq, Show)

-- | Build a 'StubCoverage' from the structural (tree-sitter ++ LSP) and
-- 'ExtractStub' file lists 'partitionByExtractor' already produces.
stubCoverage :: [FilePath] -> [FilePath] -> StubCoverage
stubCoverage structuralFiles stubFiles = StubCoverage
  { scDetected     = length structuralFiles + length stubFiles
  , scStructural   = length structuralFiles
  , scFileLevel    = length fileLevel
  , scStubbedByExt = Map.toAscList $ Map.fromListWith (+)
      [ (takeExtension fp, 1 :: Int) | fp <- stubbed ]
  }
  where
    (fileLevel, stubbed) = List.partition isFileLevelFile stubFiles

-- | The extraction of a file on the 'ExtractStub' route: one @File@ node for
-- a declared file-level format ('isFileLevelFile'), the bare stub otherwise.
stubRouteExtraction :: FilePath -> Extraction
stubRouteExtraction fp
  | isFileLevelFile fp = extractionFromLists [makeFileLevelNode fp] []
  | otherwise          = extractionFromLists [makeStubNode fp] []

-- | Fraction of stubbed code files above which 'stubCoverageWarning' states
-- that the graph likely under-represents the corpus.
stubDominanceThreshold :: Double
stubDominanceThreshold = 0.5

-- | The extension responsible for the most stubbed files, if any were.
dominantStubExt :: StubCoverage -> Maybe String
dominantStubExt sc = case scStubbedByExt sc of
  []  -> Nothing
  xs  -> Just . fst $ maximumBy (comparing snd) xs

-- | Render the INFO-level stub-coverage warning (extraction-quality:
-- "Stub extraction is a visible, reported outcome"), or 'Nothing' when no
-- code file was stubbed. Appends a dominance clause when the stubbed share
-- (of the detected files that are not file-level) exceeds
-- 'stubDominanceThreshold'.
stubCoverageWarning :: StubCoverage -> Maybe String
stubCoverageWarning sc
  | null (scStubbedByExt sc) = Nothing
  | otherwise = Just $
      show totalStubbed ++ " code files produced stub nodes only (no structure extracted): "
        ++ intercalate ", " [ ext ++ " (" ++ show n ++ ")" | (ext, n) <- scStubbedByExt sc ]
        ++ dominanceSuffix
  where
    totalStubbed = sum (map snd (scStubbedByExt sc))
    -- File-level files (.xml) are neither structural nor stubbed: leaving
    -- them in the denominator would dilute the stubbed share (50 pom.xml
    -- next to 40 stubbed and 10 structural files would read 40% not 80%).
    codeCandidates = scDetected sc - scFileLevel sc
    dominanceSuffix
      | codeCandidates > 0
      , fromIntegral totalStubbed / fromIntegral codeCandidates > stubDominanceThreshold
      , Just dom <- dominantStubExt sc
      = " -- the graph likely under-represents this corpus; dominant stubbed type: " ++ dom
      | otherwise = ""

-- | Canonical fingerprint text of every extraction-affecting configuration
-- value: the effective per-extension granularity under the CLI override, the
-- extractor mode per extension, the pdf extraction level, the command argv /
-- batch / timeout of every command extractor, the tree-sitter grammar name of
-- built-in entries, the runtime grammar library and query fingerprints, and
-- the declarative @resolve:@ entries. The key-sorting
-- makes the serialization canonical so identical configs always fingerprint
-- identically.
--
-- INV-CACHE-SOUND (AVI-521 §1.2): any future extraction-affecting config value
-- MUST be added here — an unfingerprinted config change would serve stale
-- cached extractions. Documented in the cache module header contract.
--
-- Runtime inputs (grammar shared library, @.scm@ queries, @source_of_truth@
-- index) are fingerprinted by their on-disk size and mtime, so replacing or
-- editing one invalidates every cached extraction that used it
-- (custom-extractors 5.3 / runtime-tree-sitter-grammar: "Grammar change
-- invalidates cache").
-- | Version of the tree-sitter call-edge output, part of the extraction
-- fingerprint. @1@: @calls@ edges are collected inside the bodies that are
-- opaque at @function@ granularity, and a call to an imported name carries a
-- pending call record (function-call-graph), so a cached extraction from
-- before that change is never reused. @2@: calls nested in another call's
-- arguments or receiver are emitted too (function-call-graph D5). @3@: a
-- binding of a nameless function is the caller of the calls inside it, and
-- a nameless function is never a caller (anonymous-and-module-level-callers).
-- @4@: a qualified callee no longer resolves through an import binding, and a
-- default plus namespace import binds both names. @5@: a Python call to a
-- name or through a module bound by an import of a repository file resolves
-- to that file (issue #361). @6@: a C/C++ call to a name the file neither defines
-- nor binds is an include-scoped pending call record, a new 'PendingCall'
-- scope in cached extractions (c-declaration-prototypes).
callEdgesVersion :: String
callEdgesVersion = "6"

-- | Version of the C/C++ declaration output, part of the extraction
-- fingerprint. @1@: file- and namespace-level prototypes, @extern@
-- declarations and tentative definitions are symbol nodes, marked
-- @extra.declaration@ / @extra.linkage@ (c-declaration-prototypes), so a
-- cached extraction from before that change is never reused.
cDeclarationsVersion :: String
cDeclarationsVersion = "1"

-- | Version of the tree-sitter declaration-shape output, part of the
-- extraction fingerprint. @1@: top-level C/C++ declarations with an
-- initialiser are @Constant@ / @Variable@ nodes, and module-level constants
-- and variables of C, C++, TypeScript, JavaScript, Go and Rust carry
-- @extra.declared_type@ / @extra.initializer_kind@
-- (declaration-symbol-shapes), so a cached extraction from before that change
-- is never reused. @2@: a C/C++ declarator is named through its declarator
-- chain only, a misparsed declaration (parse error, keyword name) is no
-- symbol, @*const@ makes a constant, a specifier's body is cut from
-- @declared_type@, and TS/JS bindings in top-level blocks carry no shape.
declarationShapesVersion :: String
declarationShapesVersion = "2"

-- | Version of the Kotlin function-declaration output, part of the
-- extraction fingerprint. @1@: Kotlin functions the Java grammar misreads
-- (expression bodies, top-level functions, Kotlin-only modifiers) are
-- @Function@ / @Method@ nodes instead of @Variable@ / @Field@ nodes
-- (kotlin-expression-body-functions, GH #384), so a cached extraction from
-- before that change is never reused. @2@: a nested block comment and a raw
-- string ending in a run of quotes no longer leak into the parse (GH #392).
kotlinFunctionsVersion :: String
kotlinFunctionsVersion = "2"

-- | Version of the relative-import output of the tree-sitter extraction,
-- part of the extraction fingerprint. @1@: JavaScript / TypeScript
-- @require("…")@, @import("…")@ and @export … from "…"@ are @Import@ /
-- @Export@ nodes with an @imports@ edge, and a relative path climbing above
-- the start of the importing file's path keeps its @..@ instead of being
-- clamped into the tree (import-resolution-edge-cases, GH #393), so a
-- cached extraction from before that change is never reused.
relativeImportsVersion :: String
relativeImportsVersion = "1"

extractionConfigFingerprint :: PipelineConfig -> IO Text
extractionConfigFingerprint config = do
  extractorEntries <- mapM extractorEntry (Map.toAscList (gcExtractors gcfg))
  resolveEntries   <- mapM resolveEntry   (Map.toAscList (gcResolve gcfg))
  pure . T.pack . unwords $
    concat
      [ [ "granularity=" ++ show (gcGranularity gcfg)
        , "cliGranularity=" ++ maybe "none" show (cfgGranularity config)
        , "pdf=" ++ pdfLevelName (gcPdfExtraction gcfg)
          -- bump when tree-sitter extraction output changes for unchanged files
        , "treesitter-imports=go,rust,ruby:1"
          -- vendored C / Scala / Elixir grammars and the single-file
          -- component script extractor (tree-sitter-missing-grammars)
        , "grammars=c-99151b1,scala-211bb72,elixir-549a016;components=1"
          -- vendored bash grammar for .sh/.bash/.zsh and shebang scripts
          -- (shell-script-extraction)
        , "shellGrammar=bash-a06c2e4"
          -- vendored HCL grammar for .tf/.tfvars/.hcl (terraform-hcl-extraction)
        , "hclGrammar=hcl-64ad627"
          -- vendored Nix, Lua, Zig, Julia, Swift, Dart, Objective-C and
          -- PowerShell grammars and their reshaping pass
          -- (remaining-language-grammars); bump reshape= when a rule changes
          -- (2: blank names, Lua function expressions, MATLAB / Mercury .m files,
          -- absolute import paths, Nix directory imports; 3: .m sniff with BOM /
          -- Octave / line-start markers, Nix paths keep their written spelling)
        , "moreGrammars=nix-fa13efe,lua-10fe005,zig-a80a6e9,julia-e0f9dcd,swift-722a65a,dart-0038280,objc-181a81b,powershell-65ea691;reshape=3"
        , "jsxGrammar=tsx-aa950f5"  -- .tsx/.js/.jsx/.mjs/.cjs parsed with the vendored TSX grammar
          -- bump when tree-sitter node ids/labels/sig scheme changes (AVI-1452)
        , "nodeIdentity=av1452-bounded-ids"
        , "idScheme=7"  -- 3: nameless definitions keyed `anonymous`, nameless const/var lists not emitted;
                        -- 4: C/C++ ids keyed on the full file name (foo.c / foo.h no longer collide);
                        -- 5: shell ids keyed on the full file name (foo.sh / foo no longer collide);
                        -- 6: .tf/.tfvars/.hcl ids keyed on the full file name (main.tf / main.hcl no longer collide);
                        -- 7: the directory prefix of every id is a 64-bit FNV-1a hash in hex, not a 16-bit decimal one (#362)
          -- Haskell declarations carry line range and signature (function-source-access)
        , "haskellDecls=" ++ haskellDeclsVersion
          -- tree-sitter call edges inside function bodies and pending call
          -- records (function-call-graph)
        , "callEdges=" ++ callEdgesVersion
          -- C/C++ top-level declarations as symbols and the shape keys of
          -- module-level constants (declaration-symbol-shapes)
        , "declShapes=" ++ declarationShapesVersion
          -- C/C++ prototypes, extern declarations and tentative definitions
          -- as symbols with declaration / linkage marks (c-declaration-prototypes)
        , "cDeclarations=" ++ cDeclarationsVersion
          -- Kotlin functions rebuilt from the Java grammar's parse
          -- (kotlin-expression-body-functions)
        , "kotlinFunctions=" ++ kotlinFunctionsVersion
          -- JS/TS require / import() / export-from edges and above-root
          -- relative paths (import-resolution-edge-cases)
        , "relativeImports=" ++ relativeImportsVersion
          -- command extractors change the output of an unchanged file when the
          -- gate or their invocation plan changes (custom-extractors 5.3)
        , "allowCommand=" ++ show (cfgAllowCommandExtractors config)
        , "commandExtract=1"  -- bump when command id-bucketing / decoding changes
        ]
      , extractorEntries
      , resolveEntries
      ]
  where
    gcfg = cfgGraphosConfig config
    pdfLevelName PdfSmall  = "small"
    pdfLevelName PdfMedium = "medium"
    pdfLevelName PdfLarge  = "large"

    extractorEntry (ext, ec) = do
      extra <- modeExtra ec
      pure $ "extractor." ++ ext ++ "=" ++ show (ecMode ec)
        ++ ";granularity=" ++ maybe "auto" show (ecGranularity ec)
        ++ extra

    -- Mode-specific fields that change extraction output for unchanged bytes.
    modeExtra ec = case ecMode ec of
      ExtractCommand -> pure $
        ";command=" ++ show (ecCommand ec)
          ++ ";batch=" ++ maybe "false" show (ecBatch ec)
          ++ ";timeout=" ++ maybe "default" show (ecTimeoutSeconds ec)
      ExtractTreeSitter -> do
        grammarStamp <- maybe (pure "none") fileStamp (ecGrammarPath ec)
        queriesStamp <- maybe (pure "none") queryDirStamp (ecQueries ec)
        pure $ ";grammar=" ++ builtinGrammar ec
          ++ ";grammarPath=" ++ maybe "none" id (ecGrammarPath ec)
          ++ ";grammarStamp=" ++ grammarStamp
          ++ ";queries=" ++ maybe "none" id (ecQueries ec)
          ++ ";queriesStamp=" ++ queriesStamp
      _ -> pure ""

    -- The declared @grammar@ name selects the compiled-in binding when no
    -- runtime library is configured ('grammarForFile' → 'getGrammarPtr'), so
    -- changing it changes the parse of unchanged bytes and must invalidate the
    -- cache. With a @grammar_path@ the name is bypassed entirely
    -- ('parseWithConfiguredGrammar' loads the runtime library instead), so it
    -- is deliberately not fingerprinted there — renaming a runtime grammar's
    -- label is not an extraction-affecting change.
    builtinGrammar ec = case ecGrammarPath ec of
      Just _  -> "runtime"
      Nothing -> maybe "none" id (ecGrammar ec)

    -- One stamp per recognised query file, in a fixed order, so adding,
    -- deleting or editing any of them changes the fingerprint.
    queryDirStamp dir = do
      stamps <- mapM (\kind -> fileStamp (dir </> queryKindFile kind))
                     [ QueryDefinitions, QueryImports, QueryCalls ]
      pure (intercalate "," stamps)

    resolveEntry (ext, rc) = do
      -- The module index is read against the project root ('loadModuleIndexes'),
      -- so the stamp must name the same file: a cwd-relative stamp could watch a
      -- different file (or none) than the one that shaped resolution, leaving a
      -- stale cache entry.
      sotStamp <- maybe (pure "none")
                       (fileStamp . absAgainst (cfgInputPath config))
                       (rcSourceOfTruth rc)
      pure $ "resolve." ++ ext ++ "=" ++ show (rcKind rc)
        ++ ";roots=" ++ intercalate "," (rcRoots rc)
        ++ ";sourceOfTruth=" ++ maybe "none" id (rcSourceOfTruth rc)
        ++ ";sourceOfTruthStamp=" ++ sotStamp

-- | Per-file cache fingerprint: the pipeline-wide configuration fingerprint
-- plus the source path.
--
-- The extraction cache itself is content-addressed so identical bytes can share
-- a slot ('Graphos.Infrastructure.FileSystem.Cache'). Per-file products are not
-- path-independent, though: node ids and @source_file@ are derived from the
-- path, and command-extractor records embed both. Two distinct files with the
-- same bytes would therefore collide and receive the wrong path's records, so
-- the pipeline mixes the path into the fingerprint it hands to the cache.
fileCacheFingerprint :: Text -> FilePath -> Text
fileCacheFingerprint configFp fp = configFp <> ";file=" <> T.pack fp

-- | Version of the Python import resolution of the tree-sitter path, part of
-- the cache key of every Python file ('importAwareFingerprint'). @1@: Python
-- @imports@ edges (python-import-resolution); an extraction cached before
-- them holds none, so it is never reused.
pythonImportsVersion :: String
pythonImportsVersion = "1"

-- | Version of the shell @source@ resolution and command call binding,
-- part of the cache key of every shell script ('scriptAwareFingerprint').
-- @1@: @source@ / @.@ @imports@ edges and calls to same-file and sourced
-- functions (shell-script-extraction).
shellSourcesVersion :: String
shellSourcesVersion = "1"

-- | Version of the Terraform @module@ source resolution, part of the cache
-- key of every @.tf@ file ('scriptAwareFingerprint'). @1@: local module
-- sources fan out to the @.tf@ files of their directory
-- (terraform-hcl-extraction).
terraformModulesVersion :: String
terraformModulesVersion = "1"

-- | @base@ plus what the extraction of a script depends on beyond its bytes
-- (shell-script-extraction D2):
--
--   * an extensionless file detected by its shebang carries its effective
--     extension (@;as=.sh@), and a python one the Python resolver version and
--     context digest an extension-keyed 'importAwareFingerprint' does not see;
--   * a shell script carries the @source@ resolution version and the digest
--     of the corpus file list, since a @source@d path resolves against the
--     files on disk: adding or removing a file re-extracts the scripts, and
--     only them;
--   * a @.tf@ file likewise carries the @module@ source resolution version
--     and the corpus digest, since a local module source fans out to the
--     @.tf@ files on disk of its directory (terraform-hcl-extraction).
scriptAwareFingerprint :: (FilePath -> String) -> Text -> Text -> (FilePath -> Text) -> FilePath -> Text
scriptAwareFingerprint effExt pyDigest corpus base fp =
  base fp <> asPart <> pyPart <> shPart <> tfPart
  where
    e = map toLower (effExt fp)
    own = map toLower (takeExtension fp)
    asPart | e /= own  = ";as=" <> T.pack e
           | otherwise = ""
    pyPart | e /= own && e `elem` [".py", ".pyw"] =
               ";pythonImports=" <> T.pack pythonImportsVersion <> ";pythonContext=" <> pyDigest
           | otherwise = ""
    shPart | e `elem` shellExtensions =
               ";shellSources=" <> T.pack shellSourcesVersion <> ";corpus=" <> corpus
           | otherwise = ""
    tfPart | e == ".tf" =
               ";tfModules=" <> T.pack terraformModulesVersion <> ";corpus=" <> corpus
           | otherwise = ""

-- | Whether watch mode writes a file's extraction through to the cache. A
-- shell script's or a @.tf@ file's key names the corpus file list
-- ('scriptAwareFingerprint'), which watch mode does not have (only the
-- changed batch), so its extraction is not cached there: the next full build
-- re-extracts it against the corpus. Watch mode does not re-extract the
-- scripts that source a file, nor the @.tf@ files whose module source names
-- a directory, when a file appears there or disappears; the next full build
-- does.
watchCacheable :: (FilePath -> String) -> FilePath -> Bool
watchCacheable effExt fp = map toLower (effExt fp) `notElem` (".tf" : shellExtensions)

-- | SHA-256 (hex) of a file list, order-independent.
corpusDigest :: [FilePath] -> Text
corpusDigest files =
  T.pack $ concatMap (printf "%02x") $ BS.unpack $ SHA256.hash $ TE.encodeUtf8 $ T.pack $
    show (List.sort files)

-- | 'fileCacheFingerprint' plus, for a Python file, the resolver version and
-- the source roots its @imports@ edges were resolved against: the same bytes
-- resolve differently under other roots, so a change of roots (a new
-- @pyproject.toml@, a @resolve@ entry, a new top-level package) re-extracts the Python files, and only
-- them (python-import-resolution D7). Other files keep their key unchanged.
--
-- The context enters as its digest ('importContextDigest'), computed once per
-- build, so building a key costs the same whatever the size of the corpus.
importAwareFingerprint :: Text -> Text -> FilePath -> Text
importAwareFingerprint ctxDigest configFp fp
  | takeExtension fp `elem` [".py", ".pyw"] =
      fileCacheFingerprint configFp fp
        <> ";pythonImports=" <> T.pack pythonImportsVersion
        <> ";pythonContext=" <> ctxDigest
  | otherwise = fileCacheFingerprint configFp fp

-- | The entries of a saved C/C++ file index whose file still exists, so a
-- header deleted since the last full build is no include target in watch
-- mode.
pruneMissingIncludes :: Map.Map FilePath FilePath -> IO (Map.Map FilePath FilePath)
pruneMissingIncludes index =
  Map.fromList <$> filterM (doesFileExist . snd) (Map.toList index)

-- | Version of the C/C++ @#include@ resolution, part of the cache key of
-- every C/C++ file ('includeAwareFingerprint'). @1@: include @imports@ edges
-- (tree-sitter-missing-grammars).
-- | Version of the COBOL extraction (source format choice, @COPY@
-- resolution, call-site records, and since 3 the parse tree of the compiled
-- grammar): part of the cache key of COBOL files (cobol-language-support,
-- cobol-tree-sitter-grammar), so a cached extraction of an older version is
-- rebuilt once.
cobolResolutionVersion :: String
cobolResolutionVersion = "3"  -- 2: continuation lines, debugging lines, PROGRAM-ID.NAME.
                              -- 3: programs and labels from the compiled grammar, cobol_parse_errors (cobol-tree-sitter-grammar)

-- | @base@ plus, for a COBOL file, 'cobolResolutionVersion' and the digest
-- of the COBOL context: the whole COBOL file set and the format chosen for
-- each. Adding, removing or renaming a COBOL file, or a change of format,
-- re-extracts every COBOL file and no other (import-resolution "A new
-- copybook re-resolves unchanged files"). The whole set, not top-level names:
-- the review of python-import-resolution (#343) found that a coarser digest
-- leaves stale edges.
cobolAwareFingerprint :: Text -> (FilePath -> Text) -> FilePath -> Text
cobolAwareFingerprint ctxDigest base fp
  | isCobolPath fp = base fp <> ";cobol=" <> T.pack cobolResolutionVersion
                             <> ";cobolContext=" <> ctxDigest
  | otherwise = base fp

-- | SHA-256 (hex) of what COBOL extraction reads from the corpus.
cobolContextDigest :: ImportContext -> Text
cobolContextDigest ctx =
  T.pack $ concatMap (printf "%02x") $ BS.unpack $ SHA256.hash $ TE.encodeUtf8 $ T.pack $
    show (icCobolFiles ctx, Map.toAscList (icCobolFormats ctx))

-- | Watch mode: the COBOL corpus after a change, the COBOL files the last
-- full build saw ('icCobolFiles' of the saved context) and the changed
-- ones, minus those deleted since. Paths are compared canonicalised, so one
-- file spelled two ways is listed once; the changed file's spelling wins.
watchCobolCorpus :: Maybe ImportContext -> [FilePath] -> IO [FilePath]
watchCobolCorpus saved changed = do
  existing <- filterM doesFileExist (filter isCobolPath changed ++ maybe [] icCobolFiles saved)
  keyed <- mapM (\f -> (,) f <$> canonicalOrSelf f) existing
  pure (map fst (nubBy (\a b -> snd a == snd b) keyed))

-- | A path canonicalised, or as it is when that fails.
canonicalOrSelf :: FilePath -> IO FilePath
canonicalOrSelf f = either (const (normalise f)) id
  <$> (try (canonicalizePath f) :: IO (Either SomeException FilePath))

-- | Watch mode: changed files in the spelling the full build gives them,
-- whatever their language (GH #370; #369 fixed COBOL only). The watcher
-- reports paths in its own spelling: fsnotify canonicalises the watched
-- directory, and @sources:@ events are rejoined onto each configured root.
-- The full build spells a file as its root plus the path below it: the
-- input as given (relative, absolute or through a symlink) for a single
-- root; the canonical root for each source of a @sources:@ build
-- ('Graphos.UseCase.Detect.detectMultiSources'). A file reported under
-- another spelling would be matched against the previous graph under
-- neither and extracted twice, under two node ids.
--
-- Each path is matched, normalised but not resolved, against every
-- spelling of every root (as configured, absolute, canonical; the longest
-- root first, as nested sources claim files), so a symlinked file inside a
-- root keeps its own name and a deleted file, which no longer resolves,
-- takes the spelling of a modified one. Only a path under no root is
-- canonicalised and matched again; a path under no root at all is returned
-- as it is. One file reported under two spellings is listed once.
respellWatchPaths :: PipelineConfig -> [FilePath] -> IO [FilePath]
respellWatchPaths config changed = do
  roots <- watchRoots config
  let aliases = sortBy (comparing (negate . length . fst))
                  [ (alias, spelled) | (spelled, as) <- roots, alias <- as ]
      match p = case [ spelled </> rel | (alias, spelled) <- aliases, Just rel <- [below alias p] ] of
        (r : _) -> Just r
        []      -> Nothing
      respell f = case match (normalise f) of
        Just r  -> pure r
        Nothing -> maybe f id . match <$> canonicalOrSelf f
  nub <$> mapM respell changed
  where
    below alias p
      | alias == "." = if isAbsolute p || p == "." then Nothing else Just p
      | otherwise    = case List.stripPrefix (addTrailingPathSeparator alias) p of
          Just rel | not (null rel) -> Just rel
          _ -> Nothing

-- | Watch mode, @sources:@ build: the provenance of the changed files, as
-- 'Graphos.UseCase.Detect.detectMultiSources' records it for the full build
-- (real path -> (source name, @name/relative path@)), so the tick tags
-- their nodes as the full build tagged them ('applyTaggingSources') and
-- matches them against the previous graph under the qualified path. The
-- paths are in the full build's spelling ('respellWatchPaths'); the
-- innermost source owns a file, as nested sources claim files longest root
-- first. 'Nothing' for a single-root build.
watchProvenance :: PipelineConfig -> [FilePath] -> IO (Maybe (Map Text (Text, Text)))
watchProvenance config changed = case gcSources (cfgGraphosConfig config) of
  [] -> pure Nothing
  sources -> do
    roots <- mapM (\src -> (,) (scName src) <$> canonicalOrSelf (scPath src)) sources
    let ordered = sortBy (comparing (negate . length . snd)) roots
        owner f = case [ (name, rel) | (name, root) <- ordered
                                     , Just rel <- [List.stripPrefix (addTrailingPathSeparator root) f]
                                     , not (null rel) ] of
          ((name, rel) : _) -> [(T.pack f, (name, name <> "/" <> T.pack rel))]
          [] -> []
    pure (Just (Map.fromList (concatMap owner changed)))

-- | The roots of a build, each with the spelling the full build gives its
-- files and the spellings a watcher may report it under.
watchRoots :: PipelineConfig -> IO [(FilePath, [FilePath])]
watchRoots config = case gcSources (cfgGraphosConfig config) of
  [] -> (: []) <$> root (cfgInputPath config) (cfgInputPath config)
  sources -> mapM (\src -> canonicalOrSelf (scPath src) >>= \c -> root c (scPath src)) sources
  where
    root spelled given = do
      absolute <- makeAbsolute given
      canon <- canonicalOrSelf given
      pure (spelled, nub (map (dropTrailingPathSeparator . normalise) [given, absolute, canon]))

-- | Watch mode: the files to re-extract for a set of changed files, in the
-- full build's spelling ('respellWatchPaths'), as the changed files and the
-- other files their change pulls in. When a changed file is a COBOL file,
-- every COBOL file of the corpus joins the set ('watchCobolCorpus'): the
-- format majority, @COPY@ and @CALL@ resolution read the whole COBOL
-- corpus, so a new copybook, a new homonym program or a new majority can
-- change the edges of a file that did not change. Re-extracting them all
-- gives the edges a full build gives (cobol-language-support,
-- import-resolution "Watch mode re-resolves every COBOL file").
watchExtractionSets :: PipelineConfig -> [FilePath] -> IO ([FilePath], [FilePath])
watchExtractionSets config changed0 = do
  changed <- respellWatchPaths config changed0
  if not (any isCobolPath changed)
    then pure (changed, [])
    else do
      saved <- loadImportContext (cfgOutputDir config)
      corpus <- watchCobolCorpus saved changed
      seen <- mapM canonicalOrSelf changed
      extra <- filterM (fmap (`notElem` seen) . canonicalOrSelf) corpus
      pure (changed, extra)

-- | 'watchExtractionSets', as one list: the changed files, then the others.
watchExtractionSet :: PipelineConfig -> [FilePath] -> IO [FilePath]
watchExtractionSet config changed = uncurry (++) <$> watchExtractionSets config changed

includeResolutionVersion :: String
includeResolutionVersion = "2"  -- 2: nearest enclosing include/ first, ambiguity counted

-- | @base@ plus, for a C/C++ file, the include resolver version and the
-- digest of the include roots and C/C++ file set its edges were resolved
-- against: adding or removing a header can change where an unchanged
-- file's @#include@ resolves, so it re-extracts the C/C++ files, and only
-- them. Other files keep their key unchanged.
includeAwareFingerprint :: Text -> (FilePath -> Text) -> FilePath -> Text
includeAwareFingerprint ctxDigest base fp
  | map toLower (takeExtension fp) `elem` cFamilyExtensions =
      base fp <> ";cIncludes=" <> T.pack includeResolutionVersion
              <> ";includeContext=" <> ctxDigest
  | otherwise = base fp

-- | SHA-256 (hex) of what the C/C++ include resolution depends on: the
-- include roots in order and the normalised C/C++ file set.
includeContextDigest :: ImportContext -> Text
includeContextDigest ctx =
  T.pack $ concatMap (printf "%02x") $ BS.unpack $ SHA256.hash $ TE.encodeUtf8 $ T.pack $
    show (icIncludeRoots ctx, Map.keys (icIncludeFiles ctx))

-- | SHA-256 (hex) of what the Python resolution depends on: whether the
-- roots are configured, the roots in order, and the top-level names of every
-- root and script directory, in key order.
importContextDigest :: ImportContext -> Text
importContextDigest ctx =
  T.pack $ concatMap (printf "%02x") $ BS.unpack $ SHA256.hash $ TE.encodeUtf8 $ T.pack $
    show (icPythonRootsConfigured ctx, icPythonRoots ctx, Map.toAscList (icPythonNames ctx))

-- | Name the Python source roots of the build, so a wrong one is visible in
-- the build output (python-import-resolution, design Risks).
logImportContext :: LoggingPort -> ImportContext -> IO ()
logImportContext lp ctx = unless (null (icPythonRoots ctx)) $
  lpLogInfo lp $ T.pack $ "  [resolve] python source roots ("
    ++ (if icPythonRootsConfigured ctx then "configured" else "discovered") ++ "): "
    ++ intercalate ", " (icPythonRoots ctx)

-- | The Python import counts of an extraction, with the other resolution
-- statistics: sites resolved to a repository file, to an external module,
-- and unresolved (python-import-resolution, "The counts add up").
logPythonImportCounts :: LoggingPort -> Extraction -> IO ()
logPythonImportCounts lp ext =
  let (repo, external, unresolved) = pythonImportCounts ext
  in unless (repo + external + unresolved == 0) $
       lpLogInfo lp $ T.pack $ "  [resolve] python imports: " ++ show repo
         ++ " to repository files, " ++ show external ++ " to external modules, "
         ++ show unresolved ++ " unresolved"

-- | The C/C++ include counts of an extraction: includes resolved to a
-- repository file, to an external header, quoted includes that resolved
-- nowhere, and includes several unrelated include roots answer (import-resolution, "C and C++ include resolution").
logIncludeCounts :: LoggingPort -> Extraction -> IO ()
logIncludeCounts lp ext =
  let (repo, external, unresolved, ambiguous) = includeCounts ext
  in unless (repo + external + unresolved + ambiguous == 0) $
       lpLogInfo lp $ T.pack $ "  [resolve] c/c++ includes: " ++ show repo
         ++ " to repository files, " ++ show external ++ " to external headers, "
         ++ show unresolved ++ " unresolved, " ++ show ambiguous ++ " ambiguous"

-- | The shell @source@ counts of an extraction: sources resolved to a
-- repository file, and literal paths that resolved to none
-- (import-resolution, "Shell source resolution").
logTerraformModuleCounts :: LoggingPort -> Extraction -> IO ()
logTerraformModuleCounts lp ext = do
  let (repo, external, unresolved) = terraformModuleCounts ext
      (errFiles, errNodes) = hclParseErrorCounts ext
  unless (repo + external + unresolved == 0) $
    lpLogInfo lp $ T.pack $ "  [resolve] terraform module sources: " ++ show repo
      ++ " to repository directories, " ++ show external ++ " external, "
      ++ show unresolved ++ " unresolved"
  unless (errFiles == 0) $
    lpLogWarn lp $ T.pack $ "  [extract] hcl: " ++ show errFiles
      ++ " file(s) with parse errors (" ++ show errNodes
      ++ " ERROR node(s), extra.hcl_parse_errors on their module node); blocks inside them may be missing"

logShellSourceCounts :: LoggingPort -> Extraction -> IO ()
logShellSourceCounts lp ext =
  let (repo, unresolved) = shellSourceCounts ext
  in unless (repo + unresolved == 0) $
       lpLogInfo lp $ T.pack $ "  [resolve] shell sources: " ++ show repo
         ++ " to repository files, " ++ show unresolved ++ " unresolved"

-- | Size+mtime stamp of a runtime input file (grammar library, @.scm@ query,
-- resolve source-of-truth index). A missing file fingerprints as @missing@, so
-- creating or deleting it always changes the extraction fingerprint.
fileStamp :: FilePath -> IO String
fileStamp raw = do
  path <- resolveRuntimePath raw
  exists <- doesFileExist path
  if not exists
    then pure "missing"
    else do
      st <- getFileStatus path
      pure $ show (fileSize st) ++ "@"
        ++ show (realToFrac (modificationTime st) :: Double)

-- | The size of a data file above 'maxDataFileBytes' (see
-- 'exceedsDataFileCap'), or 'Nothing' for any other file or one whose size
-- cannot be read (the extractor then reports the problem itself).
oversizedDataFile :: FilePath -> IO (Maybe Integer)
oversizedDataFile fp
  | not (exceedsDataFileCap fp (maxDataFileBytes + 1)) = pure Nothing
  | otherwise = do
      r <- try (getFileStatus fp) :: IO (Either IOException FileStatus)
      pure $ case r of
        Right st | exceedsDataFileCap fp (fromIntegral (fileSize st)) -> Just (fromIntegral (fileSize st))
        _ -> Nothing

-- | INFO line for a data file skipped by 'oversizedDataFile'.
oversizedDataFileMessage :: FilePath -> Integer -> Text
oversizedDataFileMessage fp size = T.pack $
  "  [extract] " ++ fp ++ ": " ++ show size ++ " bytes exceeds the "
    ++ show maxDataFileBytes ++ "-byte data file limit, stub node only"

-- | Classify whether an Extraction represents a stub (single file node, no edges).
isStubExtraction :: Extraction -> Bool
isStubExtraction ext =
  let nodes = extractionNodes ext
      edges = extractionEdges ext
  in Map.size nodes == 1
     && Map.null edges
     && case Map.lookupMin nodes of
          Just (_, node) -> nodeKind node == Just "File"
          Nothing        -> False

-- | Extract only a list of changed files (for --watch mode).
--
-- Wire-incremental-update 5.1: every changed file's extraction is written
-- through to the persistent extraction cache under the fingerprinted key, so
-- a subsequent @--update@ run over the same content is a cache hit.
extractChangedFiles :: AppEnv -> PipelineConfig -> [FilePath] -> IO Extraction
extractChangedFiles appEnv config0 changedFiles = do
  -- A changed extensionless file is read for its shebang, as detection does.
  changedScripts <- scriptExtensionsOf (filter (null . takeExtension) changedFiles)
  let config = config0 { cfgScriptExtensions = Map.union changedScripts (cfgScriptExtensions config0) }
  let ep = extractionPort appEnv
      lp = loggingPort appEnv
      fsp = fileSystemPort appEnv
      logInfo  = lpLogInfo lp
      logDebug = lpLogDebug lp

  absRoot <- canonicalizePath (cfgInputPath config)
  fingerprint <- extractionConfigFingerprint config
  -- The changed files are not the corpus: configured roots apply, else the
  -- context the last full build saved, else roots discovered from the
  -- changed files alone, within the corpus.
  changedCtx <- epImportContext ep config changedFiles
  savedCtx <- loadImportContext (cfgOutputDir config)
  let pyCtx
        | icPythonRootsConfigured changedCtx = changedCtx
        | otherwise = fromMaybe changedCtx savedCtx
  -- C/C++ includes resolve against the whole corpus the last full build
  -- saw, not the changed files alone, minus the files deleted since.
  importCtx0 <- case savedCtx of
    Just saved | not (Map.null (icIncludeFiles saved)) -> do
      kept <- pruneMissingIncludes (Map.union (icIncludeFiles changedCtx) (icIncludeFiles saved))
      pure pyCtx { icIncludeRoots = icIncludeRoots saved, icIncludeFiles = kept }
    _ -> pure pyCtx
  -- COBOL: the source format, COPY and CALL resolution read the whole COBOL
  -- corpus, so its context is computed as the full build computes it, over
  -- the files the last full build saw plus the changed ones ('source_format'
  -- and the corpus majority included). The saved context takes the new
  -- COBOL file set and formats, so the next change sees the files added now.
  importCtx <- if not (any isCobolPath changedFiles)
    then pure importCtx0
    else do
      corpus <- watchCobolCorpus savedCtx changedFiles
      cobolCtx <- epImportContext ep config corpus
      let withCobol c = c { icCobolFiles = icCobolFiles cobolCtx, icCobolFormats = icCobolFormats cobolCtx }
      forM_ savedCtx (saveImportContext (cfgOutputDir config) . withCobol)
      pure (withCobol importCtx0)
  -- Shell scripts and .tf files are not written through here
  -- ('watchCacheable'), so the corpus part of their key is never used in
  -- watch mode.
  let cacheFp = scriptAwareFingerprint (effectiveExtension config) (importContextDigest importCtx)
                (corpusDigest changedFiles)
                (cobolAwareFingerprint (cobolContextDigest importCtx)
                  (includeAwareFingerprint (includeContextDigest importCtx)
                    (importAwareFingerprint (importContextDigest importCtx) fingerprint)))
  let (tsFiles, lspFiles, commandFiles, stubFiles) = partitionByExtractor config changedFiles

  tsExtractions <- mapM (\fp -> do
    mOversized <- oversizedDataFile fp
    case mOversized of
      Just size -> do
        logInfo (oversizedDataFileMessage fp size)
        pure (extractionFromLists [makeStubNode fp] [])
      Nothing -> do
        ext <- isolateFileExtraction lp fp (T.pack (grammarForFile config fp)) $
                 extractViaTreeSitterFFI appEnv importCtx (granularityForFile config fp) (grammarSelectionForFile config fp) fp
        when (null (extractionErrors ext) && watchCacheable (effectiveExtension config) fp) $
          fspSaveCachedExtraction fsp (cacheFp fp) fp ext (cfgOutputDir config)
        pure ext) tsFiles
  mapM_ (\ext -> epPushExtractionStreaming ep config ext) tsExtractions

  let fileGroups = groupByLSPServer (epLanguageServerCommands ep) lspFiles
  lspExtractions <- finishLSPPass appEnv (noTotalFallback (lspFallbackExtraction appEnv config importCtx))
    =<< mapM (extractGroupIsolated appEnv absRoot config) fileGroups
  mapM_ (\ext -> epPushExtractionStreaming ep config ext) lspExtractions

  -- Command route (custom-extractors 5.1): same gate, same cache write-through
  -- for successful outputs as the full extraction path.
  commandIgnorePatterns <- if null commandFiles
    then pure []
    else fspLoadIgnorePatterns fsp absRoot
  let commandGate = commandGateFor config absRoot commandIgnorePatterns
  commandExtractions <- fmap concat $ forM (commandFileGroups config commandFiles) $ \(ec, fps) -> do
    outcomes <- epExtractCommandFiles ep commandGate ec fps
    forM fps $ \fp -> case Map.lookup fp outcomes of
      Just (CommandProduced ext) -> do
        fspSaveCachedExtraction fsp (cacheFp fp) fp ext (cfgOutputDir config)
        pure ext
      Just (CommandFailed err) -> do
        lpLogWarn lp $ T.pack $ "  [command] " ++ fp ++ ": " ++ T.unpack (eeMessage err)
        pure ((extractionFromLists [makeStubNode fp] []) { extractionErrors = [err] })
      Just (CommandSkipped reason) -> do
        logDebug $ T.pack $ "  [command] " ++ fp ++ ": skipped (" ++ T.unpack reason ++ ")"
        pure (extractionFromLists [makeStubNode fp] [])
      Nothing ->
        pure ((extractionFromLists [makeStubNode fp] [])
               { extractionErrors = [ ExtractionError fp "command"
                   "the extractor reported no outcome for this file" ] })
  mapM_ (\ext -> epPushExtractionStreaming ep config ext) commandExtractions

  stubExtractions <- mapM (\fp -> do
    logDebug $ T.pack $ "  [stub] " ++ fp
    let ext = stubRouteExtraction fp
    fspSaveCachedExtraction fsp (cacheFp fp) fp ext (cfgOutputDir config)
    pure ext
    ) stubFiles
  mapM_ (\ext -> epPushExtractionStreaming ep config ext) stubExtractions

  let merged = List.foldl' mergeExtractions emptyExtraction
                  (tsExtractions ++ lspExtractions ++ commandExtractions ++ stubExtractions)
  -- Declarative import resolution over the batch of changed files (6.4).
  -- The precedence warning is emitted here too (6.3), so a watch/--update run
  -- surfaces the same "config overrides built-in resolver" notice as a full
  -- build instead of silently using a different resolver than it reports.
  let resolveCfg = gcResolve (cfgGraphosConfig config)
  mapM_ (\msg -> lpLogWarn lp (T.pack ("  [resolve] WARNING: " ++ msg)))
        (resolveOverrideWarnings resolveCfg)
  (resolved, resolveStats) <- resolveExtraction absRoot resolveCfg merged
  when (resolveTotal resolveStats > 0) $
    logInfo $ T.pack $ "  [resolve] " ++ show (resolveTotal resolveStats)
      ++ " import target(s) resolved in the changed-file batch"
      ++ " (package " ++ show (rsPackage resolveStats)
      ++ ", psr4 " ++ show (rsPSR4 resolveStats)
      ++ ", module-path " ++ show (rsModulePath resolveStats)
      ++ ", path-prefix " ++ show (rsPathPrefix resolveStats) ++ "; "
      ++ show (rsDropped resolveStats) ++ " placeholder node(s) dropped)"
  logPythonImportCounts lp resolved
  logIncludeCounts lp resolved
  logShellSourceCounts lp resolved
  logTerraformModuleCounts lp resolved
  logInfo $ T.pack $ "  [watch] Extracted " ++ show (Map.size (extractionNodes resolved)) ++ " nodes, " ++ show (Map.size (extractionEdges resolved)) ++ " edges from " ++ show (length changedFiles) ++ " changed files"
  mapM_ (lpLogWarn lp) (extractionErrorSummaryLines (extractionErrors resolved))
  pure resolved

-- | In collapse mode, produce one representative node per detected
-- (non-'Source') file. Each node carries 'childCount' = the number of nodes
-- that file would have produced if extracted normally. Detected files are not
-- added to the graph as their full node set; they are represented compactly so
-- a huge generated/vendored/minified file occupies a single node.
collapseDetectedFiles
  :: AppEnv
  -> PipelineConfig
  -> Map.Map FileClass [FilePath] -- ^ detectionClassification (all files by class)
  -> IO [Node]
collapseDetectedFiles appEnv config classification = do
  let detectedFiles = [ f | (c, fs) <- Map.toList classification, not (isSourceClass c), f <- fs ]
  if null detectedFiles
    then pure []
    else mapM (\fp -> do
                  count <- countExtractedNodes appEnv config fp
                  pure (collapsedNode fp count)
                ) detectedFiles

-- | Count the nodes a single file would produce if extracted normally.
-- Mirrors the routing in 'extractAll' (tree-sitter / LSP / stub) but processes
-- exactly one file, then keeps only nodes whose source is this file so imported
-- and external nodes (which belong to other files) are not double-counted.
countExtractedNodes
  :: AppEnv -> PipelineConfig -> FilePath -> IO Int
countExtractedNodes appEnv config fp = do
   let (tsFiles, _, commandFiles, stubFiles) = partitionByExtractor config [fp]
   ext <- if not (null tsFiles)
         then do
           ctx <- epImportContext (extractionPort appEnv) config [fp]
           extractViaTreeSitterFFI appEnv ctx (granularityForFile config fp) (grammarSelectionForFile config fp) fp
       else if not (null commandFiles)
         -- A collapsed command-mode file is represented by its stub node:
         -- counting does not spawn the external extractor a second time.
         then pure (extractionFromLists [makeStubNode fp] [])
       else if not (null stubFiles)
         then pure (extractionFromLists [makeStubNode fp] [])
        else do
          absRoot <- canonicalizePath (cfgInputPath config)
          let groups = groupByLSPServer (epLanguageServerCommands (extractionPort appEnv)) [fp]
              fallback f = do
                ctx <- epImportContext (extractionPort appEnv) config [f]
                lspFallbackExtraction appEnv config ctx f
          extractions <- finishLSPPass appEnv (noTotalFallback fallback)
            =<< mapM (extractGroupIsolated appEnv absRoot config) groups
          pure (List.foldl' mergeExtractions emptyExtraction extractions)
   pure $ length [ () | n <- Map.elems (extractionNodes ext), toText (nodeSourceFile n) == T.pack fp ]

-- | Build a single representative node for a detected file, tagging it with the
-- detection class and a childCount attribute recording how many nodes the file
-- would have produced. Kept pure so it is trivially testable.
collapsedNode :: FilePath -> Int -> Node
collapsedNode fp count = Node
  { nodeId           = T.pack fp
  , nodeLabel        = fromText (T.pack (takeFileName fp))
  , nodeFileType     = CodeFile
  , nodeSourceFile   = fromText (T.pack fp)
  , nodeSource       = Nothing
  , nodeLineStart    = Nothing
  , nodeLineEnd      = Nothing
  , nodeSignature    = Nothing
  , nodeCommunityId  = Nothing
  , nodeKind         = Just (fromText "Collapsed")
  , nodeDegree       = Nothing
  , nodeIsBridge     = Nothing
  , nodeExtra        = Just collapsedNodeExtra
  , nodePresentBits  = bitNodeKind .|. bitNodeExtra
  }
  where
    collapsedNodeExtra = object
      [ "childCount" .= count
      , "sourceFile" .= T.pack fp
      ]