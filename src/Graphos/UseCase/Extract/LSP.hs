-- | LSP extraction workflow — connect to a server, extract symbols per file.
module Graphos.UseCase.Extract.LSP
  ( FileGroup
  , groupByLSPServer
  , extractGroup
  , doExtractWithSharedLSP
  , extractionFromPortSymbols
  , extractFilesWithLSP
  , SessionOps(..)
  , extractFilesWithRestart
  , extractFromFile
    -- * Pending references (lsp-extraction-edges D2)
  , LSPGroupResult(..)
  , ReferenceResolution(..)
  , resolvePendingReferences
  , finishLSPPass
    -- * Fallback from LSP (lsp-unusable-server)
  , LSPFallbackReason(..)
  , fallbackReasonText
  , LSPFallback(..)
  , LSPFallbackPlan(..)
  , noTotalFallback
  , SummarySeverity(..)
  , lspFallbackSummaryLine
  , unusableServerLine
  , lspFallbackFiles
  ) where

import Control.Monad (unless)
import Data.IORef (newIORef, modifyIORef', readIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Text.Short (toText)
import Data.List (find, intercalate, nub, partition, sort, sortOn, stripPrefix)
import System.Directory (canonicalizePath)
import System.FilePath (makeRelative, takeExtension, isAbsolute)
import System.FilePath ((</>))

import Graphos.Domain.Types
  ( PipelineConfig(..), Extraction(..), ExtractionError(..), extractionFromLists
  , Node(..), Edge(..), EdgeId(..), NodeId, Relation(..), Confidence(..), relationToText )
import Graphos.LSP.Extraction (LSPExtraction(..), PendingReference(..))
import Graphos.LSP.Coverage
  ( CoverageSeverity(..), emptyCoverageCounts, addCoverageCounts, callHierarchyCoverageLine )
import Graphos.LSP.Protocol (ServerInfo(..))
import Graphos.UseCase.AppEnv (AppEnv(..))
import Graphos.UseCase.Port.ExtractionPort
  ( ExtractionPort(..), LSPHandle(..), LSPSessionOptions(..), SymbolResult(..), sessionOptionsFor )
import Graphos.UseCase.Port.LoggingPort (LoggingPort(..))
import Graphos.Graph (makeStubNode)
import Graphos.Domain.Cobol (normaliseCobolExtension)

-- | A group of files sharing the same LSP server command
type FileGroup = (String, [FilePath])

-- | The extractions of one LSP server group, in file order, the reference
-- locations their servers returned, still to resolve once every group of the
-- build is extracted ('finishLSPPass'), and the files of the group that fell
-- back from LSP, which 'finishLSPPass' extracts as if no server were
-- configured for them (lsp-unusable-server).
data LSPGroupResult = LSPGroupResult
  { lgrExtractions :: [Extraction]
  , lgrPending     :: [PendingReference]
  , lgrFallbacks   :: [LSPFallback]
  }

-- | Why a file fell back from LSP. The constructors are in the order the
-- end-of-build summary line lists them.
data LSPFallbackReason
  = FallbackNotFound          -- ^ no server command for the extension, or it disappeared
  | FallbackConnectionFailed  -- ^ the server did not start or did not answer @initialize@
  | FallbackNoDocumentSymbol  -- ^ the server advertised no @documentSymbolProvider@
  | FallbackServerDied        -- ^ the server exited and no restart remained
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The words of a reason in the summary line.
fallbackReasonText :: LSPFallbackReason -> String
fallbackReasonText FallbackNotFound         = "not found"
fallbackReasonText FallbackConnectionFailed = "connection failed"
fallbackReasonText FallbackNoDocumentSymbol = "no documentSymbol"
fallbackReasonText FallbackServerDied       = "server died"

-- | One file that fell back from LSP: its reason, and the message of the
-- 'ExtractionError' (source @lsp@) its fallback extraction carries.
data LSPFallback = LSPFallback
  { lfFile    :: FilePath
  , lfReason  :: LSPFallbackReason
  , lfMessage :: T.Text
  } deriving (Eq, Show)

-- | Every file of a group falls back for the same reason.
fallbackGroup :: LSPFallbackReason -> T.Text -> [FilePath] -> LSPGroupResult
fallbackGroup reason msg files = LSPGroupResult [] [] [ LSPFallback f reason msg | f <- files ]

-- | How 'finishLSPPass' extracts the files that fell back: the extraction a
-- file gets when no server is configured for it (tree-sitter when a grammar
-- exists for its extension, otherwise a stub node), and whether a set of
-- fallen-back files is every code file of the build.
data LSPFallbackPlan = LSPFallbackPlan
  { lfpExtract :: FilePath -> IO Extraction
  , lfpIsTotal :: [FilePath] -> Bool
  }

-- | A plan for a partial build (watch mode, one file): fallbacks are
-- extracted with @extract@ and never count as total.
noTotalFallback :: (FilePath -> IO Extraction) -> LSPFallbackPlan
noTotalFallback extract = LSPFallbackPlan extract (const False)

-- | A stub extraction that records why @fp@ contributed nothing
-- (custom-extractors 7.1): an LSP failure is per-file, never fatal.
lspFailure :: FilePath -> T.Text -> Extraction
lspFailure fp msg =
  (extractionFromLists [makeStubNode fp] [])
    { extractionErrors = [ExtractionError fp "lsp" msg] }

-- | Group files by their LSP server command
groupByLSPServer :: Map.Map String (String, [String]) -> [FilePath] -> [FileGroup]
groupByLSPServer langServerCmds files =
  let fileWithServer = [(serverCmd langServerCmds f, f) | f <- files]
      grouped = Map.toList $ Map.fromListWith (++) [(cmd, [fp]) | (cmd, fp) <- fileWithServer]
  in grouped
  where
    serverCmd cmds fp = case Map.lookup (normaliseCobolExtension (takeExtension fp)) cmds of
      Just (cmd, _) -> cmd
      Nothing       -> "stub"

-- | Extract all files in a group using a single shared LSP connection
extractGroup :: AppEnv -> FilePath -> PipelineConfig -> FileGroup -> IO LSPGroupResult
extractGroup appEnv absRoot _config (serverCmd, files) =
  let logDebug = lpLogDebug (loggingPort appEnv)
  in if serverCmd == "stub"
    then do
      -- @mode: lsp@ for an extension no server is known for: the files fall
      -- back as for a missing server (lsp-unusable-server).
      mapM_ (\fp -> logDebug $ T.pack $ "  [lsp] no server for " ++ fp ++ ", falling back") files
      pure $ LSPGroupResult [] []
        [ LSPFallback fp FallbackNotFound
            (T.pack ("no LSP server is configured for " ++ normaliseCobolExtension (takeExtension fp)))
        | fp <- files ]
    else doExtractWithSharedLSP appEnv absRoot serverCmd files

-- | Connect to an LSP server once and extract all files for it.
doExtractWithSharedLSP :: AppEnv -> FilePath -> String -> [FilePath] -> IO LSPGroupResult
doExtractWithSharedLSP appEnv0 absRoot serverCmd files = do
  -- Every session of the group adds its call hierarchy coverage when it is
  -- disconnected (a restart retires the dead session); the group logs the
  -- sum once, at the end (lsp-call-hierarchy-coverage D2).
  coverageRef <- newIORef emptyCoverageCounts
  let ep0 = extractionPort appEnv0
      retire h = do
        c <- epCallHierarchyCoverage ep0 h
        modifyIORef' coverageRef (addCoverageCounts c)
        epDisconnectLSP ep0 h
      appEnv = appEnv0 { extractionPort = ep0 { epDisconnectLSP = retire } }
  let ep = extractionPort appEnv
      lp = loggingPort appEnv
      logInfo  = lpLogInfo lp
      logDebug = lpLogDebug lp
      logWarn  = lpLogWarn lp
  -- Every per-file extraction of the group goes through 'extractOne', which
  -- keeps the pending references aside; a file extracted again after a
  -- server restart only repeats references that resolve to the same edges.
  pendingRef <- newIORef []
  let extractOne h fp = do
        LSPExtraction ext pend <- epExtractViaLSP ep h fp
        modifyIORef' pendingRef (pend :)
        pure ext

  -- The options of the first extension of the group apply to the session.
  let groupExt = normaliseCobolExtension (takeExtension (case files of (f:_) -> f; [] -> ""))
  mbLSPOpts <- epFindLSPServer ep groupExt
  case mbLSPOpts of
    Nothing -> do
      logWarn $ T.pack $ "  [lsp] " ++ serverCmd ++ " not found for " ++ show (length files)
        ++ " files (" ++ intercalate ", " (sessionExtensions files) ++ ")"
      pure (fallbackGroup FallbackNotFound ("LSP server '" <> T.pack serverCmd <> "' is no longer available") files)
    Just (cmd, args) -> do
      logDebug $ T.pack $ "  [lsp] Connecting to " ++ cmd ++ " for " ++ show (length files) ++ " files"
      let opts = sessionOptionsFor cmd args absRoot (epLSPServerConfig ep groupExt)
      result <- epConnectLSP ep opts
      case result of
        Left err -> do
          logWarn $ T.pack $ "  [lsp] Connection failed: " ++ T.unpack err
          pure (fallbackGroup FallbackConnectionFailed ("connection to '" <> T.pack serverCmd <> "' failed: " <> err) files)
        Right handle0 -> do
          hasDocSym <- epHasDocumentSymbols ep handle0
          if not hasDocSym
            then do
              -- No documentSymbol, no LSP extraction: the session is shut down
              -- before any didOpen, and its files fall back (lsp-unusable-server D1, D2).
              info <- epServerInfo ep handle0
              epDisconnectLSP ep handle0
              logWarn $ T.pack $ "  " ++ unusableServerLine cmd info (sessionExtensions files)
              pure (fallbackGroup FallbackNoDocumentSymbol
                      ("LSP server '" <> T.pack cmd <> "' advertised no documentSymbol") files)
            else do
              hasWsSym <- epHasWorkspaceSymbols ep handle0
              (extractions, handle) <- if hasWsSym
                then do
                  logInfo $ T.pack $ "  [lsp] Server supports workspace/symbol — using project-level extraction"
                  wsResult <- epExtractWorkspaceSymbols ep handle0
                  case wsResult of
                    Right fileMap
                      | not (Map.null fileMap) -> do
                        logInfo $ T.pack $ "  [lsp] workspace/symbol returned symbols across " ++ show (Map.size fileMap) ++ " files"
                        let fileMap' = normalizeWorkspaceFileMap absRoot fileMap
                        fmap (\es -> (es, handle0)) $ mapM (\fp -> do
                          let symResult = Map.findWithDefault (SymbolResult [] []) fp fileMap'
                              base = extractionFromPortSymbols fp symResult
                          if Map.null (extractionNodes base)
                            then do
                              logDebug $ T.pack $ "  [lsp] workspace/symbol yielded 0 nodes for " ++ fp ++ ", falling back to per-file extraction"
                              extractOne handle0 fp
                            else pure base
                          ) files
                      | otherwise -> do
                        logDebug $ T.pack $ "  [lsp] workspace/symbol returned empty — falling back to per-file extraction"
                        extractFilesWithLSP appEnv opts extractOne handle0 files
                    Left err -> do
                      logWarn $ T.pack $ "  [lsp] workspace/symbol failed: " ++ T.unpack err ++ " — falling back to per-file extraction"
                      extractFilesWithLSP appEnv opts extractOne handle0 files
                else do
                  logDebug $ T.pack $ "  [lsp] Server does not support workspace/symbol — using per-file extraction"
                  extractFilesWithLSP appEnv opts extractOne handle0 files
              mapM_ (\(fp, ext) -> do
                let nNodes = Map.size (extractionNodes ext)
                    nEdges = Map.size (extractionEdges ext)
                logDebug $ T.pack $ "  [lsp] " ++ fp ++ " → " ++ show nNodes ++ " nodes, " ++ show nEdges ++ " edges"
                ) (zip files extractions)
              -- A file the server died on, with no restart left, falls back like
              -- the files of a server that never started (lsp-unusable-server D2).
              let (died, extracted) = partition (isLSPFailure . snd) (zip files extractions)
                  diedFallbacks = [ LSPFallback fp FallbackServerDied (lspFailureMessage ext) | (fp, ext) <- died ]
              enriched <- mapM (\(fp, ext) ->
                if hasNoSymbols ext && takeExtension fp `elem` [".hs", ".lhs"]
                  then do
                    logDebug $ T.pack $ "  [haskell-stub] LSP gave 0 symbols for " ++ fp ++ ", using parser fallback"
                    epExtractHaskellStub ep fp
                  else pure ext
                ) extracted
              epDisconnectLSP ep handle
              coverage <- readIORef coverageRef
              case callHierarchyCoverageLine cmd groupExt coverage of
                (CoverageWarn, line) -> logWarn (T.pack ("  " ++ line))
                (CoverageInfo, line) -> logInfo (T.pack ("  " ++ line))
              pending <- concat . reverse <$> readIORef pendingRef
              pure (LSPGroupResult enriched pending diedFallbacks)

-- | An extraction 'lspFailure' made: it carries an error of source @lsp@.
isLSPFailure :: Extraction -> Bool
isLSPFailure = any ((== "lsp") . eeExtractor) . extractionErrors

-- | The message of an 'lspFailure' extraction.
lspFailureMessage :: Extraction -> T.Text
lspFailureMessage ext = case [ eeMessage e | e <- extractionErrors ext, eeExtractor e == "lsp" ] of
  (m : _) -> m
  []      -> "LSP extraction failed"

-- | The extensions of a session's files, sorted, each once.
sessionExtensions :: [FilePath] -> [String]
sessionExtensions = sort . nub . map (normaliseCobolExtension . takeExtension)

-- | The WARN of a session refused for lack of @documentSymbolProvider@: the
-- command, the server's @serverInfo@ when it sent one, the extensions of the
-- session and the missing capability.
unusableServerLine :: String -> Maybe ServerInfo -> [String] -> String
unusableServerLine cmd info exts =
  "[lsp] " ++ cmd ++ maybe "" (\i -> " (" ++ serverInfoString i ++ ")") info
    ++ " advertises no documentSymbol: session refused, its files ("
    ++ intercalate ", " exts ++ ") fall back to tree-sitter or stub"
  where
    serverInfoString i = T.unpack (serverInfoName i)
      ++ maybe "" (\v -> " " ++ T.unpack v) (serverInfoVersion i)

-- | An extraction with no node but its file's @Module@ node (an LSP
-- extraction always has one) or no node at all.
hasNoSymbols :: Extraction -> Bool
hasNoSymbols ext = all ((== Just "Module") . fmap toText . nodeKind) (Map.elems (extractionNodes ext))

-- | Build an Extraction from a port SymbolResult.
extractionFromPortSymbols :: FilePath -> SymbolResult -> Extraction
extractionFromPortSymbols _filePath symResult =
  let nodes = srNodes symResult
      edges = srEdges symResult
  in extractionFromLists nodes edges

-- | Extract files via LSP through one session, restarting a dead server up
-- to the session's @max_restarts@ (lsp-project-session D6). Returns the
-- extractions in file order and the handle of the last session, which the
-- caller disconnects.
extractFilesWithLSP :: AppEnv -> LSPSessionOptions -> (LSPHandle -> FilePath -> IO Extraction)
                    -> LSPHandle -> [FilePath] -> IO ([Extraction], LSPHandle)
extractFilesWithLSP appEnv opts extractOne handle files =
  let ep = extractionPort appEnv
      ops = SessionOps
        { soExtract    = extractOne
        , soConnected  = epIsServerConnected ep
        , soExitStatus = epServerExitStatus ep
        , soReconnect  = epConnectLSP ep opts
        , soDisconnect = epDisconnectLSP ep
        , soLogWarn    = lpLogWarn (loggingPort appEnv)
        }
  in extractFilesWithRestart ops (lsoCommand opts) (lsoMaxRestarts opts) handle files

-- | The session operations the restart loop needs; a record so the loop can
-- be tested against a fake server.
data SessionOps h = SessionOps
  { soExtract    :: h -> FilePath -> IO Extraction
  , soConnected  :: h -> IO Bool
  , soExitStatus :: h -> IO (Maybe Int)
  , soReconnect  :: IO (Either T.Text h)
  , soDisconnect :: h -> IO ()
  , soLogWarn    :: T.Text -> IO ()
  }

-- | Extract @files@ in order. When the server is found dead before or after a
-- file, that file is the one in flight: the exit status is logged with it,
-- and while fewer than @maxRestarts@ restarts were used, a new session is
-- started and the file is extracted again. Otherwise every file from the one
-- in flight on carries an 'ExtractionError' with source @lsp@, and one
-- summary line names the server, the last exit status and the count.
extractFilesWithRestart :: SessionOps h -> String -> Int -> h -> [FilePath] -> IO ([Extraction], h)
extractFilesWithRestart ops cmd maxRestarts h0 files0 = go h0 (0 :: Int) files0
  where
    go h _ [] = pure ([], h)
    go h used files@(fp : rest) = do
      alive <- soConnected ops h
      if not alive
        then died h used files
        else do
          ext <- soExtract ops h fp
          stillAlive <- soConnected ops h
          if stillAlive
            then do
              (exts, h') <- go h used rest
              pure (ext : exts, h')
            else died h used files

    died h _ [] = pure ([], h)
    died h used files@(fp : _) = do
      status <- soExitStatus ops h
      soLogWarn ops $ T.pack $ "[lsp] " ++ cmd ++ " exited with status " ++ showStatus status
        ++ " while extracting " ++ fp
      if used < maxRestarts
        then do
          soDisconnect ops h
          reconnected <- soReconnect ops
          case reconnected of
            Right h' -> do
              soLogWarn ops $ T.pack $ "[lsp] restarted " ++ cmd ++ " (restart " ++ show (used + 1)
                ++ " of " ++ show maxRestarts ++ "), extracting " ++ fp ++ " again"
              go h' (used + 1) files
            Left err -> do
              soLogWarn ops $ "[lsp] restart of " <> T.pack cmd <> " failed: " <> err
              giveUp h status files
        else giveUp h status files

    giveUp h status files = do
      soLogWarn ops $ T.pack $ "[lsp] " ++ cmd ++ ": " ++ show (length files)
        ++ " files not extracted (last exit status " ++ showStatus status ++ ")"
      let msg = T.pack $ "LSP server '" ++ cmd ++ "' exited (status " ++ showStatus status
            ++ ") and no restart remains"
      pure ([lspFailure f msg | f <- files], h)

    showStatus = maybe "unknown" show

-- | Extract from a single file using LSP (standalone)
-- | Normalize workspace URI keys to filesystem paths under @absRoot@.
-- Inserts both the absolute URI path and its path relative to @absRoot@.
normalizeWorkspaceFileMap :: FilePath -> Map.Map FilePath SymbolResult -> Map.Map FilePath SymbolResult
normalizeWorkspaceFileMap absRoot fm =
  Map.fromListWith (\_ old -> old)
    [ (key, val)
    | (uriKey, val) <- Map.toList fm
    , path <- [uriToPath uriKey]
    , absPath <- [if isAbsolute path then path else absRoot </> path]
    , key <- [absPath, makeRelative absRoot absPath]
    ]

-- | Best-effort conversion of a @file://@ URI to a filesystem path.
uriToPath :: String -> String
uriToPath uri =
  case stripPrefix "file://" uri of
    Just rest -> rest
    Nothing ->
      case stripPrefix "file:/" uri of
        Just rest -> "/" ++ rest
        Nothing   -> uri

extractFromFile :: AppEnv -> FilePath -> IO Extraction
extractFromFile appEnv filePath = do
  let ep = extractionPort appEnv
      lp = loggingPort appEnv
      logTrace = lpLogTrace lp
      logDebug = lpLogDebug lp
      logWarn  = lpLogWarn lp
      ext = normaliseCobolExtension (takeExtension filePath)
  logTrace $ T.pack $ "  Extracting: " ++ filePath ++ " (extension: " ++ ext ++ ")"
  absRoot <- canonicalizePath "."
  mbLSPOpts <- epFindLSPServer ep ext
  case mbLSPOpts of
    Nothing -> do
      logDebug $ T.pack $ "  [stub] " ++ filePath ++ " - no LSP for " ++ ext
      pure (extractionFromLists [makeStubNode filePath] [])
    Just (cmd, args) -> do
      logDebug $ T.pack $ "  [lsp] " ++ filePath ++ " → " ++ cmd ++ " " ++ unwords args
      result <- epConnectLSP ep (sessionOptionsFor cmd args absRoot (epLSPServerConfig ep ext))
      case result of
        Left err -> do
          logWarn $ T.pack $ "  [lsp] Connection failed for " ++ filePath ++ ": " ++ T.unpack err
          pure (extractionFromLists [makeStubNode filePath] [])
        Right handle -> do
          hasDocSym <- epHasDocumentSymbols ep handle
          if not hasDocSym
            then do
              info <- epServerInfo ep handle
              epDisconnectLSP ep handle
              logWarn $ T.pack $ "  " ++ unusableServerLine cmd info [ext]
              pure (lspFailure filePath ("LSP server '" <> T.pack cmd <> "' advertised no documentSymbol"))
            else do
              LSPExtraction ext0 pending <- epExtractViaLSP ep handle filePath
              epDisconnectLSP ep handle
              let resolved = resolvePendingReferences (Map.elems (extractionNodes ext0)) pending
                  extraction = ext0 { extractionEdges = Map.union (extractionEdges ext0)
                                        (Map.fromList [ (edgeId e, e) | e <- rrEdges resolved ]) }
              let nNodes = Map.size (extractionNodes extraction)
                  nEdges = Map.size (extractionEdges extraction)
              logDebug $ T.pack $ "  [lsp] " ++ filePath ++ " → " ++ show nNodes ++ " nodes, " ++ show nEdges ++ " edges"
              pure extraction

-- ───────────────────────────────────────────────
-- Pending references (lsp-extraction-edges D2, D3)
-- ───────────────────────────────────────────────

-- | The @references@ edges of a set of pending references, and how many
-- locations fell in a file that is not part of the build.
data ReferenceResolution = ReferenceResolution
  { rrEdges   :: [Edge]
  , rrOutside :: !Int
  } deriving (Eq, Show)

-- | Resolve pending references against the nodes of the LSP pass. A
-- location goes to the innermost node of its file whose line span holds its
-- line (the narrowest span; the first by start line on a tie), or to the
-- file's @Module@ node when no symbol span holds it. A location in a file
-- with no @Module@ node among @nodes@ is outside the build: no edge, counted.
-- A reference from the asked symbol to itself (recursion) gives no edge.
resolvePendingReferences :: [Node] -> [PendingReference] -> ReferenceResolution
resolvePendingReferences nodes pending =
  let fileOf n = T.unpack (toText (nodeSourceFile n))
      isModule n = fmap toText (nodeKind n) == Just "Module"
      modules = Map.fromList [ (fileOf n, nodeId n) | n <- nodes, isModule n ]
      -- per file, the symbol spans narrowest first: the first span holding a
      -- line is the innermost one
      spans = Map.map (sortOn (\(s, e, _) -> (e - s, s))) $ Map.fromListWith (++)
        [ (fileOf n, [(s, e, nodeId n)])
        | n <- nodes, not (isModule n)
        , Just s <- [nodeLineStart n], Just e <- [nodeLineEnd n] ]
      resolveOne pr = case Map.lookup (prFile pr) modules of
        Nothing  -> Nothing
        Just modId ->
          let holder = maybe modId (\(_, _, i) -> i) $
                find (\(s, e, _) -> s <= prLine pr && prLine pr <= e)
                     (Map.findWithDefault [] (prFile pr) spans)
          in Just (holder, prTarget pr)
      outcomes = map resolveOne pending
      edges = Map.elems $ Map.fromList
        [ (edgeId e, e)
        | Just (src, tgt) <- outcomes, src /= tgt
        , let e = referenceEdge src tgt ]
  in ReferenceResolution edges (length [ () | Nothing <- outcomes ])

referenceEdge :: NodeId -> NodeId -> Edge
referenceEdge src tgt = Edge
  { edgeId         = EdgeId (src <> "->" <> tgt <> ":" <> relationToText References)
  , edgeSource     = src
  , edgeTarget     = tgt
  , edgeRelation   = References
  , edgeConfidence = Confidence 0.8
  , edgeWeight     = 0.8
  , edgeExtra      = Nothing
  }

-- | The extractions of every LSP group of a build, the extractions of the
-- files that fell back from LSP ('lfpExtract', each with an
-- 'ExtractionError' of source @lsp@ giving the reason), and one extraction
-- holding the resolved @references@ edges. Logs once how many references
-- were resolved and how many fell outside the build, and once how many files
-- fell back and why ('lspFallbackSummaryLine').
finishLSPPass :: AppEnv -> LSPFallbackPlan -> [LSPGroupResult] -> IO [Extraction]
finishLSPPass appEnv plan groups = do
  let lp = loggingPort appEnv
      fallbacks = concatMap lgrFallbacks groups
  fallbackExts <- mapM (\f -> withLSPError f <$> lfpExtract plan (lfFile f)) fallbacks
  case lspFallbackSummaryLine (lfpIsTotal plan (map lfFile fallbacks)) fallbacks of
    Nothing                 -> pure ()
    Just (SummaryWarn, line) -> lpLogWarn lp (T.pack ("  " ++ line))
    Just (SummaryInfo, line) -> lpLogInfo lp (T.pack ("  " ++ line))
  let exts = concatMap lgrExtractions groups ++ fallbackExts
      pending = concatMap lgrPending groups
      res = resolvePendingReferences (concatMap (Map.elems . extractionNodes) exts) pending
  unless (null pending) $
    lpLogInfo lp $ T.pack $ "  [lsp] references: " ++ show (length (rrEdges res))
      ++ " edges from " ++ show (length pending) ++ " locations, "
      ++ show (rrOutside res) ++ " outside the build"
  pure (exts ++ [ extractionFromLists [] (rrEdges res) | not (null (rrEdges res)) ])
  where
    withLSPError f ext = ext
      { extractionErrors = extractionErrors ext ++ [ExtractionError (lfFile f) "lsp" (lfMessage f)] }

-- | The level of the end-of-build fallback line.
data SummarySeverity = SummaryInfo | SummaryWarn
  deriving (Eq, Show)

-- | The end-of-build line counting the files that fell back from LSP, by
-- reason; 'Nothing' when none did. A WARN when @total@ (every code file of
-- the build fell back, which ends the run with exit code 3 unless
-- @--allow-lsp-fallback@), an INFO otherwise.
lspFallbackSummaryLine :: Bool -> [LSPFallback] -> Maybe (SummarySeverity, String)
lspFallbackSummaryLine _ [] = Nothing
lspFallbackSummaryLine total fallbacks =
  let counts = Map.fromListWith (+) [ (lfReason f, 1 :: Int) | f <- fallbacks ]
      byReason = intercalate ", "
        [ fallbackReasonText r ++ ": " ++ show k | (r, k) <- Map.toAscList counts ]
      n = length fallbacks
      line = "[lsp] " ++ show n ++ (if n == 1 then " file" else " files")
        ++ " fell back from LSP to tree-sitter or stub (" ++ byReason ++ ")"
  in Just $ if total
       then (SummaryWarn, line ++ "; no code file of the build was extracted by LSP")
       else (SummaryInfo, line)

-- | The files of an extraction that fell back from LSP: those carrying an
-- 'ExtractionError' of source @lsp@.
lspFallbackFiles :: Extraction -> Set.Set FilePath
lspFallbackFiles ext = Set.fromList [ eeFile e | e <- extractionErrors ext, eeExtractor e == "lsp" ]
