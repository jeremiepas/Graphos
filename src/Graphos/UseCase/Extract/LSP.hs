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
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.List (stripPrefix)
import System.Directory (canonicalizePath)
import System.FilePath (makeRelative, takeExtension, isAbsolute)
import System.FilePath ((</>))

import Graphos.Domain.Types (PipelineConfig(..), Extraction(..), ExtractionError(..), extractionFromLists)
import Graphos.UseCase.AppEnv (AppEnv(..))
import Graphos.UseCase.Port.ExtractionPort
  ( ExtractionPort(..), LSPHandle(..), LSPSessionOptions(..), SymbolResult(..), sessionOptionsFor )
import Graphos.UseCase.Port.LoggingPort (LoggingPort(..))
import Graphos.Domain.Graph (makeStubNode)
import Graphos.Domain.Cobol (normaliseCobolExtension)

-- | A group of files sharing the same LSP server command
type FileGroup = (String, [FilePath])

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
extractGroup :: AppEnv -> FilePath -> PipelineConfig -> FileGroup -> IO [Extraction]
extractGroup appEnv absRoot _config (serverCmd, files) =
  let logDebug = lpLogDebug (loggingPort appEnv)
  in if serverCmd == "stub"
    then mapM (\fp -> do
      logDebug $ T.pack $ "  [stub] " ++ fp
      -- A stub mode is a deliberate fallback, not a failure: no error recorded.
      pure (extractionFromLists [makeStubNode fp] [])
    ) files
    else doExtractWithSharedLSP appEnv absRoot serverCmd files

-- | Connect to an LSP server once and extract all files for it.
doExtractWithSharedLSP :: AppEnv -> FilePath -> String -> [FilePath] -> IO [Extraction]
doExtractWithSharedLSP appEnv absRoot serverCmd files = do
  let ep = extractionPort appEnv
      lp = loggingPort appEnv
      logInfo  = lpLogInfo lp
      logDebug = lpLogDebug lp
      logWarn  = lpLogWarn lp

  -- The options of the first extension of the group apply to the session.
  let groupExt = normaliseCobolExtension (takeExtension (case files of (f:_) -> f; [] -> ""))
  mbLSPOpts <- epFindLSPServer ep groupExt
  case mbLSPOpts of
    Nothing -> mapM (\fp -> do
      logWarn $ T.pack $ "  LSP " ++ serverCmd ++ " disappeared for " ++ fp
      pure (lspFailure fp ("LSP server '" <> T.pack serverCmd <> "' is no longer available"))
      ) files
    Just (cmd, args) -> do
      logDebug $ T.pack $ "  [lsp] Connecting to " ++ cmd ++ " for " ++ show (length files) ++ " files"
      let opts = sessionOptionsFor cmd args absRoot (epLSPServerConfig ep groupExt)
      result <- epConnectLSP ep opts
      case result of
        Left err -> do
          logWarn $ T.pack $ "  [lsp] Connection failed: " ++ T.unpack err
          mapM (\fp -> pure (lspFailure fp ("connection to '" <> T.pack serverCmd <> "' failed: " <> err))) files
        Right handle0 -> do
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
                          epExtractViaLSP ep handle0 fp
                        else pure base
                      ) files
                  | otherwise -> do
                    logDebug $ T.pack $ "  [lsp] workspace/symbol returned empty — falling back to per-file extraction"
                    extractFilesWithLSP appEnv opts handle0 files
                Left err -> do
                  logWarn $ T.pack $ "  [lsp] workspace/symbol failed: " ++ T.unpack err ++ " — falling back to per-file extraction"
                  extractFilesWithLSP appEnv opts handle0 files
            else do
              logDebug $ T.pack $ "  [lsp] Server does not support workspace/symbol — using per-file extraction"
              extractFilesWithLSP appEnv opts handle0 files
          mapM_ (\(fp, ext) -> do
            let nNodes = Map.size (extractionNodes ext)
                nEdges = Map.size (extractionEdges ext)
            logDebug $ T.pack $ "  [lsp] " ++ fp ++ " → " ++ show nNodes ++ " nodes, " ++ show nEdges ++ " edges"
            ) (zip files extractions)
          enriched <- mapM (\(fp, ext) ->
            if Map.null (extractionNodes ext) && takeExtension fp `elem` [".hs", ".lhs"]
              then do
                logDebug $ T.pack $ "  [haskell-stub] LSP gave 0 symbols for " ++ fp ++ ", using parser fallback"
                epExtractHaskellStub ep fp
              else pure ext
            ) (zip files extractions)
          epDisconnectLSP ep handle
          pure enriched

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
extractFilesWithLSP :: AppEnv -> LSPSessionOptions -> LSPHandle -> [FilePath] -> IO ([Extraction], LSPHandle)
extractFilesWithLSP appEnv opts handle files =
  let ep = extractionPort appEnv
      ops = SessionOps
        { soExtract    = epExtractViaLSP ep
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
          extraction <- epExtractViaLSP ep handle filePath
          epDisconnectLSP ep handle
          let nNodes = Map.size (extractionNodes extraction)
              nEdges = Map.size (extractionEdges extraction)
          logDebug $ T.pack $ "  [lsp] " ++ filePath ++ " → " ++ show nNodes ++ " nodes, " ++ show nEdges ++ " edges"
          pure extraction