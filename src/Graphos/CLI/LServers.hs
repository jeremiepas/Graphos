-- | @graphos lservers@ (16-lsp-discovery): the language servers found on
-- @PATH@, each started once to read what it advertises at @initialize@. A
-- server that advertises no @documentSymbolProvider@ is reported
-- @unusable (no documentSymbol)@: an LSP build refuses its sessions and its
-- files fall back to tree-sitter or stub (lsp-unusable-server).
module Graphos.CLI.LServers
  ( ServerProbe(..)
  , LServerRow(..)
  , probeStatus
  , renderLServerRow
  , runLServers
  ) where

import Control.Exception (bracket, finally)
import Data.List (intercalate)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import System.Directory (getCurrentDirectory)
import System.IO (IOMode(..), hClose, hFlush, openFile, stdout)

import Graphos.LSP.Capabilities (LanguageServerInfo(..), discoverLanguageServers)
import Graphos.LSP.Client
  ( LSPClient(..), LSPClientConfig(..), ServerInfo, connectToLSP, defaultLSPConfig
  , disconnectLSP, serverInfoText )
import Graphos.LSP.Protocol (ServerCapabilities(..))

-- | What starting a server once told about it.
data ServerProbe
  = ProbeAdvertised ServerCapabilities (Maybe ServerInfo)
    -- ^ @initialize@ answered: the advertised capabilities and @serverInfo@
  | ProbeFailed T.Text
    -- ^ the server did not start or did not answer @initialize@
  deriving (Eq, Show)

-- | One row of the listing: a server command and the extensions it serves.
data LServerRow = LServerRow
  { lrName       :: T.Text
  , lrCommand    :: FilePath
  , lrExtensions :: [String]
  , lrProbe      :: ServerProbe
  } deriving (Eq, Show)

-- | The status column: @usable@ with the capabilities it advertises,
-- @unusable (no documentSymbol)@, or why the server could not be asked.
probeStatus :: ServerProbe -> String
probeStatus (ProbeFailed err) = "not started: " ++ T.unpack err
probeStatus (ProbeAdvertised caps _)
  | not (scpDocumentSymbolProvider caps) = "unusable (no documentSymbol)"
  | otherwise = "usable (" ++ intercalate ", " advertised ++ ")"
  where
    advertised =
      [ name | (name, has) <-
          [ ("documentSymbol", scpDocumentSymbolProvider caps)
          , ("references", scpReferencesProvider caps)
          , ("callHierarchy", scpCallHierarchyProvider caps)
          , ("workspaceSymbol", scpWorkspaceSymbolProvider caps) ]
      , has ]

-- | One line of the listing:
-- @name (command) [exts] - status@, followed by the @serverInfo@ when the
-- server sent one.
renderLServerRow :: LServerRow -> String
renderLServerRow row =
  "    " ++ T.unpack (lrName row) ++ " (" ++ lrCommand row ++ ") "
    ++ show (lrExtensions row) ++ " - " ++ probeStatus (lrProbe row)
    ++ case lrProbe row of
         ProbeAdvertised _ info -> maybe "" (\i -> " [" ++ i ++ "]") (serverInfoText info)
         ProbeFailed _          -> ""

-- | The listing: each server found on @PATH@ once, with every extension it
-- serves, started in the current directory (30 s to answer @initialize@).
runLServers :: IO ()
runLServers = do
  putStrLn "[graphos] Discovering available LSP servers..."
  servers <- discoverLanguageServers
  if null servers
    then putStrLn "  No LSP servers found. Install language servers for the languages you use."
    else do
      let byCommand = Map.toList $ Map.fromListWith (\new old -> old ++ new)
            [ ((lsiCommand s, lsiArgs s, lsiName s), lsiExtensions s) | s <- servers ]
      putStrLn $ "  Found " ++ show (length byCommand) ++ " LSP server(s):"
      root <- getCurrentDirectory
      mapM_ (\((cmd, args, name), exts) -> do
        probe <- probeServer root cmd args
        putStrLn (renderLServerRow (LServerRow name cmd exts probe))
        ) byCommand

-- | Start @cmd@ once, read its @initialize@ answer and shut it down. The
-- client's own progress lines are not shown.
probeServer :: FilePath -> FilePath -> [String] -> IO ServerProbe
probeServer root cmd args = do
  let cfg = (defaultLSPConfig root) { lspCommand = cmd, lspArgs = args, lspTimeout = 30 }
  result <- quietly (connectToLSP cfg)
  case result of
    Left err -> pure (ProbeFailed err)
    Right client -> do
      quietly (disconnectLSP client)
      pure (ProbeAdvertised (lspServerCaps client) (lspServerInfo client))

-- | Run an action with stdout sent to /dev/null.
quietly :: IO a -> IO a
quietly action = do
  hFlush stdout
  bracket (hDuplicate stdout) (\saved -> hDuplicateTo saved stdout >> hClose saved) $ \_ ->
    bracket (openFile "/dev/null" WriteMode) hClose $ \devNull -> do
      hDuplicateTo devNull stdout
      action `finally` hFlush stdout
