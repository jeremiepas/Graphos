{-# LANGUAGE OverloadedStrings #-}
-- | A language server that advertises no @documentSymbolProvider@ is
-- unusable (lsp-unusable-server): its session is shut down before any
-- didOpen, its files fall back as for a missing server (tree-sitter when a
-- grammar exists, otherwise a stub, each with an @lsp@ error), one summary
-- line counts the fallbacks by reason, and a build whose code files all fell
-- back exits 3 unless @--allow-lsp-fallback@.
module Graphos.UseCase.LSPUnusableServerSpec (spec) where

import Test.Hspec
import Data.Aeson (Value(..), decode)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BSL
import Data.Dynamic (toDyn)
import Data.IORef (IORef, newIORef, modifyIORef', readIORef)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import Data.Version (showVersion)
import Paths_graphos (version)
import System.Directory (createDirectoryIfMissing, doesFileExist, makeAbsolute, findExecutable)
import System.Environment (getEnvironment)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess(..), proc, readCreateProcessWithExitCode)

import Graphos.Domain.Config (defaultGraphosConfig, defaultOtelConfig)
import Graphos.Domain.Logging (LogLevel(..))
import Graphos.Domain.Types
  ( Extraction(..), ExtractionError(..), ExtractorConfig(..), ExtractorMode(..), GraphosConfig(..)
  , PipelineConfig(..), defaultConfig, emptyExtraction, extractionFromLists, Node(..) )
import Graphos.Graph (makeStubNode)
import Graphos.Infrastructure.Logging (defaultLogEnv)
import Graphos.Infrastructure.Observability.SDK (initObservability)
import Graphos.Infrastructure.Wiring (productionAppEnv)
import Graphos.LSP.Coverage (emptyCoverageCounts)
import Graphos.LSP.Extraction (LSPExtraction(..))
import Graphos.LSP.Protocol (ServerInfo(..))
import Graphos.UseCase.AppEnv (AppEnv(..))
import Graphos.UseCase.Extract.Core
  ( fallbackGrammarSelection, lspFallbackExtraction, lspFallbackTotal, lspVerdictFiles )
import Graphos.UseCase.Extract.LSP
  ( LSPGroupResult(..), LSPFallback(..), LSPFallbackReason(..), LSPFallbackPlan(..)
  , doExtractWithSharedLSP, finishLSPPass, lspFallbackSummaryLine, SummarySeverity(..) )
import Graphos.UseCase.Extract.TreeSitter (GrammarSelection(..))
import Graphos.UseCase.Port.ExtractionPort (ExtractionPort(..), LSPHandle(..))
import Graphos.UseCase.Port.LoggingPort (LoggingPort(..))
import Data.Text.Short (toText)

spec :: Spec
spec = describe "unusable LSP server (lsp-unusable-server)" $ do
  describe "a session without documentSymbol (2.1)" $ do
    it "is shut down before any didOpen, WARNs, and sends every file to the fallback" $
      withSystemTempDirectory "graphos-unusable" $ \tmp -> do
        (appEnv, calls, logs) <- capLessEnv tmp
        r <- doExtractWithSharedLSP appEnv tmp "fake-ts-server" ["a.ts", "b.ts", "c.ts"]
        lgrExtractions r `shouldSatisfy` null
        map (\f -> (lfFile f, lfReason f)) (lgrFallbacks r)
          `shouldBe` [ (f, FallbackNoDocumentSymbol) | f <- ["a.ts", "b.ts", "c.ts"] ]
        map lfMessage (lgrFallbacks r)
          `shouldSatisfy` all (== "LSP server 'fake-ts-server' advertised no documentSymbol")
        -- no extraction request, no workspace/symbol, one shutdown
        readIORef calls `shouldReturn` ["disconnect"]
        warns <- warnings logs
        length warns `shouldBe` 1
        map T.unpack warns `shouldSatisfy` all (\w -> all (`isInfixOf` w)
          ["fake-ts-server", "typescript-language-server 4.3.3", ".ts", "documentSymbol"])

    it "names no serverInfo when the server sent none" $
      withSystemTempDirectory "graphos-unusable" $ \tmp -> do
        (appEnv0, _, logs) <- capLessEnv tmp
        let ep = (extractionPort appEnv0) { epServerInfo = \_ -> pure Nothing }
        _ <- doExtractWithSharedLSP appEnv0 { extractionPort = ep } tmp "fake-ts-server" ["a.ts"]
        warns <- warnings logs
        map T.unpack warns `shouldSatisfy` all (\w -> "fake-ts-server advertises no documentSymbol" `isInfixOf` w)

  describe "fallback extraction" $ do
    it "uses the built-in TypeScript grammar for an lsp-mode .ts entry that names none" $
      gsGrammarName (fallbackGrammarSelection lspTsConfig "src/a.ts") `shouldBe` "typescript"

    it "extracts a .ts file with tree-sitter, and finishLSPPass adds the lsp error" $
      withSystemTempDirectory "graphos-unusable" $ \tmp -> do
        let fp = tmp </> "a.ts"
        writeFile fp "export function add(a: number, b: number): number { return a + b; }\n"
        (appEnv, _, _) <- capLessEnv tmp
        ctx <- epImportContext (extractionPort appEnv) lspTsConfig [fp]
        let plan = LSPFallbackPlan (lspFallbackExtraction appEnv lspTsConfig ctx) (const False)
            msg = "LSP server 'fake-ts-server' advertised no documentSymbol"
        [ext] <- finishLSPPass appEnv plan [LSPGroupResult [] [] [LSPFallback fp FallbackNoDocumentSymbol msg]]
        Map.size (extractionNodes ext) `shouldSatisfy` (> 1)
        [ toText (nodeLabelText n) | n <- Map.elems (extractionNodes ext), toText (nodeLabelText n) == "add" ]
          `shouldSatisfy` (not . null)
        extractionErrors ext `shouldBe` [ExtractionError fp "lsp" msg]

    it "falls back to a stub when no grammar exists for the extension" $
      withSystemTempDirectory "graphos-unusable" $ \tmp -> do
        let fp = tmp </> "a.zzz"
        writeFile fp "anything\n"
        (appEnv, _, _) <- capLessEnv tmp
        ctx <- epImportContext (extractionPort appEnv) lspTsConfig [fp]
        ext <- lspFallbackExtraction appEnv lspTsConfig ctx fp
        Map.keys (extractionNodes ext) `shouldBe` Map.keys (extractionNodes (extractionFromLists [makeStubNode fp] []))

  describe "end-of-build summary line (2.2)" $ do
    let fb r f = LSPFallback f r "why"
        fallbacks = [ fb FallbackNoDocumentSymbol "a.ts", fb FallbackNoDocumentSymbol "b.ts"
                    , fb FallbackNoDocumentSymbol "c.ts", fb FallbackConnectionFailed "x.cbl" ]

    it "is absent when no file fell back" $
      lspFallbackSummaryLine False [] `shouldBe` Nothing

    it "counts files by reason at INFO for a partial fallback" $
      lspFallbackSummaryLine False fallbacks `shouldBe` Just (SummaryInfo,
        "[lsp] 4 files fell back from LSP to tree-sitter or stub (connection failed: 1, no documentSymbol: 3)")

    it "is a WARN when every code file fell back" $
      fmap fst (lspFallbackSummaryLine True fallbacks) `shouldBe` Just SummaryWarn

    it "is logged once by finishLSPPass, INFO for a partial and WARN for a total fallback" $
      withSystemTempDirectory "graphos-unusable" $ \tmp -> do
        (appEnv, _, logs) <- capLessEnv tmp
        let groups = [LSPGroupResult [] [] (take 3 fallbacks)]
            stub f = pure (extractionFromLists [makeStubNode f] [])
        _ <- finishLSPPass appEnv (LSPFallbackPlan stub (const False)) groups
        _ <- finishLSPPass appEnv (LSPFallbackPlan stub (const True)) groups
        lines' <- filter (("fell back from LSP" `T.isInfixOf`) . snd) . reverse <$> readIORef logs
        map fst lines' `shouldBe` ["INFO", "WARN"]
        map snd lines' `shouldSatisfy` all ("no documentSymbol: 3" `T.isInfixOf`)

  describe "the every-code-file verdict (exit code 3)" $ do
    let config = lspTsConfig
    it "counts code files, not data files read at file granularity" $
      lspVerdictFiles config ["a.ts", "package.json", "graphos.yaml", "x.py", "notes.unknown"]
        `shouldBe` ["a.ts", "x.py"]
    it "is total when every counted file fell back" $
      lspFallbackTotal config ["a.ts", "b.ts", "package.json"] (Set.fromList ["a.ts", "b.ts"]) `shouldBe` True
    it "is partial when a tree-sitter file remains" $
      lspFallbackTotal config ["a.ts", "x.py"] (Set.fromList ["a.ts"]) `shouldBe` False
    it "is never total for a build without code files" $
      lspFallbackTotal config ["package.json"] Set.empty `shouldBe` False

  describe "graphos CLI with a server answering capabilities: {} (2.3)" $ do
    it "falls back to tree-sitter for three .ts files and exits 3" $
      withCli $ \run -> do
        (code, out, graph) <- run ["a.ts", "b.ts", "c.ts"] []
        code `shouldBe` ExitFailure 3
        out `shouldSatisfy` ("advertises no documentSymbol" `isInfixOf`)
        out `shouldSatisfy` ("3 files fell back from LSP to tree-sitter or stub (no documentSymbol: 3)" `isInfixOf`)
        graphLabels graph `shouldSatisfy` (\ls -> all (`elem` ls) ["fa", "fb", "fc"])
    it "gives the same graph and exits 0 with --allow-lsp-fallback" $
      withCli $ \run -> do
        (code3, _, graph3) <- run ["a.ts", "b.ts", "c.ts"] []
        (code0, _, graph0) <- run ["a.ts", "b.ts", "c.ts"] ["--allow-lsp-fallback"]
        code3 `shouldBe` ExitFailure 3
        code0 `shouldBe` ExitSuccess
        graphLabels graph0 `shouldBe` graphLabels graph3
    it "counts the .ts files at INFO and exits 0 when .py files are extracted by tree-sitter" $
      withCli $ \run -> do
        (code, out, _) <- run ["a.ts", "b.ts", "m.py"] []
        code `shouldBe` ExitSuccess
        out `shouldSatisfy` ("2 files fell back from LSP to tree-sitter or stub (no documentSymbol: 2)" `isInfixOf`)
  where
    nodeLabelText = nodeLabel
    warnings logs = map snd . filter ((== "WARN") . fst) . reverse <$> readIORef logs

-- | A pipeline config whose @.ts@ entry is @mode: lsp@ with no grammar, as a
-- user's @graphos.yaml@ writes it.
lspTsConfig :: PipelineConfig
lspTsConfig = defaultConfig
  { cfgGraphosConfig = defaultGraphosConfig
      { gcExtractors = Map.insert ".ts" lspEntry (gcExtractors defaultGraphosConfig) } }
  where
    lspEntry = ExtractorConfig ExtractLSP Nothing (Just "typescript") Nothing Nothing Nothing
                 Nothing Nothing Nothing Nothing

-- | The production env with a fake LSP port: the connection succeeds, the
-- server advertises no documentSymbol and names itself. Records the session
-- calls and the INFO / WARN lines.
capLessEnv :: FilePath -> IO (AppEnv, IORef [String], IORef [(Text, Text)])
capLessEnv tmp = do
  logEnv <- defaultLogEnv LogError
  obsEnv <- initObservability LogError defaultOtelConfig Nothing (tmp </> "debug")
  calls <- newIORef []
  logs <- newIORef []
  let base = productionAppEnv logEnv obsEnv
      call c = modifyIORef' calls (++ [c])
      ep = (extractionPort base)
        { epFindLSPServer = \_ -> pure (Just ("fake-ts-server", ["--stdio"]))
        , epLSPServerConfig = const Nothing
        , epConnectLSP = \_ -> pure (Right (LSPHandle (toDyn ()) "fake-ts-server" [] tmp))
        , epHasDocumentSymbols = \_ -> pure False
        , epServerInfo = \_ -> pure (Just (ServerInfo "typescript-language-server" (Just "4.3.3")))
        , epDisconnectLSP = \_ -> call "disconnect"
        , epExtractViaLSP = \_ fp -> call ("extract " ++ fp) >> pure (LSPExtraction emptyExtraction [])
        , epHasWorkspaceSymbols = \_ -> call "workspaceSymbol" >> pure False
        , epCallHierarchyCoverage = \_ -> pure emptyCoverageCounts
        }
      record lvl t = modifyIORef' logs ((lvl, t) :)
      lp = (loggingPort base) { lpLogInfo = record "INFO", lpLogWarn = record "WARN" }
  pure (base { extractionPort = ep, loggingPort = lp }, calls, logs)

-- | Run the compiled @graphos@ on a fresh project holding the given files
-- (each defines one function named after it: @a.ts@ → @fa@), whose
-- @graphos.yaml@ serves @.ts@ in LSP mode with the capability-less fake
-- server of @tests/fixtures/lsp-capless@. Gives the exit code, the output and
-- the decoded graph.json.
withCli :: (([FilePath] -> [String] -> IO (ExitCode, String, Maybe Value)) -> IO ()) -> IO ()
withCli body = do
  exe <- makeAbsolute $ "dist-newstyle/build/x86_64-linux/ghc-9.10.3/graphos-"
           ++ showVersion version ++ "/x/graphos/build/graphos/graphos"
  server <- makeAbsolute "tests/fixtures/lsp-capless/capless_lsp_server.py"
  haveExe <- doesFileExist exe
  python <- findExecutable "python3"
  case (haveExe, python) of
    (False, _) -> pendingWith ("graphos executable not built: " ++ exe)
    (_, Nothing) -> pendingWith "python3 is not on PATH"
    (True, Just py) -> withSystemTempDirectory "graphos-capless" $ \tmp -> do
      env0 <- getEnvironment
      let run files flags = do
            let root = tmp </> ("project" ++ show (length flags) ++ concat files)
                out = root </> "out"
            createDirectoryIfMissing True (root </> "home")
            mapM_ (\f -> writeFile (root </> f) (source f)) files
            writeFile (root </> "graphos.yaml") $ unlines
              [ "extractors:"
              , "  \".ts\":"
              , "    mode: lsp"
              , "    language_id: typescript"
              , "lsp:"
              , "  \".ts\":"
              , "    command: " ++ show py
              , "    args: [" ++ show server ++ "]"
              , "    language_id: typescript"
              , "    timeout_seconds: 20"
              ]
            let childEnv = ("HOME", root </> "home") : ("XDG_CONFIG_HOME", root </> "home")
                      : filter ((`notElem` ["HOME", "XDG_CONFIG_HOME"]) . fst) env0
            (code, o, e) <- readCreateProcessWithExitCode
              (proc exe ([".", "--no-viz", "--no-observability", "--no-memory-budget", "--output", out] ++ flags))
                { cwd = Just root, env = Just childEnv } ""
            graph <- do
              exists <- doesFileExist (out </> "graph.json")
              if exists then decode <$> BSL.readFile (out </> "graph.json") else pure Nothing
            pure (code, o ++ e, graph)
      body run
  where
    source f = case f of
      "m.py" -> "def fm():\n    return 1\n"
      _      -> "export function f" ++ take 1 f ++ "(): number { return 1; }\n"

-- | The labels of the nodes of a graph.json (JGF @graph.nodes@ or a plain
-- @nodes@ list).
graphLabels :: Maybe Value -> [Text]
graphLabels mv = case mv of
  Just (Object o) -> labelsOf (nodesOf o)
  _ -> []
  where
    nodesOf o = case KM.lookup "graph" o of
      Just (Object g) -> KM.lookup "nodes" g
      _ -> KM.lookup "nodes" o
    labelsOf (Just (Array a)) = [ l | Object n <- V.toList a, Just (String l) <- [KM.lookup "label" n] ]
    labelsOf (Just (Object m)) = [ l | Object n <- KM.elems m, Just (String l) <- [KM.lookup "label" n] ]
    labelsOf _ = []
