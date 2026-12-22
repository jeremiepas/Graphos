{-# LANGUAGE OverloadedStrings #-}
-- | lsp-extraction-edges: the LSP @Module@ node shares the tree-sitter module
-- id (D1), pending references resolve after the LSP pass (D2, D3), and the
-- port repro of @test-corpus/lsp-port-calls/@ builds without unknown
-- endpoints (pending when @typescript-language-server@ is not on PATH).
-- lsp-call-hierarchy-coverage: the same repro gives every incoming call with
-- the default cap, and a WARN coverage line with a cap of 5.
module Graphos.UseCase.LSPExtractionEdgesSpec (spec) where

import Test.Hspec
import Test.QuickCheck hiding (Confidence)

import Data.Containers.ListUtils (nubOrd)
import Data.IORef (newIORef, modifyIORef', readIORef)
import Data.List (intercalate)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Short (fromText, toText)
import System.Directory (canonicalizePath, findExecutable)
import System.FilePath ((</>), takeFileName)
import System.IO.Temp (withSystemTempDirectory)

import Graphos.Domain.Config (Granularity(..), defaultOtelConfig)
import Graphos.Domain.Config.Extraction (LSPServerConfig(..), lspServer)
import Graphos.Domain.Logging (LogLevel(..))
import Graphos.Domain.Types
  ( Node(..), Edge(..), Extraction(..), FileType(..), NodeId, Relation(..), Confidence(..)
  , emptyExtraction )
import Graphos.Graph.Core (mergeExtractions, buildGraphWithStats)
import Graphos.Infrastructure.Extract.TreeSitter.Convert (tsNodesToExtraction)
import Graphos.Infrastructure.Extract.TreeSitter.Core
  ( parseWithGrammar, mkSourceFile, defaultTruncationBudget, extractedSourceFile, makeNodeId
  , truncateText )
import Graphos.Infrastructure.Logging (defaultLogEnv)
import Graphos.Infrastructure.Observability.SDK (initObservability)
import Graphos.Infrastructure.Wiring (productionAppEnv, getGrammarPtr)
import Graphos.LSP.Extraction (PendingReference(..), moduleNodeId)
import qualified Graphos.LSP.Extraction as LSPX
import Graphos.UseCase.AppEnv (AppEnv(..))
import Graphos.UseCase.Extract.LSP
  ( ReferenceResolution(..), resolvePendingReferences, doExtractWithSharedLSP, finishLSPPass
  , noTotalFallback )
import Graphos.UseCase.Port.ExtractionPort (ExtractionPort(..))
import Graphos.UseCase.Port.LoggingPort (LoggingPort(..))

-- | The module id the tree-sitter import resolvers give a file
-- ('Graphos.Infrastructure.Extract.TreeSitter.Imports.pythonModuleId').
treeSitterModuleId :: FilePath -> NodeId
treeSitterModuleId f =
  makeNodeId (extractedSourceFile f) "Module" (truncateText defaultTruncationBudget (T.pack (takeFileName f)))

-- | The Module node of one source text extracted by tree-sitter.
treeSitterModuleNode :: String -> FilePath -> Text -> IO [NodeId]
treeSitterModuleNode grammar path src = do
  lang <- maybe (fail ("no grammar " ++ grammar)) pure (getGrammarPtr grammar)
  ts <- maybe (fail ("parse failed: " ++ path)) pure =<< parseWithGrammar lang (TE.encodeUtf8 src)
  let ex = tsNodesToExtraction (mkSourceFile path "") GranularityFunction defaultTruncationBudget ts
  pure [ nodeId n | n <- Map.elems (extractionNodes ex), fmap toText (nodeKind n) == Just "Module" ]

newtype GenPath = GenPath FilePath deriving Show

instance Arbitrary GenPath where
  arbitrary = do
    prefix <- elements ["", "./", "/work/p/", "../x/"]
    depth <- chooseInt (0, 4)
    dirs <- vectorOf depth segment
    base <- segment
    ext <- elements [".ts", ".py", ".hs"]
    pure (GenPath (prefix ++ intercalate "/" (dirs ++ [base ++ ext])))
    where
      segment = do
        n <- chooseInt (1, 12)
        vectorOf n (elements (['a' .. 'z'] ++ ['0' .. '9'] ++ "-_."))
          `suchThat` (\s -> take 1 s /= ".")

symNode :: FilePath -> Text -> Text -> Int -> Int -> Node
symNode fp name kind s e = Node
  { nodeId = LSPX.makeNodeId fp name, nodeLabel = fromText name, nodeFileType = CodeFile
  , nodeSourceFile = fromText (T.pack fp), nodeSource = Nothing
  , nodeLineStart = Just s, nodeLineEnd = Just e, nodeCommunityId = Nothing, nodeDegree = Nothing
  , nodeIsBridge = Nothing, nodeExtra = Nothing, nodeKind = Just (fromText kind)
  , nodeSignature = Nothing, nodePresentBits = 0 }

refPairs :: ReferenceResolution -> [(NodeId, NodeId)]
refPairs r = [ (edgeSource e, edgeTarget e) | e <- rrEdges r ]

spec :: Spec
spec = do
  describe "moduleNodeId (lsp-extraction-edges 2.1, D1)" $ do
    it "equals the tree-sitter module id for generated .ts, .py and .hs paths" $
      property $ \(GenPath p) -> moduleNodeId p === treeSitterModuleId p

    it "is the id of the Module node tree-sitter emits for a .ts and a .py file" $ do
      ts <- treeSitterModuleNode "typescript" "./src/db/thing-repository.ts" "export const a = 1;\n"
      ts `shouldBe` [moduleNodeId "./src/db/thing-repository.ts"]
      py <- treeSitterModuleNode "python" "pkg/mod.py" "x = 1\n"
      py `shouldBe` [moduleNodeId "pkg/mod.py"]

  describe "resolvePendingReferences (lsp-extraction-edges 2.2, D2, D3)" $ do
    let ports = "./src/contracts/ports.ts"
        service = "./src/services/service.ts"
        target = LSPX.makeNodeId ports "findThingNumber07"
        nodes =
          [ LSPX.moduleNode ports 32, symNode ports "ThingRepository" "Interface" 0 31
          , symNode ports "findThingNumber07" "Method" 7 7
          , LSPX.moduleNode service 122, symNode service "use07" "Function" 26 28
          , symNode service "start" "Function" 110 121 ]

    it "goes from the innermost enclosing node of the location to the asked symbol" $ do
      let r = resolvePendingReferences nodes [PendingReference service 27 16 target]
      refPairs r `shouldBe` [(LSPX.makeNodeId service "use07", target)]
      map edgeRelation (rrEdges r) `shouldBe` [References]
      map edgeConfidence (rrEdges r) `shouldBe` [Confidence 0.8]
      rrOutside r `shouldBe` 0

    it "starts at the Module node of the file for a location outside every symbol" $ do
      let r = resolvePendingReferences nodes [PendingReference service 2 0 (LSPX.makeNodeId service "start")]
      refPairs r `shouldBe` [(moduleNodeId service, LSPX.makeNodeId service "start")]

    it "makes no edge for a file outside the build and counts it" $ do
      let r = resolvePendingReferences nodes
                [ PendingReference "./node_modules/x/index.d.ts" 3 4 target
                , PendingReference service 27 16 target ]
      length (rrEdges r) `shouldBe` 1
      rrOutside r `shouldBe` 1

    it "picks the narrowest span, and makes no edge from a symbol to itself" $ do
      let r = resolvePendingReferences nodes
                [ PendingReference ports 7 10 (LSPX.makeNodeId service "use07")
                , PendingReference ports 7 2 target ]
      refPairs r `shouldBe` [(target, LSPX.makeNodeId service "use07")]

  describe "port repro (lsp-extraction-edges 2.3)" $
    it "builds with 0 unknown endpoints, 3 Module nodes, 30 contains edges from ThingRepository and use07 → findThingNumber07" $ do
      mExe <- findExecutable "typescript-language-server"
      case mExe of
        Nothing -> pendingWith "typescript-language-server is not on PATH"
        Just _ -> withSystemTempDirectory "graphos-lsp-port" $ \tmp -> do
          root <- canonicalizePath "test-corpus/lsp-port-calls"
          let files = [ root </> "src" </> f
                      | f <- ["contracts/ports.ts", "db/thing-repository.ts", "services/service.ts"] ]
          appEnv <- tsEnv tmp (Just 0)
          group <- doExtractWithSharedLSP appEnv root "typescript-language-server" files
          exts <- finishLSPPass appEnv (noTotalFallback (const (pure emptyExtraction))) [group]
          let merged = foldl mergeExtractions emptyExtraction exts
              (_, (unknown, _)) = buildGraphWithStats True merged
              nodes = Map.elems (extractionNodes merged)
              edges = Map.elems (extractionEdges merged)
              kindOf n = fmap toText (nodeKind n)
              ports = root </> "src/contracts/ports.ts"
              service = root </> "src/services/service.ts"
              repoId = LSPX.makeNodeId ports "ThingRepository"
          unknown `shouldBe` 0
          length [ () | n <- nodes, kindOf n == Just "Module" ] `shouldBe` 3
          length [ () | e <- edges, edgeRelation e == Contains, edgeSource e == repoId ] `shouldBe` 30
          [ () | e <- edges, edgeRelation e == References
               , edgeSource e == LSPX.makeNodeId service "use07"
               , edgeTarget e == LSPX.makeNodeId ports "findThingNumber07" ]
            `shouldBe` [()]
          isJust (Map.lookup (moduleNodeId service) (extractionNodes merged)) `shouldBe` True

  describe "call hierarchy coverage on the port repro (lsp-call-hierarchy-coverage 2.3)" $ do
    it "gives 60 calls edges from 30 callers and an INFO coverage line with the default cap" $
      withPortRepro Nothing $ \edges logs -> do
        let calls = [ e | e <- edges, edgeRelation e == Calls ]
        length calls `shouldBe` 60
        length (nubOrd (map edgeSource calls)) `shouldBe` 30
        let cov = [ l | l@(_, t) <- logs, "call hierarchy coverage" `T.isInfixOf` t ]
        map fst cov `shouldBe` ["INFO"]
        map snd cov `shouldSatisfy` all (\t -> "0 files cut, 0 symbols not asked" `T.isInfixOf` t)

    it "gives 10 calls edges and a WARN naming call_hierarchy_max_symbols and .ts with a cap of 5" $
      withPortRepro (Just 5) $ \edges logs -> do
        length [ () | e <- edges, edgeRelation e == Calls ] `shouldBe` 10
        let cov = [ l | l@(_, t) <- logs, "call hierarchy coverage" `T.isInfixOf` t ]
        map fst cov `shouldBe` ["WARN"]
        map snd cov `shouldSatisfy` all (\t -> all (`T.isInfixOf` t)
          [ "3 files cut", "77 symbols not asked", "call_hierarchy_max_symbols", "\".ts\"" ])
  where
    -- Build the port repro in LSP mode with the given cap (Nothing: the
    -- @lsp:@ entry has no call_hierarchy_max_symbols key), and hand the
    -- merged edges and the INFO / WARN log lines to the check.
    withPortRepro mCap check = do
      mExe <- findExecutable "typescript-language-server"
      case mExe of
        Nothing -> pendingWith "typescript-language-server is not on PATH"
        Just _ -> withSystemTempDirectory "graphos-lsp-coverage" $ \tmp -> do
          root <- canonicalizePath "test-corpus/lsp-port-calls"
          let files = [ root </> "src" </> f
                      | f <- ["contracts/ports.ts", "db/thing-repository.ts", "services/service.ts"] ]
          logRef <- newIORef []
          appEnv0 <- tsEnv tmp mCap
          let record lvl t = modifyIORef' logRef ((lvl, t) :)
              lp = (loggingPort appEnv0) { lpLogInfo = record ("INFO" :: Text), lpLogWarn = record "WARN" }
              appEnv = appEnv0 { loggingPort = lp }
          group <- doExtractWithSharedLSP appEnv root "typescript-language-server" files
          exts <- finishLSPPass appEnv (noTotalFallback (const (pure emptyExtraction))) [group]
          logs <- reverse <$> readIORef logRef
          mapM_ (\(l, t) -> putStrLn ("    " ++ T.unpack l ++ " " ++ T.unpack t))
            [ x | x@(_, t) <- logs, "call hierarchy coverage" `T.isInfixOf` t ]
          let merged = foldl mergeExtractions emptyExtraction exts
          check (Map.elems (extractionEdges merged)) logs

    -- The production env with an LSP port that serves @.ts@ with
    -- typescript-language-server and the given call_hierarchy_max_symbols
    -- (Nothing: the default of an entry without the key).
    tsEnv tmp mCap = do
      logEnv <- defaultLogEnv LogError
      obsEnv <- initObservability LogError defaultOtelConfig Nothing (tmp </> "debug")
      let base = productionAppEnv logEnv obsEnv
          cfg0 = lspServer "typescript-language-server" ["--stdio"] "typescript"
          cfg = maybe cfg0 (\n -> cfg0 { lspCallHierarchyMaxSymbols = n }) mCap
          ep = (extractionPort base)
            { epFindLSPServer = \ext ->
                pure (if ext == ".ts" then Just ("typescript-language-server", ["--stdio"]) else Nothing)
            , epLSPServerConfig = \ext -> if ext == ".ts" then Just cfg else Nothing
            }
      pure (base { extractionPort = ep })
