{-# LANGUAGE OverloadedStrings #-}
-- | Python @imports@ edges (python-import-resolution): import sites read off
-- a real tree-sitter parse, source roots, absolute and relative resolution,
-- namespace packages over several roots, external modules, the counts and
-- the cache key. The resolution cases run over the fixture tree
-- @tests/fixtures/python-imports@ (see its README); the files are parsed,
-- never run.
module Graphos.Infrastructure.Extract.TreeSitter.PythonImportsSpec (spec) where

import Test.Hspec
import Control.Monad (forM, forM_)
import Data.Aeson (Value(..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import Data.List (sort, isSuffixOf)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Short (toText)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, listDirectory)
import System.FilePath ((</>), takeDirectory, takeExtension)
import System.IO.Temp (withSystemTempDirectory)

import Graphos.Domain.Types
import Graphos.Domain.Config (ResolveConfig(..), ResolveKind(..), defaultOtelConfig)
import Graphos.Domain.Community.Bunch (FileMDG, foldToFileMDG, mdgEdgeCount, mdgFileCount)
import Graphos.Domain.Community.MQ (Weighting(..))
import Graphos.Domain.Extraction (ImportContext(..), emptyImportContext)
import Graphos.Domain.Graph (buildGraph, mergeExtractions)
import Graphos.Infrastructure.Extract.TreeSitter.Core (TSNodeInfo, parseWithGrammar, mkSourceFile, defaultTruncationBudget)
import Graphos.Infrastructure.Extract.TreeSitter.Convert (tsNodesToExtraction)
import Graphos.Infrastructure.Extract.TreeSitter.Imports
import Graphos.Infrastructure.FileSystem.Cache (saveCachedFingerprinted)
import Graphos.Infrastructure.Logging (LogLevel(..))
import Graphos.Infrastructure.Observability.SDK (initObservability, ObservabilityEnv(..))
import Graphos.Infrastructure.Wiring (getGrammarPtr, productionAppEnvWithConfig)
import Graphos.UseCase.AppEnv (AppEnv(..))
import Graphos.UseCase.Extract.Core
  ( extractAll, extractionConfigFingerprint, fileCacheFingerprint, importAwareFingerprint )
import Graphos.UseCase.Port.ExtractionPort (ExtractionPort(..))

-- ───────────────────────────────────────────────
-- Helpers
-- ───────────────────────────────────────────────

fixture :: FilePath
fixture = "tests/fixtures/python-imports"

fx :: FilePath -> FilePath
fx = (fixture </>)

parsePython :: BS.ByteString -> IO [TSNodeInfo]
parsePython src = case getGrammarPtr "python" of
  Nothing -> fail "no python grammar"
  Just lang -> parseWithGrammar lang src >>= maybe (fail "parse failed") pure

-- | Import sites of a snippet: (module, level, names, deferred).
sitesOf :: Text -> IO [(Text, Int, [Text], Bool)]
sitesOf src = do
  ts <- parsePython (TE.encodeUtf8 src)
  pure [ (siteSpec s, siteLevel s, siteNames s, siteDeferred s) | s <- collectImportSites LangPython ts ]

-- | Every file below a directory, in the path form the pipeline uses.
listTree :: FilePath -> IO [FilePath]
listTree dir = do
  entries <- sort <$> listDirectory dir
  fmap concat $ forM entries $ \e -> do
    let p = dir </> e
    isDir <- doesDirectoryExist p
    if isDir then listTree p else pure [p]

fixtureFiles :: IO [FilePath]
fixtureFiles = listTree fixture

fixtureContext :: IO ImportContext
fixtureContext = do
  files <- fixtureFiles
  roots <- discoverPythonRoots fixture files
  pure (ImportContext roots False)

-- | Extraction of one Python file at function granularity, import edges
-- included: the path the production extraction port takes.
extractPy :: ImportContext -> FilePath -> IO Extraction
extractPy ctx path = do
  ts <- BS.readFile path >>= parsePython
  withImportEdges ctx "python" path ts
    (tsNodesToExtraction (mkSourceFile path "") GranularityFunction defaultTruncationBudget ts)

importEdges :: Extraction -> [Edge]
importEdges ex = [ e | e <- Map.elems (extractionEdges ex), edgeRelation e == Imports ]

-- | (target source_file, metadata) of every imports edge.
importTargets :: Extraction -> [(Text, Value)]
importTargets ex =
  sort [ (toText (nodeSourceFile n), maybe Null id (edgeExtra e))
       | e <- importEdges ex
       , Just n <- [Map.lookup (edgeTarget e) (extractionNodes ex)] ]

targetFiles :: Extraction -> [Text]
targetFiles = map fst . importTargets

extraField :: Text -> Value -> Maybe Value
extraField k (Object o) = KM.lookup (Key.fromText k) o
extraField _ _ = Nothing

metaOf :: Text -> Extraction -> Maybe Value
metaOf target ex = lookup target (importTargets ex)

importNodes :: Extraction -> [Node]
importNodes ex = [ n | n <- Map.elems (extractionNodes ex), fmap toText (nodeKind n) == Just "Import" ]

-- | The module node id the extraction of a file emits.
moduleIdOf :: FilePath -> IO NodeId
moduleIdOf path = do
  ex <- extractPy emptyImportContext path
  case [ nodeId n | n <- Map.elems (extractionNodes ex)
                  , fmap toText (nodeKind n) == Just "Module"
                  , nodeLineStart n /= Nothing
                  , toText (nodeSourceFile n) == T.pack path ] of
    (i : _) -> pure i
    [] -> fail ("no module node for " ++ path)

t :: FilePath -> Text
t = T.pack

writeTree :: FilePath -> [(FilePath, Text)] -> IO ()
writeTree root = mapM_ $ \(rel, body) -> do
  let p = root </> rel
  createDirectoryIfMissing True (takeDirectory p)
  BS.writeFile p (TE.encodeUtf8 body)

-- | Production app env with logging silenced.
quietAppEnv :: FilePath -> GraphosConfig -> IO AppEnv
quietAppEnv tracesDir gcfg = do
  obsEnv <- initObservability LogError defaultOtelConfig Nothing tracesDir
  pure (productionAppEnvWithConfig (otelLogEnv obsEnv) obsEnv gcfg)

fixtureDetection :: [FilePath] -> Detection
fixtureDetection files = Detection
  { detectionTotalFiles = length files
  , detectionTotalWords = 0
  , detectionNeedsGraph = True
  , detectionWarning = Nothing
  , detectionFiles = Map.singleton CodeFiles [ f | f <- files, takeExtension f == ".py" ]
  , detectionClassification = Map.empty
  , detectionExclusions = emptyExclusionCounts
  }

fixtureConfig :: FilePath -> GraphosConfig -> Bool -> PipelineConfig
fixtureConfig out gcfg fresh = defaultConfig
  { cfgInputPath = fixture
  , cfgOutputDir = out
  , cfgGraphosConfig = gcfg
  , cfgFresh = fresh
  , cfgThreads = 1
  , cfgNoViz = True
  }

engine :: FilePath
engine = fx "dist-a/ns/core/engine.py"

-- ───────────────────────────────────────────────
-- Spec
-- ───────────────────────────────────────────────

spec :: Spec
spec = describe "Python imports (python-import-resolution)" $ do
  describe "Python import sites" $ do
    it "Plain and aliased imports" $
      sitesOf "import os\nimport a.b.c as abc\nfrom a.b import c as d, e\n"
        `shouldReturn` [("os", 0, [], False), ("a.b.c", 0, [], False), ("a.b", 0, ["c", "e"], False)]

    it "one site per module of an import statement, star imports marked" $ do
      ts <- parsePython "import a, b.c as x\nfrom m import *\nfrom m import (p,\n  q)\n"
      [ (siteSpec s, siteStar s, siteNames s, siteLine s) | s <- collectImportSites LangPython ts ]
        `shouldBe` [("a", False, [], 1), ("b.c", False, [], 1), ("m", True, [], 2), ("m", False, ["p", "q"], 3)]

    it "Relative imports keep their level" $
      sitesOf "from . import x\nfrom .. import y\nfrom ..pkg.mod import z\nfrom ... import w\n"
        `shouldReturn` [("", 1, ["x"], False), ("", 2, ["y"], False), ("pkg.mod", 2, ["z"], False), ("", 3, ["w"], False)]

    it "Imports inside a function and under TYPE_CHECKING" $
      sitesOf (T.unlines
        [ "import a.b", "from typing import TYPE_CHECKING", "try:", "    import x.y", "except ImportError:", "    pass"
        , "def f():", "    import c.d", "if TYPE_CHECKING:", "    import e.f", "else:", "    import g.h"
        , "if typing.TYPE_CHECKING:", "    import i.j", "class K:", "    import k.l" ])
        `shouldReturn`
          [ ("a.b", 0, [], False), ("typing", 0, ["TYPE_CHECKING"], False), ("x.y", 0, [], False)
          , ("c.d", 0, [], True), ("e.f", 0, [], True), ("g.h", 0, [], False)
          , ("i.j", 0, [], True), ("k.l", 0, [], False) ]

    it "A docstring that mentions an import" $
      sitesOf "\"\"\"Usage:\n\nfrom langgraph.graph import StateGraph\n\"\"\"\nx = 'import os'\nfrom __future__ import annotations\n"
        `shouldReturn` []

  describe "Python source roots" $ do
    it "A project file marks a root; a namespace package inside it adds none" $ do
      ctx <- fixtureContext
      icPythonRoots ctx `shouldContain` [fx "dist-a", fx "dist-b"]
      -- ns/core is a chain of __init__.py directories whose parent, ns, is a
      -- namespace package of dist-a: not a root of its own
      icPythonRoots ctx `shouldNotContain` [fx "dist-a/ns"]
      icPythonRoots ctx `shouldNotContain` [fx "dist-b/ns"]

    it "A src layout" $ do
      ctx <- fixtureContext
      icPythonRoots ctx `shouldContain` [fx "srcproj", fx "srcproj/src"]
      ex <- extractPy ctx (fx "srcproj/cli.py")
      targetFiles ex `shouldBe` [t (fx "srcproj/src/app/__init__.py"), t (fx "srcproj/src/app/main.py")]

    it "A package chain with no project file" $ do
      ctx <- fixtureContext
      icPythonRoots ctx `shouldBe` sort (map fx ["dist-a", "dist-b", "srcproj", "srcproj/src", "tools"])
      ex <- extractPy ctx (fx "tools/pkg/sub/mod.py")
      -- `from pkg.sub import helper`: the submodule; `from pkg import sub`: the subpackage
      targetFiles ex `shouldBe` [t (fx "tools/pkg/sub/__init__.py"), t (fx "tools/pkg/sub/helper.py")]

    it "orders the roots of one file nearest first, then by path" $ do
      ctx <- fixtureContext
      rs <- pythonRootsFor ctx (fx "srcproj/src/app/main.py")
      rs `shouldBe` map fx ["srcproj/src", "srcproj", "dist-a", "dist-b", "tools"]

    it "A directory of scripts: the importing file's own directory comes first" $
      withSystemTempDirectory "graphos-pyimports" $ \tmp -> do
        writeTree tmp
          [ ("one.py", "def b():\n    return 1\n"), ("two.py", "from one import b\nimport json\n") ]
        roots <- discoverPythonRoots tmp [tmp </> "one.py", tmp </> "two.py"]
        roots `shouldBe` []
        ex <- extractPy (ImportContext roots False) (tmp </> "two.py")
        targetFiles ex `shouldBe` sort ["external:json", t (tmp </> "one.py")]

    it "A namespace package directory is no script directory" $
      withSystemTempDirectory "graphos-pyimports" $ \tmp -> do
        writeTree tmp
          [ ("proj/pyproject.toml", "[project]\nname = \"proj\"\n")
          , ("proj/lgx/types.py", "X = 1\n")
          , ("proj/lgx/run.py", "import types\nfrom lgx.types import X\n") ]
        let files = [tmp </> "proj/lgx/types.py", tmp </> "proj/lgx/run.py"]
        roots <- discoverPythonRoots tmp files
        roots `shouldBe` [tmp </> "proj"]
        ex <- extractPy (ImportContext roots False) (tmp </> "proj/lgx/run.py")
        -- `import types` is the standard library, not lgx/types.py
        targetFiles ex `shouldBe` sort ["external:types", t (tmp </> "proj/lgx/types.py")]
        (metaOf (t (tmp </> "proj/lgx/types.py")) ex >>= extraField "sites") `shouldBe` Just (Number 1)

    it "Configured roots replace discovery" $ withSystemTempDirectory "graphos-pyimports" $ \tmp -> do
      let gcfg = defaultGraphosConfig
            { gcResolve = Map.singleton ".py" (ResolveConfig ResolvePackage ["dist-b"] Nothing) }
      appEnv <- quietAppEnv (tmp </> "traces") gcfg
      files <- fixtureFiles
      ctx <- epImportContext (extractionPort appEnv) (fixtureConfig tmp gcfg True) files
      ctx `shouldBe` ImportContext [fx "dist-b"] True
      ex <- extractPy ctx engine
      -- dist-a is no root any more: ns.core.* is unresolved, ns.extra.* still resolves
      targetFiles ex `shouldSatisfy` all (\f -> not (fx "dist-a/ns/core/util.py" `isSuffixOf` T.unpack f))
      targetFiles ex `shouldContain` [t (fx "dist-b/ns/extra/plugin.py")]

    it "a corpus with no Python file gets the empty context" $ withSystemTempDirectory "graphos-pyimports" $ \tmp -> do
      appEnv <- quietAppEnv (tmp </> "traces") defaultGraphosConfig
      ctx <- epImportContext (extractionPort appEnv) (fixtureConfig tmp defaultGraphosConfig True) ["a.ts", "b.go"]
      ctx `shouldBe` emptyImportContext

  describe "Python absolute import resolution" $ do
    it "A module file, a package __init__, a name that is a submodule or defined in the package" $ do
      ctx <- fixtureContext
      ex <- extractPy ctx engine
      targetFiles ex `shouldBe` sort
        [ "external:os", "external:pydantic", "external:typing"
        , t (fx "dist-a/ns/core/__init__.py")      -- from . import VERSION; import ns.core.missing (prefix)
        , t (fx "dist-a/ns/core/sub/leaf.py")
        , t (fx "dist-a/ns/core/types.py")
        , t (fx "dist-a/ns/core/util.py")
        , t (fx "dist-b/ns/extra/__init__.py")     -- from ns.extra import REGISTRY
        , t (fx "dist-b/ns/extra/plugin.py")       -- from ns.extra.plugin import Plugin; from ns.extra import plugin
        , t (fx "dist-b/ns/extra/registry.py")
        ]

    it "the edge target is the module node the target file's extraction emits" $ do
      ctx <- fixtureContext
      ex <- extractPy ctx engine
      utilId <- moduleIdOf (fx "dist-a/ns/core/util.py")
      initId <- moduleIdOf (fx "dist-b/ns/extra/__init__.py")
      map edgeTarget (importEdges ex) `shouldContain` [utilId]
      map edgeTarget (importEdges ex) `shouldContain` [initId]
      engineId <- moduleIdOf engine
      map edgeSource (importEdges ex) `shouldSatisfy` all (== engineId)

    it "Several sites, one edge" $ do
      ctx <- fixtureContext
      ex <- extractPy ctx engine
      let typesMeta = metaOf (t (fx "dist-a/ns/core/types.py")) ex
      -- under TYPE_CHECKING, in a function and in a method
      (typesMeta >>= extraField "sites") `shouldBe` Just (Number 3)
      (typesMeta >>= extraField "deferred") `shouldBe` Just (Bool True)
      (metaOf "external:os" ex >>= extraField "sites") `shouldBe` Just (Number 2)
      (metaOf "external:os" ex >>= extraField "deferred") `shouldBe` Just (Bool False)
      (metaOf (t (fx "dist-b/ns/extra/plugin.py")) ex >>= extraField "sites") `shouldBe` Just (Number 2)
      length (importEdges ex) `shouldBe` length (importTargets ex)

  describe "Python relative import resolution" $ do
    it "A sibling module, a module of the parent package, a name of the package itself" $ do
      ctx <- fixtureContext
      leaf <- extractPy ctx (fx "dist-a/ns/core/sub/leaf.py")
      -- from ..util import helper; from ... import core (ns is a namespace package)
      targetFiles leaf `shouldBe` [t (fx "dist-a/ns/core/__init__.py"), t (fx "dist-a/ns/core/util.py")]
      reg <- extractPy ctx (fx "dist-b/ns/extra/registry.py")
      -- from .plugin import *, and ns.core.util from the other distribution
      targetFiles reg `shouldBe` [t (fx "dist-a/ns/core/util.py"), t (fx "dist-b/ns/extra/plugin.py")]

    it "Above the top: no edge, no node, counted" $ do
      ctx <- fixtureContext
      ex <- extractPy ctx engine
      -- `from ... import above` and `import ns.nothing` (ns is held, nothing resolves)
      [ toText (nodeSourceFile n) | n <- Map.elems (extractionNodes ex) ]
        `shouldSatisfy` all (\f -> not ("above" `T.isInfixOf` f || "nothing" `T.isInfixOf` f))
      pythonImportCounts ex `shouldBe` (11, 4, 2)
      src <- T.lines . TE.decodeUtf8 <$> BS.readFile engine
      let lineOf needle = [ i | (i, l) <- zip [1 :: Int ..] src, l == needle ]
          importLines = [ l | n <- importNodes ex, Just l <- [nodeLineStart n] ]
      importLines `shouldSatisfy` all (`notElem` (lineOf "from ... import above" ++ lineOf "import ns.nothing"))
      importLines `shouldSatisfy` (\ls -> all (`elem` ls) (lineOf "import os" ++ lineOf "from . import util"))

  describe "Python namespace packages across roots" $ do
    it "One package name, two distributions" $ do
      ctx <- fixtureContext
      ex <- extractPy ctx engine
      targetFiles ex `shouldContain` [t (fx "dist-b/ns/extra/plugin.py")]
      reg <- extractPy ctx (fx "dist-b/ns/extra/registry.py")
      targetFiles reg `shouldContain` [t (fx "dist-a/ns/core/util.py")]

  describe "Python external modules" $
    around (withSystemTempDirectory "graphos-pyimports") $ do
      it "A standard library module and a package; they add no file pair" $ \tmp -> do
        let files = [ ("app/m" ++ show i ++ ".py", "import os.path\n") | i <- [1 .. 12 :: Int] ]
                 ++ [ ("app/p" ++ show i ++ ".py", "from pydantic.fields import Field\n") | i <- [1 .. 5 :: Int] ]
        writeTree tmp (("pyproject.toml", "[project]\nname = \"app\"\n") : files)
        let paths = map ((tmp </>) . fst) files
        roots <- discoverPythonRoots tmp paths
        exs <- mapM (extractPy (ImportContext roots False)) paths
        let merged = foldl mergeExtractions emptyExtraction exs
            externals = [ n | n <- Map.elems (extractionNodes merged), fmap toText (nodeKind n) == Just "External" ]
            incoming sf = length [ () | e <- importEdges merged
                                      , Just n <- [Map.lookup (edgeTarget e) (extractionNodes merged)]
                                      , toText (nodeSourceFile n) == sf ]
        sort (map (toText . nodeSourceFile) externals) `shouldBe` ["external:os", "external:pydantic"]
        incoming "external:os" `shouldBe` 12
        incoming "external:pydantic" `shouldBe` 5
        let mdg = foldToFileMDG UnitWeights (buildGraph True merged) :: FileMDG
        mdgEdgeCount mdg `shouldBe` 0

  describe "Python participates in cross-file connectivity" $ do
    it "The counts add up, and the build sees the edges end to end" $ withSystemTempDirectory "graphos-pyimports" $ \tmp -> do
      files <- fixtureFiles
      appEnv <- quietAppEnv (tmp </> "traces") defaultGraphosConfig
      ex <- extractAll appEnv (fixtureConfig tmp defaultGraphosConfig True) (fixtureDetection files) Nothing
      let (repo, external, unresolved) = pythonImportCounts ex
          pyFiles = [ f | f <- files, takeExtension f == ".py" ]
      -- engine 11/4/2, leaf 2/0/0, registry 2/0/0, main 1/0/0, cli 2/0/0, mod 2/0/0
      (repo, external, unresolved) `shouldBe` (20, 4, 2)
      let byId = extractionNodes ex
          sf i = toText . nodeSourceFile <$> Map.lookup i byId
          pairs = [ (s, d) | e <- importEdges ex, Just s <- [sf (edgeSource e)], Just d <- [sf (edgeTarget e)]
                           , s /= d, not ("external:" `T.isPrefixOf` d) ]
      pairs `shouldContain` [(t engine, t (fx "dist-b/ns/extra/plugin.py"))]
      length pairs `shouldBe` 16
      -- every placeholder merged into the real module node
      [ n | n <- Map.elems byId, fmap toText (nodeKind n) == Just "Module", nodeLineStart n == Nothing ]
        `shouldBe` []
      -- no orphan Import node: every Python file with an Import node has an imports edge
      forM_ pyFiles $ \f -> do
        let imps = [ n | n <- importNodes ex, toText (nodeSourceFile n) == t f ]
            outs = [ e | e <- importEdges ex, sf (edgeSource e) == Just (t f) ]
        (null imps || not (null outs)) `shouldBe` True
      let mdg = foldToFileMDG UnitWeights (buildGraph True ex)
      mdgFileCount mdg `shouldSatisfy` (> 0)
      mdgEdgeCount mdg `shouldSatisfy` (> 0)

  describe "Cached Python extractions are refreshed" $ do
    it "Incremental update over an old cache" $ withSystemTempDirectory "graphos-pyimports" $ \tmp -> do
      files <- fixtureFiles
      appEnv <- quietAppEnv (tmp </> "traces") defaultGraphosConfig
      let config = fixtureConfig tmp defaultGraphosConfig False
      fp <- extractionConfigFingerprint config
      -- what a build without Python import resolution cached for engine.py:
      -- its extraction with no imports edge, under the old key
      oldTs <- BS.readFile engine >>= parsePython
      let oldEx = tsNodesToExtraction (mkSourceFile engine "") GranularityFunction defaultTruncationBudget oldTs
      importEdges oldEx `shouldBe` []
      saveCachedFingerprinted (fileCacheFingerprint fp engine) engine oldEx tmp
      ex <- extractAll appEnv config (fixtureDetection files) Nothing
      [ e | e <- importEdges ex, fmap (toText . nodeSourceFile) (Map.lookup (edgeSource e) (extractionNodes ex)) == Just (t engine) ]
        `shouldSatisfy` (not . null)
      -- the second build is served from the new entries and keeps the edges
      ex2 <- extractAll appEnv config (fixtureDetection files) Nothing
      pythonImportCounts ex2 `shouldBe` pythonImportCounts ex

    it "only a Python file's cache key carries the resolver and the roots" $ do
      ctx <- fixtureContext
      importAwareFingerprint ctx "cfg" "a/x.ts" `shouldBe` fileCacheFingerprint "cfg" "a/x.ts"
      importAwareFingerprint ctx "cfg" "a/x.py" `shouldNotBe` fileCacheFingerprint "cfg" "a/x.py"
      importAwareFingerprint ctx "cfg" "a/x.py"
        `shouldNotBe` importAwareFingerprint (ctx { icPythonRoots = ["other"] }) "cfg" "a/x.py"
