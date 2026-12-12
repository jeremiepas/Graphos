{-# LANGUAGE OverloadedStrings #-}
-- | haskell-call-edges: @calls@ edges between Haskell function declarations,
-- inferred from declaration bodies (D1–D5).
--
-- Same-file behaviour is checked on inline snippets; cross-file behaviour on
-- @test-corpus/haskell-calls/@:
--
--   * @App.main@ names @loadConfig@ (imported from @Config@), @S.get@
--     (@import qualified Kv.Store as S@) and @when@ (@Control.Monad@,
--     outside the corpus); @App@ also imports @Cache@, which declares @get@
--     too;
--   * @Ambiguous.run@ names @get@ with @Kv.Store@ and @Cache@ both imported
--     unqualified;
--   * @Kv.Store.put@ names @get@ of its own file.
--
-- @Kv/Store.hs@ sits in its own directory: two files of one directory that
-- declare the same name share a node id (design M3), which would merge the
-- two @get@ nodes.
module Graphos.UseCase.Extract.HaskellCallsSpec (spec) where

import Test.Hspec
import qualified Data.Aeson as Aeson
import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Short (toText)
import System.FilePath ((</>))

import qualified Data.Text.Encoding as TE

import Graphos.Domain.Graph (gNodes, gEdges)
import Graphos.Domain.Graph.Core (mergeExtractions)
import Graphos.Infrastructure.Extract.TreeSitter.Convert (tsNodesToExtraction)
import Graphos.Infrastructure.Extract.TreeSitter.Core (parseWithGrammar, mkSourceFile, defaultTruncationBudget)
import Graphos.Infrastructure.Wiring (getGrammarPtr)
import Graphos.UseCase.Build (buildGraphFromExtractions)
import Graphos.UseCase.Pipeline.Core (resolveCorpus)
import Graphos.UseCase.Pipeline.Incremental (incrementalCorpus)
import Graphos.Domain.Types
import Graphos.UseCase.CallResolution (CallResolutionStats(..), resolvePendingCalls)
import Graphos.UseCase.Extract.Haskell

fixtureDir :: FilePath
fixtureDir = "test-corpus/haskell-calls"

fixtureFiles :: [FilePath]
fixtureFiles = ["Ambiguous.hs", "App.hs", "Cache.hs", "Config.hs", "Kv/Store.hs"]

-- | Same-file extraction of an inline snippet (no import resolves).
snippet :: String -> Extraction
snippet src =
  let fp = "src/A.hs"
      nodes = haskellStubNodesWith fp src (map (const Nothing) (parseHaskellImports src))
      (calls, pcs) = haskellCallsWith fp src (map (const Nothing) (parseHaskellImports src))
  in (extractionFromLists nodes (haskellStubEdges fp nodes ++ calls)) { extractionPendingCalls = pcs }

-- | @(caller label, callee label)@ of the @calls@ edges, one row per edge.
callPairs :: Extraction -> [(Text, Text)]
callPairs ex = sort
  [ (labelOf (edgeSource e), labelOf (edgeTarget e))
  | e <- Map.elems (extractionEdges ex), edgeRelation e == Calls ]
  where
    labelOf nid = maybe nid (toText . nodeLabel) (Map.lookup nid (extractionNodes ex))

-- | @(caller label, callee label, callee source file)@ of the @calls@ edges.
callTargets :: Extraction -> [(Text, Text, Text)]
callTargets ex = sort
  [ (lbl (edgeSource e), lbl (edgeTarget e), file (edgeTarget e))
  | e <- Map.elems (extractionEdges ex), edgeRelation e == Calls ]
  where
    lbl nid = maybe nid (toText . nodeLabel) (Map.lookup nid (extractionNodes ex))
    file nid = maybe "" (toText . nodeSourceFile) (Map.lookup nid (extractionNodes ex))

-- | The fixture extracted file by file and merged, as the pipeline does.
fixtureMerged :: IO Extraction
fixtureMerged = do
  exs <- mapM (extractHaskellStub . (fixtureDir </>)) fixtureFiles
  pure (foldl mergeExtractions emptyExtraction exs)

-- | The fixture after the build-stage resolution of its pending calls.
fixtureResolved :: IO (Extraction, CallResolutionStats)
fixtureResolved = resolvePendingCalls <$> fixtureMerged

tok :: String -> BodyToken
tok = BodyToken Nothing

spec :: Spec
spec = describe "haskell-call-edges" $ do

  describe "body tokens (D1)" $ do
    it "keeps lower-case identifiers with their qualifier and drops constructors" $
      bodyTokens ["  x <- T.pack (Map.lookup k m) >>= Just . go"]
        `shouldBe` [ tok "x", BodyToken (Just "T") "pack", BodyToken (Just "Map") "lookup"
                   , tok "k", tok "m", tok "go" ]

    it "drops line comments, block comments and pragmas" $
      bodyTokens [ "  a -- see helper", "  {- helper {- nested -} helper -} b", "  {-# INLINE c #-} d" ]
        `shouldBe` [tok "a", tok "b", tok "d"]

    it "drops string and character literals, escapes included" $
      bodyTokens [ "  f \"helper \\\" helper\" 'h' '\\'' g" ]
        `shouldBe` [tok "f", tok "g"]

    it "keeps an operator line, not a comment, for --> and |--" $
      bodyTokens [ "  a --> b", "  c |-- d" ] `shouldBe` [tok "a", tok "b", tok "c", tok "d"]

    it "keeps primes and underscores, drops numbers, keywords and wildcards" $
      bodyTokens [ "  let go' _ = 0x1F + 1.5e3 + x_1 in case y of _ -> go'" ]
        `shouldBe` [tok "go'", tok "x_1", tok "y", tok "go'"]

    it "drops qualified operators and constructors" $
      bodyTokens [ "  a M.<> Data.Map.Map b" ] `shouldBe` [tok "a", tok "b"]

    it "a body is the declaration's lines after its type signature" $ do
      let src = unlines
            [ "connect :: helper", "        -> Int", "connect h = go h", "  where go = id" ]
      [ (hdName d, map btName ts) | (d, ts) <- parseHaskellDeclBodies src ]
        `shouldBe` [("connect", ["connect", "h", "go", "h", "go", "id"])]

  describe "same-file call edges (D2)" $ do
    it "emits a call inside the same file, and none backwards" $
      callPairs (snippet (unlines [ "helper x = x * 2", "verdict x = helper x + 42" ]))
        `shouldBe` [("verdict", "helper")]

    it "gives one edge for repeated calls" $ do
      let ex = snippet (unlines [ "step = 1", "run = do", "  step", "  step", "  step" ])
      callPairs ex `shouldBe` [("run", "step")]
      length [ e | e <- Map.elems (extractionEdges ex), edgeRelation e == Calls ] `shouldBe` 1

    it "gives no self edge for recursion" $
      callPairs (snippet (unlines [ "loop :: Int -> Int", "loop 0 = 0", "loop n = loop (n - 1)" ]))
        `shouldBe` []

    it "ignores a name in a comment or a string" $
      callPairs (snippet (unlines
        [ "helper = 1", "report :: String", "report = \"helper\" -- see helper", "  {- helper -}" ]))
        `shouldBe` []

    it "ignores the type signature: no edge leaves size" $ do
      let ex = snippet (unlines
            [ "data Mode = Auto | Manual", "helper = 1", "size :: Mode -> helper -> Int", "size _ _ = 3" ])
      [ s | (s, _) <- callPairs ex, s == "size" ] `shouldBe` []

    it "does not look up type, class or constructor names" $
      callPairs (snippet (unlines
        [ "data Mode = Auto", "class Shape a where", "auto = Auto", "pick :: Mode", "pick = Auto" ]))
        `shouldBe` []

    it "edges carry confidence 0.8 and the tree-sitter call edge id scheme" $ do
      let es = [ e | e <- Map.elems (extractionEdges (snippet "helper = 1\nverdict = helper\n"))
                   , edgeRelation e == Calls ]
      map edgeConfidence es `shouldBe` [Confidence 0.8]
      map (\e -> edgeId e == EdgeId (edgeSource e <> "->call:" <> edgeTarget e)) es `shouldBe` [True]

    it "names no record for a name the file declares" $
      extractionPendingCalls (snippet "helper = 1\nverdict = helper\n") `shouldBe` []

  describe "imports (D4)" $ do
    it "parses qualification, alias, import and hiding lists" $
      map (\i -> (hiModule i, hiQualified i, hiAlias i, hiList i, hiHiding i))
          (parseHaskellImportDecls (unlines
            [ "module M where"
            , "import qualified Data.Map.Strict as Map"
            , "import Data.List (sortOn, nub)"
            , "import Prelude hiding (lookup)"
            , "import Store qualified as S"
            , "import {-# SOURCE #-} Cache"
            , "import Data.Text (Text, pack)"
            , "import Graphos.Types"
            , "  ( Node(..)"
            , "  , Edge (edgeId, edgeSource)  -- comment"
            , "  , mkNode"
            , "  )"
            , "f = 1" ]))
        `shouldBe`
          [ ("Data.Map.Strict", True, Just "Map", Nothing, [])
          , ("Data.List", False, Nothing, Just ["sortOn", "nub"], [])
          , ("Prelude", False, Nothing, Nothing, ["lookup"])
          , ("Store", True, Just "S", Nothing, [])
          , ("Cache", False, Nothing, Nothing, [])
          , ("Data.Text", False, Nothing, Just ["pack"], [])
          , ("Graphos.Types", False, Nothing, Just ["edgeId", "edgeSource", "mkNode"], [])
          ]

    it "keeps the module-name list of the import edges" $ do
      src <- readFile (fixtureDir </> "App.hs")
      parseHaskellImports src `shouldBe` ["Control.Monad", "Config", "Kv.Store", "Cache"]
      map hiModule (parseHaskellImportDecls src) `shouldBe` parseHaskellImports src

    it "keeps the import edges of the fixture" $ do
      let fp = fixtureDir </> "App.hs"
      src <- readFile fp
      nodes <- haskellStubNodesIO fp src
      ex <- extractHaskellStub fp
      let importEdges e = [ x | x <- Map.elems (extractionEdges e), edgeRelation x == Imports ]
      importEdges ex `shouldBe` importEdges (extractionFromLists nodes (haskellStubEdges fp nodes))
      length (importEdges ex) `shouldBe` 4

    it "honours an import list and a hiding list" $ do
      let src = unlines
            [ "module A where", "import Store (put)", "import Cache hiding (get)"
            , "run = get 1 + put 2" ]
          (_, pcs) = haskellCallsWith "src/A.hs" src [Just "src/Store.hs", Just "src/Cache.hs"]
      sort [ (pcCallee pc, pcCandidates pc) | pc <- pcs ]
        `shouldBe` [ ("put", ["mod_Store", "mod_Cache"]) ]

    it "looks a qualified name up only in the module imported under that name" $ do
      let src = unlines
            [ "module A where", "import qualified Store as S", "import Cache", "import qualified Config"
            , "run = S.get 1 + Config.loadConfig + get 2" ]
          (_, pcs) = haskellCallsWith "src/A.hs" src [Just "src/Store.hs", Just "src/Cache.hs", Just "src/Config.hs"]
      sort [ (pcCallee pc, pcCandidates pc) | pc <- pcs ]
        `shouldBe` [ ("get", ["mod_Cache"]), ("get", ["mod_Store"]), ("loadConfig", ["mod_Config"]) ]

  describe "pending call records (D3)" $ do
    it "the records of App.hs name every candidate module of each name" $ do
      ex <- extractHaskellStub (fixtureDir </> "App.hs")
      sort [ (pcCallee pc, pcImportTarget pc, pcCandidates pc) | pc <- extractionPendingCalls ex ]
        `shouldBe` sort
          ( ("get", "mod_Kv.Store", ["mod_Kv.Store"])
          : [ (n, "mod_Config", ["mod_Config", "mod_Cache"])
            | n <- ["cfg", "loadConfig", "null", "print", "pure", "when"] ] )
      Set.fromList (map pcCaller (extractionPendingCalls ex)) `shouldSatisfy` ((== 1) . Set.size)

    it "round-trip through JSON with their candidates" $ do
      ex <- extractHaskellStub (fixtureDir </> "App.hs")
      extractionPendingCalls ex `shouldNotBe` []
      mapM_ (\pc -> Aeson.decode (Aeson.encode pc) `shouldBe` Just pc) (extractionPendingCalls ex)

  describe "cross-file call edges in the build stage (D3, D4)" $ do
    it "ends an unqualified imported call on the function of the imported file" $ do
      (ex, _) <- fixtureResolved
      callTargets ex `shouldSatisfy` elem ("main", "loadConfig", T.pack (fixtureDir </> "Config.hs"))

    it "resolves a qualified use only through its alias" $ do
      (ex, _) <- fixtureResolved
      [ f | (c, n, f) <- callTargets ex, c == "main", n == "get" ]
        `shouldBe` [T.pack (fixtureDir </> "Kv/Store.hs")]

    it "emits no edge for a name two imported modules define" $ do
      (ex, _) <- fixtureResolved
      [ r | r@(c, _, _) <- callTargets ex, c == "run" ] `shouldBe` []

    it "emits no edge for a name of a module outside the corpus" $ do
      (ex, _) <- fixtureResolved
      sort [ n | (c, n, _) <- callTargets ex, c == "main" ] `shouldBe` ["get", "loadConfig"]

    it "keeps same-file edges and consumes the records" $ do
      (ex, stats) <- fixtureResolved
      callTargets ex `shouldSatisfy` elem ("put", "get", T.pack (fixtureDir </> "Kv/Store.hs"))
      extractionPendingCalls ex `shouldBe` []
      crsInferred stats `shouldBe` 2
      length (callTargets ex) `shouldBe` 3

    it "counts no tree-sitter record on a Haskell-only corpus" $ do
      (_, stats) <- fixtureResolved
      (crsResolved stats, crsKept stats) `shouldBe` (0, 0)

  describe "regressions: tree-sitter records, legacy JSON, incremental builds" $ do
    it "leaves the tree-sitter outcome of a mixed corpus unchanged" $ do
      ts <- tsFixture
      hs <- fixtureMerged
      extractionPendingCalls ts `shouldNotBe` []
      -- The TS fixture keeps one module edge: `Missing` is re-exported.
      let (tsAlone, tsStats) = resolvePendingCalls ts
          (mixed, mixedStats) = resolvePendingCalls (mergeExtractions ts hs)
          tsFiles = Set.fromList (map (toText . nodeSourceFile) (Map.elems (extractionNodes ts)))
          tsCalls ex = Set.fromList
            [ (edgeId e, edgeTarget e, edgeConfidence e)
            | e <- Map.elems (extractionEdges ex), edgeRelation e == Calls
            , Just n <- [Map.lookup (edgeSource e) (extractionNodes ex)]
            , toText (nodeSourceFile n) `Set.member` tsFiles ]
      tsCalls mixed `shouldBe` tsCalls tsAlone
      Set.size (tsCalls tsAlone) `shouldBe` 2
      (crsResolved mixedStats, crsKept mixedStats) `shouldBe` (crsResolved tsStats, crsKept tsStats)
      (crsResolved tsStats, crsKept tsStats) `shouldBe` (1, 1)
      crsInferred mixedStats `shouldBe` 2

    it "decodes a record written before the candidate list (no `candidates` key)" $ do
      Aeson.decode "{\"caller\":\"c\",\"target\":\"mod_M\",\"callee\":\"f\"}"
        `shouldBe` Just (PendingCall "c" "mod_M" "f" [] Nothing ScopeImport)
      Aeson.encode (PendingCall "c" "mod_M" "f" [] Nothing ScopeImport)
        `shouldBe` "{\"callee\":\"f\",\"caller\":\"c\",\"target\":\"mod_M\"}"

    it "gives the same calls through incrementalCorpus + resolveCorpus, whichever file changed" $ do
      full <- fullGraph
      mapM_ (\changed -> do
                new <- extractHaskellStub (fixtureDir </> changed)
                let file = T.pack (fixtureDir </> changed)
                    removed = Set.fromList
                      [ nodeId n | n <- Map.elems (gNodes full), toText (nodeSourceFile n) == file ]
                    (resolved, _, _) = resolveCorpus [] (incrementalCorpus removed (Just full) new)
                    g = buildGraphFromExtractions True [resolved]
                (changed, graphCalls g) `shouldBe` (changed, graphCalls full))
            fixtureFiles
      Set.size (graphCalls full) `shouldBe` 3

  describe "call edges leave nodes unchanged" $
    it "gives the same node set and keeps every earlier edge" $ do
      (ex, _) <- fixtureResolved
      earlier <- mapM (\f -> do
                        let fp = fixtureDir </> f
                        src <- readFile fp
                        nodes <- haskellStubNodesIO fp src
                        pure (extractionFromLists nodes (haskellStubEdges fp nodes)))
                     fixtureFiles
      let old = foldl mergeExtractions emptyExtraction earlier
      extractionNodes ex `shouldBe` extractionNodes old
      Map.keysSet (extractionEdges old) `shouldSatisfy` (`Set.isSubsetOf` Map.keysSet (extractionEdges ex))
      Map.keysSet (extractionEdges ex) `Set.difference` Map.keysSet (extractionEdges old)
        `shouldSatisfy` all (T.isInfixOf "->call:" . unEdgeId) . Set.toList
  where
    unEdgeId (EdgeId t) = t
    fullGraph = do
      ex <- fixtureMerged
      let (resolved, _, _) = resolveCorpus [] ex
      pure (buildGraphFromExtractions True [resolved])
    graphCalls g = Set.fromList
      [ (edgeSource e, edgeTarget e) | e <- Map.elems (gEdges g), edgeRelation e == Calls ]

-- | Two TypeScript files with one call resolved to its definition and one
-- kept on the module (a re-exported name), as in CallGraphSpec.
tsFixture :: IO Extraction
tsFixture = do
  a <- tsExtract "src/a.ts" "export function verdict(x: number) { return x; }\nexport { Missing } from './c.ts';\n"
  b <- tsExtract "src/b.ts" "import { verdict, Missing } from './a.ts';\nexport function wrap(x: number) { return verdict(x) + Missing(x); }\n"
  pure (mergeExtractions a b)
  where
    tsExtract path src = do
      lang <- maybe (fail "no typescript grammar") pure (getGrammarPtr "typescript")
      ts <- maybe (fail ("parse failed: " ++ path)) pure =<< parseWithGrammar lang (TE.encodeUtf8 src)
      pure (tsNodesToExtraction (mkSourceFile path "") GranularityFunction defaultTruncationBudget ts)
