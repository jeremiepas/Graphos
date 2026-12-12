{-# LANGUAGE OverloadedStrings #-}
-- | function-call-graph: call edges at function granularity (D1), cross-file
-- callee resolution in the build stage (D2), and the callers / callees
-- queries (D3, D4).
--
-- The TypeScript fixture is @test-corpus/ts-calls/@ (a.ts, b.ts). Expected
-- call pairs:
--
--   * @verdict -> helper@  (same file, a.ts)
--   * @wrap    -> verdict@ (b.ts → a.ts, imported)
--   * @K.run   -> verdict@ (b.ts → a.ts, imported, from a method)
module Graphos.UseCase.CallGraphSpec (spec) where

import Test.Hspec
import qualified Data.ByteString as BS
import Data.List (permutations, sort, subsequences)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Short (toText)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

import Graphos.Domain.Config (Granularity(..))
import Graphos.Domain.Graph (Graph, gNodes, gEdges)
import Graphos.Domain.Graph.Core (mergeExtractions, mergeGraphs, buildGraphWithStats, makeStubNode)
import Data.Aeson (Value(..), object, toJSON, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Graphos.Domain.Graph.Index (buildIndex)
import Graphos.Domain.Types
  ( Node(..), Edge(..), EdgeId(..), Relation(..), Confidence(..), Extraction(..), PendingCall(..)
  , NodeId, emptyExtraction, extractionFromLists, alsoRelations, edgeCarries )
import Graphos.Infrastructure.Extract.TreeSitter.Convert (tsNodesToExtraction)
import Graphos.Infrastructure.Extract.TreeSitter.Core (parseWithGrammar, mkSourceFile, defaultTruncationBudget)
import Graphos.Infrastructure.Wiring (getGrammarPtr)
import Graphos.Infrastructure.FileSystem.Cache (saveCachedFingerprinted, loadCachedFingerprinted)
import Graphos.UseCase.Build (buildGraphFromExtractions)
import Graphos.UseCase.CallResolution (CallResolutionStats(..), resolvePendingCalls)
import Graphos.UseCase.Pipeline.Core (resolveCorpus)
import Graphos.UseCase.Pipeline.Incremental (incrementalCorpus)
import Graphos.UseCase.Load (LoadResult(..), loadGraphFromFile)
import qualified Graphos.Infrastructure.Export.IncrementalJSON as Inc
import Graphos.UseCase.Query
  ( CallDirection(..), CallRow(..), CallQueryResult(..), callQuery
  , NodeResolution(..), resolveNodeArg )

fixtureDir :: FilePath
fixtureDir = "test-corpus/ts-calls"

-- | Parse source text with a grammar and convert it at a granularity.
extractSource :: String -> Granularity -> FilePath -> Text -> IO Extraction
extractSource grammar gran path src = do
  lang <- maybe (fail ("no grammar " ++ grammar)) pure (getGrammarPtr grammar)
  ts <- maybe (fail ("parse failed: " ++ path)) pure =<< parseWithGrammar lang (TE.encodeUtf8 src)
  pure (tsNodesToExtraction (mkSourceFile path "") gran defaultTruncationBudget ts)

extractFile :: Granularity -> FilePath -> IO Extraction
extractFile gran path = do
  src <- BS.readFile path
  extractSource "typescript" gran path (TE.decodeUtf8 src)

-- | The fixture extracted file by file and merged, as the pipeline does.
fixtureExtraction :: Granularity -> IO Extraction
fixtureExtraction gran = do
  exs <- mapM (extractFile gran . (fixtureDir </>)) ["a.ts", "b.ts"]
  pure (foldl mergeExtractions emptyExtraction exs)

callPairs :: Extraction -> [(Text, Text)]
callPairs ex = sort
  [ (labelOf (edgeSource e), labelOf (edgeTarget e))
  | e <- Map.elems (extractionEdges ex), edgeRelation e == Calls ]
  where
    labelOf nid = maybe nid (toText . nodeLabel) (Map.lookup nid (extractionNodes ex))

callIds :: Extraction -> Set.Set (NodeId, NodeId)
callIds ex = Set.fromList
  [ (edgeSource e, edgeTarget e) | e <- Map.elems (extractionEdges ex), edgeRelation e == Calls ]

-- | The node ids the fixture had at function granularity before this change
-- (graphos 0.3.2, test-corpus/ts-calls; directory prefix rehashed to 64-bit hex by #362).
baselineFunctionNodeIds :: [NodeId]
baselineFunctionNodeIds =
  [ "01cd4fe8d2aea91d_a_Function:helper", "01cd4fe8d2aea91d_a_Function:verdict", "01cd4fe8d2aea91d_a_Module:a.ts"
  , "01cd4fe8d2aea91d_b_Class:K", "01cd4fe8d2aea91d_b_Function:wrap", "01cd4fe8d2aea91d_b_Import:.a.js"
  , "01cd4fe8d2aea91d_b_Method:run", "01cd4fe8d2aea91d_b_Module:b.ts" ]

-- | The fixture built into a graph, pending calls resolved.
fixtureGraph :: IO Graph
fixtureGraph = do
  ex <- fixtureExtraction GranularityFunction
  pure (buildGraphFromExtractions True [fst (resolvePendingCalls ex)])

rows :: CallQueryResult -> [(Text, Int)]
rows NoCallEdges   = []
rows (CallRows rs) = sort [ (crLabel r, crDistance r) | r <- rs ]

nodeIdByLabel :: Graph -> Text -> IO NodeId
nodeIdByLabel g lbl =
  case resolveNodeArg lbl g (buildIndex g Map.empty) of
    ResolvedSingle nid -> pure nid
    other -> fail ("cannot resolve " ++ T.unpack lbl ++ ": " ++ show other)

-- | Keep every edge (the `--edges all` mode).
keepAll :: Edge -> Bool
keepAll = const True

spec :: Spec
spec = describe "function-call-graph" $ do

  describe "call edges at function granularity (D1)" $ do
    it "emits the same-file call inside a body, and no node for the call" $ do
      ex <- extractSource "typescript" GranularityFunction "src/m.ts"
              "function a() {}\nfunction b() { a(); }\n"
      callPairs ex `shouldBe` [("b", "a")]
      sort [ toText k | n <- Map.elems (extractionNodes ex), Just k <- [nodeKind n] ]
        `shouldBe` ["Function", "Function", "Module"]

    it "agrees with fine granularity on calls between function-level nodes" $ do
      forFn <- extractFile GranularityFunction (fixtureDir </> "a.ts")
      forFine <- extractFile GranularityFine (fixtureDir </> "a.ts")
      let fnNodes = Map.keysSet (extractionNodes forFn)
          between = Set.filter (\(s, t) -> Set.member s fnNodes && Set.member t fnNodes)
      between (callIds forFine) `shouldBe` callIds forFn
      callIds forFn `shouldSatisfy` (not . Set.null)

    it "keeps the node ids of the fixture unchanged" $ do
      ex <- fixtureExtraction GranularityFunction
      sort (Map.keys (extractionNodes ex)) `shouldBe` baselineFunctionNodeIds

    it "does not take a function nested in a body as the caller" $ do
      ex <- extractSource "typescript" GranularityFunction "src/n.ts"
              "function a() {}\nfunction outer() { function inner() { a(); } inner(); }\n"
      callPairs ex `shouldBe` [("outer", "a")]

    -- extraction-semantic-enrichment 2.1b: the callee comes from the
    -- grammar's own fields (C# `function` / `type`, Perl `function_name`).
    it "C#: a method calls a sibling method and a constructor" $ do
      ex <- extractSource "c_sharp" GranularityFunction "src/Svc.cs"
              "class Repo { }\nclass Svc {\n  int Helper() { return 1; }\n  int Run() { var r = new Repo(); return this.Helper(); }\n}\n"
      callPairs ex `shouldBe` [("Run", "Helper"), ("Run", "Repo")]

    it "C#: a qualified call ends on the final name segment" $ do
      ex <- extractSource "c_sharp" GranularityFunction "src/Svc.cs"
              "class Svc {\n  static int Helper() { return 1; }\n  int Run() { return Svc.Helper(); }\n}\n"
      callPairs ex `shouldBe` [("Run", "Helper")]

    it "Perl: a sub calls another sub, with and without parentheses" $ do
      ex <- extractSource "perl" GranularityFunction "lib/Svc.pm"
              "sub helper { return 1; }\nsub other { return 2; }\nsub run { my $a = helper(); return other $a; }\n"
      callPairs ex `shouldBe` [("run", "helper"), ("run", "other")]

    it "Perl: a method invocation ends on the method" $ do
      ex <- extractSource "perl" GranularityFunction "lib/Svc.pm"
              "package Svc;\nsub helper { return 1; }\nsub run { my $self = shift; return $self->helper(); }\n"
      callPairs ex `shouldBe` [("run", "helper")]

    it "Java: a method calls a sibling method from its body" $ do
      ex <- extractSource "java" GranularityFunction "src/Svc.java"
              "class Svc {\n  int helper() { return 1; }\n  int run() { return helper(); }\n}\n"
      callPairs ex `shouldBe` [("run", "helper")]

    it "Python: a function calls another from its body" $ do
      ex <- extractSource "python" GranularityFunction "src/svc.py"
              "def helper():\n    return 1\n\ndef run():\n    return helper()\n"
      callPairs ex `shouldBe` [("run", "helper")]

  describe "calls nested in another call (D5)" $ do
    it "TypeScript: a call in another call's arguments and in a chained receiver" $ do
      ex <- extractSource "typescript" GranularityFunction "src/n.ts"
              "function a(x: number) { return x; }\nfunction c(x: number) { return [x]; }\nfunction b() { return c(a(1)).map(a); }\n"
      callPairs ex `shouldBe` [("b", "a"), ("b", "c")]

    it "Java: a call in the receiver of a chained call" $ do
      ex <- extractSource "java" GranularityFunction "src/Svc.java"
              "class Svc {\n  Svc helper(int x) { return this; }\n  int other() { return 1; }\n  int run() { return helper(1).other(); }\n}\n"
      callPairs ex `shouldBe` [("run", "helper"), ("run", "other")]

    it "PHP: a call in the receiver of a chained call" $ do
      ex <- extractSource "php" GranularityFunction "src/svc.php"
              "<?php\nfunction helper() { return new X(); }\nfunction run() { return helper()->go(); }\n"
      callPairs ex `shouldSatisfy` elem ("run", "helper")

    it "Ruby: a method_call over its call node is one call" $ do
      ex <- extractSource "ruby" GranularityFunction "src/svc.rb"
              "class Svc\n  def helper(x)\n    x\n  end\n  def run\n    helper(1)\n  end\nend\n"
      callPairs ex `shouldBe` [("run", "helper")]

  describe "pending call records (D2)" $ do
    it "records each call to an imported name with its callee name" $ do
      ex <- extractFile GranularityFunction (fixtureDir </> "b.ts")
      sort [ (pcCaller pc, pcCallee pc) | pc <- extractionPendingCalls ex ]
        `shouldBe` [ ("01cd4fe8d2aea91d_b_Function:wrap", "verdict"), ("01cd4fe8d2aea91d_b_Method:run", "verdict") ]

    it "records the original name of a renamed import" $ do
      ex <- extractSource "typescript" GranularityFunction "src/b.ts"
              "import { verdict as v } from './a.js';\nexport function wrap() { return v(); }\n"
      map pcCallee (extractionPendingCalls ex) `shouldBe` ["verdict"]

    it "records nothing for a member call whose final name matches an import" $ do
      ex <- extractSource "typescript" GranularityFunction "src/b.ts"
              "import { save } from './db.js';\nexport function store(x) { this.cache.save(x); svc.save(x); }\n"
      extractionPendingCalls ex `shouldBe` []
      callPairs ex `shouldBe` []

    it "still records a bare call to the same import" $ do
      ex <- extractSource "typescript" GranularityFunction "src/b.ts"
              "import { save } from './db.js';\nexport function store(x) { save(x); this.cache.save(x); }\n"
      map pcCallee (extractionPendingCalls ex) `shouldBe` ["save"]

    it "binds both names of a default plus namespace import" $ do
      ex <- extractSource "typescript" GranularityFunction "src/b.ts"
              "import d, * as ns from './a.js';\nexport function f() { d(); ns(); }\n"
      sort (map pcCallee (extractionPendingCalls ex)) `shouldBe` ["d", "ns"]

    it "records nothing for a same-file call" $ do
      ex <- extractFile GranularityFunction (fixtureDir </> "a.ts")
      extractionPendingCalls ex `shouldBe` []

  describe "cross-file callee resolution in the build stage (D2)" $ do
    it "ends a cross-file call on the function, not on the module" $ do
      ex <- fixtureExtraction GranularityFunction
      let (resolved, stats) = resolvePendingCalls ex
      callPairs resolved `shouldBe` [("run", "verdict"), ("verdict", "helper"), ("wrap", "verdict")]
      crsResolved stats `shouldBe` 2
      [ e | e <- Map.elems (extractionEdges resolved)
          , edgeRelation e == Calls, edgeTarget e == "01cd4fe8d2aea91d_a_Module:a.ts" ] `shouldBe` []

    it "resolves a renamed import through its binding" $ do
      a <- extractSource "typescript" GranularityFunction "src/a.ts" "export function verdict() { return 1; }\n"
      b <- extractSource "typescript" GranularityFunction "src/b.ts"
             "import { verdict as v } from './a.ts';\nexport function wrap() { return v(); }\n"
      let (resolved, _) = resolvePendingCalls (mergeExtractions a b)
      callPairs resolved `shouldBe` [("wrap", "verdict")]

    it "keeps the import target when the callee is outside the corpus" $ do
      b <- extractSource "typescript" GranularityFunction "src/b.ts"
             "import { join } from 'node:path';\nexport function wrap() { return join(); }\n"
      let (resolved, stats) = resolvePendingCalls b
      callIds resolved `shouldBe` callIds b
      crsResolved stats `shouldBe` 0
      crsKept stats `shouldBe` 1

    it "keeps the module target when the imported file declares the name twice" $ do
      a <- extractSource "typescript" GranularityFunction "src/a.ts"
             "export function verdict() { return 1; }\nexport class C { verdict() { return 2; } }\n"
      b <- extractSource "typescript" GranularityFunction "src/b.ts"
             "import { verdict } from './a.ts';\nexport function wrap() { return verdict(); }\n"
      let merged = mergeExtractions a b
          (resolved, stats) = resolvePendingCalls merged
      callIds resolved `shouldBe` callIds merged
      crsKept stats `shouldBe` 1

    it "resolves the resolvable calls of an edge and keeps the module for the others" $ do
      a <- extractSource "typescript" GranularityFunction "src/a.ts"
             "export function verdict(x: number) { return x; }\nexport { Missing } from './c.ts';\n"
      b <- extractSource "typescript" GranularityFunction "src/b.ts"
             "import { verdict, Missing } from './a.ts';\nexport function wrap(x: number) { return verdict(x) + Missing(x); }\n"
      let merged = mergeExtractions a b
          (resolved, stats) = resolvePendingCalls merged
          moduleTargets = [ edgeTarget e | e <- Map.elems (extractionEdges merged), edgeRelation e == Calls ]
      callPairs resolved `shouldSatisfy` elem ("wrap", "verdict")
      [ e | e <- Map.elems (extractionEdges resolved), edgeRelation e == Calls
          , edgeTarget e `elem` moduleTargets ] `shouldSatisfy` (not . null)
      crsResolved stats `shouldBe` 1
      crsKept stats `shouldBe` 1

    it "does not take a same-file function for the original name of a renamed import" $ do
      b <- extractSource "typescript" GranularityFunction "src/b.ts"
             "import { verdict as v } from './a.ts';\nfunction verdict() { return 0; }\nexport function wrap() { return verdict(); }\n"
      callPairs b `shouldBe` [("wrap", "verdict")]
      extractionPendingCalls b `shouldBe` []

    it "consumes the records, so none reaches the built graph" $ do
      ex <- fixtureExtraction GranularityFunction
      let (resolved, _) = resolvePendingCalls ex
      extractionPendingCalls resolved `shouldBe` []

  describe "cross-file callee resolution in the incremental pipeline (GH #305)" $ do
    -- --watch / --update re-extract only the changed files; the retained
    -- graph, minus those files' nodes, supplies the rest of the corpus.
    let fullBuild = do
          ex <- fixtureExtraction GranularityFunction
          let (resolved, _, _) = resolveCorpus [] ex
          pure (buildGraphFromExtractions True [resolved])
        incremental changed = do
          old <- fullBuild
          new <- extractFile GranularityFunction (fixtureDir </> changed)
          let file = T.pack (fixtureDir </> changed)
              removed = Set.fromList
                [ nodeId n | n <- Map.elems (gNodes old), toText (nodeSourceFile n) == file ]
              (resolved, _, stats) = resolveCorpus [] (incrementalCorpus removed (Just old) new)
          pure (resolved, stats)
        graphCalls g = callIds (extractionFromLists [] (Map.elems (gEdges g)))

    it "ends a changed file's cross-file call on the function in an unchanged file" $ do
      (resolved, stats) <- incremental "b.ts"
      callPairs resolved `shouldBe` [("run", "verdict"), ("verdict", "helper"), ("wrap", "verdict")]
      crsResolved stats `shouldBe` 2

    it "gives the same calls as a full build, whichever file changed" $ do
      full <- fullBuild
      mapM_ (\f -> do
                (resolved, _) <- incremental f
                graphCalls (buildGraphFromExtractions True [resolved]) `shouldBe` graphCalls full)
            ["a.ts", "b.ts"]

  describe "callers and callees (D3)" $ do
    it "lists the direct callers of a function" $ do
      g <- fixtureGraph
      v <- nodeIdByLabel g "verdict"
      rows (callQuery Callers keepAll 1 v g) `shouldBe` [("run", 1), ("wrap", 1)]

    it "lists the direct callees of a function" $ do
      g <- fixtureGraph
      v <- nodeIdByLabel g "verdict"
      rows (callQuery Callees keepAll 1 v g) `shouldBe` [("helper", 1)]

    it "extends the traversal with the depth" $ do
      g <- fixtureGraph
      h <- nodeIdByLabel g "helper"
      rows (callQuery Callers keepAll 2 h g) `shouldBe` [("run", 2), ("verdict", 1), ("wrap", 2)]

    it "ignores edges of other relations" $ do
      g <- fixtureGraph
      h <- nodeIdByLabel g "helper"
      -- a.ts contains helper; b.ts imports a.ts: neither is a caller.
      map fst (rows (callQuery Callers keepAll 3 h g))
        `shouldNotContain` ["a.ts"]
      map fst (rows (callQuery Callers keepAll 3 h g))
        `shouldNotContain` ["b.ts"]

    it "does not guess an ambiguous name" $ do
      a <- extractSource "typescript" GranularityFunction "src/a.ts" "function main() { return 1; }\n"
      b <- extractSource "typescript" GranularityFunction "src/b.ts" "function main() { return 2; }\n"
      let g = buildGraphFromExtractions True [a, b]
      case resolveNodeArg "main" g (buildIndex g Map.empty) of
        Ambiguous cands -> length cands `shouldBe` 2
        other -> expectationFailure ("expected Ambiguous, got " ++ show other)

  describe "a graph without call edges (D4)" $ do
    it "is reported as such" $ do
      ex <- extractSource "typescript" GranularityFile "src/a.ts" "function verdict() { return 1; }\n"
      let g = buildGraphFromExtractions True [ex]
      Map.null (extractionNodes ex) `shouldBe` False
      sequence_ [ callQuery Callers keepAll 1 nid g `shouldBe` NoCallEdges
                | nid <- Map.keys (extractionNodes ex) ]

    it "keeps an empty result successful on a graph that has call edges" $ do
      g <- fixtureGraph
      w <- nodeIdByLabel g "wrap"
      callQuery Callers keepAll 1 w g `shouldBe` CallRows []

  describe "pending call records survive the extraction cache" $
    it "round-trip through a cache entry" $
      withSystemTempDirectory "graphos-calls-cache" $ \dir -> do
        let path = dir </> "b.ts"
        BS.readFile (fixtureDir </> "b.ts") >>= BS.writeFile path
        ex <- extractFile GranularityFunction path
        saveCachedFingerprinted "fp" path ex dir
        loaded <- loadCachedFingerprinted "fp" path dir
        fmap extractionPendingCalls loaded `shouldBe` Just (extractionPendingCalls ex)
        fmap extractionPendingCalls loaded `shouldNotBe` Just []

  -- anonymous-and-module-level-callers (GH #304), D4: a call collapsed into a
  -- stronger edge with the same ends is recorded on the kept edge.
  describe "calls absorbed by a stronger edge (GH #304)" $ do
    let modId = nodeId (makeStubNode "src/m.ts")
        fnId  = nodeId (makeStubNode "src/v.ts")
        stubs = [makeStubNode "src/m.ts", makeStubNode "src/v.ts"]
        edge eid rel conf = Edge (EdgeId eid) modId fnId rel conf (Confidence conf) Nothing
        containsE = edge "m->v:contains" Contains 1.0
        callsE    = edge "m->call:v" Calls 0.9
        build es = buildGraphWithStats True (extractionFromLists stubs es)
        keptEdge g = Map.lookup (modId, fnId) (gEdges g)

    it "keeps contains and records calls in extra.also_relations" $ do
      let (g, (_, dups)) = build [containsE, callsE]
      fmap edgeRelation (keptEdge g) `shouldBe` Just Contains
      fmap edgeExtra (keptEdge g) `shouldBe` Just (Just (object ["also_relations" .= ["calls" :: Text]]))
      fmap alsoRelations (keptEdge g) `shouldBe` Just [Calls]
      dups `shouldBe` 1

    it "keeps the kept edge's id, weight and confidence" $ do
      let (g, _) = build [callsE, containsE]
      fmap (\e -> (edgeId e, edgeWeight e, edgeConfidence e)) (keptEdge g)
        `shouldBe` Just (edgeId containsE, edgeWeight containsE, edgeConfidence containsE)

    it "keeps the other keys of an existing extra object" $ do
      let tagged = containsE { edgeExtra = Just (object ["note" .= ("x" :: Text)]) }
          (g, _) = build [tagged, callsE]
      case keptEdge g >>= edgeExtra of
        Just (Object km) -> do
          KM.lookup (Key.fromText "note") km `shouldBe` Just (String "x")
          KM.lookup (Key.fromText "also_relations") km `shouldBe` Just (toJSONList ["calls"])
        other -> expectationFailure ("expected an extra object, got " ++ show other)

    it "adds no key to an edge that absorbed no call" $ do
      let (g, (_, dups)) = build [containsE]
      fmap edgeExtra (keptEdge g) `shouldBe` Just Nothing
      dups `shouldBe` 0

    it "records the module-level call of a real file" $ do
      ex <- extractSource "typescript" GranularityFunction "src/a.ts"
              "function verdict() { return 1; }\nverdict(1);\n"
      let g = buildGraphFromExtractions True [ex]
      v <- nodeIdByLabel g "verdict"
      m <- nodeIdByLabel g "a.ts"
      fmap (\e -> (edgeRelation e, alsoRelations e)) (Map.lookup (m, v) (gEdges g))
        `shouldBe` Just (Contains, [Calls])

    it "survives a graph.json write and load" $
      withSystemTempDirectory "graphos-absorbed-calls" $ \dir -> do
        let path = dir </> "graph.json"
            (g, _) = build [containsE, callsE]
        iw <- Inc.openWriter path
        Inc.writeNodes iw (Map.elems (gNodes g))
        Inc.writeEdges iw (Map.elems (gEdges g))
        Inc.writeCommunities iw Map.empty
        Inc.writeAnalysisTail iw Nothing
        Inc.closeWriter iw
        res <- loadGraphFromFile path
        case res of
          Left err -> expectationFailure (T.unpack err)
          Right lr -> fmap alsoRelations (Map.lookup (modId, fnId) (gEdges (lrGraph lr)))
                        `shouldBe` Just [Calls]

    it "keeps contains and records calls whatever the order of contains, imports and calls" $ do
      let importsE = edge "m->v:imports" Imports 1.0
          families = [ fam | k <- [1 .. 3], fam <- subsequencesOf k [containsE, importsE, callsE] ]
      sequence_
        [ do let (g, (_, dups)) = build order
                 hasCalls = any ((== Calls) . edgeRelation) order
                 strongest = minimum (map (rank . edgeRelation) order)
             fmap (rank . edgeRelation) (keptEdge g) `shouldBe` Just strongest
             fmap alsoRelations (keptEdge g)
               `shouldBe` Just [ Calls | hasCalls, strongest /= rank Calls ]
             dups `shouldBe` length order - 1
        | fam <- families, order <- permutations fam ]

    it "mergeGraphs keeps the old edge and records a call, in every order" $ do
      let importsE = edge "m->v:imports" Imports 1.0
          single e = fst (build [e])
      sequence_
        [ do let merged = foldl1 mergeGraphs (map single order)
                 kept = Map.lookup (modId, fnId) (gEdges merged)
                 hasCalls = any ((== Calls) . edgeRelation) order
             map edgeRelation (maybe [] pure kept) `shouldBe` map edgeRelation (take 1 order)
             fmap (edgeCarries Calls) kept `shouldBe` Just hasCalls
        | order <- permutations [containsE, importsE, callsE] ++ permutations [containsE, callsE] ]

  describe "callers over module-level and binding callers (GH #304)" $ do
    it "lists the module of a same-file module-level call, over the kept contains edge" $ do
      ex <- extractSource "typescript" GranularityFunction "src/a.ts"
              "function verdict() { return 1; }\nverdict(1);\n"
      let g = buildGraphFromExtractions True [ex]
      v <- nodeIdByLabel g "verdict"
      rows (callQuery Callers keepAll 1 v g) `shouldBe` [("a.ts", 1)]
      m <- nodeIdByLabel g "a.ts"
      rows (callQuery Callees keepAll 1 m g) `shouldBe` [("verdict", 1)]

    it "does not report no_call_edges on a graph whose only call is absorbed" $ do
      ex <- extractSource "typescript" GranularityFunction "src/a.ts"
              "function verdict() { return 1; }\nverdict(1);\n"
      let g = buildGraphFromExtractions True [ex]
      [ e | e <- Map.elems (gEdges g), edgeRelation e == Calls ] `shouldBe` []
      v <- nodeIdByLabel g "verdict"
      callQuery Callers keepAll 1 v g `shouldNotBe` NoCallEdges

    it "lists the module, h1 and handler for the one-file fixture (design M1)" $
      mapM_ (\gran -> do
               ex <- extractSource "typescript" gran "src/a.ts" oneFile
               let g = buildGraphFromExtractions True [ex]
               v <- nodeIdByLabel g "verdict"
               rows (callQuery Callers keepAll 1 v g)
                 `shouldBe` [("a.ts", 1), ("b", 1), ("h1", 1), ("handler", 1)])
            [GranularityFunction, GranularityFine]

    it "lists b.ts and h1 for the two-file fixture (design M2)" $ do
      a <- extractSource "typescript" GranularityFunction "src/a.ts"
             "export function verdict(x?: number) { return 1; }\n"
      b <- extractSource "typescript" GranularityFunction "src/b.ts" twoFile
      let (resolved, _) = resolvePendingCalls (mergeExtractions a b)
          g = buildGraphFromExtractions True [resolved]
      v <- nodeIdByLabel g "verdict"
      rows (callQuery Callers keepAll 1 v g)
        `shouldBe` [("b.ts", 1), ("h1", 1), ("handler", 1)]

-- | Design M1: every shape of issue #304 in one file.
oneFile :: Text
oneFile = T.unlines
  [ "function verdict(x?: number) { return 1; }"
  , "function b() { return verdict(0); }"
  , "verdict(1);"
  , "const h1 = (x) => verdict(x);"
  , "export const handler = async () => { verdict(3); };"
  , "[1].forEach(function (y) { verdict(y); });"
  ]

-- | Design M2: the same shapes calling an imported @verdict@.
twoFile :: Text
twoFile = T.unlines
  [ "import { verdict } from './a.ts';"
  , "verdict(1);"
  , "const h1 = (x) => verdict(x);"
  , "export const handler = async () => { verdict(3); };"
  , "[1].forEach(function (y) { verdict(y); });"
  ]

-- | The k-element subsequences of a list.
subsequencesOf :: Int -> [a] -> [[a]]
subsequencesOf k xs = filter ((== k) . length) (subsequences xs)

-- | 'relationPrecedence' order of the three relations under test (lower wins).
rank :: Relation -> Int
rank Contains = 0
rank Imports  = 1
rank _        = 4

toJSONList :: [Text] -> Value
toJSONList = toJSON
