{-# LANGUAGE OverloadedStrings #-}
-- | c-declaration-prototypes: C/C++ declarations link to their definition
-- (D4), calls resolve through the caller's include closure (D5), and a call
-- ending on a linked declaration ends on its definition.
--
-- Each case extracts in-memory C/C++ files with the production tree-sitter
-- path and include resolution (the grammar of the extension: @.h@ through
-- @cpp@, as the pipeline does), merges them, and runs the corpus passes.
module Graphos.UseCase.CDeclarationsSpec (spec) where

import Test.Hspec
import qualified Data.ByteString as BS
import Data.List (isInfixOf, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Short (toText)
import Data.Aeson (Value(..))
import qualified Data.Aeson.KeyMap as KM
import System.Directory (createDirectoryIfMissing, makeAbsolute)
import System.FilePath ((</>), takeDirectory, takeExtension)
import System.IO.Temp (withSystemTempDirectory)

import Graphos.Domain.Config (Granularity(..), defaultOtelConfig)
import Graphos.Domain.Logging (LogLevel(..))
import Graphos.Domain.Extraction (ImportContext(..), emptyImportContext)
import Graphos.Domain.Graph (gNodes, gEdges, mergeExtractions)
import Graphos.Domain.Types
  ( Node(..), Edge(..), Relation(..), Confidence(..), Extraction(..), PendingCall(..)
  , PendingScope(..), NodeId, emptyExtraction )
import Graphos.Infrastructure.Extract.TreeSitter.Convert (tsNodesToExtraction)
import Graphos.Infrastructure.Extract.TreeSitter.Core (parseWithGrammar, extractedSourceFile, defaultTruncationBudget)
import Graphos.Infrastructure.Extract.TreeSitter.Imports (includeContext, withImportEdges)
import Graphos.Infrastructure.Wiring (getGrammarPtr, productionAppEnv)
import Graphos.Infrastructure.Logging (defaultLogEnv)
import Graphos.Infrastructure.Observability.SDK (initObservability)
import Graphos.Domain.Types.Pipeline (PipelineConfig(..), defaultConfig)
import Graphos.UseCase.Build (buildGraphFromExtractions)
import Graphos.UseCase.CallResolution
  ( CallResolutionStats(..), DeclarationLinkStats(..), linkDeclarations, resolvePendingCalls )
import Graphos.UseCase.Load (LoadResult(..), loadGraphFromFile)
import Graphos.UseCase.Pipeline (runPipeline)
import Graphos.UseCase.Pipeline.Core (resolveCorpusWithLinks, callResolutionLogLine)
import Graphos.UseCase.Pipeline.Incremental (incrementalCorpus)
import Graphos.Domain.Graph.Index (buildIndex)
import Graphos.UseCase.Query
  ( CallDirection(..), CallRow(..), CallQueryResult(..), callQuery
  , NodeResolution(..), resolveNodeArg )

-- | The grammar the pipeline gives a C/C++ extension.
grammarOf :: FilePath -> String
grammarOf f = if takeExtension f == ".c" then "c" else "cpp"

-- | One file extracted at function granularity, include edges resolved
-- against the whole corpus.
extractOne :: [FilePath] -> (FilePath, Text) -> IO Extraction
extractOne files (path, body) = do
  let (roots, index) = includeContext ["."] files
      ctx = emptyImportContext { icIncludeRoots = roots, icIncludeFiles = index }
      grammar = grammarOf path
  lang <- maybe (fail ("no grammar " ++ grammar)) pure (getGrammarPtr grammar)
  ts <- maybe (fail ("parse failed: " ++ path)) pure =<< parseWithGrammar lang (TE.encodeUtf8 body)
  withImportEdges ctx grammar path ts
    (tsNodesToExtraction (extractedSourceFile path) GranularityFunction defaultTruncationBudget ts)

-- | The corpus extracted file by file and merged, as the pipeline does.
corpus :: [(FilePath, Text)] -> IO Extraction
corpus fs = foldl mergeExtractions emptyExtraction <$> mapM (extractOne (map fst fs)) fs

-- | The corpus after the build-stage passes.
built :: [(FilePath, Text)] -> IO (Extraction, DeclarationLinkStats, CallResolutionStats)
built fs = do
  ex <- corpus fs
  let (resolved, _, links, calls) = resolveCorpusWithLinks [] ex
  pure (resolved, links, calls)

nodeAt :: Extraction -> FilePath -> Text -> IO NodeId
nodeAt ex file label =
  case [ nodeId n | n <- Map.elems (extractionNodes ex)
                  , toText (nodeSourceFile n) == T.pack file, toText (nodeLabel n) == label
                  , fmap toText (nodeKind n) /= Just "Module" ] of
    [i] -> pure i
    other -> fail ("expected one node " ++ T.unpack label ++ " in " ++ file ++ ", got " ++ show other)

edgesOf :: Relation -> Extraction -> [(NodeId, NodeId)]
edgesOf rel ex = sort [ (edgeSource e, edgeTarget e) | e <- Map.elems (extractionEdges ex), edgeRelation e == rel ]

callsFrom :: Extraction -> NodeId -> [NodeId]
callsFrom ex src = [ t | (s, t) <- edgesOf Calls ex, s == src ]

isDeclaration :: Node -> Bool
isDeclaration n = case nodeExtra n of
  Just (Object o) -> KM.lookup "declaration" o == Just (Bool True)
  _ -> False

-- | The tmux-shaped corpus of the spec scenarios.
tmuxCorpus :: [(FilePath, Text)]
tmuxCorpus =
  [ ("tmux.h", "#ifndef TMUX_H\n#define TMUX_H\n#include \"xmalloc.h\"\n#include \"compat.h\"\nstruct window;\nstruct window *window_find_by_id(unsigned int);\nextern struct options *global_options;\n#endif\n")
  , ("xmalloc.h", "char *xstrdup(const char *);\n")
  , ("compat.h", "unsigned long strlcpy(char *, const char *, unsigned long);\n")
  , ("window.c", "#include \"tmux.h\"\nstruct window *window_find_by_id(unsigned int id) { return 0; }\n")
  , ("xmalloc.c", "#include \"xmalloc.h\"\nchar *xstrdup(const char *s) { return 0; }\n")
  , ("tmux.c", "#include \"tmux.h\"\nstruct options *global_options;\n")
  , ("cmd-find.c", "#include <stdio.h>\n#include \"tmux.h\"\nstatic int cmd_find_get_window(unsigned int id) { printf(\"x\"); return window_find_by_id(id) != 0; }\n")
  , ("a.c", "#include \"tmux.h\"\nchar *dup_name(const char *s, char *d) { strlcpy(d, s, 4); return xstrdup(s); }\n")
  ]

spec :: Spec
spec = describe "c-declaration-prototypes" $ do

  describe "C and C++ declarations link to their definition (D4)" $ do
    it "Header prototype and source definition" $ do
      (ex, _, _) <- built tmuxCorpus
      decl <- nodeAt ex "tmux.h" "window_find_by_id"
      def <- nodeAt ex "window.c" "window_find_by_id"
      edgesOf Implements ex `shouldSatisfy` elem (def, decl)

    it "extern variable and its tentative definition" $ do
      (ex, _, _) <- built tmuxCorpus
      decl <- nodeAt ex "tmux.h" "global_options"
      def <- nodeAt ex "tmux.c" "global_options"
      edgesOf Implements ex `shouldSatisfy` elem (def, decl)

    it "Library API without definition" $ do
      (ex, links, _) <- built tmuxCorpus
      decl <- nodeAt ex "compat.h" "strlcpy"
      [ s | (s, t) <- edgesOf Implements ex, t == decl ] `shouldBe` []
      -- window_find_by_id, xstrdup, global_options linked; strlcpy unlinked
      (dlsLinked links, dlsUnlinked links, dlsAmbiguous links) `shouldBe` (3, 1, 0)

    it "static definitions do not satisfy a declaration" $ do
      (ex, _, _) <- built
        [ ("util.h", "void log_line(const char *);\n")
        , ("a.c", "static void log_line(const char *s) { }\n")
        , ("b.c", "void log_line(const char *s) { }\n") ]
      decl <- nodeAt ex "util.h" "log_line"
      def <- nodeAt ex "b.c" "log_line"
      [ (s, t) | (s, t) <- edgesOf Implements ex, t == decl ] `shouldBe` [(def, decl)]

    it "Ambiguous definitions are not guessed" $ do
      (ex, links, _) <- built
        [ ("loop.h", "int main_loop(void);\n")
        , ("a.c", "int main_loop(void) { return 0; }\n")
        , ("b.c", "int main_loop(void) { return 1; }\n") ]
      edgesOf Implements ex `shouldBe` []
      dlsAmbiguous links `shouldBe` 1

    it "two declarations of one name link to the same definition" $ do
      (ex, _, _) <- built
        [ ("x.h", "int shared(void);\n"), ("y.h", "int shared(void);\n")
        , ("s.c", "int shared(void) { return 0; }\n") ]
      def <- nodeAt ex "s.c" "shared"
      map fst (edgesOf Implements ex) `shouldBe` [def, def]

    it "links within the kind family only" $ do
      (ex, _, _) <- built
        [ ("k.h", "extern const int limit;\nint size(void);\n")
        , ("k.c", "const int limit = 4;\nint size = 3;\n") ]
      decl <- nodeAt ex "k.h" "limit"
      def <- nodeAt ex "k.c" "limit"
      edgesOf Implements ex `shouldBe` [(def, decl)]

    it "recomputes the links of a retained graph instead of keeping stale ones" $ do
      ex <- corpus
        [ ("loop.h", "int main_loop(void);\n"), ("a.c", "int main_loop(void) { return 0; }\n") ]
      let (once, _) = linkDeclarations ex
      b <- extractOne ["loop.h", "a.c", "b.c"] ("b.c", "int main_loop(void) { return 1; }\n")
      let (twice, links) = linkDeclarations (mergeExtractions once b)
      edgesOf Implements once `shouldSatisfy` ((== 1) . length)
      edgesOf Implements twice `shouldBe` []
      dlsAmbiguous links `shouldBe` 1

  describe "Built graph resolves a C or C++ call through included headers (D5)" $ do
    it "records an include-scoped call for an unbound callee, and none for a qualified one" $ do
      ex <- extractOne ["cmd-find.c", "tmux.h"] ("cmd-find.c",
              "#include \"tmux.h\"\nstruct s { int (*f)(void); };\nstatic int get(struct s obj, struct s *p) { obj.f(); p->f(); return window_find_by_id(1) != 0; }\n")
      [ (pcCallee pc, pcScope pc) | pc <- extractionPendingCalls ex ]
        `shouldBe` [("window_find_by_id", ScopeIncludes)]
      edgesOf Calls ex `shouldBe` []
      cpp <- extractOne ["q.cpp"] ("q.cpp", "namespace ns { int f(); }\nint g() { return ns::f(); }\n")
      [ pcCallee pc | pc <- extractionPendingCalls cpp ] `shouldBe` []

    it "Call into a function declared in a header and defined elsewhere" $ do
      (ex, _, calls) <- built tmuxCorpus
      caller <- nodeAt ex "cmd-find.c" "cmd_find_get_window"
      def <- nodeAt ex "window.c" "window_find_by_id"
      callsFrom ex caller `shouldBe` [def]
      [ e | e <- Map.elems (extractionEdges ex), edgeSource e == caller, edgeRelation e == Calls ]
        `shouldSatisfy` all ((== Confidence 0.8) . edgeConfidence)
      crsIncludeResolved calls `shouldSatisfy` (>= 3)

    it "Header reached through another header" $ do
      (ex, _, _) <- built tmuxCorpus
      caller <- nodeAt ex "a.c" "dup_name"
      def <- nodeAt ex "xmalloc.c" "xstrdup"
      callsFrom ex caller `shouldSatisfy` elem def

    it "Library function declared in a repository header" $ do
      (ex, _, _) <- built tmuxCorpus
      caller <- nodeAt ex "a.c" "dup_name"
      decl <- nodeAt ex "compat.h" "strlcpy"
      callsFrom ex caller `shouldSatisfy` elem decl

    it "System header call is not resolved" $ do
      (ex, _, calls) <- built tmuxCorpus
      [ n | n <- Map.elems (extractionNodes ex), toText (nodeLabel n) == "printf" ] `shouldBe` []
      -- printf from cmd-find.c is the one unresolved include-scoped call
      crsIncludeUnresolved calls `shouldBe` 1
      extractionPendingCalls ex `shouldBe` []

    it "Same name declared in two included headers with different definitions" $ do
      (ex, _, calls) <- built
        [ ("x.h", "void init(void);\n"), ("y.h", "void init(void);\n")
        , ("x.c", "void init(void) { }\n"), ("y.c", "void init(void) { }\n")
        , ("a.c", "#include \"x.h\"\n#include \"y.h\"\nint run(void) { init(); return 0; }\n") ]
      caller <- nodeAt ex "a.c" "run"
      callsFrom ex caller `shouldBe` []
      crsIncludeAmbiguous calls `shouldBe` 1

    it "Function defined in an included header" $ do
      (ex, _, _) <- built
        [ ("util.h", "static inline int clamp(int v) { return v; }\n")
        , ("a.c", "#include \"util.h\"\nint run(int x) { return clamp(x); }\n") ]
      caller <- nodeAt ex "a.c" "run"
      def <- nodeAt ex "util.h" "clamp"
      callsFrom ex caller `shouldBe` [def]

    it "a header not included by the caller is not searched" $ do
      (ex, _, _) <- built
        [ ("other.h", "int hidden(void);\n"), ("o.c", "int hidden(void) { return 0; }\n")
        , ("a.c", "int run(void) { return hidden(); }\n") ]
      caller <- nodeAt ex "a.c" "run"
      callsFrom ex caller `shouldBe` []

    it "an include cycle terminates" $ do
      (ex, _, _) <- built
        [ ("a.h", "#include \"b.h\"\nint from_a(void);\n")
        , ("b.h", "#include \"a.h\"\nint from_b(void);\n")
        , ("b.c", "int from_b(void) { return 0; }\n")
        , ("m.c", "#include \"a.h\"\nint run(void) { return from_a() + from_b() + nowhere(); }\n") ]
      caller <- nodeAt ex "m.c" "run"
      a <- nodeAt ex "a.h" "from_a"
      b <- nodeAt ex "b.c" "from_b"
      sort (callsFrom ex caller) `shouldBe` sort [a, b]

  describe "A call ending on a linked declaration ends on the definition" $ do
    it "Prototype in the calling source file" $ do
      (ex, _, calls) <- built
        [ ("a.c", "int parse(const char *);\nint run(void) { return parse(\"x\"); }\n")
        , ("b.c", "int parse(const char *s) { return 0; }\n") ]
      caller <- nodeAt ex "a.c" "run"
      decl <- nodeAt ex "a.c" "parse"
      def <- nodeAt ex "b.c" "parse"
      callsFrom ex caller `shouldBe` [def]
      callsFrom ex caller `shouldNotSatisfy` elem decl
      [ edgeConfidence e | e <- Map.elems (extractionEdges ex), edgeSource e == caller, edgeRelation e == Calls ]
        `shouldBe` [Confidence 0.9]
      crsRetargeted calls `shouldBe` 1

    it "Unlinked prototype keeps the call" $ do
      (ex, _, _) <- built
        [ ("a.c", "int ext_hook(void);\nint run(void) { return ext_hook(); }\n") ]
      caller <- nodeAt ex "a.c" "run"
      decl <- nodeAt ex "a.c" "ext_hook"
      callsFrom ex caller `shouldBe` [decl]
      fmap isDeclaration (Map.lookup decl (extractionNodes ex)) `shouldBe` Just True

    it "consumes every record, include-scoped ones included" $ do
      ex <- corpus tmuxCorpus
      extractionPendingCalls ex `shouldSatisfy` any ((== ScopeIncludes) . pcScope)
      let (resolved, _) = resolvePendingCalls (fst (linkDeclarations ex))
      extractionPendingCalls resolved `shouldBe` []

  describe "node arguments (4.5)" $ do
    it "a function's name resolves to its definition, and callers lists the cross-file caller" $ do
      (ex, _, _) <- built tmuxCorpus
      let g = buildGraphFromExtractions True [ex]
          idx = buildIndex g Map.empty
      def <- nodeAt ex "window.c" "window_find_by_id"
      lib <- nodeAt ex "compat.h" "strlcpy"
      resolveNodeArg "window_find_by_id" g idx `shouldBe` ResolvedSingle def
      resolveNodeArg "strlcpy" g idx `shouldBe` ResolvedSingle lib
      case callQuery Callers (const True) 1 def g of
        CallRows rs -> [ (crLabel r, crDistance r) | r <- rs ] `shouldBe` [("cmd_find_get_window", 1)]
        NoCallEdges -> expectationFailure "no callers"

    it "an unlinked name declared twice stays ambiguous" $ do
      (ex, _, _) <- built
        [ ("loop.h", "int main_loop(void);\n")
        , ("a.c", "int main_loop(void) { return 0; }\n"), ("b.c", "int main_loop(void) { return 1; }\n") ]
      let g = buildGraphFromExtractions True [ex]
      case resolveNodeArg "main_loop" g (buildIndex g Map.empty) of
        Ambiguous cs -> length cs `shouldBe` 3
        other -> expectationFailure ("expected ambiguous, got " ++ show other)

  describe "review fixtures (PR #373)" $ do
    it "f1: a static declaration links to nothing; a member definition does not implement a free prototype" $ do
      (ex, links, _) <- built
        [ ("api.h", "#ifndef API_H\n#define API_H\nint helper(int);\nvoid f(void);\nstatic void sp(void);\nextern int counter;\n#endif\n")
        , ("a.c", "#include \"api.h\"\nstatic void helper2(void);\nint main(void) { f(); sp(); helper2(); counter++; return helper(1); }\n")
        , ("b.c", "#include \"api.h\"\nint helper(int x) { return x; }\nint counter = 0;\n")
        , ("m.cpp", "struct A { void f(); };\nvoid A::f() {}\nvoid sp(void) {}\nvoid helper2(void) {}\n") ]
      mainF <- nodeAt ex "a.c" "main"
      spDecl <- nodeAt ex "api.h" "sp"
      fDecl <- nodeAt ex "api.h" "f"
      helper2Decl <- nodeAt ex "a.c" "helper2"
      helperDef <- nodeAt ex "b.c" "helper"
      -- only helper and counter link; sp, helper2 (static) and f (A::f is a member) do not
      sort (map snd (edgesOf Implements ex)) `shouldSatisfy` ((== 2) . length)
      [ t | (_, t) <- edgesOf Implements ex ] `shouldNotSatisfy` any (`elem` [spDecl, fDecl, helper2Decl])
      (dlsLinked links, dlsUnlinked links) `shouldBe` (2, 1)
      sort (callsFrom ex mainF) `shouldBe` sort [fDecl, spDecl, helper2Decl, helperDef]

    it "f7: a definition does not implement an overload prototype of another parameter list" $ do
      (ex, links, _) <- built
        [ ("o.hpp", "int f(char);\nint g(int);\nint k();\n")
        , ("o.cpp", "int f(double d) { return 0; }\nint g(int x) { return x; }\nint k(int x) { return x; }\n") ]
      fDecl <- nodeAt ex "o.hpp" "f"
      gDecl <- nodeAt ex "o.hpp" "g"
      kDecl <- nodeAt ex "o.hpp" "k"
      gDef <- nodeAt ex "o.cpp" "g"
      kDef <- nodeAt ex "o.cpp" "k"
      [ t | (_, t) <- edgesOf Implements ex ] `shouldNotSatisfy` elem fDecl
      edgesOf Implements ex `shouldBe` sort [(gDef, gDecl), (kDef, kDecl)]
      (dlsLinked links, dlsUnlinked links) `shouldBe` (2, 1)

    it "f4: a struct tag of the callee's name is no include-scoped candidate" $ do
      (ex, _, calls) <- built
        [ ("compat.h", "struct stat { int a; };\nint stat(const char *, struct stat *);\n")
        , ("compat.c", "#include \"compat.h\"\nint stat(const char *p, struct stat *s) { return 0; }\n")
        , ("use.c", "#include \"compat.h\"\nint go(void) { struct stat st; return stat(\"x\", &st); }\n") ]
      caller <- nodeAt ex "use.c" "go"
      def <- nodeAt ex "compat.c" "stat"
      callsFrom ex caller `shouldBe` [def]
      crsIncludeAmbiguous calls `shouldBe` 0

    it "f5: an .ipp definition links and is reached through the includes" $ do
      (ex, links, _) <- built
        [ ("api.hpp", "#include \"impl.ipp\"\nint work(int);\n")
        , ("impl.ipp", "int work(int x) { return x; }\n")
        , ("use.cpp", "#include \"api.hpp\"\nint go(void) { return work(2); }\n") ]
      decl <- nodeAt ex "api.hpp" "work"
      def <- nodeAt ex "impl.ipp" "work"
      caller <- nodeAt ex "use.cpp" "go"
      edgesOf Implements ex `shouldBe` [(def, decl)]
      dlsLinked links `shouldBe` 1
      callsFrom ex caller `shouldBe` [def]

    it "f6: declarations and definitions sharing a line keep the definitions and the call" $ do
      (ex, _, _) <- built
        [ ("one.c", "int g(int); int g(int a) { return a; }\nextern int x; int x = 1;\nint y = 2; extern int y;\nvoid h(void) { g(x); }\n") ]
      let symbols = sort [ (toText (nodeLabel n), isDeclaration n) | n <- Map.elems (extractionNodes ex)
                         , fmap toText (nodeKind n) `elem` map Just ["Function", "Variable"] ]
      symbols `shouldBe` [("g", False), ("h", False), ("x", False), ("y", False)]
      h <- nodeAt ex "one.c" "h"
      g <- nodeAt ex "one.c" "g"
      callsFrom ex h `shouldBe` [g]

  describe "incremental builds" $ do
    let relEdges g = Set.fromList [ (edgeSource e, edgeTarget e, edgeRelation e)
                                  | e <- Map.elems (gEdges g), edgeRelation e `elem` [Calls, Implements] ]
        -- the edges of an incremental build after @path@ changes to @body@
        -- in @before@, and of a full build of the changed corpus
        afterChange corpus0 (path, body) = do
          (full0, _, _) <- built corpus0
          let old = buildGraphFromExtractions True [full0]
              changed = [ if p == path then (p, body) else (p, b) | (p, b) <- corpus0 ]
          new <- extractOne (map fst changed) (path, body)
          let removed = Set.fromList [ nodeId n | n <- Map.elems (gNodes old)
                                                , toText (nodeSourceFile n) == T.pack path ]
              (inc, _, _, _) = resolveCorpusWithLinks [] (incrementalCorpus removed (Just old) new)
          (full1, _, _) <- built changed
          pure (relEdges (buildGraphFromExtractions True [inc]), relEdges (buildGraphFromExtractions True [full1]))

    it "a definition that disappears gives the calls of unchanged callers back to the declaration" $ do
      (inc, full) <- afterChange tmuxCorpus ("window.c", "#include \"tmux.h\"\n")
      inc `shouldBe` full
      (ex, _, _) <- built [ if p == "window.c" then (p, "#include \"tmux.h\"\n") else (p, b) | (p, b) <- tmuxCorpus ]
      decl <- nodeAt ex "tmux.h" "window_find_by_id"
      caller <- nodeAt ex "cmd-find.c" "cmd_find_get_window"
      full `shouldSatisfy` Set.member (caller, decl, Calls)

    it "a definition that becomes ambiguous drops the moved and include-resolved calls like a full build" $ do
      let corpus0 = tmuxCorpus ++ [ ("a.h", "int parse(const char *);\n")
                                 , ("p.c", "#include \"a.h\"\nint parse(const char *s) { return 0; }\n")
                                 , ("q.c", "int parse(const char *);\nint run(void) { return parse(\"x\"); }\n")
                                 , ("other.c", "int unrelated(void) { return 0; }\n") ]
      (inc, full) <- afterChange corpus0 ("other.c", "int parse(const char *s) { return 1; }\n")
      inc `shouldBe` full

    -- Known limitation (design.md, "Incremental builds"): a call of an
    -- unchanged caller that had no edge (unresolved or ambiguous) is not
    -- looked up again when another file makes it resolvable.
    it "a call left without an edge is not resolved again when another file changes" $ do
      let corpus0 = [ ("x.h", "void init(void);\n"), ("y.h", "void init(void);\n")
                   , ("x.c", "void init(void) { }\n"), ("y.c", "void init(void) { }\n")
                   , ("a.c", "#include \"x.h\"\n#include \"y.h\"\nint run(void) { init(); return 0; }\n") ]
      (inc, full) <- afterChange corpus0 ("y.c", "\n")
      (ex, _, _) <- built [ if p == "y.c" then (p, "\n") else (p, b) | (p, b) <- corpus0 ]
      run <- nodeAt ex "a.c" "run"
      def <- nodeAt ex "x.c" "init"
      full `shouldSatisfy` Set.member (run, def, Calls)
      inc `shouldNotSatisfy` Set.member (run, def, Calls)
      Set.delete (run, def, Calls) full `shouldBe` inc

    it "give the same implements and calls edges as a full build, whichever file changed" $ do
      (full, _, _) <- built tmuxCorpus
      let fullGraph = buildGraphFromExtractions True [full]
      mapM_ (\(path, body) -> do
                new <- extractOne (map fst tmuxCorpus) (path, body)
                let removed = Set.fromList [ nodeId n | n <- Map.elems (gNodes fullGraph)
                                                      , toText (nodeSourceFile n) == T.pack path ]
                    (resolved, _, _, _) = resolveCorpusWithLinks [] (incrementalCorpus removed (Just fullGraph) new)
                relEdges (buildGraphFromExtractions True [resolved]) `shouldBe` relEdges fullGraph)
            tmuxCorpus

  describe "the pipeline on a three-file C fixture (3.2)" $ do
    it "writes the implements edge to graph.json and logs the counts" $
      withSystemTempDirectory "graphos-cdecl" $ \tmp -> do
        let input = tmp </> "src"
            files = [ ("util.h", "int helper(int);\nint missing(void);\n")
                    , ("util.c", "#include \"util.h\"\nint helper(int x) { return x; }\n")
                    , ("main.c", "#include \"util.h\"\nint main(void) { return helper(1); }\n") ]
        mapM_ (\(rel, body) -> do
                createDirectoryIfMissing True (takeDirectory (input </> rel))
                BS.writeFile (input </> rel) (TE.encodeUtf8 body)) files
        absInput <- makeAbsolute input
        logEnv <- defaultLogEnv LogError
        obsEnv <- initObservability LogError defaultOtelConfig Nothing (tmp </> "debug")
        let out = tmp </> "out"
            cfg = defaultConfig
              { cfgInputPath = absInput, cfgOutputDir = out, cfgNoViz = True
              , cfgNoCluster = True, cfgFresh = True, cfgMetricsPort = Nothing
              , cfgNoObservability = True }
        r <- runPipeline (productionAppEnv logEnv obsEnv) cfg
        either (\e -> expectationFailure ("pipeline failed: " ++ T.unpack e)) (const (pure ())) r
        lr <- loadGraphFromFile (out </> "graph.json")
        case lr of
          Left e -> expectationFailure (T.unpack e)
          Right loaded -> do
            let g = lrGraph loaded
                labelOf i = maybe "" (toText . nodeLabel) (Map.lookup i (gNodes g))
                fileOf i = maybe "" (T.takeWhileEnd (/= '/') . toText . nodeSourceFile) (Map.lookup i (gNodes g))
                rel r' = sort [ ((labelOf (edgeSource e), fileOf (edgeSource e)), (labelOf (edgeTarget e), fileOf (edgeTarget e)))
                              | e <- Map.elems (gEdges g), edgeRelation e == r' ]
            rel Implements `shouldBe` [(("helper", "util.c"), ("helper", "util.h"))]
            rel Calls `shouldBe` [(("main", "main.c"), ("helper", "util.c"))]
            -- the include-resolved edge says how it was resolved, so an
            -- incremental build can resolve it again
            [ edgeExtra e | e <- Map.elems (gEdges g), edgeRelation e == Calls ]
              `shouldSatisfy` all (\x -> case x of
                                    Just (Object o) -> KM.lookup "resolution" o == Just (String "includes")
                                                       && KM.lookup "callee" o == Just (String "helper")
                                    _ -> False)
        -- the build-log line of the same corpus carries the counts
        (_, links, calls) <- built files
        let line = callResolutionLogLine links calls
        (dlsLinked links, dlsUnlinked links) `shouldBe` (1, 1)
        line `shouldSatisfy` isInfixOf "C/C++ declarations: 1 linked, 1 unlinked, 0 ambiguous"
        line `shouldSatisfy` isInfixOf "include-scoped calls: 1 resolved, 0 unresolved, 0 ambiguous"
