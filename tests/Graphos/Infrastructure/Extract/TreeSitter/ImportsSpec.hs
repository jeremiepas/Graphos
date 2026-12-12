{-# LANGUAGE OverloadedStrings #-}
-- | @imports@ edges for Go, Rust, Ruby, Java, Kotlin (and Python, see
-- "Graphos.Infrastructure.Extract.TreeSitter.PythonImportsSpec"): real tree-sitter
-- parse of small on-disk projects (written to a temp directory), then
-- 'withImportEdges' — the same path the production extraction port takes.
module Graphos.Infrastructure.Extract.TreeSitter.ImportsSpec (spec) where

import Test.Hspec
import Data.Aeson (Value(..), decode, encode)
import qualified Data.Set as Set
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Short (toText)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>), takeDirectory)
import System.IO.Temp (withSystemTempDirectory)

import Graphos.Domain.Config (Granularity(..))
import Graphos.Domain.Types (Node(..), Edge(..), Relation(..), Extraction(..))
import Graphos.Domain.Extraction (ImportContext(..), emptyImportContext)
import Graphos.Infrastructure.Extract.TreeSitter.Core (parseWithGrammar, mkSourceFile, defaultTruncationBudget)
import Graphos.Infrastructure.Extract.TreeSitter.Convert (tsNodesToExtraction)
import Graphos.Infrastructure.Extract.TreeSitter.Imports
import Graphos.Infrastructure.Wiring (getGrammarPtr)
import Graphos.UseCase.Extract.Core (includeAwareFingerprint, includeContextDigest, pruneMissingIncludes)

-- | Write @files@ (relative path, content) under @root@.
writeTree :: FilePath -> [(FilePath, Text)] -> IO ()
writeTree root = mapM_ $ \(rel, body) -> do
  let p = root </> rel
  createDirectoryIfMissing True (takeDirectory p)
  BS.writeFile p (TE.encodeUtf8 body)

-- | Extraction of one file, import edges included.
extractFile :: String -> FilePath -> IO Extraction
extractFile grammar path = do
  src <- BS.readFile path
  case getGrammarPtr grammar of
    Nothing -> fail ("no grammar " ++ grammar)
    Just lang -> do
      parsed <- parseWithGrammar lang src
      case parsed of
        Nothing -> fail ("parse failed: " ++ path)
        Just ts -> withImportEdges emptyImportContext grammar path ts (tsNodesToExtraction (mkSourceFile path "") GranularityFunction defaultTruncationBudget ts)

-- | (target source_file, weight, extra) of every imports edge.
importTargets :: Extraction -> [(Text, Double, Value)]
importTargets ex =
  sort [ (toText (nodeSourceFile n), edgeWeight e, maybe Null id (edgeExtra e))
       | e <- Map.elems (extractionEdges ex), edgeRelation e == Imports
       , Just n <- [Map.lookup (edgeTarget e) (extractionNodes ex)] ]

targetFiles :: Extraction -> [Text]
targetFiles ex = sort [f | (f, _, _) <- importTargets ex]

extraField :: Text -> Value -> Maybe Value
extraField k (Object o) = KM.lookup (Key.fromText k) o
extraField _ _ = Nothing

-- | A file that emits @Import@ nodes must also emit @imports@ edges
-- ('import-resolution': no orphan import nodes).
noOrphanImports :: Extraction -> Expectation
noOrphanImports ex =
  [ n | n <- Map.elems (extractionNodes ex), fmap toText (nodeKind n) == Just "Import" ]
    `shouldSatisfy` \imports -> null imports || not (null (importTargets ex))

-- | Every imports edge leaves the file's module node.
sourcesAreModule :: Extraction -> Expectation
sourcesAreModule ex =
  [ fmap toText (nodeKind =<< Map.lookup (edgeSource e) (extractionNodes ex))
  | e <- Map.elems (extractionEdges ex), edgeRelation e == Imports ]
    `shouldSatisfy` all (== Just "Module")

-- | The include context of an in-memory corpus rooted at the current
-- directory (paths as a single-root build of @.@ writes them).
includeCtx :: [FilePath] -> ImportContext
includeCtx files =
  let (roots, index) = includeContext ["."] files
  in emptyImportContext { icIncludeRoots = roots, icIncludeFiles = index }

-- | Where the include of @spec@ (quoted unless @angle@) in @file@ resolves.
includeTarget :: [FilePath] -> FilePath -> Bool -> Text -> IncludeResolution
includeTarget files file angle spec' =
  resolveIncludeSite (includeCtx files) file
    (ImportSite LangC (if angle then "include <>" else "include") spec' Nothing 1 [] 0 [] False False)

-- | Parse a C/C++ source in memory and add its include edges against @ctx@.
extractC :: ImportContext -> String -> FilePath -> Text -> IO Extraction
extractC ctx grammar path body = do
  Just lang <- pure (getGrammarPtr grammar)
  parsed <- parseWithGrammar lang (TE.encodeUtf8 body)
  case parsed of
    Nothing -> fail ("parse failed: " ++ path)
    Just ts -> withImportEdges ctx grammar path ts
                 (tsNodesToExtraction (mkSourceFile path "") GranularityFunction defaultTruncationBudget ts)

-- | Id of the module node the extraction of @path@ emits.
moduleIdOf :: String -> FilePath -> Text -> IO Text
moduleIdOf grammar path body = do
  ex <- extractC emptyImportContext grammar path body
  case [ nodeId n | n <- Map.elems (extractionNodes ex), fmap toText (nodeKind n) == Just "Module" ] of
    (i : _) -> pure i
    [] -> fail ("no module node for " ++ path)

spec :: Spec
spec = describe "tree-sitter imports edges (Go, Rust, Ruby, Java, Kotlin)" $ do
  -- import-resolution, "C and C++ include resolution" (tree-sitter-missing-grammars)
  describe "C/C++ includes" $ do
    let corpus = [ "src/cmd.c", "src/tmux.h", "src/format.cc", "include/fmt/core.h"
                 , "lib/include/util.h", "README.md" ]

    it "computes include roots: repository root, src, then include directories" $
      fst (includeContext ["."] corpus) `shouldBe` ["", "src", "include", "lib/include"]

    it "resolves a quoted include next to the including file" $
      includeTarget corpus "src/cmd.c" False "tmux.h" `shouldBe` IncludeFile "src/tmux.h"

    it "resolves a quoted include through an include root" $
      includeTarget corpus "src/format.cc" False "fmt/core.h" `shouldBe` IncludeFile "include/fmt/core.h"

    it "prefers the including directory over an include root" $
      includeTarget (corpus ++ ["include/tmux.h"]) "src/cmd.c" False "tmux.h"
        `shouldBe` IncludeFile "src/tmux.h"

    it "resolves ../ in a quoted include" $
      includeTarget corpus "include/fmt/core.h" False "../../src/tmux.h" `shouldBe` IncludeFile "src/tmux.h"

    it "keeps the path form of the corpus (./ prefix)" $
      includeTarget ["./src/cmd.c", "./src/tmux.h"] "./src/cmd.c" False "tmux.h"
        `shouldBe` IncludeFile "./src/tmux.h"

    it "an angle include resolves against the include roots only" $ do
      includeTarget corpus "src/cmd.c" True "fmt/core.h" `shouldBe` IncludeFile "include/fmt/core.h"
      -- src/ is an include root, so <tmux.h> reaches src/tmux.h; a sibling
      -- header outside every root is not reached by <...>
      includeTarget corpus "src/cmd.c" True "tmux.h" `shouldBe` IncludeFile "src/tmux.h"
      includeTarget ["a/x.c", "a/y.h"] "a/x.c" True "y.h" `shouldBe` IncludeExternal

    it "a system header is external:stdio.h" $
      includeTarget corpus "src/cmd.c" True "stdio.h" `shouldBe` IncludeExternal

    it "an unresolved quoted include is external and counted unresolved" $ do
      let ctx = includeCtx corpus
      ex <- extractC ctx "c" "src/cmd.c" "#include \"missing.h\"\n#include <stdio.h>\n#include \"tmux.h\"\n"
      includeCounts ex `shouldBe` (1, 1, 1, 0)
      targetFiles ex `shouldBe` sort ["external:missing.h", "external:stdio.h", "src/tmux.h"]

    it "the edge targets the module node the included file's extraction emits" $ do
      let ctx = includeCtx corpus
      ex <- extractC ctx "c" "src/cmd.c" "#include \"tmux.h\"\nint main(void) { return 0; }\n"
      header <- moduleIdOf "cpp" "src/tmux.h" "struct cmd_entry { const char *name; };\n"
      src <- moduleIdOf "c" "src/cmd.c" "int main(void) { return 0; }\n"
      [ (edgeSource e, edgeTarget e) | e <- Map.elems (extractionEdges ex), edgeRelation e == Imports ]
        `shouldBe` [(src, header)]
      sourcesAreModule ex
      noOrphanImports ex

    it "one edge per including file and target, whatever the number of directives" $ do
      ex <- extractC (includeCtx corpus) "c" "src/cmd.c" "#include \"tmux.h\"\n#include \"tmux.h\"\n"
      length [ () | e <- Map.elems (extractionEdges ex), edgeRelation e == Imports ] `shouldBe` 1

    it "a macro include produces no edge and leaves no orphan Import node" $ do
      ex <- extractC (includeCtx corpus) "c" "src/cmd.c" "#include CONFIG_HEADER\nint x;\n"
      importTargets ex `shouldBe` []
      [ n | n <- Map.elems (extractionNodes ex), fmap toText (nodeKind n) == Just "Import" ] `shouldBe` []

    it "C++: <vector> becomes an edge to external:vector, no orphan Import" $ do
      ex <- extractC emptyImportContext "cpp" "a.cpp" "#include <vector>\nnamespace shop { int f(); }\n"
      targetFiles ex `shouldBe` ["external:vector"]
      sourcesAreModule ex
      noOrphanImports ex

    -- review of #351: two libraries ship a header of the same name
    describe "two libraries with a util.h each" $ do
      let libs = [ "liba/include/util.h", "liba/src/a.c", "libb/include/util.h", "libb/src/b.c", "main.c" ]

      it "a library's own include/ wins, quoted or angle" $ do
        includeTarget libs "libb/src/b.c" False "util.h" `shouldBe` IncludeFile "libb/include/util.h"
        includeTarget libs "libb/src/b.c" True "util.h" `shouldBe` IncludeFile "libb/include/util.h"
        includeTarget libs "liba/src/a.c" True "util.h" `shouldBe` IncludeFile "liba/include/util.h"

      it "a file outside both libraries is ambiguous, counted and never guessed" $ do
        includeTarget libs "main.c" False "util.h"
          `shouldBe` IncludeAmbiguous ["liba/include/util.h", "libb/include/util.h"]
        ex <- extractC (includeCtx libs) "c" "main.c" "#include \"util.h\"\n"
        includeCounts ex `shouldBe` (0, 0, 0, 1)
        targetFiles ex `shouldBe` ["external:util.h"]
        noOrphanImports ex

    it "external header ids carry the language, apart from a Python module of the same name" $ do
      ex <- extractC emptyImportContext "cpp" "a.cpp" "#include <string>\n"
      [ edgeTarget e | e <- Map.elems (extractionEdges ex), edgeRelation e == Imports ]
        `shouldSatisfy` all ("c:string" `T.isSuffixOf`)

    it "foo.c and foo.h in one directory keep distinct node ids" $ do
      c <- extractC emptyImportContext "c" "src/foo.c" "#include \"foo.h\"\nint foo(void) { return 0; }\n"
      h <- extractC emptyImportContext "cpp" "src/foo.h" "#include <stddef.h>\nint foo(void);\nstruct foo { int n; };\n"
      let ownIds ex' = Set.fromList [ nodeId n | n <- Map.elems (extractionNodes ex'), nodeLineStart n /= Nothing ]
      Set.toList (Set.intersection (ownIds c) (ownIds h)) `shouldBe` []
      -- foo.h's include stays foo.h's, contained by foo.h's module node
      let hIncludes = [ n | n <- Map.elems (extractionNodes h), fmap toText (nodeKind n) == Just "Import" ]
      map (toText . nodeSourceFile) hIncludes `shouldBe` ["src/foo.h"]

    it "a non-C file keeps its extension-less id stem" $ do
      ex <- extractC emptyImportContext "cpp" "src/foo.h" "int x;\n"
      Just lang <- pure (getGrammarPtr "python")
      Just ts <- parseWithGrammar lang "x = 1\n"
      let py = tsNodesToExtraction (mkSourceFile "src/foo.py" "") GranularityFunction defaultTruncationBudget ts
      [ nodeId n | n <- Map.elems (extractionNodes py), fmap toText (nodeKind n) == Just "Module" ]
        `shouldSatisfy` all ("_foo_Module:" `T.isInfixOf`)
      [ nodeId n | n <- Map.elems (extractionNodes ex), fmap toText (nodeKind n) == Just "Module" ]
        `shouldSatisfy` all ("_foo.h_Module:" `T.isInfixOf`)

  describe "include context in the cache key and in watch mode" $ do
    let ctxA = includeCtx ["src/a.c", "src/a.h"]
        ctxB = includeCtx ["src/a.c", "src/a.h", "src/b.h"]
        base fp = "cfg;file=" <> T.pack fp

    it "changes the key of C/C++ files only, when the C/C++ file set changes" $ do
      let dA = includeContextDigest ctxA
          dB = includeContextDigest ctxB
      dA `shouldNotBe` dB
      includeAwareFingerprint dA base "src/x.ts" `shouldBe` base "src/x.ts"
      includeAwareFingerprint dA base "src/a.c" `shouldNotBe` includeAwareFingerprint dB base "src/a.c"
      includeAwareFingerprint dA base "src/a.hpp" `shouldNotBe` base "src/a.hpp"

    it "decodes a context saved before the include fields existed" $ do
      let old = "{\"icPythonRoots\":[\"src\"],\"icPythonRootsConfigured\":false,\"icPythonNames\":{},\"icCorpusBounds\":[\".\"]}"
      fmap (\c -> (icPythonRoots c, icIncludeRoots c, Map.null (icIncludeFiles c))) (decode old)
        `shouldBe` Just (["src"], [], True)
      decode (encode ctxB) `shouldBe` Just ctxB

    it "watch mode drops the headers deleted since the last full build" $
      withSystemTempDirectory "graphos-includes" $ \tmp -> do
        writeTree tmp [("a.h", "int a;\n")]
        kept <- pruneMissingIncludes (Map.fromList [("a.h", tmp </> "a.h"), ("gone.h", tmp </> "gone.h")])
        Map.keys kept `shouldBe` ["a.h"]

  describe "Scala and Elixir imports" $ around (withSystemTempDirectory "graphos-imports-se") $ do
    it "Scala: imports resolve like Java, selectors and wildcards included" $ \tmp -> do
      writeTree tmp
        [ ("src/main/scala/shop/model/Item.scala", "package shop.model\nclass Item\n")
        , ("src/main/scala/shop/model/Price.scala", "package shop.model\nclass Price\n")
        , ("src/main/scala/shop/Main.scala", T.unlines
            [ "package shop", "import shop.model.Item", "import shop.model.{Price => P}"
            , "import scala.collection.mutable._", "object Main" ])
        ]
      ex <- extractFile "scala" (tmp </> "src/main/scala/shop/Main.scala")
      targetFiles ex `shouldBe` sort
        [ T.pack (tmp </> "src/main/scala/shop/model/Item.scala")
        , T.pack (tmp </> "src/main/scala/shop/model/Price.scala")
        , "external:scala.collection.mutable.*" ]
      sourcesAreModule ex
      noOrphanImports ex

    it "Elixir: alias/import/use resolve to the defmodule node by name, else external" $ \tmp -> do
      writeTree tmp
        [ ("mix.exs", "defmodule Shop.MixProject do\nend\n")
        , ("lib/shop/cart_item.ex", "defmodule Shop.CartItem do\n  def n, do: 1\nend\n")
        , ("lib/shop/cart.ex", T.unlines
            [ "defmodule Shop.Cart do", "  alias Shop.CartItem", "  use GenServer"
            , "  import :lists", "  def total(c), do: 0", "end" ])
        ]
      ex <- extractFile "elixir" (tmp </> "lib/shop/cart.ex")
      item <- extractFile "elixir" (tmp </> "lib/shop/cart_item.ex")
      let itemModule = [ nodeId n | n <- Map.elems (extractionNodes item)
                                  , fmap toText (nodeKind n) == Just "Module", toText (nodeLabel n) == "Shop.CartItem" ]
          targets = [ edgeTarget e | e <- Map.elems (extractionEdges ex), edgeRelation e == Imports ]
      length itemModule `shouldBe` 1
      targets `shouldSatisfy` (\ts -> all (`elem` ts) itemModule)
      targetFiles ex `shouldBe` sort ["external:GenServer", "external:lists", T.pack (tmp </> "lib/shop/cart_item.ex")]
      sourcesAreModule ex
      noOrphanImports ex

    it "Elixir: module names follow Macro.underscore" $ \_ -> do
      elixirModulePath "Shop.CartItem" `shouldBe` Just "shop/cart_item.ex"
      elixirModulePath "MyApp.HTTPClient" `shouldBe` Just "my_app/http_client.ex"
      elixirModulePath ":lists" `shouldBe` Nothing

  describe "parseUseTree" $ do
    it "expands groups, self, globs and aliases" $
      map (\u -> (upSegs u, upGlob u, upAlias u)) (parseUseTree "crate::a::{self, b::C, d::*, e as f}")
        `shouldBe` [ (["crate", "a"], False, Nothing)
                   , (["crate", "a", "b", "C"], False, Nothing)
                   , (["crate", "a", "d"], True, Nothing)
                   , (["crate", "a", "e"], False, Just "f") ]
    it "keeps a leading :: and nests groups" $
      map (\u -> (upAbsolute u, upSegs u)) (parseUseTree "::x::{y::{z, w}, /* c */ v}")
        `shouldBe` [(True, ["x", "y", "z"]), (True, ["x", "y", "w"]), (True, ["x", "v"])]
    it "rejects text that is not a use tree" $
      parseUseTree "a::b; fn" `shouldBe` []

  describe "manifests" $ do
    it "reads the go.mod module path" $
      parseGoModule "// c\nmodule example.com/shop // x\n\ngo 1.22\n" `shouldBe` Just "example.com/shop"
    it "reads Cargo.toml package, lib and path/workspace deps" $ do
      let cm = parseCargoManifest $ T.unlines
            [ "[package]", "name = \"my-app\"", "[lib]", "name = \"mylib\""
            , "[dependencies]", "core-lib = { workspace = true }", "serde = \"1\""
            , "[target.'cfg(unix)'.dependencies.local-dep]", "path = \"../local\"" ]
      cmPackageName cm `shouldBe` Just "my-app"
      cmLibName cm `shouldBe` Just "mylib"
      Map.keys (cmDeps cm) `shouldBe` ["core_lib", "local_dep", "serde"]

  around (withSystemTempDirectory "graphos-imports") $ do
    it "Go: internal package → one edge per non-test file (weight 1/n), alias kept, stdlib external" $ \tmp -> do
      writeTree tmp
        [ ("go.mod", "module example.com/shop\n\ngo 1.22\n")
        , ("cmd/main.go", T.unlines
            [ "package main", "", "import (", "\t\"fmt\""
            , "\tm \"example.com/shop/internal/model\""
            , "\t\"example.com/shop/internal/store\"", "\t_ \"embed\"", ")"
            , "", "func main() { fmt.Println(m.Cart{}, store.New()) }" ])
        , ("internal/model/cart.go", "package model\n\ntype Cart struct{}\n")
        , ("internal/model/item.go", "package model\n\ntype Item struct{}\n")
        , ("internal/model/cart_test.go", "package model\n")
        , ("internal/store/store.go", "package store\n\nimport \"example.com/shop/internal/model\"\n\nfunc New() model.Cart { return model.Cart{} }\n")
        ]
      ex <- extractFile "go" (tmp </> "cmd/main.go")
      targetFiles ex `shouldBe`
        sort [ "external:embed", "external:fmt"
             , T.pack (tmp </> "internal/model/cart.go"), T.pack (tmp </> "internal/model/item.go")
             , T.pack (tmp </> "internal/store/store.go") ]
      let model = [ (w, x) | (f, w, x) <- importTargets ex, "internal/model/" `T.isInfixOf` f ]
      map fst model `shouldBe` [0.5, 0.5]
      map (extraField "alias" . snd) model `shouldBe` replicate 2 (Just (String "m"))
      map (extraField "package_files" . snd) model `shouldBe` replicate 2 (Just (Number 2))
      [ extraField "alias" x | (f, _, x) <- importTargets ex, f == "external:embed" ] `shouldBe` [Just (String "_")]
      sourcesAreModule ex
      store <- extractFile "go" (tmp </> "internal/store/store.go")
      targetFiles store `shouldBe` sort (map (T.pack . (tmp </>)) ["internal/model/cart.go", "internal/model/item.go"] ++ ["external:example.com/shop/internal/model"])

    xit "Rust: crate/super/self/group/glob, workspace crate, fn-body use, repeated use" $ \tmp -> do
      writeTree tmp
        [ ("Cargo.toml", T.unlines
            [ "[workspace]", "members = [\"crates/*\"]", "", "[workspace.dependencies]"
            , "core-lib = { path = \"crates/core-lib\", version = \"0.1\" }", "serde = \"1\"" ])
        , ("crates/core-lib/Cargo.toml", "[package]\nname = \"core-lib\"\n\n[dependencies]\nserde = { workspace = true }\n")
        , ("crates/core-lib/src/lib.rs", "pub mod model;\npub mod util;\n")
        , ("crates/core-lib/src/util.rs", "pub mod fmt;\npub fn helper() {}\n")
        , ("crates/core-lib/src/util/fmt.rs", "use serde::Serialize;\npub fn render() {}\n")
        , ("crates/core-lib/src/model/mod.rs", "pub mod item;\nuse crate::util::{self, fmt::*};\npub enum Kind { A }\n")
        , ("crates/core-lib/src/model/item.rs", T.unlines
            [ "use std::fmt;", "use super::Kind;", "use crate::util::helper;", "pub struct Item;"
            , "fn build() {", "    use crate::util::fmt::render;", "    render();", "}"
            , "mod tests {", "    use super::*;", "    use crate::util::helper;", "}" ])
        , ("crates/app/Cargo.toml", "[package]\nname = \"app\"\n\n[dependencies]\ncore-lib = { workspace = true }\nanyhow = \"1\"\n")
        , ("crates/app/src/main.rs", T.unlines
            [ "mod cli;", "use core_lib::model::{item::Item, Kind};", "use anyhow::Result;"
            , "use cli::run;", "enum Color { Red }", "use Color::*;", "fn main() {}" ])
        , ("crates/app/src/cli.rs", "use ::core_lib::util;\npub fn run() {}\n")
        ]
      let f = T.pack . (tmp </>)
      item <- extractFile "rust" (tmp </> "crates/core-lib/src/model/item.rs")
      targetFiles item `shouldBe` sort
        [ "external:std", f "crates/core-lib/src/model/mod.rs", f "crates/core-lib/src/util.rs"
        , f "crates/core-lib/src/util/fmt.rs" ]
      sourcesAreModule item
      -- one Import node per occurrence: the repeated `use crate::util::helper;`
      -- (module level + mod tests) and the `use` inside fn build
      let imports = [ (toText (nodeLabel n), nodeLineStart n)
                    | n <- Map.elems (extractionNodes item), fmap toText (nodeKind n) == Just "Import" ]
      [l | (t, l) <- imports, t == "use crate::util::helper;"] `shouldMatchList` [Just 3, Just 11]
      [l | (t, l) <- imports, t == "use crate::util::fmt::render;"] `shouldBe` [Just 6]

      modrs <- extractFile "rust" (tmp </> "crates/core-lib/src/model/mod.rs")
      targetFiles modrs `shouldBe` sort [f "crates/core-lib/src/util.rs", f "crates/core-lib/src/util/fmt.rs"]

      mainrs <- extractFile "rust" (tmp </> "crates/app/src/main.rs")
      targetFiles mainrs `shouldBe` sort
        [ "external:anyhow", f "crates/app/src/cli.rs"
        , f "crates/core-lib/src/model/item.rs", f "crates/core-lib/src/model/mod.rs" ]
      cli <- extractFile "rust" (tmp </> "crates/app/src/cli.rs")
      targetFiles cli `shouldBe` [f "crates/core-lib/src/util.rs"]

    it "Ruby: require_relative, require of a lib/ file, gem; no junk targets" $ \tmp -> do
      writeTree tmp
        [ ("Gemfile", "source \"https://rubygems.org\"\n")
        , ("lib/shop/pricing.rb", "module Shop; module Pricing; end; end\n")
        , ("app/helpers/money.rb", "module Money; end\n")
        , ("app/models/cart.rb", T.unlines
            [ "require_relative \"../helpers/money\"", "require 'shop/pricing'", "require \"json\""
            , "require \"x/#{name}\"", "require File.join(\"a\", \"b\")", "require_relative \"missing\""
            , "class Cart", "  def total", "    require 'bigdecimal'", "  end", "end" ])
        ]
      ex <- extractFile "ruby" (tmp </> "app/models/cart.rb")
      targetFiles ex `shouldBe` sort
        [ "external:bigdecimal", "external:json"
        , T.pack (tmp </> "app/helpers/money.rb"), T.pack (tmp </> "lib/shop/pricing.rb") ]
      sourcesAreModule ex
      [ extraField "via" x | (t, _, x) <- importTargets ex, "money.rb" `T.isSuffixOf` t ]
        `shouldBe` [Just (String "require_relative")]

    it "Java: package path under a source root, wildcard and static imports, JDK external" $ \tmp -> do
      writeTree tmp
        [ ("src/main/java/org/example/App.java", T.unlines
            [ "package org.example;", ""
            , "import java.util.List;"
            , "import org.example.model.Cart;"
            , "import org.example.util.*;"
            , "import static org.example.util.Money.zero;"
            , "", "public class App { }" ])
        , ("src/main/java/org/example/model/Cart.java", "package org.example.model;\npublic class Cart { }\n")
        , ("src/main/java/org/example/util/Money.java", "package org.example.util;\npublic class Money { }\n")
        , ("src/main/java/org/example/util/Clock.java", "package org.example.util;\npublic class Clock { }\n")
        ]
      ex <- extractFile "java" (tmp </> "src/main/java/org/example/App.java")
      let f = T.pack . (tmp </>)
      targetFiles ex `shouldBe` sort
        [ "external:java.util.List"
        , f "src/main/java/org/example/model/Cart.java"
        , f "src/main/java/org/example/util/Clock.java"
        , f "src/main/java/org/example/util/Money.java" ]
      sourcesAreModule ex
      -- the static import reaches the class, not a `Money/zero.java` that
      -- does not exist
      [ extraField "via" x | (t, _, x) <- importTargets ex, "util/Money.java" `T.isSuffixOf` t ]
        `shouldBe` [Just (String "import static")]
      -- a wildcard package import spreads its weight over the package files
      [ w | (t, w, _) <- importTargets ex, "util/Clock.java" `T.isSuffixOf` t ] `shouldBe` [0.5]

    it "Java: a test class resolves both the main class it imports and a test-only helper" $ \tmp -> do
      writeTree tmp
        [ ("src/main/java/org/example/Cart.java", "package org.example;\npublic class Cart { }\n")
        , ("src/test/java/org/example/Fixtures.java", "package org.example;\npublic class Fixtures { }\n")
        , ("src/test/java/org/example/app/CartTest.java", T.unlines
            [ "package org.example.app;", ""
            , "import org.example.Cart;"
            , "import org.example.Fixtures;"
            , "import org.example.missing.Absent;"
            , "", "public class CartTest { }" ])
        ]
      ex <- extractFile "java" (tmp </> "src/test/java/org/example/app/CartTest.java")
      let f = T.pack . (tmp </>)
      targetFiles ex `shouldBe` sort
        [ "external:org.example.missing.Absent"          -- not in the corpus: not fabricated
        , f "src/main/java/org/example/Cart.java"
        , f "src/test/java/org/example/Fixtures.java" ]
      sourcesAreModule ex

    it "Java: a same-package wildcard import never targets the importing file" $ \tmp -> do
      writeTree tmp
        [ ("src/main/java/org/example/App.java", "package org.example;\nimport org.example.*;\npublic class App { }\n")
        ]
      ex <- extractFile "java" (tmp </> "src/main/java/org/example/App.java")
      targetFiles ex `shouldBe` ["external:org.example.*"]

    it "Kotlin: imports resolve against src/main/kotlin, then Java interop, then external" $ \tmp -> do
      writeTree tmp
        [ ("src/main/kotlin/org/example/App.kt", T.unlines
            [ "package org.example", ""
            , "import org.example.model.Cart"
            , "import org.example.legacy.Ledger"
            , "import kotlin.collections.List"
            , "", "class App" ])
        , ("src/main/kotlin/org/example/model/Cart.kt", "package org.example.model\nclass Cart\n")
        , ("src/main/java/org/example/legacy/Ledger.java", "package org.example.legacy;\npublic class Ledger { }\n")
        ]
      ex <- extractFile "kotlin" (tmp </> "src/main/kotlin/org/example/App.kt")
      let f = T.pack . (tmp </>)
      targetFiles ex `shouldBe` sort
        [ "external:kotlin.collections.List"
        , f "src/main/java/org/example/legacy/Ledger.java"   -- Kotlin/Java interop
        , f "src/main/kotlin/org/example/model/Cart.kt" ]
      sourcesAreModule ex
      noOrphanImports ex
      [ extraField "lang" x | (_, _, x) <- importTargets ex ] `shouldBe` replicate 3 (Just (String "kotlin"))

    -- The `import-resolution` spec forbids emitting an Import node without an
    -- imports edge. PHP/Perl/C# write their specifiers unquoted, so the edge
    -- comes from the bare-specifier path in Convert, not from a resolver here.
    it "PHP/Perl/C#: unquoted import forms still produce imports edges" $ \tmp -> do
      writeTree tmp
        [ ("a.php", "<?php\nnamespace Shop;\nuse Vendor\\Lib\\Util;\nclass C {}\n")
        , ("a.pl", "package Shop;\nuse Foo::Bar;\nsub t { 1 }\n")
        , ("a.cs", "using System.Text;\nusing static System.Math;\nnamespace Shop { class C {} }\n")
        ]
      php <- extractFile "php" (tmp </> "a.php")
      targetFiles php `shouldBe` ["external:Vendor\\Lib\\Util"]
      noOrphanImports php
      perl <- extractFile "perl" (tmp </> "a.pl")
      targetFiles perl `shouldBe` ["external:Foo::Bar"]
      noOrphanImports perl
      cs <- extractFile "csharp" (tmp </> "a.cs")
      targetFiles cs `shouldBe` sort ["external:System.Math", "external:System.Text"]
      noOrphanImports cs
      -- these are imports, not TypeScript-style re-exports
      [ extraField "re-export" x | (_, _, x) <- importTargets cs ] `shouldBe` [Nothing, Nothing]

    -- Python (python-import-resolution 3.5): an unresolved statement leaves
    -- no Import node, every other one has its edge.
    it "Python: no orphan import nodes" $ \tmp -> do
      writeTree tmp
        [ ("pyproject.toml", "[project]\nname = \"shop\"\n")
        , ("shop/__init__.py", "")
        , ("shop/cart.py", "import os\nfrom .model import Item\nfrom ... import x\n")
        , ("shop/model.py", "class Item: ...\n")
        ]
      ex <- extractFile "python" (tmp </> "shop/cart.py")
      targetFiles ex `shouldBe` sort ["external:os", T.pack (tmp </> "shop/model.py")]
      sourcesAreModule ex
      noOrphanImports ex
      -- `from ... import x` climbs above the root: its Import node is gone
      [ nodeLineStart n | n <- Map.elems (extractionNodes ex), fmap toText (nodeKind n) == Just "Import" ]
        `shouldSatisfy` ((== [Just 1, Just 2]) . sort)

    it "leaves other grammars untouched" $ \tmp -> do
      writeTree tmp [("a.ts", "import { x } from './b';\n"), ("b.ts", "export const x = 1;\n")]
      src <- BS.readFile (tmp </> "a.ts")
      Just lang <- pure (getGrammarPtr "typescript")
      Just ts <- parseWithGrammar lang src
      let plain = tsNodesToExtraction (mkSourceFile (tmp </> "a.ts") "") GranularityFunction defaultTruncationBudget ts
      withImportEdges emptyImportContext "typescript" (tmp </> "a.ts") ts plain `shouldReturn` plain
