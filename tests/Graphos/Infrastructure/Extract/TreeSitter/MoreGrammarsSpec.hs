{-# LANGUAGE OverloadedStrings #-}
-- | The grammars of remaining-language-grammars (#158): Nix, Lua, Zig,
-- Julia, Swift, Dart, Objective-C and PowerShell. Each file goes through the
-- production tree-sitter path ('epParseWithGrammar': parse, reshaping pass,
-- conversion, import edges), so the checks see what a build writes.
module Graphos.Infrastructure.Extract.TreeSitter.MoreGrammarsSpec (spec) where

import Test.Hspec
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Short (toText)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

import Graphos.Domain.Config
  ( Granularity(..), ExtractorConfig(..), ExtractorMode(..), defaultExtractors
  , FileExtensionConfig(..), defaultFileExtensions, defaultGraphosConfig, defaultOtelConfig
  , builtInExtractorGrammars )
import Graphos.Domain.Config.Extraction (fileLevelExtensions)
import Graphos.Domain.Extraction (ImportContext(..), emptyImportContext)
import Graphos.Domain.Types
  ( Node(..), Edge(..), Relation(..), Extraction(..), PipelineConfig(..), Detection(..)
  , FileCategory(..), emptyExclusionCounts )
import Graphos.Domain.Types.Pipeline (defaultConfig)
import Graphos.Infrastructure.Extract.TreeSitter.Grammar (LanguageInfo(..), languageForExt)
import Graphos.Infrastructure.Extract.TreeSitter.Imports (includeContext)
import Graphos.Infrastructure.Logging (LogLevel(..), defaultLogEnv)
import Graphos.Infrastructure.Observability.SDK (initObservability, ObservabilityEnv(..))
import Graphos.Infrastructure.Wiring (getGrammarPtr, productionExtractionPort, productionAppEnvWithConfig)
import Graphos.UseCase.Extract.Core (extractAll)
import Graphos.UseCase.Port.ExtractionPort (ExtractionPort(..))

-- | Extraction of one in-memory file at function granularity.
extractWith :: ImportContext -> String -> FilePath -> Text -> IO Extraction
extractWith ctx grammar path body = do
  logEnv <- defaultLogEnv LogError
  let ep = productionExtractionPort logEnv defaultGraphosConfig
  r <- epParseWithGrammar ep ctx GranularityFunction grammar Nothing Nothing path (TE.encodeUtf8 body)
  case r of
    Just ex -> pure ex
    Nothing -> expectationFailure ("parse failed for " ++ grammar) >> fail "unreachable"

extract :: String -> FilePath -> Text -> IO Extraction
extract = extractWith emptyImportContext

-- | (kind, label) of every node.
kl :: Extraction -> [(Text, Text)]
kl ex = [ (maybe "" toText (nodeKind n), toText (nodeLabel n)) | n <- Map.elems (extractionNodes ex) ]

has :: Extraction -> Text -> Text -> Expectation
has ex kind label = kl ex `shouldSatisfy` elem (kind, label)

hasNot :: Extraction -> Text -> Expectation
hasNot ex label = map snd (kl ex) `shouldSatisfy` notElem label

-- | Some node @parent@ (kind, label) contains some node @child@.
contains :: Extraction -> (Text, Text) -> (Text, Text) -> Expectation
contains ex parent child =
  [ () | e <- Map.elems (extractionEdges ex), edgeRelation e == Contains
       , Just p <- [Map.lookup (edgeSource e) ns], Just c <- [Map.lookup (edgeTarget e) ns]
       , key p == parent, key c == child ]
    `shouldSatisfy` (not . null)
  where
    ns = extractionNodes ex
    key n = (maybe "" toText (nodeKind n), toText (nodeLabel n))

-- | Source file of the target of every imports edge.
importTargets :: Extraction -> [Text]
importTargets ex = sort
  [ toText (nodeSourceFile t)
  | e <- Map.elems (extractionEdges ex), edgeRelation e == Imports
  , Just t <- [Map.lookup (edgeTarget e) (extractionNodes ex)] ]

count :: Extraction -> Text -> Text -> Int
count ex kind label = length (filter (== (kind, label)) (kl ex))

-- | The routing of an extension: default extractor in tree-sitter mode on
-- @grammar@, the same grammar in the registry, listed as code, and bound.
routes :: String -> String -> Text -> Expectation
routes ext grammar langId = do
  Map.lookup ext defaultExtractors `shouldSatisfy`
    maybe False (\ec -> ecMode ec == ExtractTreeSitter && ecGrammar ec == Just grammar
                        && ecLanguageId ec == Just langId)
  fmap liGrammarName (languageForExt ext) `shouldBe` Just grammar
  fecCode defaultFileExtensions `shouldContain` [ext]
  getGrammarPtr grammar `shouldSatisfy` isJust

spec :: Spec
spec = describe "remaining language grammars (#158)" $ do
  describe "routing" $ do
    it "routes every new extension to its linked grammar" $ do
      routes ".nix" "nix" "nix"
      routes ".lua" "lua" "lua"
      routes ".zig" "zig" "zig"
      routes ".jl" "julia" "julia"
      routes ".swift" "swift" "swift"
      routes ".dart" "dart" "dart"
      routes ".m" "objc" "objective-c"
      routes ".mm" "objc" "objective-cpp"
      routes ".ps1" "powershell" "powershell"
      routes ".psm1" "powershell" "powershell"

    -- extraction spec: "A code extension without an extractor is a declared stub"
    it "leaves no default code extension as an undeclared stub" $ do
      let resolves ext = case Map.lookup ext defaultExtractors of
            Just ec | ecMode ec == ExtractTreeSitter, Just g <- ecGrammar ec ->
              isJust (getGrammarPtr g) || g `elem` builtInExtractorGrammars || g == "haskell"
            Just _ -> True
            Nothing -> False
      [ ext | ext <- fecCode defaultFileExtensions
            , not (resolves ext), ext `notElem` fileLevelExtensions ] `shouldBe` []

    it "a tree of one file per new extension extracts with no error and a module node each" $
      withSystemTempDirectory "graphos-more-grammars" $ \root -> do
        let out = root </> "out"
        createDirectoryIfMissing True out
        -- distinct stems: node ids are keyed on the stem, so a `main`
        -- function of main.zig and of main.dart would share one id
        let files =
              [ ("default.nix", "{ pkgs }: { hello = pkgs.hello; }\n")
              , ("init.lua", "local function f() end\nreturn { f = f }\n")
              , ("main.zig", "pub fn main() void {}\n")
              , ("Main.jl", "f(x) = x + 1\n")
              , ("App.swift", "func run() {}\n")
              , ("app.dart", "void main() {}\n")
              , ("Greeter.m", "@implementation Greeter\n- (void)run {}\n@end\n")
              , ("Bridge.mm", "#import \"Greeter.h\"\nint main() { return 0; }\n")
              , ("build.ps1", "function Invoke-Build { }\n")
              , ("Tools.psm1", "function Get-Tool { }\n")
              ]
        paths <- mapM (\(f, body) -> let p = root </> f in writeFile p body >> pure p) files
        let config = defaultConfig
              { cfgInputPath = root, cfgOutputDir = out, cfgFresh = True
              , cfgThreads = 1, cfgNoViz = True }
            detection = Detection
              { detectionTotalFiles = length paths, detectionTotalWords = 0
              , detectionNeedsGraph = True, detectionWarning = Nothing
              , detectionFiles = Map.singleton CodeFiles paths
              , detectionClassification = Map.empty
              , detectionExclusions = emptyExclusionCounts
              , detectionScriptExtensions = Map.empty }
        obsEnv <- initObservability LogError defaultOtelConfig Nothing (root </> "traces")
        let appEnv = productionAppEnvWithConfig (otelLogEnv obsEnv) obsEnv defaultGraphosConfig
        ex <- extractAll appEnv config detection Nothing
        extractionErrors ex `shouldBe` []
        let modules = [ T.unpack (toText (nodeSourceFile n)) | n <- Map.elems (extractionNodes ex)
                      , fmap toText (nodeKind n) == Just "Module", nodeLineStart n /= Nothing ]
        [ p | p <- paths, p `notElem` modules ] `shouldBe` []
        -- every file has a symbol besides its module node
        let symbolFiles = [ T.unpack (toText (nodeSourceFile n)) | n <- Map.elems (extractionNodes ex)
                          , fmap toText (nodeKind n) `elem` map Just ["Function", "Method", "Variable"] ]
        [ p | p <- paths, p `notElem` symbolFiles ] `shouldBe` []

  describe "Nix" $ do
    it "top-level bindings, functions and imports" $ do
      ex <- extract "nix" "devenv.nix" $ T.unlines
        [ "{ pkgs ? import <nixpkgs> {} }:"
        , "let"
        , "  helper = x: x + 1;"
        , "  lib = import ./lib.nix;"
        , "in {"
        , "  greet = name: \"hi ${name}\";"
        , "  packages = [ pkgs.git ];"
        , "  nested = { inner = 1; };"
        , "}" ]
      has ex "Module" "devenv.nix"
      has ex "Function" "helper"
      has ex "Function" "greet"
      has ex "Variable" "lib"
      has ex "Variable" "packages"
      has ex "Variable" "nested"
      hasNot ex "inner"
      has ex "Import" "./lib.nix"
      has ex "Import" "nixpkgs"
      importTargets ex `shouldBe` ["external:nixpkgs", "lib.nix"]

    it "callPackage of a path is an import; a flake's outputs are bindings" $ do
      ex <- extract "nix" "flake.nix" $ T.unlines
        [ "{"
        , "  inputs.nixpkgs.url = \"github:NixOS/nixpkgs\";"
        , "  outputs = { self, nixpkgs }: { packages.x = nixpkgs.callPackage ./pkg.nix { }; };"
        , "}" ]
      has ex "Variable" "inputs.nixpkgs.url"
      has ex "Function" "outputs"
      -- the callPackage sits in a function body: opaque at function granularity
      hasNot ex "./pkg.nix"

  describe "Lua" $ do
    it "functions in every form and require" $ do
      ex <- extract "lua" "lib/m.lua" $ T.unlines
        [ "local json = require(\"dkjson\")"
        , "local util = require \"app.util\""
        , "local M = {}"
        , "function M.greet(n) return \"hi \" .. n end"
        , "function M:method(x) end"
        , "local function helper() end"
        , "M.add = function(a, b) return a + b end"
        , "local t = { cb = function() end }"
        , "return M" ]
      has ex "Module" "m.lua"
      mapM_ (has ex "Function") ["M.greet", "M:method", "helper", "M.add", "cb"]
      has ex "Import" "dkjson"
      has ex "Import" "app.util"
      importTargets ex `shouldBe` ["external:app.util", "external:dkjson"]

  describe "Zig" $ do
    it "functions, containers, constants and imports" $ do
      ex <- extract "zig" "src/main.zig" $ T.unlines
        [ "const std = @import(\"std\");"
        , "const util = @import(\"util.zig\");"
        , "const Point = struct {"
        , "    x: i32,"
        , "    pub fn len(self: Point) i32 { return self.x; }"
        , "};"
        , "const Color = enum { red, green };"
        , "const U = union(enum) { a: u8 };"
        , "const E = error{ Oops };"
        , "const limit: u32 = 10;"
        , "var counter: u32 = 0;"
        , "pub fn main() void {"
        , "    const local = 1;"
        , "    _ = local;"
        , "}"
        , "test \"adds\" { }" ]
      has ex "Module" "main.zig"
      has ex "Struct" "Point"
      contains ex ("Struct", "Point") ("Function", "len")
      has ex "Enum" "Color"
      has ex "Union" "U"
      has ex "Type" "E"
      has ex "Constant" "limit"
      has ex "Variable" "counter"
      has ex "Function" "main"
      has ex "Function" "test \"adds\""
      hasNot ex "local"
      importTargets ex `shouldBe` ["external:std", "src/util.zig"]

  describe "Julia" $ do
    it "module, functions in both forms, types, macros and imports" $ do
      ex <- extract "julia" "src/Shapes.jl" $ T.unlines
        [ "module Shapes"
        , "using LinearAlgebra, .Inner"
        , "import Base: show"
        , "include(\"util.jl\")"
        , "export area"
        , "const N = 3"
        , "abstract type Shape end"
        , "struct Circle <: Shape"
        , "    r::Float64"
        , "end"
        , "mutable struct Box{T}"
        , "    v::T"
        , "end"
        , "function area(c::Circle)"
        , "    inner(x) = x"
        , "    return pi * c.r^2"
        , "end"
        , "perimeter(c::Circle) = 2pi * c.r"
        , "Base.show(io::IO, c::Circle) = print(io, c.r)"
        , "scale(x::T, k) where {T} = x * k"
        , "macro twice(ex)"
        , "    :($ex; $ex)"
        , "end"
        , "end" ]
      has ex "Module" "Shapes.jl"
      has ex "Module" "Shapes"
      contains ex ("Module", "Shapes") ("Function", "area")
      has ex "Type" "Shape"
      has ex "Struct" "Circle"
      has ex "Struct" "Box"
      has ex "Constant" "N"
      mapM_ (has ex "Function") ["area", "perimeter", "Base.show", "scale"]
      hasNot ex "inner"
      has ex "Macro" "twice"
      mapM_ (has ex "Import") ["LinearAlgebra", "Inner", "Base"]
      importTargets ex `shouldSatisfy` elem "src/util.jl"
      importTargets ex `shouldSatisfy` elem "external:LinearAlgebra"

  describe "Swift" $ do
    it "types by keyword, members, protocols and imports" $ do
      ex <- extract "swift" "App/View.swift" $ T.unlines
        [ "import Foundation"
        , "import UIKit"
        , "protocol Drawable { func draw() }"
        , "struct Point { var x: Int; func norm() -> Int { return x } }"
        , "class View: Drawable {"
        , "    init() {}"
        , "    func draw() {}"
        , "}"
        , "actor Store {}"
        , "enum Color { case red, green }"
        , "extension View { func extra() {} }"
        , "typealias Callback = (Int) -> Void"
        , "func main() { print(\"hi\") }" ]
      has ex "Module" "View.swift"
      has ex "Interface" "Drawable"
      has ex "Struct" "Point"
      contains ex ("Struct", "Point") ("Function", "norm")
      has ex "Property" "x"
      has ex "Class" "View"
      has ex "Class" "Store"
      contains ex ("Class", "View") ("Constructor", "init")
      contains ex ("Class", "View") ("Function", "draw")
      has ex "Enum" "Color"
      contains ex ("Impl", "View") ("Function", "extra")
      has ex "Type" "Callback"
      has ex "Function" "main"
      importTargets ex `shouldBe` ["external:Foundation", "external:UIKit"]

  describe "Dart" $ do
    it "classes, members with their bodies, constructors and imports" $ do
      ex <- extract "dart" "lib/shapes.dart" $ T.unlines
        [ "import 'package:flutter/material.dart';"
        , "import 'utils.dart' as u;"
        , "export 'src/cart.dart';"
        , "abstract class Shape { double area(); }"
        , "class Circle extends Shape {"
        , "  final double r;"
        , "  Circle(this.r);"
        , "  Circle.unit() : r = 1;"
        , "  factory Circle.of(double r) => Circle(r);"
        , "  @override"
        , "  double area() { var tmp = 3.14; return tmp * r * r; }"
        , "  double get diameter => 2 * r;"
        , "}"
        , "mixin Loud {}"
        , "enum Color { red, green }"
        , "extension Ext on String { int get len => length; }"
        , "typedef Cb = void Function(int);"
        , "const limit = 3;"
        , "final created = DateTime.now();"
        , "void main() { print(Circle(1).area()); }" ]
      has ex "Module" "shapes.dart"
      has ex "Class" "Shape"
      has ex "Class" "Circle"
      count ex "Function" "area" `shouldBe` 2
      contains ex ("Class", "Circle") ("Function", "area")
      contains ex ("Class", "Circle") ("Constructor", "Circle")
      has ex "Constructor" "Circle.unit"
      has ex "Constructor" "Circle.of"
      has ex "Function" "diameter"
      has ex "Mixin" "Loud"
      has ex "Enum" "Color"
      contains ex ("Impl", "Ext") ("Function", "len")
      has ex "Type" "Cb"
      has ex "Constant" "limit"
      has ex "Variable" "created"
      has ex "Function" "main"
      hasNot ex "tmp"
      importTargets ex `shouldBe`
        ["external:package:flutter/material.dart", "lib/src/cart.dart", "lib/utils.dart"]

  describe "Objective-C" $ do
    it "interface, implementation, selectors, properties and #import to the sibling header" $ do
      let (roots, index) = includeContext ["."] ["src/Greeter.h", "src/Greeter.m"]
          ctx = emptyImportContext { icIncludeRoots = roots, icIncludeFiles = index }
      ex <- extractWith ctx "objc" "src/Greeter.m" $ T.unlines
        [ "#import \"Greeter.h\""
        , "#import <Foundation/Foundation.h>"
        , "@import UIKit;"
        , "@interface Greeter : NSObject"
        , "@property (nonatomic, copy) NSString *name;"
        , "- (void)greet:(NSString *)name with:(int)n;"
        , "+ (instancetype)shared;"
        , "@end"
        , "@interface Greeter (Extra)"
        , "- (void)extra;"
        , "@end"
        , "@implementation Greeter"
        , "- (void)greet:(NSString *)name with:(int)n { NSLog(@\"hi %@\", name); }"
        , "+ (instancetype)shared { return nil; }"
        , "@end"
        , "@protocol Drawable"
        , "- (void)draw;"
        , "@end"
        , "int helper(int x) { return x; }" ]
      has ex "Module" "Greeter.m"
      has ex "Class" "Greeter"
      has ex "Class" "Greeter(Extra)"
      has ex "Property" "name"
      contains ex ("Impl", "Greeter") ("Method", "greet:with:")
      contains ex ("Impl", "Greeter") ("Method", "shared")
      contains ex ("Interface", "Drawable") ("Method", "draw")
      has ex "Function" "helper"
      has ex "Import" "UIKit"
      map fst (kl ex) `shouldSatisfy` notElem "Struct"
      importTargets ex `shouldSatisfy` elem "src/Greeter.h"
      importTargets ex `shouldSatisfy` elem "external:UIKit"

    it ".m and .h of one stem share no node id" $ do
      m <- extract "objc" "src/Greeter.m" "@implementation Greeter\n@end\n"
      h <- extract "cpp" "src/Greeter.h" "struct Greeter { int x; };\n"
      Map.keys (extractionNodes m) `shouldSatisfy` all (`notElem` Map.keys (extractionNodes h))

  describe "PowerShell" $ do
    it "functions, classes, enums and the three import forms" $ do
      ex <- extract "powershell" "scripts/build.ps1" $ T.unlines
        [ "using module MyModule"
        , "Import-Module Pester"
        , "Import-Module .\\lib\\Util.psm1"
        , ". \"$PSScriptRoot\\helpers.ps1\""
        , "function Get-Greeting {"
        , "    param([string]$Name)"
        , "    function Inner { }"
        , "    return \"hi $Name\""
        , "}"
        , "filter Only-Even { if ($_ % 2 -eq 0) { $_ } }"
        , "class Point {"
        , "    [int]$X"
        , "    [int] Len() { return $this.X }"
        , "}"
        , "enum Color { Red; Green }" ]
      has ex "Module" "build.ps1"
      has ex "Function" "Get-Greeting"
      has ex "Function" "Only-Even"
      hasNot ex "Inner"
      has ex "Class" "Point"
      contains ex ("Class", "Point") ("Property", "X")
      contains ex ("Class", "Point") ("Method", "Len")
      has ex "Enum" "Color"
      importTargets ex `shouldBe`
        [ "external:MyModule", "external:Pester"
        , "scripts/helpers.ps1", "scripts/lib/Util.psm1" ]
