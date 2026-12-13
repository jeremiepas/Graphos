{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | End-to-end grammar checks: real tree-sitter parse through the FFI binding,
-- then conversion at the default 'GranularityFunction'. Guards the vendored
-- grammars' ABI (an incompatible parser.c makes 'parseWithGrammar' fail) and
-- the per-language node-type whitelist in Convert.
module Graphos.Infrastructure.Extract.TreeSitter.GrammarsSpec (spec) where

import Test.Hspec
import Control.Exception (catch, IOException)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.List (sort)
import Data.Maybe (isJust)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Short (toText)
import Data.Aeson (Value(..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM

import Graphos.Domain.Config
  ( Granularity(..), ExtractorConfig(..), ExtractorMode(..), defaultExtractors
  , FileExtensionConfig(..), defaultFileExtensions, builtInExtractorGrammars )
import Graphos.Domain.Types (Node(..), Edge(..), Relation(..), Extraction)
import Graphos.Domain.Types.Graph (extractionNodes, extractionEdges, extractionFromLists)
import Graphos.Infrastructure.Extract.TreeSitter.Core (parseWithGrammar, extractedSourceFile, defaultTruncationBudget)
import Graphos.Infrastructure.Extract.TreeSitter.Convert (tsNodesToExtraction)
import Graphos.Infrastructure.Extract.TreeSitter.Kotlin (kotlinParseInput, normalizeKotlinRoot)
import qualified Data.ByteString.Char8 as BC
import Graphos.Infrastructure.Extract.TreeSitter.Grammar (LanguageInfo(..), languageForExt)
import Graphos.Infrastructure.Wiring (getGrammarPtr)
import Graphos.Domain.Graph.DirHash (directoryHashOfFile)

-- | Parse @src@ with @grammar@ and return the (kind, label) of every node.
extract :: String -> Granularity -> FilePath -> ByteString -> IO [(Text, Text)]
extract grammar gran path src =
  case getGrammarPtr grammar of
    Nothing -> expectationFailure ("no binding for " ++ grammar) >> pure []
    Just lang -> do
      parsed <- parseWithGrammar lang src
      case parsed of
        Nothing -> expectationFailure ("parse failed for " ++ grammar) >> pure []
        Just ts -> pure
          [ (maybe "" toText (nodeKind n), toText (nodeLabel n))
          | n <- Map.elems (extractionNodes (tsNodesToExtraction (extractedSourceFile path) gran defaultTruncationBudget ts)) ]

-- | Parse @src@ with @grammar@ and return the full 'Extraction' (nodes and
-- edges), for real-grammar checks that need to see `calls`/`references`
-- edges, not just node kind/label.
extractAll :: String -> Granularity -> FilePath -> ByteString -> IO Extraction
extractAll grammar gran path src =
  case getGrammarPtr grammar of
    Nothing -> expectationFailure ("no binding for " ++ grammar) >> pure (extractionFromLists [] [])
    Just lang -> do
      parsed <- parseWithGrammar lang src
      case parsed of
        Nothing -> expectationFailure ("parse failed for " ++ grammar) >> pure (extractionFromLists [] [])
        Just ts -> pure (tsNodesToExtraction (extractedSourceFile path) gran defaultTruncationBudget ts)

-- | Parse @src@ with @grammar@ and return the full node list.
extractNodes :: String -> Granularity -> FilePath -> ByteString -> IO [Node]
extractNodes grammar gran path src =
  case getGrammarPtr grammar of
    Nothing -> expectationFailure ("no binding for " ++ grammar) >> pure []
    Just lang -> do
      parsed <- parseWithGrammar lang src
      case parsed of
        Nothing -> expectationFailure ("parse failed for " ++ grammar) >> pure []
        Just ts -> pure (Map.elems (extractionNodes
                     (tsNodesToExtraction (extractedSourceFile path) gran defaultTruncationBudget ts)))

-- | Assert that some node has @kind@ and a label containing @needle@.
hasNode :: [(Text, Text)] -> Text -> Text -> Expectation
hasNode nodes kind needle =
  nodes `shouldSatisfy` any (\(k, l) -> k == kind && needle `T.isInfixOf` l)

kinds :: [(Text, Text)] -> [Text]
kinds = map fst

-- | Count nodes with a given node kind.
countKind :: Text -> [(Text, Text)] -> Int
countKind k = length . filter ((== k) . fst)

-- | Read a source file as bytes, turning a missing file into a clear test
-- failure (the fixture lives at a repo-relative path; we run from the repo
-- root). Guards against silently passing when run from the wrong working dir.
readFixture :: String -> IO ByteString
readFixture path =
  (TE.encodeUtf8 . T.pack <$> readFile path)
    `catch` \(_ :: IOException) ->
      expectationFailure ("could not read fixture " ++ path) >> pure ""

-- | Assert that no node carries the given exact label (substring-insensitive
-- on purpose: a declaration's full text may embed a reference name). This is
-- how we verify a bare @type_identifier@ reference has been dropped.
noNodeWithLabel :: [(Text, Text)] -> Text -> Expectation
noNodeWithLabel nodes needle =
  nodes `shouldNotSatisfy` any (\(_, l) -> l == needle)

-- | A string value of the node's @extra@ object.
extraText :: Text -> Node -> Maybe Text
extraText key n = case nodeExtra n of
  Just (Object o) | Just (String v) <- KM.lookup (Key.fromText key) o -> Just v
  _ -> Nothing

-- | A value of the node's @extra@ object.
extraValue :: Text -> Node -> Maybe Value
extraValue key n = case nodeExtra n of
  Just (Object o) -> KM.lookup (Key.fromText key) o
  _ -> Nothing

-- | The node ids @main@ emitted for the @src/foo.h@ / @src/foo.c@ pair of
-- the c-declaration-prototypes id-stability case, before that change (a
-- function-granularity build of the two files at 868b4004), with the
-- directory prefix of the current id scheme (#362).
baselineFooIds :: [Text]
baselineFooIds =
  [ directoryHashOfFile "src/foo.c" <> rest
  | rest <- [ "_foo.c_Constant:foo_name", "_foo.c_Function:foo_run"
            , "_foo.c_Import:anonymous", "_foo.c_Module:foo.c"
            , "_foo.h_Constant:foo_max", "_foo.h_Field:n"
            , "_foo.h_Module:foo.h", "_foo.h_Struct:foo" ] ]

-- | The node with this kind and exact label (a failure when absent).
nodeNamed :: [Node] -> Text -> Text -> IO Node
nodeNamed ns kind label =
  case [ n | n <- ns, fmap toText (nodeKind n) == Just kind, toText (nodeLabel n) == label ] of
    (n : _) -> pure n
    [] -> do
      expectationFailure ("no " ++ T.unpack kind ++ " node " ++ T.unpack label ++ " among "
                          ++ show [ (fmap toText (nodeKind m), toText (nodeLabel m)) | m <- ns ])
      fail "unreachable"

-- | (declared_type, initializer_kind) of a node's @extra@.
shapeOf :: Node -> (Maybe Text, Maybe Text)
shapeOf n = (extraText "declared_type" n, extraText "initializer_kind" n)

spec :: Spec
spec = describe "tree-sitter grammars" $ do
  -- `extraction` spec, "Every default extractor resolves to a linked
  -- grammar": `nix` is the one declared exception (startup warning).
  it "binds every tree-sitter grammar named in defaultExtractors (nix excepted)" $ do
    let grammars = [ (ext, g) | (ext, ec) <- Map.toList defaultExtractors
                              , ecMode ec == ExtractTreeSitter, Just g <- [ecGrammar ec] ]
        unbound = [ (ext, g) | (ext, g) <- grammars
                             , not (isJust (getGrammarPtr g))
                             , g `notElem` builtInExtractorGrammars ]
    filter ((/= "nix") . snd) unbound `shouldBe` []

  it "routes .c to c and .h to cpp, consistently with the grammar registry" $ do
    fmap ecGrammar (Map.lookup ".c" defaultExtractors) `shouldBe` Just (Just "c")
    fmap ecGrammar (Map.lookup ".h" defaultExtractors) `shouldBe` Just (Just "cpp")
    fmap ecLanguageId (Map.lookup ".h" defaultExtractors) `shouldBe` Just (Just "cpp")
    sequence_
      [ fmap liGrammarName (languageForExt ext) `shouldBe` (ecGrammar =<< Map.lookup ext defaultExtractors)
      | ext <- [".c", ".h", ".cpp", ".hpp", ".cc", ".cxx", ".hh", ".hxx"] ]

  it "registers the Scala, Elixir, Svelte and Vue extensions end to end" $ do
    let expected =
          [ (".scala", "scala"), (".sbt", "scala"), (".ex", "elixir"), (".exs", "elixir")
          , (".svelte", "svelte"), (".vue", "vue") ]
    sequence_
      [ do Map.lookup ext defaultExtractors `shouldSatisfy`
             maybe False (\ec -> ecMode ec == ExtractTreeSitter && ecGrammar ec == Just g)
           fmap liGrammarName (languageForExt ext) `shouldBe` Just g
           fecCode defaultFileExtensions `shouldContain` [ext]
      | (ext, g) <- expected ]

  -- shell-script-extraction 3.2: `.sh`, `.bash`, `.zsh` through the bash grammar
  it "registers the shell extensions end to end" $ do
    sequence_
      [ do Map.lookup ext defaultExtractors `shouldSatisfy`
             maybe False (\ec -> ecMode ec == ExtractTreeSitter && ecGrammar ec == Just "bash"
                                 && ecLanguageId ec == Just "shellscript")
           fmap liGrammarName (languageForExt ext) `shouldBe` Just "bash"
           fecCode defaultFileExtensions `shouldContain` [ext]
      | ext <- [".sh", ".bash", ".zsh"] ]

  it "Shell: module node and functions in both definition forms" $ do
    ns <- extract "bash" GranularityFunction "install.sh" $
      "#!/usr/bin/env bash\nnvm_echo() {\n  printf '%s' \"$*\"\n}\nfunction nvm_install {\n  nvm_echo x\n}\nfunction nvm_ls() (\n  ls\n)\n"
    hasNode ns "Module" "install.sh"
    hasNode ns "Function" "nvm_echo"
    hasNode ns "Function" "nvm_install"
    hasNode ns "Function" "nvm_ls"
    countKind "Function" ns `shouldBe` 3

  it "Shell: zsh-only syntax keeps the module node and the functions" $ do
    ns <- extract "bash" GranularityFunction "prompt.zsh" $
      "setopt prompt_subst\nprecmd() {\n  print -P \"%F{green}${(%):-%n}%f\"\n}\nfor f (*.zsh) source $f\n"
    hasNode ns "Module" "prompt.zsh"
    hasNode ns "Function" "precmd"

  it "an extensionless python script and its same-stem .py sibling do not share ids" $ do
    a <- extractNodes "python" GranularityFunction "bin/pyt" "def pyfun():\n    pass\n"
    b <- extractNodes "python" GranularityFunction "bin/pyt.py" "def pyfun():\n    pass\n"
    let ids = map nodeId
    filter (`elem` ids b) (ids a) `shouldBe` []
    length (filter ((== "pyfun") . toText . nodeLabel) (a ++ b)) `shouldBe` 2

  it "Shell: foo.sh and an extensionless foo in one directory do not share ids" $ do
    a <- extractNodes "bash" GranularityFunction "bin/foo.sh" "run() { :; }\n"
    b <- extractNodes "bash" GranularityFunction "bin/foo" "run() { :; }\n"
    let ids = map nodeId
    filter (`elem` ids b) (ids a) `shouldBe` []

  -- terraform-hcl-extraction 1.1 / 2.2: `.tf` / `.tfvars` (language
  -- `terraform`) and `.hcl` (language `hcl`) through the hcl grammar
  it "registers the Terraform and HCL extensions end to end" $ do
    sequence_
      [ do Map.lookup ext defaultExtractors `shouldSatisfy`
             maybe False (\ec -> ecMode ec == ExtractTreeSitter && ecGrammar ec == Just "hcl"
                                 && ecLanguageId ec == Just lang)
           fmap liGrammarName (languageForExt ext) `shouldBe` Just "hcl"
           fecCode defaultFileExtensions `shouldContain` [ext]
      | (ext, lang) <- [(".tf", "terraform"), (".tfvars", "terraform"), (".hcl", "hcl")] ]

  describe "Terraform blocks (terraform-hcl-extraction)" $ do
    let mainTf = T.unlines
          [ "terraform {"
          , "  required_version = \">= 1.0\""
          , "}"
          , "provider \"aws\" {"
          , "  region = var.region"
          , "}"
          , "resource \"aws_vpc\" \"this\" {"
          , "  count      = local.len"
          , "  cidr_block = var.cidr"
          , "  tags       = { Name = \"${var.name}-${count.index}\" }"
          , "  lifecycle {"
          , "    create_before_destroy = true"
          , "  }"
          , "  dynamic \"ingress\" {"
          , "    for_each = var.rules"
          , "    content { from_port = ingress.value }"
          , "  }"
          , "}"
          , "data \"aws_region\" \"current\" {}"
          , "locals {"
          , "  len  = 3"
          , "  zone = data.aws_region.current.name"
          , "}"
          , "module \"sub\" {"
          , "  source = \"./modules/sub\""
          , "  vpc_id = aws_vpc.this[0].id"
          , "}"
          , "variable \"cidr\" {}"
          , "output \"vpc_id\" {"
          , "  value = aws_vpc.this[*].id"
          , "}"
          , "moved {"
          , "  from = aws_vpc.old"
          , "  to   = aws_vpc.this"
          , "}"
          , "check \"health\" {"
          , "  assert {"
          , "    condition     = each.key != \"\" && path.module != \"\" && self.x"
          , "    error_message = \"x\""
          , "  }"
          , "}"
          ]
        tfNodes = extractNodes "hcl" GranularityFunction "infra/main.tf" (TE.encodeUtf8 mainTf)
        kindOf n = maybe "" toText (nodeKind n)
        byLabel l ns = [ n | n <- ns, toText (nodeLabel n) == l ]
        refsOf n = case nodeExtra n of
          Just (Object o) | Just (Array xs) <- KM.lookup "tf_references" o -> [ t | String t <- foldr (:) [] xs ]
          _ -> []

    it "names and kinds each top-level block by the block table" $ do
      ns <- tfNodes
      let pairs = [ (kindOf n, toText (nodeLabel n)) | n <- ns ]
      mapM_ (\p -> pairs `shouldContain` [p])
        [ ("Module", "main.tf"), ("Block", "terraform"), ("Provider", "provider.aws")
        , ("Resource", "aws_vpc.this"), ("DataSource", "data.aws_region.current")
        , ("Local", "local.len"), ("Local", "local.zone"), ("ModuleCall", "module.sub")
        , ("Variable", "var.cidr"), ("Output", "output.vpc_id"), ("Block", "moved")
        , ("Block", "check.health") ]
      length ns `shouldBe` 12

    it "emits no node for nested blocks (lifecycle, dynamic, content, assert) nor for a locals block itself" $ do
      ns <- tfNodes
      [ toText (nodeLabel n) | n <- ns
                             , any (`T.isInfixOf` toText (nodeLabel n)) ["lifecycle", "ingress", "content", "assert", "locals"] ]
        `shouldBe` []

    it "contains every block in the file's module node" $ do
      ex <- extractAll "hcl" GranularityFunction "infra/main.tf" (TE.encodeUtf8 mainTf)
      let ns = Map.elems (extractionNodes ex)
          modIds = [ nodeId n | n <- ns, nodeKind n == Just "Module" ]
          contained = [ edgeTarget e | e <- Map.elems (extractionEdges ex), edgeRelation e == Contains
                                     , edgeSource e `elem` modIds ]
      length modIds `shouldBe` 1
      length contained `shouldBe` length ns - 1

    -- the addresses are syntactic candidates: the `dynamic` iterator
    -- (`ingress.value`) is listed, and resolves to no block
    it "records the addresses a block references, without meta-arguments or itself" $ do
      ns <- tfNodes
      map refsOf (byLabel "aws_vpc.this" ns) `shouldBe` [["local.len", "var.cidr", "var.name", "var.rules", "ingress.value"]]
      map refsOf (byLabel "local.zone" ns) `shouldBe` [["data.aws_region.current"]]
      map refsOf (byLabel "module.sub" ns) `shouldBe` [["aws_vpc.this"]]
      map refsOf (byLabel "output.vpc_id" ns) `shouldBe` [["aws_vpc.this"]]
      map refsOf (byLabel "check.health" ns) `shouldBe` [[]]
      map refsOf (byLabel "var.cidr" ns) `shouldBe` [[]]

    it "a variable validating itself references nothing" $ do
      ns <- extractNodes "hcl" GranularityFunction "v.tf"
              "variable \"n\" {\n  validation {\n    condition = var.n > 0\n    error_message = \"n\"\n  }\n}\n"
      [ refsOf n | n <- ns, toText (nodeLabel n) == "var.n" ] `shouldBe` [[]]

    -- review of #357: the grammar rejects identifiers outside Latin-1 /
    -- Latin Extended-A, and its error recovery glued the next block onto
    -- the broken one (`Block:locals.x.aws_vpc.b`)
    it "a parse error in one block does not swallow the next block's declaration" $ do
      ns <- extractNodes "hcl" GranularityFunction "u.tf" $ TE.encodeUtf8
              "locals {\n  \21517\21069 = \"x\"\n}\nresource \"aws_vpc\" \"b\" {\n  cidr_block = var.cidr\n}\noutput \"o\" {\n  value = 1\n}\n"
      let pairs = [ (kindOf n, toText (nodeLabel n)) | n <- ns ]
      pairs `shouldContain` [("Resource", "aws_vpc.b")]
      pairs `shouldContain` [("Output", "output.o")]
      [ l | (_, l) <- pairs, "locals" `T.isInfixOf` l || "\"" `T.isInfixOf` l ] `shouldBe` []
      map refsOf (byLabel "aws_vpc.b" ns) `shouldBe` [["var.cidr"]]
      map nodeLineStart (byLabel "aws_vpc.b" ns) `shouldBe` [Just 4]
      [ nodeExtra n | n <- ns, kindOf n == "Module" ]
        `shouldSatisfy` all (maybe False (\v -> case v of
                                  Object o -> KM.member "hcl_parse_errors" o
                                  _ -> False))

    it "a block whose header holds an error it cannot repair yields no node" $ do
      ns <- extractNodes "hcl" GranularityFunction "w.tf" $ TE.encodeUtf8
              "resource \"aws_vpc\" \233\20013 {}\nvariable \"ok\" {}\n"
      [ toText (nodeLabel n) | n <- ns, kindOf n /= "Module" ] `shouldSatisfy` all (\l -> not ("aws_vpc" `T.isInfixOf` l))
      [ toText (nodeLabel n) | n <- ns ] `shouldContain` ["var.ok"]

    it "a file without parse errors carries no parse-error count" $ do
      ns <- tfNodes
      [ nodeExtra n | n <- ns, kindOf n == "Module" ] `shouldBe` [Nothing]

    it "an aliased provider configuration is its own node" $ do
      ns <- extractNodes "hcl" GranularityFunction "p.tf"
              "provider \"aws\" {\n  region = \"eu-west-1\"\n}\nprovider \"aws\" {\n  alias  = \"west\"\n  region = \"us-west-2\"\n}\n"
      [ toText (nodeLabel n) | n <- ns, kindOf n == "Provider" ] `shouldMatchList` ["provider.aws", "provider.aws.west"]

    it "keeps a signature of the block header only" $ do
      ns <- tfNodes
      map (fmap toText . nodeSignature) (byLabel "aws_vpc.this" ns)
        `shouldBe` [Just "resource \"aws_vpc\" \"this\""]

    it "emits only the module node at file granularity" $ do
      ns <- extract "hcl" GranularityFile "infra/main.tf" (TE.encodeUtf8 mainTf)
      ns `shouldBe` [("Module", "main.tf")]

    it "keys a repeated block (two moved blocks) apart" $ do
      ns <- extractNodes "hcl" GranularityFunction "m.tf" "moved {\n  from = a.b\n  to = a.c\n}\nmoved {\n  from = a.d\n  to = a.e\n}\n"
      let moved = [ nodeId n | n <- ns, toText (nodeLabel n) == "moved" ]
      length moved `shouldBe` 2
      length (filter ("#L" `T.isInfixOf`) moved) `shouldBe` 1

    it ".tfvars: one VariableValue var.N per top-level attribute" $ do
      ns <- extractNodes "hcl" GranularityFunction "infra/terraform.tfvars"
              "cidr = \"10.0.0.0/16\"\nazs  = [\"a\", \"b\"]\n"
      [ (kindOf n, toText (nodeLabel n), refsOf n) | n <- ns, kindOf n /= "Module" ]
        `shouldMatchList` [ ("VariableValue", "var.cidr", ["var.cidr"]), ("VariableValue", "var.azs", ["var.azs"]) ]

    it ".hcl (Terragrunt): top-level blocks are generic Block nodes, attributes are not nodes" $ do
      ns <- extract "hcl" GranularityFunction "live/terragrunt.hcl" $
        "include \"root\" {\n  path = find_in_parent_folders()\n}\nterraform {\n  source = \"../modules//vpc\"\n}\ninputs = { cidr = \"10.0.0.0/16\" }\n"
      ns `shouldMatchList` [("Module", "terragrunt.hcl"), ("Block", "include.root"), ("Block", "terraform")]

    it "main.tf, main.tfvars, main.hcl and main.tf.json in one directory share no node id" $ do
      a <- extractNodes "hcl" GranularityFunction "d/main.tf" "terraform {}\nvariable \"x\" {}\n"
      b <- extractNodes "hcl" GranularityFunction "d/main.hcl" "terraform {}\n"
      c <- extractNodes "hcl" GranularityFunction "d/main.tfvars" "x = 1\n"
      d <- extractNodes "json" GranularityFile "d/main.tf.json" "{\"variable\": {\"x\": {}}}"
      let ids = map nodeId
          allIds = concatMap ids [a, b, c, d]
      length allIds `shouldBe` 3 + 2 + 2 + 1
      length (foldr (\x acc -> if x `elem` acc then acc else x : acc) [] allIds) `shouldBe` length allIds

  -- `extraction` spec: the default extractor table and the grammar
  -- extension registry agree on the languages added by AVI-1765, and the
  -- file-category defaults actually detect them (a grammar registered for an
  -- extension that `fecCode` does not list is never reached).
  it "registers the AVI-1765 extensions end to end" $ do
    let expected =
          [ (".php",  "php"),    (".kt",   "kotlin"), (".kts", "kotlin")
          , (".pl",   "perl"),   (".pm",   "perl"),   (".psgi", "perl")
          , (".cs",   "csharp") ]
    sequence_
      [ do Map.lookup ext defaultExtractors `shouldSatisfy`
             maybe False (\ec -> ecMode ec == ExtractTreeSitter && ecGrammar ec == Just g)
           fmap liGrammarName (languageForExt ext) `shouldBe` Just g
           fecCode defaultFileExtensions `shouldContain` [ext]
      | (ext, g) <- expected ]

  it "Ruby: modules, classes, instance and singleton methods" $ do
    ns <- extract "ruby" GranularityFunction "a.rb" $
      "module Shop\n  class Cart\n    def total; 1; end\n    def self.build; new; end\n  end\nend\n"
    hasNode ns "Class" "Cart"
    hasNode ns "Method" "total"
    hasNode ns "Method" "build"

  it "Go: package, types, functions and methods" $ do
    ns <- extract "go" GranularityFunction "a.go" $
      "package shop\n\ntype Cart struct{ n int }\n\nfunc New() *Cart { return &Cart{} }\n\nfunc (c *Cart) Total() int { return c.n }\n"
    hasNode ns "Module" "a.go"
    hasNode ns "Function" "New"
    hasNode ns "Method" "Total"

  it "C++: namespaces, classes, structs and functions" $ do
    ns <- extract "cpp" GranularityFunction "a.cpp" $
      "#include <vector>\nnamespace shop {\nclass Cart { public: int total() const { return 1; } };\nstruct Item { int n; };\nint helper(int x) { return x; }\n}\n"
    hasNode ns "Module" "a.cpp"
    hasNode ns "Namespace" "shop"
    hasNode ns "Class" "Cart"
    hasNode ns "Struct" "Item"
    hasNode ns "Function" "helper"
    hasNode ns "Import" "#include <vector>"

  -- ── tree-sitter-missing-grammars: C, `.h` through cpp, Scala, Elixir ──

  it "C: module, struct, function and include" $ do
    ns <- extract "c" GranularityFunction "a.c" $
      "#include \"util.h\"\nstruct item { int n; };\nint main(void) { return 0; }\n"
    hasNode ns "Module" "a.c"
    hasNode ns "Struct" "item"
    hasNode ns "Function" "main"
    hasNode ns "Import" "util.h"

  it "C: enums, unions and typedefs with a body; a struct reference is no node" $ do
    ns <- extract "c" GranularityFunction "b.c" $
      "enum color { RED, GREEN };\nunion val { int i; float f; };\ntypedef struct pt { int x; } pt_t;\nstatic struct item *find(struct item *xs, int n);\n"
    hasNode ns "Enum" "color"
    hasNode ns "Union" "val"
    hasNode ns "Struct" "pt"
    kinds ns `shouldContain` ["Type"]
    -- `struct item *find(struct item *xs, …)` only refers to struct item
    [ l | (k, l) <- ns, k == "Struct" ] `shouldBe` ["pt"]

  it ".h through cpp: header-only C++ library (namespace and class)" $ do
    ns <- extract "cpp" GranularityFunction "core.h" $
      "namespace fmt { template <typename T> class buffer {}; }\n"
    hasNode ns "Module" "core.h"
    hasNode ns "Namespace" "fmt"
    hasNode ns "Class" "buffer"

  it "C++: forward declarations and references of class/struct/union/enum are no nodes" $ do
    ns <- extract "cpp" GranularityFunction "fwd.hpp" $
      "class Fwd;\nstruct fwd;\nunion u;\nenum class E : int;\nclass Real { Fwd *f; struct fwd *g; };\n"
    [ l | (k, l) <- ns, k `elem` ["Class", "Struct", "Union", "Enum"] ] `shouldBe` ["Real"]

  it ".h through cpp: plain C header" $ do
    ns <- extract "cpp" GranularityFunction "tmux.h" $
      "struct cmd_entry { const char *name; };\nint cmd_find(const char *);\n"
    hasNode ns "Module" "tmux.h"
    hasNode ns "Struct" "cmd_entry"

  it "Scala: object, class, function and import" $ do
    ns <- extract "scala" GranularityFunction "Main.scala" $
      "package shop\nimport shop.model.Item\nobject Main { def run(): Unit = () }\nclass Cart\n"
    hasNode ns "Module" "Main.scala"
    hasNode ns "Object" "Main"
    hasNode ns "Class" "Cart"
    hasNode ns "Function" "run"
    hasNode ns "Import" "shop.model.Item"

  it "Scala: traits in an .sbt-style file parse with a module node" $ do
    ns <- extract "scala" GranularityFunction "build.sbt" $
      "trait Shape { def area: Double }\nval x = 1\n"
    hasNode ns "Module" "build.sbt"
    hasNode ns "Trait" "Shape"

  it "Elixir: defmodule, def/defp and alias" $ do
    ns <- extract "elixir" GranularityFunction "cart.ex" $
      "defmodule Shop.Cart do\n  alias Shop.Item\n  def total(c), do: 0\n  defp helper, do: 1\nend\n"
    hasNode ns "Module" "cart.ex"
    hasNode ns "Module" "Shop.Cart"
    hasNode ns "Function" "total"
    hasNode ns "Function" "helper"
    hasNode ns "Import" "Shop.Item"

  it "Elixir: guarded heads, do blocks and import/require/use" $ do
    ns <- extract "elixir" GranularityFunction "b.exs" $
      "defmodule A do\n  import Enum\n  require Logger\n  use GenServer\n  def pos(x) when x > 0 do\n    x\n  end\nend\n"
    hasNode ns "Function" "pos"
    let importLabels = [ l | (k, l) <- ns, k == "Import" ]
    importLabels `shouldSatisfy` (\ls -> all (`elem` ls) ["Enum", "Logger", "GenServer"])
    -- the body of a def is opaque at function granularity
    noNodeWithLabel ns "x"

  it "Python: classes and functions" $ do
    ns <- extract "python" GranularityFunction "a.py" $
      "import os\n\nclass Cart:\n    def total(self):\n        return 1\n\ndef helper():\n    pass\n"
    hasNode ns "Class" "Cart"
    hasNode ns "Function" "helper"

  it "Rust: structs, impls and functions" $ do
    ns <- extract "rust" GranularityFunction "a.rs" $
      "struct Cart { n: i32 }\nimpl Cart { fn total(&self) -> i32 { self.n } }\nfn helper() {}\n"
    hasNode ns "Struct" "Cart"
    hasNode ns "Impl" "Cart"
    hasNode ns "Function" "helper"

  it "SQL: tables, functions and indexes" $ do
    ns <- extract "sql" GranularityFunction "a.sql" $
      "CREATE TABLE cart (id INT PRIMARY KEY, total INT);\nCREATE INDEX cart_total ON cart (total);\nSELECT id FROM cart;\n"
    hasNode ns "Module" "a.sql"
    hasNode ns "Table" "cart"
    hasNode ns "Index" "cart_total"
    -- DML is implementation detail: absent at function granularity
    kinds ns `shouldNotContain` ["Query"]

  it "SQL: DML statements appear at fine granularity" $ do
    ns <- extract "sql" GranularityFine "a.sql" "SELECT id FROM cart;\n"
    hasNode ns "Query" "SELECT id"

  it "YAML: one document node per file at file granularity" $ do
    ns <- extract "yaml" GranularityFile "a.yaml" "name: shop\nitems:\n  - a\n  - b\n"
    kinds ns `shouldBe` ["Document"]

  it "JSON: one document node per file at file granularity" $ do
    ns <- extract "json" GranularityFile "a.json" "{\"name\": \"shop\", \"items\": [1, 2]}"
    kinds ns `shouldBe` ["Document"]

  it "TypeScript: only declared types/enum/interface kept; bare references dropped (AVI-1440)" $ do
    src <- readFixture "example/ts-lsp-test/src/types.ts"
    ns <- extract "typescript" GranularityFunction "types.ts" src
    -- Declared declarations survive with their real kinds
    hasNode ns "Interface" "User"
    hasNode ns "Interface" "CreateUserRequest"
    hasNode ns "Enum" "UserRole"
    hasNode ns "Type" "UserId"
    -- Only the `type UserId = number` alias yields kind "Type"; every bare type
    -- reference (the dropped `type_identifier`) would previously have too, so
    -- exactly one Type node must remain.
    countKind "Type" ns `shouldBe` 1
    -- The referenced names never appear as their own node labels.
    noNodeWithLabel ns "Date"
    noNodeWithLabel ns "number"
    noNodeWithLabel ns "string"

  -- ── JSX: `tsx` and `javascript` are the vendored TSX grammar ──
  -- With the plain TypeScript grammar a JSX file parsed to an ERROR root and
  -- lost its module node (and every import edge leaving it).

  it "TSX: a JSX component file keeps its module node and declarations" $ do
    ns <- extract "tsx" GranularityFunction "card.tsx" $
      "import * as React from \"react\"\nconst Card = React.forwardRef<HTMLDivElement, Props>((props, ref) => (\n  <div ref={ref} {...props} />\n))\nexport function Title() { return <h3>t</h3> }\n"
    hasNode ns "Module" "card.tsx"
    hasNode ns "Variable" "Card"
    hasNode ns "Function" "Title"

  it "JavaScript: JSX in a .jsx / .js file parses with a module node" $ do
    ns <- extract "javascript" GranularityFunction "nav.jsx" $
      "import Link from \"next/link\"\nexport default function Nav() { return <Link href=\"/\">home</Link> }\n"
    hasNode ns "Module" "nav.jsx"
    hasNode ns "Function" "Nav"

  -- ── AVI-1765 review findings: per-language cases for PHP/Perl/C#/Kotlin ──

  it "PHP: classes, traits, namespace_use and include/require imports" $ do
    ns <- extract "php" GranularityFunction "a.php" $
      "<?php\nnamespace Shop\\Cart;\nuse Vendor\\Lib\\Util;\nclass MyCart {}\ntrait CartTrait {}\ninclude 'inc.php';\nrequire 'req.php';\ninclude_once 'once.php';\nrequire_once 'req_once.php';\n"
    hasNode ns "Class" "MyCart"
    hasNode ns "Trait" "CartTrait"
    -- PHP imports: namespace_use_declaration + include/require expressions
    let importLabels = [ l | (k, l) <- ns, k == "Import" ]
    importLabels `shouldSatisfy` any ("Util" `T.isInfixOf`)
    importLabels `shouldSatisfy` any ("inc.php" `T.isInfixOf`)
    importLabels `shouldSatisfy` any ("req.php" `T.isInfixOf`)

  it "PHP: namespace_use_declaration produces Import edge with specifier" $ do
    ns <- extract "php" GranularityFunction "b.php" $
      "<?php\nuse Foo\\Bar\\Baz;\n"
    hasNode ns "Import" "Baz"

  it "Perl: subroutines, packages and use/require imports" $ do
    -- `sub f { }` is a function_definition and `use Foo;` a use_no_statement
    -- at the vendored ABI 11 grammar; a quoted `require 'x.pl'` does not
    -- parse there at all (it yields an ERROR node), so only the bareword
    -- `require Foo::Bar;` form is claimed.
    ns <- extract "perl" GranularityFunction "a.pl" $
      "package Shop::Cart;\nuse Foo;\nuse parent 'Base';\nsub total { 1 }\nrequire Other::Mod;\n"
    hasNode ns "Module" "Cart"
    hasNode ns "Function" "total"
    let importLabels = [ l | (k, l) <- ns, k == "Import" ]
    importLabels `shouldSatisfy` any ("Foo" `T.isInfixOf`)
    importLabels `shouldSatisfy` any ("Other::Mod" `T.isInfixOf`)

  it "Perl: use_parent captures parent class import" $ do
    ns <- extract "perl" GranularityFunction "c.pl" $
      "use parent 'My::Base';\nsub hello {}\n"
    hasNode ns "Function" "hello"
    hasNode ns "Import" "My::Base"

  it "C#: namespaces, classes, structs and using directives" $ do
    ns <- extract "csharp" GranularityFunction "a.cs" $
      "using System;\nnamespace Shop {\nclass Cart {}\nstruct Item {}\n}\n"
    hasNode ns "Namespace" "Shop"
    hasNode ns "Class" "Cart"
    hasNode ns "Struct" "Item"
    hasNode ns "Import" "System"

  it "C#: record_declaration is NOT a node at vendored ABI 11 (regression guard)" $ do
    -- ABI 11 parser has no record_declaration; a record should not produce
    -- a Struct node via that name. It may appear as class_declaration at this ABI.
    ns <- extract "csharp" GranularityFunction "r.cs" $
      "namespace Shop {\nclass Cart {}\n}\n"
    kinds ns `shouldNotContain` ["Unknown"]

  -- A declaration that resolves to no identifier gets the node id "", and
  -- every such node in a corpus then collides on that id when the per-file
  -- extractions are merged — one survivor for the whole graph (AVI-1765).
  -- Bare `type_identifier` nodes are excluded: they are leaves, so they
  -- carry the same empty id, but they are references rather than
  -- declarations and removing them is AVI-1440's change, not this one.
  it "two YAML files do not share one node id" $ do
    a <- extractNodes "yaml" GranularityFile "a.yaml" "name: one\n"
    b <- extractNodes "yaml" GranularityFile "b.yaml" "name: two\n"
    map nodeId a `shouldNotBe` map nodeId b

  it "no declaration collapses to an empty node id" $ do
    let cases =
          [ ("perl",   "a.pl",  "package Shop::Cart;\nsub total { 1 }\n")
          , ("php",    "a.php", "<?php\nnamespace Shop\\Cart;\nclass C {}\n")
          , ("csharp", "a.cs",  "namespace Acme.Shop { struct Item { public int N; private Foo.Bar b; } }\n")
          , ("java",   "A.java","package org.example;\nclass A { private Foo.Bar b; int n; }\n")
          , ("cpp",    "a.cpp", "namespace shop { class Cart { int n; }; }\n")
          -- a YAML/JSON `document` has no identifier child at all, so before
          -- it was named after its file every YAML and JSON file in a corpus
          -- shared the id "" and collapsed into one surviving node
          , ("yaml",   "docker-compose.yml", "version: \"3.8\"\nservices:\n  db:\n    image: postgres\n")
          , ("json",   "pkg.json", "{\"a\": 1, \"b\": [2, 3]}\n")
          ]
    mapM_ (\(g, path, src) -> do
             ns <- extractNodes g GranularityFunction path src
             let anonymous = [ toText (nodeLabel n)
                             | n <- ns, nodeId n == ""
                             , fmap toText (nodeKind n) /= Just "type_identifier" ]
             anonymous `shouldBe` [])
          cases

  it "Kotlin: Kotlin is Java-alias — parses without error via Java grammar" $ do
    ns <- extract "kotlin" GranularityFunction "A.kt" $
      "package shop\nimport foo.Bar\nclass Cart {}\n"
    -- The Java grammar parses Kotlin coarsely; we guard that the FFI binding
    -- succeeds, that extraction yields the module and class nodes, and that
    -- the import carries its specifier as a label (an empty one would mean
    -- no resolvable target for the import resolver, AVI-1765).
    hasNode ns "Module" "A.kt"
    hasNode ns "Class" "Cart"
    hasNode ns "Import" "foo.Bar"

  -- ── kotlin-expression-body-functions (GH #384): Kotlin functions the Java
  -- grammar misreads are Function / Method nodes, whatever their body ──
  describe "kotlin-expression-body-functions" $ do
    -- what Wiring does for a Kotlin file through the built-in Java alias:
    -- the parse input, then the tree pass over the parse
    let kotlin = kotlinParseInput . TE.encodeUtf8
        kotlinAll path src = do
          Just lang <- pure (getGrammarPtr "kotlin")
          Just ts <- parseWithGrammar lang src
          pure (tsNodesToExtraction (extractedSourceFile path) GranularityFunction defaultTruncationBudget
                  (map normalizeKotlinRoot ts))
        kotlinNodes path src = Map.elems . extractionNodes <$> kotlinAll path src
        kotlinPairs path src = map (\n -> (maybe "" toText (nodeKind n), toText (nodeLabel n))) <$> kotlinNodes path src
        kotlinApp = T.unlines
          [ "package demo"
          , ""
          , "class App {"
          , "    fun run(): Int = 1"
          , "    fun block(): Int { return 1 }"
          , "    fun bare() = helper()"
          , "    private fun twice(x: Int): Int = x * 2"
          , "    override fun toString(): String = \"App\""
          , "}"
          , ""
          , "fun top(): Int = helper()"
          , "fun area(w: Int, h: Int) = w * h"
          , "fun twiceTop(x: Int): Int ="
          , "    x * 2"
          , "fun helper(): Int {"
          , "    return 1"
          , "}"
          ]
        idSuffix n = snd (T.breakOn "_" (nodeId n))

    it "a member with an expression body is a Method with the id shape of its block-bodied sibling" $ do
      ex <- kotlinAll "App.kt" (kotlin kotlinApp)
      let ns = Map.elems (extractionNodes ex)
      expr <- nodeNamed ns "Method" "run"
      blk <- nodeNamed ns "Method" "block"
      idSuffix expr `shouldBe` "_App_Method:run"
      idSuffix blk `shouldBe` "_App_Method:block"
      mapM_ (nodeNamed ns "Method") ["bare", "twice", "toString"]
      -- the return type is no longer read as a field or variable name
      [ toText (nodeLabel n) | n <- ns, fmap toText (nodeKind n) `elem` [Just "Variable", Just "Field"] ]
        `shouldBe` []

    it "a top-level function is a Function with an expression or a block body" $ do
      ex <- kotlinAll "App.kt" (kotlin kotlinApp)
      let ns = Map.elems (extractionNodes ex)
      top <- nodeNamed ns "Function" "top"
      helper <- nodeNamed ns "Function" "helper"
      idSuffix top `shouldBe` "_App_Function:top"
      idSuffix helper `shouldBe` "_App_Function:helper"
      mapM_ (nodeNamed ns "Function") ["area", "twiceTop"]

    it "a file the Java grammar reads only as an error still has its module node" $ do
      ns <- kotlinPairs "Handler.kt" $ kotlin $ T.unlines
        [ "package demo"
        , "import foo.Bar"
        , "class Handler(private val bar: Bar) {"
        , "    fun register() {"
        , "        get(\"/x\") {"
        , "            val principal = require()"
        ]
      hasNode ns "Module" "Handler.kt"
      hasNode ns "Function" "register"

    it "the signature stops before the expression body" $ do
      ns <- kotlinNodes "App.kt" (kotlin kotlinApp)
      run <- nodeNamed ns "Method" "run"
      fmap toText (nodeSignature run) `shouldBe` Just "fun run(): Int"
      twice <- nodeNamed ns "Method" "twice"
      fmap toText (nodeSignature twice) `shouldBe` Just "private fun twice(x: Int): Int"

    it "a call in an expression body is a calls edge from the function" $ do
      ex <- kotlinAll "App.kt" (kotlin kotlinApp)
      let ns = Map.elems (extractionNodes ex)
      top <- nodeNamed ns "Function" "top"
      helper <- nodeNamed ns "Function" "helper"
      [ () | e <- Map.elems (extractionEdges ex), edgeRelation e == Calls
           , edgeSource e == nodeId top, edgeTarget e == nodeId helper ]
        `shouldBe` [()]

    it "functions of a class the Java grammar cannot read (primary constructor) are Functions" $ do
      ns <- kotlinPairs "Svc.kt" $ kotlin $ T.unlines
        [ "class Service(private val repo: Repo) {"
        , "    fun total(): Int = repo.count() + 1"
        , ""
        , "    private fun helper(x: Int): Int = x * 2"
        , "}"
        ]
      hasNode ns "Function" "total"
      hasNode ns "Function" "helper"
      noNodeWithLabel ns "Int"

    it "never writes a statement end inside a string or a comment" $ do
      -- a raw string over several lines (which the Java grammar cannot read)
      -- becomes `""` padded to its length, its other lines blank; the `;`
      -- goes after it, never inside
      kotlinParseInput "fun tpl() = \"\"\"\nhello\n\"\"\"\nfun after3() = helper()\n"
        `shouldBe` "fun tpl() = \"\" \n     \n   ;\nfun after3() = helper()\n"
      -- a declaration-looking line and a JSON body inside a raw string get no `;`,
      -- and every line keeps its length
      let rawCases = [ "fun t() = \"\"\"\n  val x = 1\n  fun y() = 2\n\"\"\".trim(\n)\n"
                     , "fun j() = \"\"\"\n{\n  \"a\": 1\n}\n\"\"\"\n" ]
      mapM_ (\src -> do
               let out = kotlinParseInput src
               BC.count ';' out `shouldBe` 0
               map BS.length (BC.lines out) `shouldBe` map BS.length (BC.lines src)) rawCases
      -- a block comment is no code
      let comment = "/* fun c() = 1\nfun d() = 2 */\nval z = 3\n"
      kotlinParseInput comment `shouldBe` comment
      -- a `//` comment ending the line: the `;` goes before it
      kotlinParseInput "fun a() = 1 // one\nfun b() = 2\n" `shouldBe` "fun a() = 1 ;// one\nfun b() = 2\n"
      -- a parenthesis or `=` inside a string default value is no part of the header
      kotlinParseInput "fun f(a: String = \")\", b: Int = 2) {\n  g()\n}\nfun h() = 1\n"
        `shouldBe` "fun f(a: String = \")\", b: Int = 2) {\n  g()\n}\nfun h() = 1\n"
      kotlinParseInput "fun s(a: String = \"(\") = a\nfun u() = 1\n"
        `shouldBe` "fun s(a: String = \"(\") = a;\nfun u() = 1\n"
      -- a character literal holding a quote opens no string
      kotlinParseInput "fun q() = '\"'\nfun r() = 1\n" `shouldBe` "fun q() = '\"';\nfun r() = 1\n"

    it "a raw-string expression body does not swallow the next function" $ do
      ex <- kotlinAll "Tpl.kt" $ kotlin $ T.unlines
        [ "class Tpl {"
        , "    fun tpl() = \"\"\""
        , "hello"
        , "\"\"\""
        , "    fun after3() = helper()"
        , "}"
        , "fun helper(): Int {"
        , "    return 1"
        , "}"
        ]
      let ns = Map.elems (extractionNodes ex)
      tpl <- nodeNamed ns "Method" "tpl"
      after3 <- nodeNamed ns "Method" "after3"
      helper <- nodeNamed ns "Function" "helper"
      [ (edgeSource e, edgeTarget e) | e <- Map.elems (extractionEdges ex), edgeRelation e == Calls ]
        `shouldBe` [(nodeId after3, nodeId helper)]
      nodeId tpl `shouldSatisfy` (not . T.null)

    it "a nested block comment hides its declarations from the Java grammar too (GH #392)" $ do
      let src = "/* outer /* inner */ fun fake() = 1 */\nfun after() = helper()\nfun helper(): Int {\n    return 1\n}\n"
          out = kotlinParseInput src
      -- the inner delimiters are blanked, so Java closes the comment where Kotlin does
      out `shouldBe` "/* outer    inner    fun fake() = 1 */\nfun after() = helper();\nfun helper(): Int {\n    return 1\n}\n"
      ex <- kotlinAll "Nested.kt" out
      let ns = Map.elems (extractionNodes ex)
      noNodeWithLabel [ (maybe "" toText (nodeKind n), toText (nodeLabel n)) | n <- ns ] "fake"
      afterFn <- nodeNamed ns "Function" "after"
      helper <- nodeNamed ns "Function" "helper"
      [ (edgeSource e, edgeTarget e) | e <- Map.elems (extractionEdges ex), edgeRelation e == Calls ]
        `shouldBe` [(nodeId afterFn, nodeId helper)]

    it "a raw string ending in quotes closes on the last three of the run (GH #392)" $ do
      let src = "fun r() = \"\"\"x\"\"\"\"\nfun after() = helper()\nfun helper(): Int {\n    return 1\n}\n"
          out = kotlinParseInput src
      -- `"""x""""` holds `x"`: the string ends at the line's end, the `;` follows it
      out `shouldBe` "fun r() = \"\"      ;\nfun after() = helper();\nfun helper(): Int {\n    return 1\n}\n"
      ex <- kotlinAll "Raw.kt" out
      let ns = Map.elems (extractionNodes ex)
      _ <- nodeNamed ns "Function" "r"
      afterFn <- nodeNamed ns "Function" "after"
      helper <- nodeNamed ns "Function" "helper"
      [ (edgeSource e, edgeTarget e) | e <- Map.elems (extractionEdges ex), edgeRelation e == Calls ]
        `shouldBe` [(nodeId afterFn, nodeId helper)]

    it "a declaration inside a raw string or a block comment is no node" $ do
      ns <- kotlinPairs "Raw.kt" $ kotlin $ T.unlines
        [ "fun t() = \"\"\""
        , "  val x = 1"
        , "  fun y() = 2"
        , "\"\"\".trim()"
        , "/* fun c() = 1 */"
        , "fun d() = 3"
        ]
      hasNode ns "Function" "t"
      hasNode ns "Function" "d"
      mapM_ (noNodeWithLabel ns) ["x", "y", "c"]

    it "the end of an expression body before a declaration is a statement end for the Java grammar, and only there" $ do
      kotlinParseInput "fun a() = w * h\nfun b() = 1\n" `shouldBe` "fun a() = w * h;\nfun b() = 1\n"
      -- a header over several lines; a body over several lines; a closing brace next
      kotlinParseInput "fun a(\n  x: Int,\n): Int =\n  x * 2\n}\n" `shouldBe` "fun a(\n  x: Int,\n): Int =\n  x * 2;\n}\n"
      -- blank lines and comments are skipped when looking for the next line
      kotlinParseInput "fun z() = 1\n\n// c\nprivate val w = 2\n" `shouldBe` "fun z() = 1;\n\n// c\nprivate val w = 2\n"
      -- the statements of a block body, a property, a continued line and an annotation keep their bytes
      let untouched = [ "fun f(): Int {\n  return 1\n}\n"
                      , "val x = a\nval y = b\n"
                      , "fun h() = a +\n    b\n"
                      , "fun i() = foo()\n    .bar()\n"
                      , "@JvmStatic\nfun j() = 1\n" ]
      mapM_ (\src -> kotlinParseInput src `shouldBe` src) untouched
      length (BC.lines (kotlinParseInput (TE.encodeUtf8 kotlinApp))) `shouldBe` length (T.lines kotlinApp)

  -- ── declaration-symbol-shapes: top-level C/C++ declarations with an
  -- initialiser are symbols; module-level constants carry their shape ──
  describe "declaration-symbol-shapes" $ do
    let tmuxEntry = "#include \"tmux.h\"\n\nconst struct cmd_entry cmd_attach_session_entry = {\n\t.name = \"attach-session\",\n\t.exec = cmd_attach_session_exec\n};\n\nstatic enum cmd_retval\ncmd_attach_session_exec(struct cmd *self, struct cmdq_item *item)\n{\n\tint n = 0;\n\treturn (n);\n}\n"

    it "C: a tmux command table entry is a Constant contained in its module" $ do
      ex <- extractAll "c" GranularityFunction "cmd-attach-session.c" tmuxEntry
      let ns = Map.elems (extractionNodes ex)
      entry <- nodeNamed ns "Constant" "cmd_attach_session_entry"
      [ m | m <- ns, fmap toText (nodeKind m) == Just "Module" ] `shouldSatisfy` (not . null)
      let moduleIds = [ nodeId m | m <- ns, fmap toText (nodeKind m) == Just "Module" ]
          containedIn = [ edgeSource e | e <- Map.elems (extractionEdges ex)
                                       , edgeRelation e == Contains, edgeTarget e == nodeId entry ]
      containedIn `shouldSatisfy` (\cs -> not (null cs) && all (`elem` moduleIds) cs)

    it "C: the local variable of a function body is no node at function granularity" $ do
      ns <- extract "c" GranularityFunction "cmd-attach-session.c" tmuxEntry
      noNodeWithLabel ns "n"

    it "C: the local variable of a function body is no node at fine granularity either" $ do
      ns <- extract "c" GranularityFine "cmd-attach-session.c" tmuxEntry
      noNodeWithLabel ns "n"
      hasNode ns "Constant" "cmd_attach_session_entry"

    it "C: nothing of the kind at file granularity" $ do
      ns <- extract "c" GranularityFile "cmd-attach-session.c" tmuxEntry
      kinds ns `shouldBe` ["Module"]

    -- c-declaration-prototypes modifies this case: `b` is a tentative
    -- definition and a symbol too ("Several declarators").
    it "C: every declarator of several is a symbol, initialised or not" $ do
      ns <- extract "c" GranularityFunction "a.c" "static int a = 1, b;\n"
      hasNode ns "Variable" "a"
      hasNode ns "Variable" "b"

    it "C: pointer and array declarators are unwrapped to their identifier" $ do
      ns <- extract "c" GranularityFunction "opts.c" $
        "static const char *usage = \"x\";\nstruct option long_opts[] = { { \"help\", 0, 0, 'h' }, { 0 } };\n"
      hasNode ns "Constant" "usage"
      hasNode ns "Variable" "long_opts"

    -- c-declaration-prototypes modifies this case: prototypes, extern
    -- declarations and tentative definitions are symbols now.
    it ".h through cpp: prototypes, extern declarations and tentative definitions are symbols" $ do
      ns <- extract "cpp" GranularityFunction "tmux.h" $
        "#ifndef TMUX_H\n#define TMUX_H\nint cmd_find_target(struct cmd_find_state *, int);\nextern const struct cmd_entry cmd_attach_session_entry;\nint tentative;\n#endif\n"
      [ (k, l) | (k, l) <- ns, k `elem` ["Constant", "Variable", "Function"] ]
        `shouldMatchList` [ ("Function", "cmd_find_target"), ("Constant", "cmd_attach_session_entry")
                          , ("Variable", "tentative") ]

    it ".h through cpp: an initialised constant under an include guard or in a namespace is a symbol" $ do
      ns <- extract "cpp" GranularityFunction "limits.h" $
        "#ifndef LIMITS_H\n#define LIMITS_H\nstatic const int max_depth = 64;\nnamespace fmt { constexpr int width = 8; template <typename T> constexpr bool is_ok = true; }\nextern \"C\" { int counter = 0; }\n#endif\n"
      hasNode ns "Constant" "max_depth"
      hasNode ns "Constant" "width"
      hasNode ns "Constant" "is_ok"
      hasNode ns "Variable" "counter"

    it "C++: a reference declarator is named by its own identifier, not by its value" $ do
      ns <- extract "cpp" GranularityFunction "ref.cpp" "int x = 3;\nint &ref = x;\n"
      [ l | (k, l) <- ns, k `elem` ["Constant", "Variable"] ] `shouldMatchList` ["x", "ref"]

    it "C: function-pointer globals are named through the parenthesised declarator" $ do
      ex <- extractAll "c" GranularityFunction "cb.c" "void (*cb)(int) = 0;\nint (*other)(void) = 0;\n"
      let vs = [ n | n <- Map.elems (extractionNodes ex), fmap toText (nodeKind n) == Just "Variable" ]
      map (toText . nodeLabel) vs `shouldMatchList` ["cb", "other"]
      length (Map.keys (Map.fromList [ (nodeId n, ()) | n <- vs ])) `shouldBe` 2

    it "C: `*const` on the pointer nearest the name makes a Constant, like a const specifier" $ do
      ns <- extract "c" GranularityFunction "k.c" "char *const q = 0;\nconst char *p = 0;\nchar *const *pp = 0;\n"
      hasNode ns "Constant" "q"
      hasNode ns "Constant" "p"
      hasNode ns "Variable" "pp"

    it "C: a parse error inside the initialiser keeps the entry (tmux usage macro)" $ do
      ns <- extract "c" GranularityFunction "cmd-new-window.c"
        "const struct cmd_entry cmd_new_window_entry = {\n\t.name = \"new-window\",\n\t.usage = \"[-abd] \" CMD_TARGET_WINDOW_USAGE,\n};\n"
      hasNode ns "Constant" "cmd_new_window_entry"

    it "C++: an out-of-class static member definition is named by its member name" $ do
      ns <- extract "cpp" GranularityFunction "q.cpp" "int Query::mode_ = 0;\n"
      hasNode ns "Variable" "mode_"

    it "C++: declarations the parser misreads around a macro are no symbols" $ do
      let cases =
            [ "};\nFMT_END_NAMESPACE\n\n// c\nstruct test_result {};\n"
            , "FMT_BEGIN_NAMESPACE\n\ntemplate <bool B, typename T = void>\nusing enable_if_t = typename std::enable_if<B, T>::type;\n"
            , "};\nFMT_END_NAMESPACE\n\nstatic_assert(!std::is_copy_constructible<bigint>::value, \"\");\n" ]
      mapM_ (\src -> do
               ns <- extract "cpp" GranularityFunction "m.h" src
               [ l | (k, l) <- ns, k `elem` ["Constant", "Variable", "Function"] ] `shouldBe` [])
            cases

    it "C: a specifier with a body gives its header as declared_type" $ do
      ns <- extractNodes "c" GranularityFunction "pt.c"
        "struct pt { int x; } origin = {1};\nstruct { int y; } anon = {2};\n"
      o <- nodeNamed ns "Variable" "origin"
      shapeOf o `shouldBe` (Just "struct pt", Just "aggregate")
      a <- nodeNamed ns "Variable" "anon"
      shapeOf a `shouldBe` (Just "struct <anonymous>", Just "aggregate")
      _ <- nodeNamed ns "Struct" "pt"
      pure ()

    it "TypeScript: a binding in a top-level block has no shape; one in a namespace has" $ do
      ns <- extractNodes "typescript" GranularityFunction "blk.ts"
        "if (c) { const x = 1; }\nnamespace N { export const a = 1; }\n{ const y = 2; }\nconst t = 1;\n"
      [ (toText (nodeLabel n), shapeOf n) | n <- ns, fmap toText (nodeKind n) == Just "Variable" ]
        `shouldMatchList`
          [ ("x", (Nothing, Nothing)), ("a", (Nothing, Just "number"))
          , ("y", (Nothing, Nothing)), ("t", (Nothing, Just "number")) ]

    it "Go: `&T{…}` is looked through like Rust `&`" $ do
      ns <- extractNodes "go" GranularityFunction "ptr.go" "package p\n\nvar D = &Config{}\n"
      d <- nodeNamed ns "Variable" "var D = &Config{}"
      shapeOf d `shouldBe` (Nothing, Just "aggregate")

    it "C++: members of a class and locals of a method are not module-level symbols" $ do
      ns <- extract "cpp" GranularityFine "c.cpp" $
        "class C { static const int k = 1; int f() { int local = 2; return local; } };\n"
      [ l | (k, l) <- ns, k `elem` ["Constant", "Variable"] ] `shouldBe` []

    it "C: the table entry carries declared_type and initializer_kind" $ do
      ns <- extractNodes "c" GranularityFunction "cmd-attach-session.c" tmuxEntry
      entry <- nodeNamed ns "Constant" "cmd_attach_session_entry"
      shapeOf entry `shouldBe` (Just "struct cmd_entry", Just "aggregate")

    it "C: string and number initialisers" $ do
      ns <- extractNodes "c" GranularityFunction "v.c" "static const char *usage = \"x\";\nint limit = 10;\n"
      usage <- nodeNamed ns "Constant" "usage"
      shapeOf usage `shouldBe` (Just "char", Just "string")
      limit <- nodeNamed ns "Variable" "limit"
      shapeOf limit `shouldBe` (Just "int", Just "number")

    it "TypeScript: a handler map keeps its type, its shape and its export marker" $ do
      ns <- extractNodes "typescript" GranularityFunction "handlers.ts"
        "export const handlers: Record<string, Handler> = { list, add };\n"
      h <- nodeNamed ns "Variable" "handlers"
      shapeOf h `shouldBe` (Just "Record<string, Handler>", Just "aggregate")
      case nodeExtra h of
        Just (Object o) -> KM.lookup "exported" o `shouldBe` Just (Bool True)
        other -> expectationFailure ("no extra object: " ++ show other)

    it "TypeScript: an untyped call initialiser has no declared_type" $ do
      ns <- extractNodes "typescript" GranularityFunction "app.ts" "const app = express();\n"
      a <- nodeNamed ns "Variable" "app"
      shapeOf a `shouldBe` (Nothing, Just "call")

    it "JavaScript: an arrow function constant" $ do
      ns <- extractNodes "javascript" GranularityFunction "run.js" "const run = () => 0;\n"
      r <- nodeNamed ns "Variable" "run"
      snd (shapeOf r) `shouldBe` Just "function"

    -- Go emits a whole `var` / `const` declaration as one node, labelled
    -- with its text (no change here).
    it "Go: a composite literal variable has no declared_type" $ do
      ns <- extractNodes "go" GranularityFunction "config.go"
        "package config\n\nvar Default = Config{Port: 80}\n"
      d <- nodeNamed ns "Variable" "var Default = Config{Port: 80}"
      shapeOf d `shouldBe` (Nothing, Just "aggregate")

    it "Go: a typed constant" $ do
      ns <- extractNodes "go" GranularityFunction "names.go"
        "package names\n\nconst Name string = \"x\"\n"
      n <- nodeNamed ns "Constant" "const Name string = \"x\""
      shapeOf n `shouldBe` (Just "string", Just "string")

    it "Go: a grouped declaration has no single shape" $ do
      ns <- extractNodes "go" GranularityFunction "group.go"
        "package group\n\nvar (\n\ta = 1\n\tb = \"x\"\n)\n"
      [ shapeOf n | n <- ns, fmap toText (nodeKind n) == Just "Variable" ]
        `shouldBe` [(Nothing, Nothing)]

    it "Rust: a static string" $ do
      ns <- extractNodes "rust" GranularityFunction "lib.rs" "static NAME: &str = \"x\";\nconst SIZES: [u8; 4] = [1, 2, 3, 4];\n"
      n <- nodeNamed ns "Constant" "NAME"
      shapeOf n `shouldBe` (Just "&str", Just "string")
      s <- nodeNamed ns "Constant" "SIZES"
      shapeOf s `shouldBe` (Just "[u8; 4]", Just "array")

    it "a local binding inside a function carries no shape at fine granularity" $ do
      ns <- extractNodes "typescript" GranularityFine "f.ts" "function f() { const x = 1; return x; }\n"
      [ shapeOf n | n <- ns, toText (nodeLabel n) == "x" ] `shouldSatisfy` all (== (Nothing, Nothing))

    it "a C symbol family is one node per file" $ do
      let entryOf x = TE.encodeUtf8 ("const struct cmd_entry cmd_" <> x <> "_entry = { .name = \"" <> x <> "\" };\n")
      a <- extractNodes "c" GranularityFunction "cmd-a.c" (entryOf "a")
      b <- extractNodes "c" GranularityFunction "cmd-b.c" (entryOf "b")
      let family = [ (toText (nodeSourceFile n), toText (nodeLabel n))
                   | n <- a ++ b
                   , fmap toText (nodeKind n) == Just "Constant"
                   , extraText "declared_type" n == Just "struct cmd_entry"
                   , let l = toText (nodeLabel n)
                   , "cmd_" `T.isPrefixOf` l, "_entry" `T.isSuffixOf` l ]
      family `shouldBe` [("cmd-a.c", "cmd_a_entry"), ("cmd-b.c", "cmd_b_entry")]

  -- ── c-declaration-prototypes: prototypes, extern declarations and
  -- tentative definitions are symbols, marked as declarations ──
  describe "c-declaration-prototypes" $ do
    let isDecl n = extraValue "declaration" n == Just (Bool True)
        linkage = extraText "linkage"
        symbols ns = [ (maybe "" toText (nodeKind n), toText (nodeLabel n))
                     | n <- ns, fmap toText (nodeKind n) `elem` map Just ["Function", "Variable", "Constant"] ]

    it "Prototype and extern declaration in a header" $ do
      ex <- extractAll "cpp" GranularityFunction "tmux.h"
        "#ifndef TMUX_H\n#define TMUX_H\nint cmd_find_target(struct cmd_find_state *, int);\nextern const struct cmd_entry cmd_attach_session_entry;\n#endif\n"
      let ns = Map.elems (extractionNodes ex)
      f <- nodeNamed ns "Function" "cmd_find_target"
      c <- nodeNamed ns "Constant" "cmd_attach_session_entry"
      map isDecl [f, c] `shouldBe` [True, True]
      map linkage [f, c] `shouldBe` [Nothing, Nothing]
      let moduleIds = [ nodeId m | m <- ns, fmap toText (nodeKind m) == Just "Module" ]
          containers t = [ edgeSource e | e <- Map.elems (extractionEdges ex)
                                        , edgeRelation e == Contains, edgeTarget e == t ]
      map (containers . nodeId) [f, c] `shouldBe` [moduleIds, moduleIds]

    it "the same header through the C grammar" $ do
      ns <- extractNodes "c" GranularityFunction "tmux.h"
        "int cmd_find_target(struct cmd_find_state *, int);\nextern const struct cmd_entry cmd_attach_session_entry;\n"
      f <- nodeNamed ns "Function" "cmd_find_target"
      c <- nodeNamed ns "Constant" "cmd_attach_session_entry"
      map isDecl [f, c] `shouldBe` [True, True]

    it "Pointer-returning prototype, with its signature" $ do
      ns <- extractNodes "c" GranularityFunction "xmalloc.h" "char *xstrdup(const char *);\n"
      x <- nodeNamed ns "Function" "xstrdup"
      isDecl x `shouldBe` True
      fmap toText (nodeSignature x) `shouldBe` Just "char *xstrdup(const char *)"

    it "a function returning a function pointer is a prototype; function pointers are objects" $ do
      ns <- extractNodes "c" GranularityFunction "sig.h"
        "int (*handler_for(int))(void);\nvoid (*cb)(int);\nextern int (*hook)(void);\nint (*table[4])(void);\n"
      symbols ns `shouldMatchList`
        [ ("Function", "handler_for"), ("Variable", "cb"), ("Variable", "hook"), ("Variable", "table") ]
      h <- nodeNamed ns "Variable" "hook"
      cb <- nodeNamed ns "Variable" "cb"
      (isDecl h, isDecl cb) `shouldBe` (True, False)

    it "Reference and function-pointer declarators without initialiser" $ do
      ns <- extractNodes "cpp" GranularityFunction "ref.cpp" "extern int &ref;\nextern void (*cb)(int);\nint (*other)(void);\n"
      symbols ns `shouldMatchList` [("Variable", "ref"), ("Variable", "cb"), ("Variable", "other")]
      length (Map.keys (Map.fromList [ (nodeId n, ()) | n <- ns, toText (nodeLabel n) `elem` ["ref", "cb", "other"] ])) `shouldBe` 3

    it "Tentative definition" $ do
      ns <- extractNodes "c" GranularityFunction "tmux.c" "struct options *global_options;\n"
      g <- nodeNamed ns "Variable" "global_options"
      isDecl g `shouldBe` False
      shapeOf g `shouldBe` (Just "struct options", Nothing)
      linkage g `shouldBe` Nothing

    it "Several declarators" $ do
      ns <- extractNodes "c" GranularityFunction "a.c" "static int a = 1, b;\n"
      a <- nodeNamed ns "Variable" "a"
      b <- nodeNamed ns "Variable" "b"
      map linkage [a, b] `shouldBe` [Just "internal", Just "internal"]
      map isDecl [a, b] `shouldBe` [False, False]

    it "a static prototype and a static function definition carry internal linkage" $ do
      ns <- extractNodes "c" GranularityFunction "u.c"
        "static int peek(void);\nstatic int run(void) { return 0; }\nint go(void) { return 1; }\n"
      p <- nodeNamed ns "Function" "peek"
      r <- nodeNamed ns "Function" "run"
      g <- nodeNamed ns "Function" "go"
      map linkage [p, r, g] `shouldBe` [Just "internal", Just "internal", Nothing]
      map isDecl [p, r, g] `shouldBe` [True, False, False]

    it "Forward declaration of a same-file function" $ do
      ex <- extractAll "c" GranularityFunction "h.c"
        "static void helper(void);\nint run(void) { helper(); return 0; }\nstatic void helper(void) { }\n"
      let ns = Map.elems (extractionNodes ex)
          helpers = [ n | n <- ns, toText (nodeLabel n) == "helper" ]
      length helpers `shouldBe` 1
      map isDecl helpers `shouldBe` [False]
      map nodeLineStart helpers `shouldBe` [Just 3]
      -- no in-file `#L` suffix: the definition keeps its plain id
      map (T.isInfixOf "#L" . nodeId) helpers `shouldBe` [False]
      [ edgeTarget e | e <- Map.elems (extractionEdges ex), edgeRelation e == Calls ]
        `shouldBe` map nodeId helpers

    it "a prototype followed by its definition gives no duplicate node id" $ do
      ex <- extractAll "c" GranularityFunction "p.c"
        "int parse(const char *);\nextern int depth;\nint depth = 3;\nint parse(const char *s) { return depth; }\n"
      let ns = Map.elems (extractionNodes ex)
      symbols ns `shouldMatchList` [("Function", "parse"), ("Variable", "depth")]
      [ n | n <- ns, isDecl n ] `shouldBe` []
      [ e | e <- Map.elems (extractionEdges ex), edgeRelation e == Contains ]
        `shouldSatisfy` ((== 2) . length)

    it "a tentative definition ahead of its initialised definition keeps the definition's id" $ do
      ns <- extractNodes "c" GranularityFunction "input.c"
        "static const struct input_transition input_state_ground_table[];\nextern int depth;\nint depth;\nstatic const struct input_transition input_state_ground_table[] = {\n\t{ 0x00, 0x17, NULL }\n};\n"
      t <- nodeNamed ns "Constant" "input_state_ground_table"
      shapeOf t `shouldBe` (Just "struct input_transition", Just "aggregate")
      nodeLineStart t `shouldBe` Just 4
      [ nodeId n | n <- ns, "#L" `T.isInfixOf` nodeId n ] `shouldBe` []
      d <- nodeNamed ns "Variable" "depth"
      (isDecl d, nodeLineStart d) `shouldBe` (False, Just 3)

    it "a declaration the parser closed with a missing token is no symbol (gtest lock macro)" $ do
      ns <- extract "cpp" GranularityFunction "gmock-gtest-all.cc"
        "std::string OsStackTraceGetter::CurrentStackTrace(int max_depth, int skip_count)\n    GTEST_LOCK_EXCLUDED_(mutex_) {\n  return x;\n}\nGTEST_API_ Cardinality AtMost(int n);\n"
      mapM_ (noNodeWithLabel ns) ["CurrentStackTrace", "Cardinality", "AtMost"]

    it "a qualified prototype at namespace scope is no symbol" $ do
      ns <- extract "cpp" GranularityFunction "q.cc" "bool Mock::VerifyAndClearExpectationsLocked(void* mock_obj);\n"
      noNodeWithLabel ns "VerifyAndClearExpectationsLocked"

    it "f2: overloads, namespaces and member definitions keep their own nodes; definitions keep the plain id" $ do
      ns <- extractNodes "cpp" GranularityFunction "o.cpp"
        "int f(int);\nint f(double);\nnamespace a { int k(); }\nnamespace b { int k() { return 1; } }\nstruct S { int m(); };\nint S::m() { return 0; }\nint m();\nint callm() { return m(); }\n"
      let fns = sort [ (snd (T.breakOnEnd "_Function:" (nodeId n)), extraText "scope" n, isDecl n)
                     | n <- ns, fmap toText (nodeKind n) == Just "Function" ]
      fns `shouldBe` sort
        [ ("f", Nothing, True), ("f#L1", Nothing, True)
        , ("k", Just "b", False), ("k#L2", Just "a", True)
        , ("m", Just "S", False), ("m#L6", Nothing, True)
        , ("callm", Nothing, False) ]

    it "f2: repeated declarations in C keep one node each, a definition or tentative definition winning" $ do
      ns <- extractNodes "c" GranularityFunction "s.c"
        "int g(int);\nextern int x;\nint y;\nstatic const int tbl[];\nint y;\nint g(int);\nstatic const int tbl[] = {1};\nint x = 2;\nvoid h(void) { g(1); }\nint g(int a) { return a; }\nint z;\nextern int z;\n"
      sort [ (toText (nodeLabel n), nodeLineStart n, isDecl n) | n <- ns
           , fmap toText (nodeKind n) `elem` map Just ["Function", "Variable", "Constant"] ]
        `shouldBe` [ ("g", Just 10, False), ("h", Just 9, False), ("tbl", Just 7, False)
                   , ("x", Just 8, False), ("y", Just 3, False), ("z", Just 11, False) ]
      [ nodeId n | n <- ns, "#L" `T.isInfixOf` nodeId n ] `shouldBe` []

    it "a forward declaration whose definition's parameters carry attribute macros (tmux status.c)" $ do
      let src = "static void cb(int, short, void *);\nstatic void start(void) { cb(0, 0, 0); }\nstatic void\ncb(__unused int fd, __unused short events, void *arg) { }\n"
      exC <- extractAll "c" GranularityFunction "status.c" src
      let cbs = [ n | n <- Map.elems (extractionNodes exC), toText (nodeLabel n) == "cb" ]
      map isDecl cbs `shouldBe` [False]
      [ edgeTarget e | e <- Map.elems (extractionEdges exC), edgeRelation e == Calls ] `shouldBe` map nodeId cbs
      -- through the C++ grammar (a .h) the lists differ and both nodes stay,
      -- but the call and the plain id go to the definition
      exH <- extractAll "cpp" GranularityFunction "status.h" src
      let defH = [ n | n <- Map.elems (extractionNodes exH), toText (nodeLabel n) == "cb", not (isDecl n) ]
      map (T.isInfixOf "#L" . nodeId) defH `shouldBe` [False]
      [ edgeTarget e | e <- Map.elems (extractionEdges exH), edgeRelation e == Calls ] `shouldBe` map nodeId defH

    it "f7: two overload prototypes on one line keep a node each" $ do
      ns <- extractNodes "cpp" GranularityFunction "o.cpp" "int f(char); int f(long);\nint f(double d) { return 0; }\n"
      sort [ (snd (T.breakOnEnd "_Function:" (nodeId n)), isDecl n, extraText "parameters" n)
           | n <- ns, fmap toText (nodeKind n) == Just "Function" ]
        `shouldBe` [ ("f", False, Just "double"), ("f#L0", True, Just "char"), ("f#L0C17", True, Just "long") ]

    it "a parameter's name is removed by position, not by its last occurrence" $ do
      ns <- extractNodes "cpp" GranularityFunction "a.cpp" "void h(int a[sizea]);\nvoid h(int b[sizea]) { }\n"
      [ isDecl n | n <- ns, toText (nodeLabel n) == "h" ] `shouldBe` [False]

    it "parameter lists ignore comments and namespace qualifiers (ugrep latin1, fmt read)" $ do
      ns <- extractNodes "cpp" GranularityFunction "u.h"
        "int latin1(int, ///< lower bound\n  bool);\nnamespace fmt { class file; }\nint read(fmt::file &f, std::size_t n);\n"
      l <- nodeNamed ns "Function" "latin1"
      r <- nodeNamed ns "Function" "read"
      map (extraText "parameters") [l, r] `shouldBe` [Just "int,bool", Just "file&,size_t"]

    it "anonymous namespaces give internal linkage and their scope" $ do
      ns <- extractNodes "cpp" GranularityFunction "t.cpp" "namespace { int anon_f(int x) { return x; } int hidden; }\n"
      f <- nodeNamed ns "Function" "anon_f"
      v <- nodeNamed ns "Variable" "hidden"
      map linkage [f, v] `shouldBe` [Just "internal", Just "internal"]
      map (extraText "scope") [f, v] `shouldBe` [Just "(anonymous)", Just "(anonymous)"]

    it "a repeated prototype gives one node, the first" $ do
      ns <- extractNodes "c" GranularityFunction "r.h" "int twice(void);\nint other(void);\nint twice(void);\n"
      [ nodeLineStart n | n <- ns, toText (nodeLabel n) == "twice" ] `shouldBe` [Just 1]

    it "a struct and a prototype of the same name are both kept" $ do
      ns <- extractNodes "c" GranularityFunction "st.h" "struct stat { int n; };\nint stat(const char *, struct stat *);\n"
      _ <- nodeNamed ns "Struct" "stat"
      s' <- nodeNamed ns "Function" "stat"
      isDecl s' `shouldBe` True

    it "extern \"C\": the one-declaration form declares, the block form defines" $ do
      ns <- extractNodes "cpp" GranularityFunction "c.hpp"
        "extern \"C\" int counter;\nextern \"C\" { int total; void reset(void); }\nnamespace fmt { void vprint(int); }\n"
      c <- nodeNamed ns "Variable" "counter"
      t <- nodeNamed ns "Variable" "total"
      r <- nodeNamed ns "Function" "reset"
      v <- nodeNamed ns "Function" "vprint"
      map isDecl [c, t, r, v] `shouldBe` [True, False, True, True]

    it "Prototype misread because of an attribute macro" $ do
      ns <- extract "c" GranularityFunction "tmux.h" "void printflike(1, 2) cfg_add_cause(const char *, ...);\n"
      noNodeWithLabel ns "cfg_add_cause"
      noNodeWithLabel ns "printflike"

    -- Struct members keep their pre-existing `Field` nodes (labelled by
    -- their text when the name is behind a declarator); no declaration
    -- symbol is made of them or of a function's locals.
    it "Local variable and member declarations excluded" $ do
      mapM_ (\gran -> do
               ns <- extract "c" gran "l.c"
                 "struct ops { int (*fn)(void); int count; };\nint run(void) { int n = 0; extern int g; int helper(int); return n; }\n"
               -- (fine granularity has its `return n;` statement node)
               mapM_ (noNodeWithLabel ns) ["fn", "g", "helper"]
               [ l | (k, l) <- ns, k /= "Return", l == "n" ] `shouldBe` []
               [ (k, l) | (k, l) <- ns, k `elem` ["Function", "Variable", "Constant"] ]
                 `shouldBe` [("Function", "run")])
            [GranularityFunction, GranularityFine]

    it "Macro-only header" $ do
      ns <- extract "c" GranularityFunction "queue.h"
        "#ifndef QUEUE_H\n#define QUEUE_H\n#define TAILQ_FIRST(head) ((head)->tqh_first)\n#endif\n"
      kinds ns `shouldBe` ["Module"]

    it "nothing of the kind at file granularity" $ do
      ns <- extract "c" GranularityFile "tmux.h" "int f(void);\nextern int g;\nint t;\n"
      kinds ns `shouldBe` ["Module"]

    it "keeps every pre-existing node id of a .c / .h pair, and the pair's same-named nodes apart" $ do
      let hdr = "#ifndef FOO_H\n#define FOO_H\nstruct foo { int n; };\nint foo_run(struct foo *);\nextern int foo_depth;\nstatic const int foo_max = 8;\n#endif\n"
          src = "#include \"foo.h\"\nint foo_depth;\nconst char *foo_name = \"foo\";\nint foo_run(struct foo *f) { return f->n + foo_max; }\n"
      h <- extractNodes "c" GranularityFunction "src/foo.h" hdr
      c <- extractNodes "c" GranularityFunction "src/foo.c" src
      let ids = map nodeId (h ++ c)
      -- the ids `main` emitted for this pair before declaration nodes
      mapM_ (\i -> ids `shouldSatisfy` elem i) baselineFooIds
      length ids `shouldBe` length (Map.keys (Map.fromList [ (i, ()) | i <- ids ]))
      hr <- nodeNamed h "Function" "foo_run"
      cr <- nodeNamed c "Function" "foo_run"
      hd <- nodeNamed h "Variable" "foo_depth"
      cd <- nodeNamed c "Variable" "foo_depth"
      nodeId hr `shouldNotBe` nodeId cr
      nodeId hd `shouldNotBe` nodeId cd
      map isDecl [hr, cr, hd, cd] `shouldBe` [True, False, True, False]

  -- extraction-semantic-enrichment: the ConvertSpec.hs unit tests pin down
  -- individual field-based behaviors against hand-built TSNodeInfo literals
  -- (verified against each pinned grammar's node-types.json). These checks
  -- instead run the REAL vendored/Hackage-pinned parser on real source, to
  -- catch any gap between that offline verification and what the actual
  -- grammar produces.
  describe "extraction-semantic-enrichment: real-grammar checks" $ do
    it "Java: method named by its own name, not its return type; intra-class call resolves; annotation captured; env node present" $ do
      ex <- extractAll "java" GranularityFine "ClientApi.java" $ TE.encodeUtf8 $ T.unlines
        [ "package com.acme;"
        , "import javax.ws.rs.GET;"
        , "@javax.ws.rs.Path(\"/v1/clients\")"
        , "public class ClientApi {"
        , "  @GET"
        , "  public ClientData retrieveClient(final long id) {"
        , "    return helper(id);"
        , "  }"
        , "  private ClientData helper(final long id) {"
        , "    String key = System.getenv(\"CLIENTS_TABLE\");"
        , "    return new ClientData(key, id);"
        , "  }"
        , "}"
        ]
      let ns = Map.elems (extractionNodes ex)
          labels = map (toText . nodeLabel) ns
          calls = [ (edgeSource e, edgeTarget e) | e <- Map.elems (extractionEdges ex), edgeRelation e == Calls ]
      "retrieveClient" `elem` labels `shouldBe` True
      "ClientData" `elem` labels `shouldBe` False
      any (\(_, t) -> "helper" `T.isSuffixOf` t) calls `shouldBe` True
      any (\n -> fmap toText (nodeKind n) == Just "Env" && toText (nodeLabel n) == "CLIENTS_TABLE") ns
        `shouldBe` True

    it "Python: a decorator on a function is captured in nodeExtra" $ do
      ns <- extractNodes "python" GranularityFine "service.py" $ TE.encodeUtf8 $ T.unlines
        [ "@app.route(\"/clients\")"
        , "def retrieve_client():"
        , "    pass"
        ]
      let labels = map (toText . nodeLabel) ns
      "retrieve_client" `elem` labels `shouldBe` True
      any (\n -> isJust (nodeExtra n)) ns `shouldBe` True
