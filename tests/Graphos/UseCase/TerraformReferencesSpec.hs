{-# LANGUAGE OverloadedStrings #-}
-- | terraform-hcl-extraction 1.3 / 3.3: the per-directory pass turning the
-- addresses kept on Terraform block nodes into @references@ edges
-- (extraction, "References resolve within the module directory"). The
-- extractions come from a real parse of in-memory sources; the pass itself
-- is pure.
module Graphos.UseCase.TerraformReferencesSpec (spec) where

import Test.Hspec
import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Short (toText)

import Graphos.Domain.Config (Granularity(..))
import Graphos.Domain.Graph.Core (mergeExtractions)
import Graphos.Domain.Graph (gNodes)
import Graphos.Domain.Types
  ( Node(..), Edge(..), EdgeId(..), Extraction(..), Relation(..), Confidence(..) )
import Graphos.Domain.Types.Graph (emptyExtraction)
import Graphos.Infrastructure.Extract.TreeSitter.Convert (tsNodesToExtraction)
import Graphos.Infrastructure.Extract.TreeSitter.Core (parseWithGrammar, extractedSourceFile, defaultTruncationBudget)
import Graphos.Infrastructure.Extract.TreeSitter.Terraform (tfReferencesKey)
import Graphos.Infrastructure.Wiring (getGrammarPtr)
import Graphos.UseCase.Build (buildGraphFromExtractions)
import Graphos.UseCase.Pipeline.Core (resolveCorpus)
import Graphos.UseCase.Pipeline.Incremental (incrementalCorpus)
import Graphos.UseCase.TerraformReferences (resolveTerraformReferences, terraformReferencesKey)

extractHcl :: FilePath -> Text -> IO Extraction
extractHcl path body = do
  Just lang <- pure (getGrammarPtr "hcl")
  Just ts <- parseWithGrammar lang (TE.encodeUtf8 body)
  pure (tsNodesToExtraction (extractedSourceFile path) GranularityFunction defaultTruncationBudget ts)

corpusOf :: [(FilePath, Text)] -> IO Extraction
corpusOf files = foldl mergeExtractions emptyExtraction <$> mapM (uncurry extractHcl) files

-- | (source label, source file, target label, target file) of every
-- @references@ edge.
refPairs :: Extraction -> [(Text, Text, Text, Text)]
refPairs ex = sort
  [ (toText (nodeLabel s), toText (nodeSourceFile s), toText (nodeLabel t), toText (nodeSourceFile t))
  | e <- Map.elems (extractionEdges ex), edgeRelation e == References
  , Just s <- [Map.lookup (edgeSource e) (extractionNodes ex)]
  , Just t <- [Map.lookup (edgeTarget e) (extractionNodes ex)] ]

resolved :: [(FilePath, Text)] -> IO [(Text, Text, Text, Text)]
resolved files = refPairs . fst . resolveTerraformReferences <$> corpusOf files

rootModule :: [(FilePath, Text)]
rootModule =
  [ ("vpc/main.tf", "resource \"aws_vpc\" \"this\" {\n  cidr_block = var.cidr\n  count = length(var.azs) > 0 ? 1 : 0\n}\nresource \"aws_subnet\" \"a\" {\n  for_each = toset(var.azs)\n  vpc_id = aws_vpc.this[0].id\n  cidr_block = cidrsubnet(aws_vpc.this[0].cidr_block, 8, each.key)\n  tags = { Name = \"${each.value}-${count.index}\" }\n}\nlocals {\n  ids = aws_subnet.a[*].id\n}\n")
  , ("vpc/variables.tf", "variable \"cidr\" {}\nvariable \"azs\" {\n  validation {\n    condition = length(var.azs) > 0\n    error_message = \"azs\"\n  }\n}\n")
  , ("vpc/outputs.tf", "output \"vpc_id\" {\n  value = aws_vpc.this[0].id\n}\noutput \"subnets\" {\n  value = local.ids\n}\n")
  , ("vpc/terraform.tfvars", "cidr = \"10.0.0.0/16\"\nundeclared = 1\n")
  ]

spec :: Spec
spec = describe "Terraform references (terraform-hcl-extraction)" $ do
  it "the converter and the pass agree on the extra key" $
    tfReferencesKey `shouldBe` terraformReferencesKey

  it "resolves references across the .tf files of one directory, once per pair" $ do
    ps <- resolved rootModule
    ps `shouldBe` sort
      [ ("aws_vpc.this", "vpc/main.tf", "var.cidr", "vpc/variables.tf")
      , ("aws_vpc.this", "vpc/main.tf", "var.azs", "vpc/variables.tf")
      , ("aws_subnet.a", "vpc/main.tf", "var.azs", "vpc/variables.tf")
      , ("aws_subnet.a", "vpc/main.tf", "aws_vpc.this", "vpc/main.tf")
      , ("local.ids", "vpc/main.tf", "aws_subnet.a", "vpc/main.tf")
      , ("output.vpc_id", "vpc/outputs.tf", "aws_vpc.this", "vpc/main.tf")
      , ("output.subnets", "vpc/outputs.tf", "local.ids", "vpc/main.tf")
      , ("var.cidr", "vpc/terraform.tfvars", "var.cidr", "vpc/variables.tf")
      ]

  it "emits no edge for meta-arguments, self references or undeclared variables" $ do
    ps <- resolved rootModule
    [ () | (s, sf, t, tf) <- ps, s == t, sf == tf ] `shouldBe` []
    [ t | (_, _, t, _) <- ps, t `elem` ["each.key", "each.value", "count.index", "var.undeclared"] ] `shouldBe` []

  it "does not resolve a reference against another directory" $ do
    ps <- resolved (rootModule ++
      [ ("examples/simple/main.tf", "module \"vpc\" {\n  source = \"../../vpc\"\n  cidr = var.cidr\n}\noutput \"id\" {\n  value = module.vpc.vpc_id\n}\n") ])
    [ p | p@(_, sf, _, _) <- ps, sf == "examples/simple/main.tf" ]
      `shouldBe` [("output.id", "examples/simple/main.tf", "module.vpc", "examples/simple/main.tf")]

  it "treats ./main.tf and main.tf as one directory" $ do
    ps <- resolved [ ("./main.tf", "variable \"x\" {}\n"), ("outputs.tf", "output \"o\" {\n  value = var.x\n}\n") ]
    ps `shouldBe` [("output.o", "outputs.tf", "var.x", "./main.tf")]

  it "prefers a declaration outside override files, and leaves a duplicate declaration unresolved" $ do
    over <- resolved
      [ ("m/main.tf", "resource \"aws_vpc\" \"this\" {}\noutput \"o\" {\n  value = aws_vpc.this.id\n}\n")
      , ("m/main_override.tf", "resource \"aws_vpc\" \"this\" {\n  tags = {}\n}\n") ]
    over `shouldBe` [("output.o", "m/main.tf", "aws_vpc.this", "m/main.tf")]
    dup <- resolved
      [ ("m/a.tf", "variable \"x\" {}\noutput \"o\" {\n  value = var.x\n}\n")
      , ("m/b.tf", "variable \"x\" {}\n") ]
    dup `shouldBe` []

  it "returns the extraction unchanged when it holds no Terraform reference" $ do
    ex <- corpusOf [("m/main.tf", "variable \"x\" {}\n")]
    resolveTerraformReferences ex `shouldBe` (ex, 0)

  it "keeps an unchanged file's edges when another file of the directory changes (incremental corpus)" $ do
    full <- corpusOf rootModule
    let (fullResolved, _, _) = resolveCorpus [] full
        old = buildGraphFromExtractions True [fullResolved]
    changed <- extractHcl "vpc/main.tf"
      "resource \"aws_vpc\" \"this\" {\n  cidr_block = var.cidr\n}\nlocals {\n  ids = []\n}\n"
    let removed = Set.fromList [ nodeId n | n <- Map.elems (gNodes old), toText (nodeSourceFile n) == "vpc/main.tf" ]
        (incResolved, _, _) = resolveCorpus [] (incrementalCorpus removed (Just old) changed)
        ps = refPairs incResolved
    ps `shouldContain` [("output.vpc_id", "vpc/outputs.tf", "aws_vpc.this", "vpc/main.tf")]
    ps `shouldContain` [("output.subnets", "vpc/outputs.tf", "local.ids", "vpc/main.tf")]
    [ p | p@("aws_subnet.a", _, _, _) <- ps ] `shouldBe` []

  -- review of #357: the pass replaces the references of Terraform nodes, so
  -- a watch-mode build ends where a full build does
  describe "incremental build equals full build" $ do
    let fullPairs files = do
          ex <- corpusOf files
          let (r, _, _) = resolveCorpus [] ex
          pure (refPairs r)
        incrementalPairs old (changedPath, newBody) = do
          ex <- corpusOf old
          let (r, _, _) = resolveCorpus [] ex
              g = buildGraphFromExtractions True [r]
              removed = Set.fromList [ nodeId n | n <- Map.elems (gNodes g)
                                                , toText (nodeSourceFile n) == T.pack changedPath ]
          changed <- extractHcl changedPath newBody
          let (r', _, _) = resolveCorpus [] (incrementalCorpus removed (Just g) changed)
          pure (refPairs r')
        sameAsFull old change@(path, body) = do
          inc <- incrementalPairs old change
          full <- fullPairs ([ f | f@(p, _) <- old, p /= path ] ++ [(path, body)])
          inc `shouldBe` full
          pure inc

    it "a declaration added beside an override declaration moves the edge (override promotion)" $ do
      inc <- sameAsFull
        [ ("m/override.tf", "resource \"aws_vpc\" \"b\" {}\n")
        , ("m/outputs.tf", "output \"o\" {\n  value = aws_vpc.b.id\n}\n")
        , ("m/main.tf", "variable \"x\" {}\n") ]
        ("m/main.tf", "variable \"x\" {}\nresource \"aws_vpc\" \"b\" {}\n")
      inc `shouldBe` [("output.o", "m/outputs.tf", "aws_vpc.b", "m/main.tf")]

    it "a second declaration outside override files drops the edge" $ do
      inc <- sameAsFull
        [ ("m/main.tf", "resource \"aws_vpc\" \"b\" {}\n")
        , ("m/outputs.tf", "output \"o\" {\n  value = aws_vpc.b.id\n}\n")
        , ("m/other.tf", "variable \"x\" {}\n") ]
        ("m/other.tf", "variable \"x\" {}\nresource \"aws_vpc\" \"b\" {}\n")
      inc `shouldBe` []

    it "a removed declaration drops the edge of an unchanged file" $ do
      inc <- sameAsFull
        [ ("m/main.tf", "variable \"x\" {}\n")
        , ("m/outputs.tf", "output \"o\" {\n  value = var.x\n}\n") ]
        ("m/main.tf", "variable \"y\" {}\n")
      inc `shouldBe` []

    it "leaves references edges of non-Terraform nodes alone" $ do
      ex <- corpusOf [("m/main.tf", "variable \"x\" {}\n")]
      let tgt = case Map.keys (extractionNodes ex) of
            (i : _) -> i
            [] -> "none"
          e = Edge { edgeId = EdgeId "doc->ref:x", edgeSource = "doc", edgeTarget = tgt
                   , edgeRelation = References, edgeConfidence = Confidence 1, edgeWeight = 1, edgeExtra = Nothing }
          ex' = ex { extractionEdges = Map.insert (edgeId e) e (extractionEdges ex) }
      Map.member (edgeId e) (extractionEdges (fst (resolveTerraformReferences ex'))) `shouldBe` True
