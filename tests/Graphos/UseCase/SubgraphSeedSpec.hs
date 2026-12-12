{-# LANGUAGE OverloadedStrings #-}
-- | consumable-graph-outputs §3: seed parsing, glob matching, hop expansion
-- and the induced sub-graph of seed mode.
module Graphos.UseCase.SubgraphSeedSpec (spec) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Test.Hspec

import Graphos.ConsumableFixtures
import Graphos.Domain.Graph (gNodes, gEdges)
import Graphos.UseCase.Subgraph
import qualified Graphos.Domain.Types.Graph as LG

spec :: Spec
spec = do
  describe "parseSeedLines" $ do
    it "keeps one pattern per line, dropping blanks and # comments" $
      parseSeedLines "# seeds\nsrc/a.ts\n\n  src/b/*  \n#src/c\n" `shouldBe` ["src/a.ts", "src/b/*"]

  describe "matchSeedPattern" $ do
    it "* stays within one segment" $ do
      matchSeedPattern "src/domain/design/plan*" "src/domain/design/plan-runner.ts" `shouldBe` True
      matchSeedPattern "src/domain/*" "src/domain/design/plan.ts" `shouldBe` False
    it "** crosses segments" $
      matchSeedPattern "src/**/*.ts" "src/domain/design/plan.ts" `shouldBe` True
    it "relative patterns match at any depth (absolute graph paths)" $
      matchSeedPattern "src/domain/design/plan.ts" "/home/u/repo/src/domain/design/plan.ts" `shouldBe` True
    it "a leading / anchors at the root" $ do
      matchSeedPattern "/src/a.ts" "src/a.ts" `shouldBe` False
      matchSeedPattern "/home/u/src/a.ts" "/home/u/src/a.ts" `shouldBe` True
    it "a plain directory selects everything under it" $ do
      matchSeedPattern "src/domain" "src/domain/design/plan.ts" `shouldBe` True
      matchSeedPattern "src/domain/" "./src/domain/x.ts" `shouldBe` True
      matchSeedPattern "src/dom" "src/domain/x.ts" `shouldBe` False
    it "is case-insensitive and ignores a leading ./" $
      matchSeedPattern "SRC/Other/*" "./src/other/util.ts" `shouldBe` True

  describe "seedNodeIds / expandHops" $ do
    it "seeds every node whose source_file matches" $
      seedNodeIds ["src/other/*"] newGraph `shouldBe` Set.fromList ["util_mod", "util_other", "util_helper"]
    it "unions several patterns" $
      seedNodeIds ["src/other/*", "docs/*"] newGraph `shouldBe` Set.fromList ["util_mod", "util_other", "util_helper", "doc_plan"]
    it "hop 0 keeps the seeds only" $
      expandHops 0 newGraph (Set.fromList ["util_helper"]) `shouldBe` Set.fromList ["util_helper"]
    it "hop 1 adds every undirected neighbour" $
      expandHops 1 newGraph (Set.fromList ["util_helper"]) `shouldBe`
        Set.fromList ["util_helper", "util_mod", "plan_runPlan", "plan_stable"]
    it "hop 2 follows both edge directions again" $
      expandHops 2 newGraph (Set.fromList ["util_helper"]) `shouldSatisfy`
        (\s -> all (`Set.member` s) ["cfg_app", "plan_mod", "test_plan", "extra_fresh", "util_other"])

  describe "extractSeeded" $ do
    let SeedExtraction seeds sub = extractSeeded ["src/other/util.ts"] 1 newGraph
    it "returns the seeds" $
      seeds `shouldBe` Set.fromList ["util_mod", "util_other", "util_helper"]
    it "keeps seeds plus 1-hop neighbours and nothing else" $
      Map.keysSet (gNodes sub) `shouldBe`
        Set.fromList ["util_mod", "util_other", "util_helper", "cfg_app", "plan_runPlan", "plan_stable"]
    it "keeps exactly the induced edges" $
      Map.keysSet (gEdges sub) `shouldBe` Set.fromList
        [ ("util_mod", "util_helper"), ("util_mod", "util_other"), ("plan_runPlan", "util_helper")
        , ("plan_stable", "util_helper"), ("cfg_app", "util_mod") ]
    it "toLabeledGraph keeps every node and edge" $ do
      let lg = toLabeledGraph sub
      Map.size (LG.gNodes lg) `shouldBe` Map.size (gNodes sub)
      Map.size (LG.gEdges lg) `shouldBe` Map.size (gEdges sub)
