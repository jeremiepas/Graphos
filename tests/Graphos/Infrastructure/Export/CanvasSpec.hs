{-# LANGUAGE OverloadedStrings #-}
-- | consumable-graph-outputs §5: the shared canvas writer — vault canvas
-- unchanged, focused file-level canvases golden and byte-deterministic.
module Graphos.Infrastructure.Export.CanvasSpec (spec) where

import Data.Aeson (Value(..), eitherDecodeStrict)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Graphos.ConsumableFixtures
import Graphos.Domain.Graph (buildGraph)
import Graphos.Domain.Types
import Graphos.Infrastructure.Export.Canvas
import Graphos.UseCase.Diff (computeDiff, fileStatuses)

arrayLen :: KM.Key -> Value -> Int
arrayLen k (Object o) = case KM.lookup k o of
  Just (Array a) -> V.length a
  _              -> -1
arrayLen _ _ = -1

spec :: Spec
spec = do
  describe "fileCategory" $ do
    it "classifies by path convention" $ do
      map fileCategory
        [ "src/Graphos/UseCase/Diff.hs", "tests/Graphos/UseCase/DiffSpec.hs", "src/a/foo.test.ts"
        , "pkg/util_test.go", "test_api.py", "docs/guide.html", "README.md", "graphos.cabal"
        , "config/app.yaml", "Dockerfile", "src/latest.ts" ]
        `shouldBe`
        [ SourceCategory, TestCategory, TestCategory
        , TestCategory, TestCategory, DocCategory, DocCategory, ConfigCategory
        , ConfigCategory, ConfigCategory, SourceCategory ]

  describe "vault canvas (moved from Export.Obsidian, unchanged)" $ do
    it "renders communities then edges in the historical format" $ do
      let g = buildGraph False (extractionFromLists
                [ mkNode "a" "a" "Function" "a.hs" Nothing (Just 1)
                , mkNode "b" "b" "Function" "a.hs" Nothing (Just 2) ]
                [ mkEdge "a" "b" Calls ])
      renderVaultCanvas g (Map.fromList [(0, ["a", "b"])]) `shouldBe`
        "---\nnodes:\n  - id: 0\n    node: a\n    community: 0\n  - id: 1\n    node: b\n    community: 0\nedges:\n  - from: a\n    to: b\n"

  describe "subgraphCanvas" $ do
    let canvas = subgraphCanvas newGraph
    it "matches the golden canvas" $
      golden "subgraph.canvas" canvas
    it "is valid JSON with a legend plus one node per file and cross-file edges only" $
      case eitherDecodeStrict (TE.encodeUtf8 canvas) of
        Right v -> do
          arrayLen "nodes" v `shouldBe` 1 + 6   -- legend + 6 source files
          arrayLen "edges" v `shouldBe` 5        -- plan->util, test->plan, doc->plan, config->util, fresh->plan
        Left e -> expectationFailure e
    it "is deterministic: the same extraction yields byte-identical files" $
      withSystemTempDirectory "canvas" $ \dir -> do
        writeCanvas (dir </> "a.canvas") (subgraphCanvas newGraph)
        writeCanvas (dir </> "b.canvas") (subgraphCanvas newGraph)
        a <- BS.readFile (dir </> "a.canvas")
        b <- BS.readFile (dir </> "b.canvas")
        a `shouldBe` b

  describe "diffCanvas" $ do
    let statuses = fileStatuses oldGraph newGraph (computeDiff [] oldGraph newGraph)
        canvas = diffCanvas oldGraph newGraph statuses
    it "matches the golden canvas (only changed files, status colors)" $
      golden "diff.canvas" canvas
    it "contains only the files with differences" $
      case eitherDecodeStrict (TE.encodeUtf8 canvas) of
        Right v -> arrayLen "nodes" v `shouldBe` 1 + 3
        Left e  -> expectationFailure e
