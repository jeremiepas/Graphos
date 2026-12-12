{-# LANGUAGE OverloadedStrings #-}
-- | consumable-graph-outputs §4: changed-node detection (Domain), per-file
-- rollups and scope (UseCase), markdown / JSON report renderings.
module Graphos.UseCase.DiffSpec (spec) where

import Data.Aeson (Value(..), eitherDecodeStrict)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Short (fromText)
import Test.Hspec

import Graphos.ConsumableFixtures
import Graphos.Domain.Graph.Diff
import Graphos.Domain.Types
import Graphos.UseCase.Diff

named :: DiffReport -> DiffReport
named r = r { drOld = "old.json", drNew = "new.json" }

spec :: Spec
spec = do
  describe "Domain.Graph.Diff changed-node detection" $ do
    let base = mkNode "n" "f" "Function" "a.hs" (Just "Int") (Just 3)
    it "flags a label change" $
      nodeChangedFields base base { nodeLabel = fromText "g" } `shouldBe` [LabelChanged]
    it "flags a kind change" $
      nodeChangedFields base base { nodeKind = Just (fromText "Method") } `shouldBe` [KindChanged]
    it "flags a signature change" $
      nodeChangedFields base base { nodeSignature = Just (fromText "Bool") } `shouldBe` [SignatureChanged]
    it "flags a span change (start or end)" $ do
      nodeChangedFields base base { nodeLineStart = Just 4 } `shouldBe` [SpanChanged]
      nodeChangedFields base base { nodeLineEnd = Just 99 } `shouldBe` [SpanChanged]
    it "ignores other fields (community, degree)" $
      nodeChangedFields base base { nodeCommunityId = Just 7, nodeDegree = Just 2 } `shouldBe` []
    it "changedNodes is the id-intersection with differing content" $
      Map.keys (changedNodes oldGraph newGraph) `shouldBe` ["plan_runPlan", "util_helper"]
    it "keeps graphDiff's added/removed result unchanged" $ do
      let d = graphDiff oldGraph newGraph
      Map.keys (diffAddedNodes d) `shouldBe` ["extra_fresh", "plan_newThing"]
      Map.keys (diffRemovedNodes d) `shouldBe` ["plan_oldThing"]

  describe "computeDiff" $ do
    let r = computeDiff [] oldGraph newGraph
        file f = [ fd | fd <- drFiles r, fdFile fd == f ]
    it "classifies added, removed and changed symbols and attributes them to their file" $ do
      case file "src/domain/design/plan.ts" of
        [fd] -> do
          map symName (fdAdded fd) `shouldBe` ["newThing"]
          map symName (fdRemoved fd) `shouldBe` ["oldThing"]
          map (\c -> (symName (csSymbol c), csFields c)) (fdChanged fd) `shouldBe` [("runPlan", ["signature"])]
        other -> expectationFailure ("plan.ts rollup: " ++ show other)
      map (\c -> csFields c) (concatMap fdChanged (file "src/other/util.ts")) `shouldBe` [["span"]]
      map (map symName . fdAdded) (file "src/extra/fresh.ts") `shouldBe` [["fresh"]]
    it "summarises counts" $
      drSummary r `shouldBe` DiffSummary 2 1 2 3 2 1
    it "files are sorted by path" $
      map fdFile (drFiles r) `shouldBe` ["src/domain/design/plan.ts", "src/extra/fresh.ts", "src/other/util.ts"]
    it "identical graphs give an empty diff" $ do
      let same = computeDiff [] newGraph newGraph
      diffIsEmpty same `shouldBe` True
      drSummary same `shouldBe` DiffSummary 0 0 0 0 0 0
    it "--scope restricts to matching source files" $ do
      let scoped = computeDiff ["src/domain/design/*"] oldGraph newGraph
      map fdFile (drFiles scoped) `shouldBe` ["src/domain/design/plan.ts"]
      dsChanged (drSummary scoped) `shouldBe` 1
    it "--scope keeps an edge when either endpoint is in scope" $ do
      let scoped = computeDiff ["src/extra/**"] oldGraph newGraph
      map erSource (drEdgesAdded scoped) `shouldBe` ["extra_fresh"]
    it "repeated --scope patterns union" $ do
      let scoped = computeDiff ["src/domain/design/*", "src/other/*"] oldGraph newGraph
      map fdFile (drFiles scoped) `shouldBe` ["src/domain/design/plan.ts", "src/other/util.ts"]
    it "fileStatuses: absent from OLD = added, otherwise changed" $
      fileStatuses oldGraph newGraph r `shouldBe`
        [ ("src/domain/design/plan.ts", FileChanged)
        , ("src/extra/fresh.ts", FileAdded)
        , ("src/other/util.ts", FileChanged) ]
    it "fileStatuses: absent from NEW = removed" $
      fileStatuses newGraph oldGraph (computeDiff [] newGraph oldGraph) `shouldContain`
        [("src/extra/fresh.ts", FileRemoved)]

  describe "renderDiffMarkdown" $ do
    it "matches the golden report" $
      golden "diff-report.md" (renderDiffMarkdown defaultMaxRowsPerFile (named (computeDiff [] oldGraph newGraph)))
    it "matches the golden zero-difference report" $
      golden "diff-empty.md" (renderDiffMarkdown defaultMaxRowsPerFile (named (computeDiff [] newGraph newGraph)))
    it "caps rows per file with an explicit 'and N more' line" $ do
      let md = renderDiffMarkdown 1 (computeDiff [] oldGraph newGraph)
      md `shouldSatisfy` T.isInfixOf "| ... | and 2 more | | |"
    it "escapes pipes and newlines in symbol names" $ do
      let n = mkNode "x" "a|b\nc" "Function" "f.hs" Nothing (Just 1)
          r = DiffReport "o" "n" [] (DiffSummary 1 0 0 1 0 0)
                [FileDiff "f.hs" [SymbolRef "x" "a|b\nc" Nothing "f.hs"] [] []] [] []
      nodeId n `shouldBe` "x"
      renderDiffMarkdown 0 r `shouldSatisfy` T.isInfixOf "`a\\|b c`"

  describe "renderDiffJSON" $ do
    let txt = renderDiffJSON (named (computeDiff [] oldGraph newGraph))
    it "is exactly one JSON document on one line" $ do
      T.lines txt `shouldSatisfy` ((== 1) . length)
      (eitherDecodeStrict (TE.encodeUtf8 txt) :: Either String Value) `shouldSatisfy` either (const False) (const True)
    it "carries summary counts, per-file entries and edge sets at top level" $
      case eitherDecodeStrict (TE.encodeUtf8 txt) of
        Right (Object o) -> do
          map Key.toText (KM.keys o) `shouldMatchList` ["old", "new", "scope", "summary", "files", "edges"]
          case KM.lookup "summary" o of
            Just (Object s) -> KM.lookup "changed" s `shouldBe` Just (Number 2)
            other -> expectationFailure (show other)
        other -> expectationFailure (show other)
    it "matches the golden document" $
      golden "diff-report.json" (txt <> "\n")
