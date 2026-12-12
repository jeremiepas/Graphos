{-# LANGUAGE OverloadedStrings #-}
-- | query-groups (progressive-graph-interface §4): whole-graph evaluation,
-- paging, per-community counts, first-match-wins precedence, validation and
-- the portable group-set document.
module Graphos.UseCase.Query.GroupsSpec (spec, groupsFixture) where

import Test.Hspec
import qualified Data.Aeson as A
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T

import Graphos.Domain.Graph (buildGraph)
import Graphos.Domain.Types
import Graphos.UseCase.Load (LoadResult(..))
import Graphos.UseCase.Query.Groups
import Graphos.UseCase.Query.Slice
import Graphos.UseCase.Query.SliceSpec (sliceNode, sliceEdge, loadResultFrom)

-- | 3,000 "authToken_*" nodes spread over communities 1..3, 40 "testAuthToken_*"
-- nodes in community 4, 500 unrelated nodes in community 5, and
-- "verifyTokenTest" matching both an auth query and a test query.
groupsFixture :: LoadResult
groupsFixture =
  let auth = [ T.pack ("authToken_" ++ show i) | i <- [0 .. 2999 :: Int] ]
      tests = [ T.pack ("testAuthToken_" ++ show i) | i <- [0 .. 39 :: Int] ]
      other = [ T.pack ("widget" ++ show i) | i <- [0 .. 499 :: Int] ]
      both = "verifyTokenTest"
      commOf i = 1 + (i `mod` 3)
      authNodes = [ sliceNode (Just (commOf i)) n | (i, n) <- zip [0 ..] auth ]
      nodes = authNodes ++ map (sliceNode (Just 4)) tests ++ map (sliceNode (Just 5)) other
              ++ [sliceNode (Just 4) both]
      g = buildGraph False (extractionFromLists nodes [sliceEdge both "widget0"])
      commMap = Map.fromListWith (++)
        ([ (commOf i, [n]) | (i, n) <- zip [0 ..] auth ]
         ++ [ (4, both : tests), (5, other) ])
  in loadResultFrom g commMap

grp :: T.Text -> T.Text -> T.Text -> QueryGroup
grp name q color = QueryGroup name q color Nothing False False

spec :: Spec
spec = describe "query groups" $ do
  let lim = defaultSliceLimits

  describe "evaluateGroup" $ do
    it "counts matches over the whole graph, independent of any client state" $ do
      let p = ok $ evaluateGroup lim groupsFixture "authtoken_0" Nothing (Just 10) Nothing
      gpTotal p `shouldBe` 1
      let q = ok $ evaluateGroup lim groupsFixture "verifytokentest" Nothing Nothing Nothing
      gpTotal q `shouldBe` 1

    it "pages membership with totals and per-community counts" $ do
      let p = ok $ evaluateGroup lim { slMaxGroupPage = 1000 } groupsFixture "token" Nothing (Just 5000) Nothing
      -- every node whose label contains the token "token" matches
      gpTotal p `shouldBe` 3041
      length (gpMembers p) `shouldBe` 1000
      psCapped (gpPageSize p) `shouldBe` True
      gpNextCursor p `shouldSatisfy` (/= Nothing)
      sum (map snd (gpCommunities p)) `shouldBe` 3041
      lookup (Just 4) (gpCommunities p) `shouldBe` Just 41

    it "walks the membership pages to the total without duplicates" $ do
      let walk cur acc = case evaluateGroup lim groupsFixture "token" Nothing (Just 1000) cur of
            Left e -> error (show e)
            Right p -> let acc' = acc ++ [ i | (i, _, _) <- gpMembers p ]
                       in maybe acc' (\c -> walk (Just c) acc') (gpNextCursor p)
          ids = walk Nothing []
      length ids `shouldBe` 3041
      Set.size (Set.fromList ids) `shouldBe` 3041

    it "restricts membership to a source-path scope" $ do
      let p = ok $ evaluateGroup lim groupsFixture "token" (Just "src/testAuthToken_1*") Nothing Nothing
      gpTotal p `shouldBe` 11

    it "gives a repeated term the same members and scores as the term once" $ do
      let once  = ok $ evaluateGroup lim groupsFixture "token" Nothing (Just 50) Nothing
          many  = ok $ evaluateGroup lim groupsFixture (T.unwords (replicate 200 "token")) Nothing (Just 50) Nothing
      gpTotal many `shouldBe` gpTotal once
      gpMembers many `shouldBe` gpMembers once

    it "rejects a query with no usable term" $
      evaluateGroup lim groupsFixture "a b" Nothing Nothing Nothing `shouldSatisfy` isLeft

  describe "resolveGroups (first match wins)" $ do
    let auth = grp "auth" "token" "#ff8800"
        tst  = grp "tests" "test" "#888888"

    it "colors a node by the first group in panel order that matches it" $ do
      let r = ok $ resolveGroups lim groupsFixture [auth, tst] ["verifyTokenTest", "widget3"]
      lookup "verifyTokenTest" (grAssignments r) `shouldBe` Just (Just 0)
      lookup "widget3" (grAssignments r) `shouldBe` Just Nothing

    it "re-colors on reorder" $ do
      let r = ok $ resolveGroups lim groupsFixture [tst, auth] ["verifyTokenTest"]
      lookup "verifyTokenTest" (grAssignments r) `shouldBe` Just (Just 0)
      map (qgName . rgGroup) (grGroups r) `shouldBe` ["tests", "auth"]

    it "reports raw matches and effective (post-precedence) counts" $ do
      let r = ok $ resolveGroups lim groupsFixture [auth, tst] []
          (ra, rt) = two (grGroups r)
      rgMatches ra `shouldBe` 3041
      rgEffective ra `shouldBe` 3041
      rgMatches rt `shouldBe` 41
      rgEffective rt `shouldBe` 0
      let r' = ok $ resolveGroups lim groupsFixture [tst, auth] []
          (rt', ra') = two (grGroups r')
      rgEffective rt' `shouldBe` 41
      rgEffective ra' `shouldBe` 3000
      sum (map snd (rgCommunities ra')) `shouldBe` 3000

    it "reports unknown ids and truncates oversized id lists" $ do
      let r = ok $ resolveGroups lim { slMaxGroupPage = 2 } groupsFixture [auth]
                      ["ghost", "authToken_1", "authToken_2"]
      grUnknownIds r `shouldBe` ["ghost"]
      grIdsTruncated r `shouldBe` True
      map fst (grAssignments r) `shouldBe` ["authToken_1"]

    it "stops evaluating once the match budget is spent and says so" $ do
      let r = ok $ resolveGroups lim { slResolveMatchBudget = 3000 } groupsFixture
                [auth, tst, grp "widgets" "widget" "#00aa00"] ["widget3", "verifyTokenTest"]
      map rgEvaluated (grGroups r) `shouldBe` [True, False, False]
      grBudgetHit r `shouldBe` True
      map rgEffective (grGroups r) `shouldBe` [3041, 0, 0]
      -- assignments only reflect evaluated groups
      lookup "widget3" (grAssignments r) `shouldBe` Just Nothing
      lookup "verifyTokenTest" (grAssignments r) `shouldBe` Just (Just 0)
      let full = ok $ resolveGroups lim groupsFixture [auth, tst] []
      grBudgetHit full `shouldBe` False

    it "rejects more groups than the resolve cap" $
      resolveGroups lim { slMaxResolveGroups = 1 } groupsFixture [auth, tst] [] `shouldSatisfy` isLeft

    it "rejects an invalid group set" $
      resolveGroups lim groupsFixture [grp "bad" "token" "orange"] [] `shouldSatisfy` isLeft

  describe "group set document" $ do
    let gs = GroupSet (Just "abc") [ grp "auth" "auth token" "#ff8800"
                                    , (grp "tests" "test" "#888") { qgHidden = True, qgScope = Just "tests/**" }
                                    , (grp "core" "core" "#123456") { qgIsolated = True } ]

    it "round-trips through JSON preserving order, colors and flags" $
      A.eitherDecode (A.encode gs) `shouldBe` Right gs

    it "accepts a minimal document (flags default to false)" $
      A.eitherDecode "{\"version\":1,\"groups\":[{\"name\":\"a\",\"query\":\"auth\",\"color\":\"#fff\"}]}"
        `shouldBe` Right (GroupSet Nothing [grp "a" "auth" "#fff"])

    it "rejects an unsupported version" $
      (A.eitherDecode "{\"version\":2,\"groups\":[]}" :: Either String GroupSet) `shouldSatisfy` isLeft

    it "validates names, queries, colors, uniqueness and the group cap" $ do
      validateGroupSet 64 gs `shouldBe` Right gs
      validateGroupSet 2 gs `shouldSatisfy` isLeft
      validateGroupSet 64 (GroupSet Nothing [grp "" "auth" "#fff"]) `shouldSatisfy` isLeft
      validateGroupSet 64 (GroupSet Nothing [grp "a" "ab" "#fff"]) `shouldSatisfy` isLeft
      validateGroupSet 64 (GroupSet Nothing [grp "a" "auth" "#ggg"]) `shouldSatisfy` isLeft
      validateGroupSet 64 (GroupSet Nothing [grp "a" "auth" "#fff", grp "a" "core" "#000"]) `shouldSatisfy` isLeft

-- | Unwrap a successful slice result (test helper).
ok :: Show e => Either e a -> a
ok = either (error . show) id

two :: Show a => [a] -> (a, a)
two xs = case xs of
  [a, b] -> (a, b)
  _      -> error ("expected two groups, got " ++ show xs)
