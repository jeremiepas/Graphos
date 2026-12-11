{-# LANGUAGE OverloadedStrings #-}

module Graphos.Domain.LabelingSpec where

import Test.Hspec
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import Test.QuickCheck (property, (==>), (===))
import Data.Text.Short (fromText)
import qualified Data.Set as Set
import Data.Set (Set)
import Graphos.Domain.Types
import Graphos.Domain.Graph (buildGraph, gCompositions)

import Graphos.Domain.Labeling
  ( labelPrompt
  , batchCommunities
  , LabelCacheEntry(..)
  , MatchKind(..)
  , fingerprintOf
  , matchCommunity
  )
import Graphos.Domain.Community (CommunityComposition(..))

testNode :: Text -> Node
testNode nid = Node
  { nodeId           = nid
  , nodeLabel        = fromText nid
  , nodeFileType     = CodeFile
  , nodeSourceFile   = fromText "test.hs"
,   nodeSource = Nothing
  , nodeCommunityId  = Nothing
  , nodeDegree       = Nothing
  , nodeIsBridge     = Nothing
  , nodeExtra        = Nothing
  , nodeLineStart    = Just 1
  , nodeLineEnd      = Nothing
  , nodeKind         = Nothing
  , nodeSignature    = Nothing
  , nodePresentBits  = 0
  }

testFileNode :: Text -> FileType -> Node
testFileNode nid ft = (testNode nid) { nodeFileType = ft }

testDocNode :: Text -> Node
testDocNode nid = Node
  { nodeId           = nid
  , nodeLabel        = fromText nid
  , nodeFileType     = DocFile
  , nodeSourceFile   = fromText "test.md"
,   nodeSource = Nothing
  , nodeCommunityId  = Nothing
  , nodeDegree       = Nothing
  , nodeIsBridge     = Nothing
  , nodeExtra        = Nothing
  , nodeLineStart    = Just 1
  , nodeLineEnd      = Nothing
  , nodeKind         = Nothing
  , nodeSignature    = Nothing
  , nodePresentBits  = 0
  }

spec :: Spec
spec = do
  describe "labelPrompt" $ do
    let mixedNodes =
          [ testNode "verifyToken", testNode "AuthMiddleware", testNode "refreshToken"
          , testDocNode "JWT validation", testDocNode "Auth flow" ]
        mixedMembers = ["verifyToken", "AuthMiddleware", "refreshToken", "JWT validation", "Auth flow"]
        mixedGraph = buildGraph False (extractionFromLists mixedNodes [])
        mixedComm = Map.fromList [(483, mixedMembers)]
        withComps g cs = g { gCompositions = Just (Map.fromList cs) }

    it "mixed cluster: composition line and split code / doc lines" $ do
      let g = withComps mixedGraph [(483, CommunityComposition 3 2 0 (Just "function") (2/3) 3)]
          prompt = labelPrompt g mixedComm (Map.fromList [(483, 0.72)]) [483]
      prompt `shouldSatisfy` T.isInfixOf
        "Community 483 (cohesion: 0.72, size: 5, composition: 3 code + 2 docs, 3 code↔doc links):"
      prompt `shouldSatisfy` T.isInfixOf "Top code nodes: "
      prompt `shouldSatisfy` T.isInfixOf "Top doc nodes: "
      prompt `shouldSatisfy` (not . T.isInfixOf "Top nodes:")

    it "tags each top node by nodeFileType on the matching line" $ do
      let g = withComps mixedGraph [(483, CommunityComposition 3 2 0 Nothing (2/3) 0)]
          ls = T.lines (labelPrompt g mixedComm Map.empty [483])
          lineWith p = filter (T.isInfixOf p) ls
      case (lineWith "Top code nodes:", lineWith "Top doc nodes:") of
        ([codeLine], [docLine]) -> do
          mapM_ (\n -> codeLine `shouldSatisfy` T.isInfixOf (n <> " (code)"))
                ["verifyToken", "AuthMiddleware", "refreshToken"]
          mapM_ (\n -> docLine `shouldSatisfy` T.isInfixOf (n <> " (doc)"))
                ["JWT validation", "Auth flow"]
          codeLine `shouldSatisfy` (not . T.isInfixOf "(doc)")
          docLine `shouldSatisfy` (not . T.isInfixOf "(code)")
        other -> expectationFailure ("expected one code and one doc line, got " ++ show other)

    it "pure-code cluster: only the code line and a 0-docs composition" $ do
      let nodes = [testNode (T.pack ("f" ++ show i)) | i <- [1 .. 10 :: Int]]
          g = withComps (buildGraph False (extractionFromLists nodes []))
                [(0, CommunityComposition 10 0 0 (Just "function") 0.0 0)]
          prompt = labelPrompt g (Map.fromList [(0, map nodeId nodes)]) Map.empty [0]
      prompt `shouldSatisfy` T.isInfixOf "composition: 10 code + 0 docs"
      prompt `shouldSatisfy` T.isInfixOf "Top code nodes:"
      prompt `shouldSatisfy` (not . T.isInfixOf "Top doc nodes:")

    it "pure-doc cluster: only the doc line" $ do
      let g = withComps (buildGraph False (extractionFromLists [testDocNode "Intro", testDocNode "Usage"] []))
                [(0, CommunityComposition 0 2 0 Nothing 0.0 0)]
          prompt = labelPrompt g (Map.fromList [(0, ["Intro", "Usage"])]) Map.empty [0]
      prompt `shouldSatisfy` T.isInfixOf "composition: 0 code + 2 docs"
      prompt `shouldSatisfy` T.isInfixOf "Top doc nodes: "
      prompt `shouldSatisfy` (not . T.isInfixOf "Top code nodes:")

    it "a paper node is tagged as doc, not code" $ do
      let g = withComps (buildGraph False (extractionFromLists [testNode "solve", testFileNode "Theorem 1" PaperFile] []))
                [(0, CommunityComposition 1 1 0 Nothing 1.0 0)]
          prompt = labelPrompt g (Map.fromList [(0, ["solve", "Theorem 1"])]) Map.empty [0]
      prompt `shouldSatisfy` T.isInfixOf "Theorem 1 (doc)"
      prompt `shouldSatisfy` (not . T.isInfixOf "Theorem 1 (code)")

    it "preamble names the unifying concept when compositions are available" $ do
      let g = withComps mixedGraph [(483, CommunityComposition 3 2 0 Nothing (2/3) 0)]
          prompt = labelPrompt g mixedComm Map.empty [483]
      prompt `shouldSatisfy` T.isInfixOf "code-and-knowledge architecture analyst"
      prompt `shouldSatisfy` T.isInfixOf "CONCEPT"
      prompt `shouldSatisfy` T.isInfixOf "unifies"

    it "legacy graph (no compositions): original preamble and flat untagged list" $ do
      let prompt = labelPrompt mixedGraph mixedComm Map.empty [483]
      prompt `shouldSatisfy` T.isInfixOf
        "You are a code architecture analyst. Given these communities of related code nodes,"
      prompt `shouldSatisfy` (not . T.isInfixOf "CONCEPT")
      prompt `shouldSatisfy` T.isInfixOf "Community 483 (cohesion: N/A, size: 5):"
      prompt `shouldSatisfy` T.isInfixOf "Top nodes: "
      prompt `shouldSatisfy` (not . T.isInfixOf "Top code nodes:")
      prompt `shouldSatisfy` (not . T.isInfixOf "Top doc nodes:")
      prompt `shouldSatisfy` (not . T.isInfixOf "composition:")
      prompt `shouldSatisfy` (not . T.isInfixOf "(code)")
      prompt `shouldSatisfy` (not . T.isInfixOf "(doc)")
      -- every member label is listed (the flat list is not filtered by corpus)
      mapM_ (\n -> prompt `shouldSatisfy` T.isInfixOf n) mixedMembers

    it "an empty compositions map is treated like a legacy graph" $ do
      let prompt = labelPrompt (mixedGraph { gCompositions = Just Map.empty }) mixedComm Map.empty [483]
      prompt `shouldSatisfy` T.isInfixOf "Top nodes: "
      prompt `shouldSatisfy` (not . T.isInfixOf "composition:")

    it "a community missing from the compositions map falls back to the flat list" $ do
      let comm = Map.insert 7 ["refreshToken"] (Map.fromList [(483, ["verifyToken", "Auth flow"])])
          g = withComps mixedGraph [(483, CommunityComposition 1 1 0 Nothing 1.0 0)]
          prompt = labelPrompt g comm Map.empty [483, 7]
      prompt `shouldSatisfy` T.isInfixOf "Community 7 (cohesion: N/A, size: 1):\n  Top nodes: refreshToken"
      prompt `shouldSatisfy` T.isInfixOf "composition: 1 code + 1 docs"

    it "lists at most 10 top nodes" $ do
      let nodes = [testNode (T.pack ("n" ++ show i)) | i <- [1 .. 15 :: Int]]
          g = buildGraph False (extractionFromLists nodes [])
          prompt = labelPrompt g (Map.fromList [(0, map nodeId nodes)]) Map.empty [0]
      case [l | l <- T.lines prompt, "  Top nodes: " `T.isPrefixOf` l] of
        [topLine] -> length (T.splitOn ", " (T.drop (T.length "  Top nodes: ") topLine)) `shouldBe` 10
        other     -> expectationFailure ("expected one Top nodes line, got " ++ show other)

  describe "batchCommunities" $ do
    it "splits communities into batches of given size" $ do
      let cids = [1..7 :: Int]
      batchCommunities cids 3 `shouldBe` [[1,2,3],[4,5,6],[7]]

    it "returns empty list for empty input" $ do
      batchCommunities ([] :: [Int]) 5 `shouldBe` []

    it "returns empty list for size 0" $ do
      batchCommunities [1,2,3] 0 `shouldBe` []

  describe "fingerprintOf" $ do
    it "is stable across insertion order" $ do
      let a = Set.fromList ["a", "b", "c"]
          b = Set.fromList ["c", "a", "b"]
      fingerprintOf a `shouldBe` fingerprintOf b
  
    it "differs when members differ" $ do
      fingerprintOf (Set.fromList ["a", "b"])
        `shouldNotBe` fingerprintOf (Set.fromList ["a", "b", "c"])
  
  describe "matchCommunity" $ do
    let entry _cid model members lab =
          LabelCacheEntry (fingerprintOf members) (Set.toList members) lab model "2026-10-06T00:00:00Z"
  
    it "exact hit reuses the cached label with no LLM call" $ do
      let cache = [entry (0 :: Int) "gpt-4o" (Set.fromList ["a", "b"]) "Auth"]
          newC  = Set.fromList ["a", "b"]
      matchCommunity cache "gpt-4o" newC `shouldBe` Just (cache !! 0, ExactMatch)
  
    it "drift hit inherits label within bidirectional containment (0.9)" $ do
      let old = Set.fromList ["m0", "m1", "m2", "m3", "m4", "m5", "m6", "m7", "m8", "m9"]
          new = Set.difference old (Set.fromList ["m0"]) <> Set.fromList ["n0"]
          cache = [entry (0 :: Int) "gpt-4o" old "Auth"]
      matchCommunity cache "gpt-4o" new `shouldBe` Just (cache !! 0, FuzzyMatch)

    it "drift hit inherits label for 100-member community (±5 in/out, ratios 0.95)" $ do
      let old = Set.fromList [ "m" <> T.pack (show i) | i <- [0 .. 99 :: Int] ]
          out = Set.fromList [ "m" <> T.pack (show i) | i <- [0 .. 4 :: Int] ]
          ins = Set.fromList [ "n" <> T.pack (show i) | i <- [0 .. 4 :: Int] ]
          new = Set.difference old out <> ins
          cache = [entry (0 :: Int) "gpt-4o" old "Auth"]
      matchCommunity cache "gpt-4o" new `shouldBe` Just (cache !! 0, FuzzyMatch)
  
    it "split miss re-labels when containment from old fails against each half" $ do
      let old  = Set.fromList ["x0", "x1", "x2", "x3", "x4", "x5", "x6", "x7", "x8", "x9"]
          half = Set.fromList ["x0", "x1", "x2", "x3", "x4"]
          cache = [entry (0 :: Int) "gpt-4o" old "Auth"]
      matchCommunity cache "gpt-4o" half `shouldBe` Nothing
  
    it "merge miss re-labels when new-side containment of either old fails" $ do
      let x  = Set.fromList ["x0", "x1", "x2", "x3", "x4"]
          y  = Set.fromList ["y0", "y1", "y2", "y3", "y4"]
          m  = x <> y
          cache = [entry (0 :: Int) "gpt-4o" x "AuthX", entry (1 :: Int) "gpt-4o" y "AuthY"]
      matchCommunity cache "gpt-4o" m `shouldBe` Nothing
  
    it "merge does not shadow exact-match lookups" $ do
      let x  = Set.fromList ["x0", "x1", "x2", "x3", "x4"]
          big = x <> Set.fromList ["y0", "y1", "y2", "y3", "y4"]  -- contains all of x
          cache = [entry (0 :: Int) "gpt-4o" x "AuthX"]
      -- the containing community has new-side ratio 0.5 -> no match
      matchCommunity cache "gpt-4o" big `shouldBe` Nothing
  
    it "tie-break by largest intersection then lowest community id" $ do
      let new = Set.fromList ["n0", "n1", "n2", "n3", "n4", "n5", "n6", "n7", "n8", "n9"]
          a   = Set.difference new (Set.fromList ["n0"]) <> Set.fromList ["a0"]
          b   = Set.difference new (Set.fromList ["n1"]) <> Set.fromList ["b0"]
          -- both intersect new equally (9); entry 0 has the lower community id
          cache = [entry (0 :: Int) "gpt-4o" a "AuthA", entry (1 :: Int) "gpt-4o" b "AuthB"]
      matchCommunity cache "gpt-4o" new `shouldBe` Just (cache !! 0, FuzzyMatch)
  
    it "ignores entries recorded under a different model" $ do
      let cache = [entry (0 :: Int) "gpt-3.5" (Set.fromList ["a", "b"]) "Auth"]
          newC  = Set.fromList ["a", "b"]
      matchCommunity cache "gpt-4o" newC `shouldBe` Nothing
  
    it "exact match wins over any fuzzy match on the same entry" $ do
      let cache = [entry (0 :: Int) "gpt-4o" (Set.fromList ["a", "b"]) "Auth"]
          newC  = Set.fromList ["a", "b"]
      matchCommunity cache "gpt-4o" newC `shouldBe` Just (cache !! 0, ExactMatch)
  
    it "returns Nothing when the cache is empty" $ do
      matchCommunity ([] :: [LabelCacheEntry]) "gpt-4o" (Set.fromList ["a"]) `shouldBe` Nothing
  
    it "re-labels when containment ratio drops below the 0.8 boundary" $ do
      let old = Set.fromList ["x0", "x1", "x2", "x3", "x4"]
          new = Set.fromList ["x0", "x1", "x2"]  -- 3 of 5 = 0.6 < 0.8
          cache = [entry (0 :: Int) "gpt-4o" old "Auth"]
      matchCommunity cache "gpt-4o" new `shouldBe` Nothing

    it "inherits label when containment ratio sits exactly at the 0.8 boundary" $ do
      let old = Set.fromList ["x0", "x1", "x2", "x3", "x4"]
          new = Set.fromList ["x0", "x1", "x2", "x3"]  -- 4 of 5 = 0.8 >= 0.8
          cache = [entry (0 :: Int) "gpt-4o" old "Auth"]
      matchCommunity cache "gpt-4o" new `shouldBe` Just (cache !! 0, FuzzyMatch)

  describe "matchCommunity (QuickCheck property)" $ do
    let qce model members lab =
          LabelCacheEntry (fingerprintOf members) (Set.toList members) lab model
            "2026-10-06T00:00:00Z"
    it "returns Nothing whenever either containment ratio < 0.8 (non-empty)" $ property $ \oldStr newStr ->
      let old = Set.fromList (map T.pack oldStr) :: Set Text
          new = Set.fromList (map T.pack newStr) :: Set Text
          inter = Set.size (Set.intersection old new)
          orl = fromIntegral inter / fromIntegral (Set.size old) :: Double
          nrl = fromIntegral inter / fromIntegral (Set.size new) :: Double
      in (not (Set.null old) && not (Set.null new)) ==>
         ((orl < 0.8 || nrl < 0.8) ==> matchCommunity [qce "gpt-4o" old "Auth"] "gpt-4o" new === Nothing)
