{-# LANGUAGE ScopedTypeVariables #-}
-- | Properties of the bounded expansion helpers (mcp-request-resilience 1.3):
-- an expansion never exceeds its cap, and the omitted count is right.
module Graphos.Domain.Graph.BoundedSpec (spec) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Text.Short (fromText)
import Test.Hspec
import Test.QuickCheck hiding (Confidence)

import Graphos.Domain.Types (Node(..), FileType(..), Edge(..), EdgeId(..)
                            , Relation(..), Confidence(..), NodeId
                            , extractionFromLists)
import Graphos.Domain.Graph (Graph, buildGraph, gNodes, neighbors, degree)
import Graphos.Domain.Graph.Bounded

nid :: Int -> NodeId
nid i = T.pack ("n" ++ show i)

mkNode :: Int -> Node
mkNode i = Node
  { nodeId = nid i, nodeLabel = fromText (nid i), nodeFileType = CodeFile
  , nodeSourceFile = fromText "src/T.hs", nodeSource = Nothing
  , nodeLineStart = Nothing, nodeLineEnd = Nothing, nodeCommunityId = Nothing
  , nodeDegree = Nothing, nodeIsBridge = Nothing, nodeExtra = Nothing
  , nodeKind = Nothing, nodeSignature = Nothing, nodePresentBits = 0 }

mkEdge :: (Int, (Int, Int)) -> Edge
mkEdge (k, (s, t)) = Edge
  { edgeId = EdgeId (T.pack ("e" ++ show k)), edgeSource = nid s, edgeTarget = nid t
  , edgeRelation = Calls, edgeWeight = 1.0, edgeConfidence = Confidence 1.0
  , edgeExtra = Nothing }

-- | A random graph over n0..n(size-1), directed or not.
newtype RGraph = RGraph Graph

instance Show RGraph where
  show (RGraph g) = "RGraph with " ++ show (Map.size (gNodes g)) ++ " nodes"

instance Arbitrary RGraph where
  arbitrary = do
    n <- chooseInt (1, 40)
    m <- chooseInt (0, 120)
    es <- vectorOf m ((,) <$> chooseInt (0, n - 1) <*> chooseInt (0, n - 1))
    directed <- arbitrary
    let ext = extractionFromLists (map mkNode [0 .. n - 1])
                                  (map mkEdge (zip [0 ..] [e | e@(s, t) <- es, s /= t]))
    pure (RGraph (buildGraph directed ext))

-- | Unbounded reference: nodes within @depth@ hops of the (known) seeds.
reachable :: Graph -> Int -> [NodeId] -> Set.Set NodeId
reachable g depth seeds = go 0 start start
  where
    start = Set.fromList [s | s <- seeds, Map.member s (gNodes g)]
    go d visited frontier
      | d >= depth || Set.null frontier = visited
      | otherwise =
          let next = Set.unions [neighbors g f | f <- Set.toList frontier] `Set.difference` visited
          in go (d + 1) (visited `Set.union` next) next

spec :: Spec
spec = describe "Graphos.Domain.Graph.Bounded" $ do
  describe "capList" $ do
    it "keeps at most the cap and counts the rest" $ property $ \(cap :: Int) (xs :: [Int]) ->
      let c = capList cap xs
      in length (cappedItems c) <= max 0 cap
         .&&. length (cappedItems c) + cappedOmitted c === length xs
         .&&. cappedItems c === take (max 0 cap) xs

  describe "boundedNeighbors" $ do
    it "never exceeds the cap; kept + omitted is the degree" $ property $
      \(RGraph g) (NonNegative cap) (NonNegative k) ->
        let n = nid (k `mod` Map.size (gNodes g))
            c = boundedNeighbors cap g n
        in length (cappedItems c) <= cap
           .&&. length (cappedItems c) + cappedOmitted c === degree g n
           .&&. Set.fromList (cappedItems c) `Set.isSubsetOf` neighbors g n
           .&&. cappedTruncated c === (degree g n > cap)

  describe "boundedExpand" $ do
    it "never exceeds the cap and admits no duplicate" $ property $
      \(RGraph g) (NonNegative cap) (Small depth) seeds ->
        let c = boundedExpand cap depth g (map (nid . (`mod` 50) . abs) seeds)
        in length (cappedItems c) <= cap
           .&&. Set.size (Set.fromList (cappedItems c)) === length (cappedItems c)

    it "is exact when nothing is omitted and full when something is" $ property $
      \(RGraph g) (NonNegative cap) (Small depth) seeds ->
        let seedIds = map (nid . (`mod` 50) . abs) seeds
            c = boundedExpand cap depth g seedIds
            full = reachable g depth seedIds
        in if cappedOmitted c == 0
             then Set.fromList (cappedItems c) === full
             else length (cappedItems c) === cap
                  .&&. Set.fromList (cappedItems c) `Set.isSubsetOf` full
                  .&&. counterexample "omitted beyond the unexpanded rest"
                         (cappedOmitted c <= Set.size full - cap)

    it "keeps a hub's neighbourhood within the cap" $ do
      let hub = buildGraph False (extractionFromLists (map mkNode [0 .. 1000])
                                    [mkEdge (k, (0, k)) | k <- [1 .. 1000]])
          c = boundedExpand 50 1 hub [nid 0]
      length (cappedItems c) `shouldBe` 50
      cappedOmitted c `shouldBe` 951
      take 1 (cappedItems c) `shouldBe` [nid 0]

  describe "boundedCommunityMembers" $ do
    it "caps a 40,000-member community and reports the omission" $ do
      let members = map nid [0 .. 39999]
          c = boundedCommunityMembers 5000 members
      length (cappedItems c) `shouldBe` 5000
      cappedOmitted c `shouldBe` 35000

    it "returns a small community whole" $ do
      let c = boundedCommunityMembers 5000 (map nid [0 .. 9])
      cappedOmitted c `shouldBe` 0
      cappedTruncated c `shouldBe` False
