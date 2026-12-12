-- | Community assignment of nodes created at runtime (mcp-graph-mutation-tools
-- D2, D3): the spec scenarios against the pure function, and the partition
-- invariant as a QuickCheck property.
module Graphos.Domain.Community.RuntimeSpec (spec) where

import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Short (fromText)
import Test.Hspec
import Test.QuickCheck hiding (Confidence)

import Graphos.Domain.Types
import Graphos.Domain.Graph (Graph, buildGraph, gNodes)
import Graphos.Domain.Context (chatCommunityId)
import Graphos.Domain.Community.Runtime

node :: Text -> Node
node x = Node
  { nodeId = x, nodeLabel = fromText x, nodeFileType = CodeFile
  , nodeSourceFile = fromText "g.hs", nodeSource = Nothing
  , nodeLineStart = Nothing, nodeLineEnd = Nothing, nodeSignature = Nothing
  , nodeCommunityId = Nothing, nodeKind = Nothing, nodeDegree = Nothing
  , nodeIsBridge = Nothing, nodeExtra = Nothing, nodePresentBits = 0 }

wedge :: Double -> Text -> Text -> Edge
wedge w u v = Edge (EdgeId (u <> "->" <> v)) u v Calls w (Confidence 1.0) Nothing

graph :: [Text] -> [Edge] -> Graph
graph ns es = buildGraph False (extractionFromLists (map node ns) es)

-- | Community 4 = {f1, f2}, community 12 = {g1}, community 0 = a conversation.
baseComms :: CommunityMap
baseComms = Map.fromList [(0, ["conv_1"]), (4, ["f1", "f2"]), (12, ["g1"])]

baseNodes :: [Text]
baseNodes = ["f1", "f2", "g1"]

baseEdges :: [Edge]
baseEdges = [wedge 1 "f1" "f2"]

assign :: Graph -> [Text] -> CommunityMap -> RuntimeAssignment
assign g = assignRuntimeNodes g Set.empty

spec :: Spec
spec = describe "Runtime community assignment (mcp-graph-mutation-tools)" $ do
  it "Node joins its neighbour's community" $ do
    let g = graph ("f_new" : baseNodes) (wedge 1 "f_new" "f1" : baseEdges)
        ra = assign g ["f_new"] baseComms
    raAssigned ra `shouldBe` Map.fromList [("f_new", 4)]
    Map.lookup 4 (raCommunities ra) `shouldBe` Just ["f1", "f2", "f_new"]

  it "follows the summed edge weight, in both directions, not the neighbour count" $ do
    let g = graph ("n" : baseNodes)
              ([wedge 1 "n" "f1", wedge 1 "f2" "n", wedge 5 "g1" "n"] ++ baseEdges)
        ra = assign g ["n"] baseComms
    Map.lookup "n" (raAssigned ra) `shouldBe` Just 12

  it "breaks a weight tie to the lower community id" $ do
    let g = graph ("n" : baseNodes) (wedge 2 "n" "g1" : wedge 2 "f1" "n" : baseEdges)
    Map.lookup "n" (raAssigned (assign g ["n"] baseComms)) `shouldBe` Just 4

  it "Isolated node gets its own community" $ do
    let g = graph ("c_new" : baseNodes) baseEdges
        ra = assign g ["c_new"] baseComms
    raAssigned ra `shouldBe` Map.fromList [("c_new", 13)]
    Map.lookup 13 (raCommunities ra) `shouldBe` Just ["c_new"]
    raRuntime ra `shouldBe` Set.fromList [13]
    raFresh ra `shouldBe` Set.fromList [13]

  it "joins code community 0 when its neighbours are there (a pipeline-numbered code community)" $ do
    let comms = Map.fromList [(0, ["conv_1", "z"])]
        g = graph ["z", "n"] [wedge 1 "n" "z"]
        ra = assign g ["n"] comms
    Map.lookup "n" (raAssigned ra) `shouldBe` Just 0

  it "never opens community 0: a node with no code neighbour in a community gets 1 when 0 holds only conversations" $ do
    let comms = Map.fromList [(0, ["conv_1"])]
        g = graph ["n"] []
    Map.lookup "n" (raAssigned (assign g ["n"] comms)) `shouldBe` Just 1

  it "stamps the community into the node records it lists, and only those" $ do
    let g = graph ("x" : baseNodes) baseEdges
        g' = stampCommunities (Map.fromList [("x", 7), ("ghost", 3)]) g
    fmap nodeCommunityId (Map.lookup "x" (gNodes g')) `shouldBe` Just (Just 7)
    fmap nodeCommunityId (Map.lookup "f1" (gNodes g')) `shouldBe` Just Nothing
    Map.member "ghost" (gNodes g') `shouldBe` False

  it "opens one fresh community for a group of new nodes connected only to each other" $ do
    let g = graph ("a" : "b" : baseNodes) (wedge 1 "a" "b" : baseEdges)
        ra = assign g ["b", "a"] baseComms
    raAssigned ra `shouldBe` Map.fromList [("a", 13), ("b", 13)]

  it "Singleton joins a community when connected" $ do
    let g1 = graph ("c_new" : baseNodes) baseEdges
        ra1 = assign g1 ["c_new"] baseComms
        g2 = graph ("c_new" : baseNodes) (wedge 1 "c_new" "f1" : baseEdges)
        ra2 = assignRuntimeNodes g2 (raRuntime ra1) [] (raCommunities ra1)
    Map.lookup "c_new" (raAssigned ra2) `shouldBe` Just 4
    Map.member 13 (raCommunities ra2) `shouldBe` False
    raRuntime ra2 `shouldBe` Set.empty

  it "leaves a loaded singleton community alone" $ do
    let g = graph baseNodes (wedge 1 "g1" "f1" : baseEdges)
        ra = assignRuntimeNodes g Set.empty [] baseComms
    raCommunities ra `shouldBe` baseComms

  it "removes deleted nodes and the communities they empty" $
    pruneCommunities (Set.fromList ["g1", "f2"]) baseComms
      `shouldBe` Map.fromList [(0, ["conv_1"]), (4, ["f1"])]

  it "numbers a fresh community above every id and never 0" $ do
    freshCommunityId Map.empty `shouldBe` 1
    freshCommunityId (Map.fromList [(0, ["c"])]) `shouldBe` 1
    freshCommunityId baseComms `shouldBe` 13

  it "keeps a partition of the code nodes with no code node in community 0 (QuickCheck)" $
    property prop_partition

-- | Random graph over @n0..n(k-1)@, a partition of a prefix of it into
-- communities 1.. (community 0 holds conversation ids only), the rest created.
prop_partition :: Property
prop_partition =
  forAll (choose (1, 25 :: Int)) $ \k ->
  forAll (choose (0, k)) $ \loaded ->
  forAll (vectorOf loaded (choose (1, 6 :: Int))) $ \cids ->
  forAll (listOf ((,) <$> choose (0, k - 1) <*> choose (0, k - 1))) $ \pairs ->
  forAll (sublistOf (Set.toList (Set.fromList [ c | c <- cids ]))) $ \runtimeIds ->
    let ids = [ T.pack ("n" ++ show i) | i <- [0 .. k - 1] ]
        es = [ wedge 1 (ids !! a) (ids !! b) | (a, b) <- pairs, a /= b ]
        g = graph ids es
        comms = Map.insert chatCommunityId ["conv_1"]
                  (Map.fromListWith (flip (++)) (zip cids (map pure ids)))
        created = drop loaded ids
        ra = assignRuntimeNodes g (Set.fromList runtimeIds) created comms
        codeMembers = [ m | (c, ms) <- Map.toList (raCommunities ra), c /= chatCommunityId, m <- ms ]
        inZero = Map.findWithDefault [] chatCommunityId (raCommunities ra)
    in counterexample (show (raCommunities ra)) $
         sort codeMembers === sort ids
         .&&. inZero === ["conv_1"]
         .&&. all (not . null) (Map.elems (raCommunities ra))
         .&&. Set.isSubsetOf (raRuntime ra) (Map.keysSet (raCommunities ra))
         .&&. Map.size (gNodes g) === k
