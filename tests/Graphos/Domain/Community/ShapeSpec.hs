-- | Community-shape post-pass (openspec change @community-shape-control@):
-- the merge-to-target examples of the spec, the invariants as QuickCheck
-- properties (partition soundness, cap, count bounds, best-effort disjunct,
-- determinism, idempotence), the auto-tune table, the count target with its
-- feasibility clamp, the seeded Leiden entry point and the stage wiring.
module Graphos.Domain.Community.ShapeSpec (spec) where

import Test.Hspec
import Test.QuickCheck
  ( Gen, Property, choose, forAll, vectorOf, elements, counterexample, conjoin, (===) )
import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Short (fromText)

import Graphos.Domain.Types
import Graphos.Domain.Graph (Graph, buildGraph, gNodes, gEdges)
import Graphos.Domain.Community
  ( Resolution(..), defaultResolution, capCommunitySizes, buildReverseIndex, detectCommunitiesSeeded )
import Graphos.Domain.Community.Shape
import Graphos.UseCase.Cluster
  ( ShapeSettings(..), defaultShapeSettings, shapeParamsFor, shapePartition, partitionQuality )
import Graphos.UseCase.Pipeline.Incremental (boundedDeltaCommunityUpdate)

-- ───────────────────────────────────────────────
-- Fixtures
-- ───────────────────────────────────────────────

node :: Text -> Node
node x = Node
  { nodeId = x, nodeLabel = fromText x, nodeFileType = CodeFile
  , nodeSourceFile = fromText "g.hs", nodeSource = Nothing
  , nodeLineStart = Nothing, nodeLineEnd = Nothing, nodeSignature = Nothing
  , nodeCommunityId = Nothing, nodeKind = Nothing, nodeDegree = Nothing
  , nodeIsBridge = Nothing, nodeExtra = Nothing, nodePresentBits = 0 }

edge :: Text -> Text -> Edge
edge u v = Edge (EdgeId (u <> "->" <> v)) u v Calls 1.0 (Confidence 1.0) Nothing

mkGraph :: [Text] -> [(Text, Text)] -> Graph
mkGraph ns es = buildGraph False (extractionFromLists (map node ns) [ edge u v | (u, v) <- es ])

nid :: Int -> Text
nid i = T.pack ("n" ++ show i)

-- | A path n0 - n1 - … - n(k-1).
pathGraph :: Int -> Graph
pathGraph k = mkGraph (map nid [0 .. k - 1]) [ (nid i, nid (i + 1)) | i <- [0 .. k - 2] ]

-- | Random graph (2–30 nodes, up to 2n undirected edges) with a random
-- partition covering every node.
genCase :: Gen (Graph, CommunityMap)
genCase = do
  n <- choose (2, 30 :: Int)
  let ns = map nid [0 .. n - 1]
  m <- choose (0, 2 * n)
  es <- vectorOf m ((,) <$> elements ns <*> elements ns)
  k <- choose (1, n)
  labels <- vectorOf n (choose (0, k - 1))
  let g  = mkGraph ns [ (u, v) | (u, v) <- es, u /= v ]
      cm = Map.fromListWith (++) [ (c, [x]) | (x, c) <- zip ns labels ]
  pure (g, cm)

genParams :: Int -> Gen ShapeParams
genParams n = do
  cap <- elements [Nothing, Just 0.05, Just 0.2, Just 0.34, Just 0.5, Just 1.0]
  k   <- choose (0, n)
  pure (ShapeParams cap k)

-- | Pairs of distinct communities joined by an edge.
adjacentPairs :: Graph -> CommunityMap -> [(CommunityId, CommunityId)]
adjacentPairs g cm =
  let owner = buildReverseIndex cm
  in Set.toList $ Set.fromList
       [ (min a b, max a b)
       | (u, v) <- Map.keys (gEdges g)
       , Just a <- [Map.lookup u owner], Just b <- [Map.lookup v owner], a /= b ]

-- | Check every invariant of one run of the post-pass.
invariants :: Graph -> CommunityMap -> ShapeParams -> Property
invariants g cm p =
  let n        = Map.size (gNodes g)
      (out, r) = shapeCommunities g p cm
      split    = maybe cm (capCommunitySizes g cm) (spCapFraction p)
      c        = Map.size split
      k        = spCountTarget p
      capCount = maybe n (`capCountFor` n) (spCapFraction p)
      sizes    = Map.map length out
      final    = Map.size out
      blocked  = and [ sizes Map.! a + sizes Map.! b > capCount | (a, b) <- adjacentPairs g out ]
  in counterexample (show (p, cm, out, r)) $ conjoin
       [ counterexample "soundness" $ sort (concat (Map.elems out)) === sort (concat (Map.elems cm))
       , counterexample "cap" $ all (<= capCount) (Map.elems sizes) || spCapFraction p == Nothing
       , counterexample "count bounds" $
           if k <= 0 then final === c else (min c k <= final && final <= c) === True
       , counterexample "best-effort" $ (k <= 0 || final <= k || blocked) === True
       , counterexample "report" $ (srFinalCount r, srMerges r, srTargetReached r)
                                   === (final, c - final, k <= 0 || final <= k)
       , counterexample "determinism" $ shapeCommunities g p cm === (out, r)
       , counterexample "idempotence" $ fst (shapeCommunities g p out) === out
       ]

spec :: Spec
spec = describe "Community.Shape (community-shape-control)" $ do

  describe "mergeToTarget examples" $ do
    -- Chain A(1) - B(2) - C(3) - D(4), ids 0..3 in chain order.
    let chainNodes = map nid [0 .. 9]
        chain = mkGraph chainNodes [ (nid i, nid (i + 1)) | i <- [0 .. 8] ]
        chainP = Map.fromList [ (0, [nid 0]), (1, map nid [1, 2]), (2, map nid [3 .. 5]), (3, map nid [6 .. 9]) ]

    it "merges the smallest first and reaches the target" $
      mergeToTarget chain 10 2 chainP
        `shouldBe` (Map.fromList [ (2, map nid [0, 1, 2, 3, 4, 5]), (3, map nid [6 .. 9]) ], 2)

    it "leaves a partition at or below the target unchanged" $ do
      mergeToTarget chain 10 4 chainP `shouldBe` (chainP, 0)
      mergeToTarget chain 10 0 chainP `shouldBe` (chainP, 0)

    it "skips a merge that would exceed the cap and reports the target missed" $ do
      let g  = mkGraph (map nid [0 .. 5]) [ (nid 0, nid 1), (nid 1, nid 2), (nid 2, nid 3), (nid 3, nid 4), (nid 4, nid 5) ]
          cm = Map.fromList [ (0, map nid [0 .. 2]), (1, map nid [3 .. 5]) ]
          (out, r) = shapeCommunities g (ShapeParams (Just 0.5) 1) cm
      out `shouldBe` cm
      srMerges r `shouldBe` 0
      srTargetReached r `shouldBe` False

    it "continues with the next smallest when the smallest is blocked" $ do
      -- 0:{a} next to 1:{b1..b4} only (1+4 > cap 4); 2:{c1,c2} next to 3:{d1,d2}.
      let g = mkGraph ["a", "b1", "b2", "b3", "b4", "c1", "c2", "d1", "d2"]
                [("a", "b1"), ("b1", "b2"), ("b2", "b3"), ("b3", "b4"), ("c1", "c2"), ("c2", "d1"), ("d1", "d2")]
          cm = Map.fromList [(0, ["a"]), (1, ["b1", "b2", "b3", "b4"]), (2, ["c1", "c2"]), (3, ["d1", "d2"])]
      mergeToTarget g 4 3 cm
        `shouldBe` (Map.fromList [(0, ["a"]), (1, ["b1", "b2", "b3", "b4"]), (3, ["c1", "c2", "d1", "d2"])], 1)

    it "breaks a tie on shared edges by the lower community id" $ do
      let g  = mkGraph ["s", "x1", "x2", "y1", "y2"] [("s", "x1"), ("s", "y1"), ("x1", "x2"), ("y1", "y2")]
          cm = Map.fromList [(1, ["x1", "x2"]), (3, ["y1", "y2"]), (5, ["s"])]
      fst (mergeToTarget g 5 2 cm) `shouldBe` Map.fromList [(1, ["s", "x1", "x2"]), (3, ["y1", "y2"])]

    it "prefers the neighbour with more shared edges" $ do
      let g  = mkGraph ["s", "x1", "x2", "y1", "y2"] [("s", "x1"), ("s", "y1"), ("s", "y2"), ("x1", "x2")]
          cm = Map.fromList [(1, ["x1", "x2"]), (3, ["y1", "y2"]), (5, ["s"])]
      fst (mergeToTarget g 5 2 cm) `shouldBe` Map.fromList [(1, ["x1", "x2"]), (3, ["s", "y1", "y2"])]

    it "takes the smallest by (size, id) first" $ do
      let g  = mkGraph ["s", "x1", "y1", "y2"] [("s", "x1"), ("s", "y1"), ("s", "y2")]
          cm = Map.fromList [(1, ["x1"]), (3, ["y1", "y2"]), (5, ["s"])]
      -- 1:{x1} and 5:{s} both have size 1; 1 goes first, into its only neighbour 5.
      fst (mergeToTarget g 5 2 cm) `shouldBe` Map.fromList [(3, ["y1", "y2"]), (5, ["x1", "s"])]

    it "never merges a community without a neighbour" $ do
      let g  = mkGraph ["a", "b", "c"] [("b", "c")]
          cm = Map.fromList [(0, ["a"]), (1, ["b"]), (2, ["c"])]
      mergeToTarget g 3 1 cm `shouldBe` (Map.fromList [(0, ["a"]), (2, ["b", "c"])], 1)

  describe "shapeCommunities" $ do
    it "is a no-op on an already-shaped partition" $ do
      let g  = pathGraph 8
          cm = Map.fromList [ (0, map nid [0 .. 3]), (1, map nid [4 .. 7]) ]
      shapeCommunities g (ShapeParams (Just 0.5) 2) cm
        `shouldBe` (cm, ShapeReport 2 [] 0 2 True)

    it "splits an oversized community below the cap and reports it" $ do
      let g = pathGraph 40
          cm = Map.fromList [ (0, map nid [0 .. 29]), (1, map nid [30 .. 39]) ]
          (out, r) = shapeCommunities g (ShapeParams (Just 0.25) 0) cm
      srOversized r `shouldBe` [(0, 30)]
      all ((<= 10) . length) (Map.elems out) `shouldBe` True
      sort (concat (Map.elems out)) `shouldBe` sort (map nid [0 .. 39])

    it "keeps every invariant on random graphs and partitions" $
      forAll genCase $ \(g, cm) ->
        forAll (genParams (Map.size (gNodes g))) $ \p -> invariants g cm p

  describe "auto-tuning (community-detection, community-shape-control D4)" $ do
    let triple r = (resGamma r, resMinSize r, resMaxIterations r)
    it "uses the historical defaults below 1k nodes" $ do
      autoResolution 0 `shouldBe` defaultResolution
      autoResolution 999 `shouldBe` defaultResolution

    it "follows the size bands" $ do
      triple (autoResolution 1000) `shouldBe` (0.8, 5, 30)
      triple (autoResolution 9999) `shouldBe` (0.8, 5, 30)
      triple (autoResolution 10000) `shouldBe` (0.5, 10, 20)
      triple (autoResolution 50000) `shouldBe` (0.5, 10, 20)
      triple (autoResolution 99999) `shouldBe` (0.5, 10, 20)

    it "pins the 100k+ row" $ do
      triple (autoResolution 100000) `shouldBe` (0.4, 15, 12)
      triple (autoResolution 130000) `shouldBe` (0.4, 15, 12)
      triple (autoResolution 500000) `shouldBe` (0.4, 15, 12)

    it "lets each flag override its own parameter" $ do
      triple (resolveResolution 50000 (Just 0.8) (Just 5) Nothing) `shouldBe` (0.8, 5, 20)
      resolveResolution 500 Nothing Nothing Nothing `shouldBe` defaultResolution
      triple (resolveResolution 200000 Nothing Nothing (Just 50)) `shouldBe` (0.4, 15, 50)

  describe "count target and feasibility" $ do
    it "targets N/1000 from 100k nodes and nothing below" $ do
      autoCountTarget 130000 `shouldBe` 130
      autoCountTarget 100000 `shouldBe` 100
      autoCountTarget 99999 `shouldBe` 0
      autoCountTarget 50000 `shouldBe` 0

    it "keeps a feasible target and clamps an infeasible one" $ do
      capCountFor 0.05 130000 `shouldBe` 6500
      feasibleCountTarget (capCountFor 0.05 130000) 130000 130 `shouldBe` 130
      capCountFor 0.001 130000 `shouldBe` 130
      feasibleCountTarget (capCountFor 0.001 130000) 130000 130 `shouldBe` 1000
      feasibleCountTarget 100 1000 0 `shouldBe` 0

    it "always leaves room for every node under the cap" $
      forAll ((,,) <$> choose (1, 10 ^ (6 :: Int)) <*> choose (1, 10 ^ (6 :: Int)) <*> choose (1, 2000)) $
        \(capCount, n, k) -> feasibleCountTarget capCount n k * capCount >= n

    it "derives the stage parameters from the settings" $ do
      shapeParamsFor defaultShapeSettings 130000 `shouldBe` ShapeParams (Just 0.05) 130
      shapeParamsFor defaultShapeSettings 50000 `shouldBe` ShapeParams (Just 0.05) 0
      shapeParamsFor defaultShapeSettings { ssMergeEnabled = False } 130000 `shouldBe` ShapeParams (Just 0.05) 0
      shapeParamsFor defaultShapeSettings { ssCountTarget = Just 80 } 50000 `shouldBe` ShapeParams (Just 0.05) 80
      shapeParamsFor defaultShapeSettings { ssCapEnabled = False } 130000 `shouldBe` ShapeParams Nothing 130
      shapeParamsFor defaultShapeSettings { ssCapFraction = 0.001 } 130000 `shouldBe` ShapeParams (Just 0.001) 1000

  describe "stage wiring" $ do
    it "returns a file partition unchanged" $ do
      let g  = pathGraph 40
          cm = Map.fromList [ (0, map nid [0 .. 37]), (1, map nid [38, 39]) ]
          q  = (partitionQuality "bunch" g cm Nothing)
      fst (shapePartition q defaultShapeSettings g cm) `shouldBe` cm
      fst (shapePartition q { cqAlgorithm = "agglomerative" } defaultShapeSettings g cm) `shouldBe` cm

    it "shapes a 120k-node graph with the default settings: no community above the cap, count at the target" $ do
      let n  = 120000
          g  = pathGraph n
          -- one 10k-node mega-community, then 11,000 communities of 10 nodes
          cm = Map.fromList $ (0, map nid [0 .. 9999])
                 : [ (c, map nid [s .. s + 9]) | (c, s) <- zip [1 ..] [10000, 10010 .. n - 10] ]
          q  = partitionQuality "leiden" g cm Nothing
          (out, r) = shapePartition q defaultShapeSettings g cm
      srOversized r `shouldBe` [(0, 10000)]
      maximum (map length (Map.elems out)) `shouldSatisfy` (<= 6000)
      Map.size out `shouldBe` 120
      srTargetReached r `shouldBe` True
      sum (map length (Map.elems out)) `shouldBe` n

  describe "seeded Leiden (community-shape-control D5)" $ do
    it "returns a seed Leiden cannot improve" $ do
      let ns = map nid [0 .. 7]
          clique xs = [ (a, b) | a <- xs, b <- xs, a < b ]
          g  = mkGraph ns (clique (take 4 ns) ++ clique (drop 4 ns))
          seed = Map.fromList [ (0, take 4 ns), (1, drop 4 ns) ]
      Map.map sort (detectCommunitiesSeeded g defaultResolution seed) `shouldBe` seed

    it "starts nodes the seed does not cover on their own" $ do
      let ns = map nid [0 .. 7]
          clique xs = [ (a, b) | a <- xs, b <- xs, a < b ]
          g  = mkGraph ns (clique (take 4 ns) ++ clique (drop 4 ns))
          seed = Map.fromList [ (0, take 4 ns) ]
          out = detectCommunitiesSeeded g defaultResolution seed
      sort (concat (Map.elems out)) `shouldBe` sort ns
      Set.fromList (map sort (Map.elems out)) `shouldBe` Set.fromList [take 4 ns, drop 4 ns]

    it "keeps an uncovered node out of the seed community its index would have collided with" $ do
      -- Node indices follow ascending ids: a0 = 0, b1 = 1, ... The seed has two
      -- communities, compressed to indices 0 and 1. The isolated, uncovered a0
      -- used to start at its own index 0, i.e. inside {b1, b2}, and having no
      -- neighbour it never moved out. It must start (and stay) alone.
      let g    = mkGraph ["a0", "b1", "b2", "c1", "c2"] [("b1", "b2"), ("c1", "c2")]
          seed = Map.fromList [ (0, ["b1", "b2"]), (1, ["c1", "c2"]) ]
          out  = detectCommunitiesSeeded g defaultResolution { resMinSize = 1 } seed
      Set.fromList (map sort (Map.elems out))
        `shouldBe` Set.fromList [["a0"], ["b1", "b2"], ["c1", "c2"]]

  describe "incremental reuse (community-shape-control 5.2)" $ do
    it "reproduces the shaped on-disk partition when nothing changed" $ do
      let g  = pathGraph 40
          cm = Map.fromList [ (0, map nid [0 .. 9]), (1, map nid [10 .. 19]), (2, map nid [20 .. 29]), (3, map nid [30 .. 39]) ]
          p  = ShapeParams (Just 0.25) 4
          delta = boundedDeltaCommunityUpdate defaultResolution g g cm []
      delta `shouldBe` cm
      fst (shapeCommunities g p delta) `shouldBe` cm
