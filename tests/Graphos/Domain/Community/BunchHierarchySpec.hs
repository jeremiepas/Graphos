{-# OPTIONS_GHC -Wno-incomplete-uni-patterns -Wno-x-partial #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | The Bunch hierarchy (openspec change @bunch-hierarchy@, capability
-- @bunch-clustering@): the cluster graph, the level loop and its stop rules,
-- the community level of the cluster stage, the report lines and the
-- @community_hierarchy@ section of @graph.json@.
module Graphos.Domain.Community.BunchHierarchySpec (spec) where

import Control.Monad (forM_)
import Data.Aeson (Value(..), toJSON)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.List (nub, sortOn, isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Short (ShortText, fromText, toText)
import qualified Data.Text.Short as TS
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import Test.QuickCheck hiding (Confidence)

import Graphos.Domain.Types
import Graphos.Domain.Graph (Graph, buildGraph, gNodes)
import Graphos.Domain.Community (Resolution(..), MergeStrategy(..))
import Graphos.Domain.Community.Bunch
import Graphos.Domain.Community.BunchHierarchy
import Graphos.Domain.Config.Clustering (BunchLevels(..))
import Graphos.UseCase.Cluster
  ( ClusterAlgorithm(..), BunchSettings(..), AutoSettings(..), defaultBunchSettings
  , defaultAgglomerativeSettings, runClustering, autoHierarchyNote )
import Graphos.UseCase.Load (LoadResult(..), loadGraphFromFile, loadGraphFromFileStrict)
import Graphos.Infrastructure.Export.JSON (exportGraph, emptyAnalysis)
import Graphos.Infrastructure.Export.PersistMutation (persistMutatedGraph)
import Graphos.UseCase.Query (queryGraphWithIndex)
import qualified Graphos.Infrastructure.Export.IncrementalJSON as Inc

spec :: Spec
spec = do
  fixtureSpec
  clusterGraphSpec
  propertySpec
  exampleSpec
  levelOneSpec
  clusterStageSpec
  graphJsonSpec

-- ───────────────────────────────────────────────
-- 1.1 Fixtures: the three measured corpora
-- ───────────────────────────────────────────────

data Fixture = Fixture
  { fxName     :: String
  , fxFiles    :: Int
  , fxPairs    :: Int
  , fxClusters :: Int     -- ^ level 1 of the build, seed 0
  , fxMQ       :: Double  -- ^ MQ of the build's report (directed edges; documentation only)
  , fxLevels3  :: [Int]   -- ^ cluster counts of @--bunch-levels 3 --seed 0@ (this change)
  , fxAuto     :: [Int]   -- ^ cluster counts of @--bunch-levels auto --bunch-target-clusters 8@
  }

fixtures :: [Fixture]
fixtures =
  -- The stopgap of reference/ found 45/14/5, 25/10/5 and 65/22/7: it keeps no
  -- isolated cluster alone, weighs a pair imported both ways twice and only
  -- sees the files with a module node.
  [ Fixture "langgraph-engine" 128 503 45 10.5771 [45, 15, 6] [45, 15, 6]
  , Fixture "langgraph-ext" 216 203 25 9.5521 [25, 10, 5] [25, 10, 5]
  , Fixture "langchain-core" 188 672 65 17.5682 [65, 24, 10] [65, 24, 10, 4]
  ]

fixturePath :: Fixture -> FilePath
fixturePath fx = "tests/fixtures/bunch-hierarchy" </> (fxName fx ++ ".tsv")

-- | The MDG of a fixture and the level-1 assignment it records.
loadFixture :: Fixture -> IO (FileMDG, VU.Vector Int)
loadFixture fx = do
  rows <- map (T.splitOn "\t") . filter (not . ("#" `T.isPrefixOf`)) . T.lines . T.pack
            <$> readFile (fixturePath fx)
  let files = [ (fromText p, readT c) | ["file", p, c] <- rows ]
      pairs = [ ((readT i, readT j), readT w) | ["pair", i, j, w] <- rows ]
  pure (mdgFromPairs (map fst files) pairs, VU.fromList (map snd files))
  where
    readT :: Read a => Text -> a
    readT = read . T.unpack

fixtureSpec :: Spec
fixtureSpec = describe "fixtures of the measured corpora (task 1.1)" $
  forM_ fixtures $ \fx -> do
    it (fxName fx ++ ": --bunch-levels 3 --seed 0 gives " ++ show (fxLevels3 fx) ++ " clusters, nested (task 5.1)") $ do
      (m, a1) <- loadFixture fx
      let h = bunchHierarchy defaultBunchConfig (HierarchyConfig (BunchLevelsN 3) 8 500) m a1
          ls = bhLevels h
      map blClusters ls `shouldBe` fxLevels3 fx
      blAssignment (head ls) `shouldBe` canonicalAssignment a1
      and [ blAssignment hi == VU.map (ps VU.!) (blAssignment lo)
          | (lo, hi) <- zip ls (drop 1 ls), Just ps <- [blParents lo] ] `shouldBe` True
    it (fxName fx ++ ": auto with target 8 stops at the target, " ++ show (fxAuto fx)) $ do
      (m, a1) <- loadFixture fx
      let h = bunchHierarchy defaultBunchConfig (HierarchyConfig BunchLevelsAuto 8 500) m a1
      map blClusters (bhLevels h) `shouldBe` fxAuto fx
      bhStop h `shouldBe` StopTarget
    it (fxName fx ++ ": loads with the file and pair counts of the build (report MQ " ++ show (fxMQ fx) ++ ")") $ do
      (m, a1) <- loadFixture fx
      mdgFileCount m `shouldBe` fxFiles fx
      mdgEdgeCount m `shouldBe` fxPairs fx
      length (canonicalPartition a1) `shouldBe` fxClusters fx
    -- The build's report MQ ('fxMQ') is scored over the directed edges of
    -- graph.json, where a pair imported both ways counts twice; the MQ of the
    -- unordered MDG differs slightly, so only the partition is compared.
    it (fxName fx ++ ": the recorded level 1 is today's Bunch result at seed 0") $ do
      (m, a1) <- loadFixture fx
      let r = bunchClusterPartitioned 500 defaultBunchConfig m
      prPartition r `shouldBe` canonicalPartition a1

-- ───────────────────────────────────────────────
-- 2.1 The cluster graph
-- ───────────────────────────────────────────────

clusterGraphSpec :: Spec
clusterGraphSpec = describe "clusterGraph" $ do
  it "canonicalPartition: ascending lists ordered by smallest member, a partition of the files (property)" $
    property $ forAll genMDGAndAssignment $ \(_, a) ->
      let part = canonicalPartition a
          heads = [ x | (x : _) <- part ]
      in all (\cl -> and (zipWith (<) cl (drop 1 cl))) part
         && and (zipWith (<) heads (drop 1 heads))
         && concat part `sameSet` [0 .. VU.length a - 1]
         && all (\cl -> length (nub [ a VU.! i | i <- cl ]) == 1) part
         && length part == length (nub (VU.toList a))

  it "canonicalPartition is linear: 200,000 files in 5 clusters" $ do
    let a = VU.generate 200000 (`mod` 5)
        part = canonicalPartition a
    map length part `shouldBe` replicate 5 40000
    map (take 2) part `shouldBe` [ [c, c + 5] | c <- [0 .. 4] ]

  it "weights are counts of crossing file pairs (spec: weight 3)" $ do
    -- a, b in cluster 0; c, d in cluster 1; pairs {a,c} {a,d} {b,c} {a,b}
    let m = mdgFromPairs ["a.py", "b.py", "c.py", "d.py"]
              [((0, 2), 1), ((0, 3), 1), ((1, 2), 1), ((0, 1), 1)]
        cg = clusterGraph m (VU.fromList [0, 0, 1, 1])
    mdgFileCount cg `shouldBe` 2
    edgesOf cg `shouldBe` [((0, 1), 3)]

  it "a cluster with no crossing edge is a node with no edge" $ do
    let m = mdgFromPairs ["a.py", "b.py", "c.py", "d.py"] [((0, 1), 1), ((2, 3), 1)]
        cg = clusterGraph m (VU.fromList [0, 0, 1, 1])
    mdgFileCount cg `shouldBe` 2
    mdgEdgeCount cg `shouldBe` 0

  it "indexes nodes by ascending smallest member file and names them after it" $ do
    let m = mdgFromPairs ["a.py", "b.py", "c.py", "d.py"] [((0, 3), 1), ((1, 2), 2)]
        cg = clusterGraph m (VU.fromList [7, 3, 3, 7])   -- ids are arbitrary
    V.toList (mdgFiles cg) `shouldBe` ["a.py", "b.py"]
    edgesOf cg `shouldBe` []

  it "sums the weights of the crossing edges (weighted MDG)" $ do
    let m = mdgFromPairs ["a.py", "b.py", "c.py"] [((0, 2), 2.5), ((1, 2), 4)]
    edgesOf (clusterGraph m (VU.fromList [0, 0, 1])) `shouldBe` [((0, 1), 6.5)]

  it "the weight of every pair equals the counted crossing weight (property)" $
    property $ forAll genMDGAndAssignment $ \(m, a) ->
      let cg = clusterGraph m a
          canon = canonicalAssignment a
          expected = Map.filter (> 0) $ Map.fromListWith (+)
            [ ((min cu cv, max cu cv), w)
            | ((u, v), w) <- edgesOf m
            , let cu = canon VU.! u
                  cv = canon VU.! v
            , cu /= cv ]
      in Map.fromList (edgesOf cg) == expected
         && mdgFileCount cg == length (canonicalPartition a)

-- ───────────────────────────────────────────────
-- 1.2 Properties of the level loop
-- ───────────────────────────────────────────────

smallCfg :: BunchConfig
smallCfg = defaultBunchConfig { bcPopulation = 2 }

hierarchyOf :: BunchLevels -> Int -> FileMDG -> BunchHierarchy
hierarchyOf lv target m =
  let a1 = assignmentOf (mdgFileCount m) (prPartition (bunchClusterPartitioned 500 smallCfg m))
  in bunchHierarchy smallCfg (HierarchyConfig lv target 500) m a1

genLevels :: Gen BunchLevels
genLevels = oneof [BunchLevelsN <$> choose (1, 5), pure BunchLevelsAuto]

propertySpec :: Spec
propertySpec = describe "bunchHierarchy (properties on random MDGs, task 1.2)" $ do
  it "levels are nested: files that share a cluster keep sharing one, and parents compose" $
    property $ forAll ((,) <$> genMDG <*> genLevels) $ \(m, lv) ->
      let ls = bhLevels (hierarchyOf lv 1 m)
      in and [ blAssignment hi == VU.map (ps VU.!) (blAssignment lo)
               && VU.length ps == blClusters lo
               && VU.all (\p -> p >= 0 && p < blClusters hi) ps
             | (lo, hi) <- zip ls (drop 1 ls), Just ps <- [blParents lo] ]
         && all (isJust . blParents) (init ls)
         && blParents (last ls) == Nothing

  it "cluster counts strictly decrease from one level to the next" $
    property $ forAll ((,) <$> genMDG <*> genLevels) $ \(m, lv) ->
      let cs = map blClusters (bhLevels (hierarchyOf lv 1 m))
      in and (zipWith (>) cs (drop 1 cs))

  it "level 1 is the Bunch partition it was given, with its MQ" $
    property $ forAll ((,) <$> genMDG <*> genLevels) $ \(m, lv) ->
      let r = bunchClusterPartitioned 500 smallCfg m
          l1 = head (bhLevels (hierarchyOf lv 1 m))
      in canonicalPartition (blAssignment l1) == prPartition r
         && blLevel l1 == 1
         && abs (blMQ l1 - prMQ r) < 1e-9

  it "never keeps more levels than asked, and one level computes nothing more" $
    property $ forAll genMDG $ \m ->
      let h1 = hierarchyOf (BunchLevelsN 1) 1 m
          h3 = hierarchyOf (BunchLevelsN 3) 1 m
      in length (bhLevels h1) == 1 && bhStop h1 == StopRequested
         && length (bhLevels h3) <= 3

  it "is deterministic and invariant under the order of the input pairs" $
    property $ forAll ((,,) <$> genPairs <*> genLevels <*> arbitrary) $ \((n, ps), lv, seed :: Int) ->
      let names = fileNames n
          shuffled = shuffleBy seed [ if odd (i + j) then ((j, i), w) else ((i, j), w) | ((i, j), w) <- ps ]
          m1 = mdgFromPairs names ps
          m2 = mdgFromPairs names shuffled
      in hierarchyOf lv 1 m1 == hierarchyOf lv 1 m2

  it "numbers the clusters of every level 0..k-1 by ascending smallest member file" $
    property $ forAll ((,) <$> genMDG <*> genLevels) $ \(m, lv) ->
      all (\l -> blAssignment l == canonicalAssignment (blAssignment l)
                 && blClusters l == length (canonicalPartition (blAssignment l)))
          (bhLevels (hierarchyOf lv 1 m))

  it "an isolated cluster of a level is a cluster of its own at the next" $
    property $ forAll genMDG $ \m ->
      let ls = bhLevels (hierarchyOf BunchLevelsAuto 1 m)
      in and [ length (filter (== (ps VU.! c)) (VU.toList ps)) == 1
             | lo <- ls, Just ps <- [blParents lo]
             , let cg = clusterGraph m (blAssignment lo)
             , c <- [0 .. blClusters lo - 1], VU.null (mdgAdj cg V.! c) ]

  it "the MQ of a higher level is the MQ of its parents on the cluster graph below" $
    property $ forAll genMDG $ \m ->
      let ls = bhLevels (hierarchyOf BunchLevelsAuto 1 m)
      in and [ abs (blMQ hi - mqOfAssignment (clusterGraph m (blAssignment lo)) ps) < 1e-9
             | (lo, hi) <- zip ls (drop 1 ls), Just ps <- [blParents lo] ]

  it "auto ends on the target, a single cluster or a graph that cannot be grouped further" $
    property $ forAll ((,) <$> genMDG <*> choose (1, 6)) $ \(m, target) ->
      let h = hierarchyOf BunchLevelsAuto target m
          lastL = last (bhLevels h)
      in case bhStop h of
           StopTarget -> blClusters lastL <= target
           StopOneCluster -> blClusters lastL <= 1
           StopNoEdge -> mdgEdgeCount (clusterGraph m (blAssignment lastL)) == 0
           StopNoCoarsening -> True
           StopRequested -> False

-- ───────────────────────────────────────────────
-- 1.3 Examples of the spec
-- ───────────────────────────────────────────────

-- | A stub search that puts node @i@ of a cluster graph in cluster @i `div` 2@.
pairUp :: FileMDG -> [[Int]]
pairUp cg = [ [i, i + 1] | i <- [0, 2 .. mdgFileCount cg - 2] ]
         ++ [ [mdgFileCount cg - 1] | odd (mdgFileCount cg) ]

-- | A path of @n@ files, each file a cluster of its own at level 1.
pathMDG :: Int -> (FileMDG, VU.Vector Int)
pathMDG n = (mdgFromPairs (fileNames n) [ ((i, i + 1), 1) | i <- [0 .. n - 2] ], VU.fromList [0 .. n - 1])

exampleSpec :: Spec
exampleSpec = describe "bunchHierarchy (examples of the spec, task 1.3)" $ do
  it "auto stops at the target and names it (12, 6, 3 with target 3)" $ do
    let (m, a1) = pathMDG 12
        h = bunchHierarchyWith pairUp (HierarchyConfig BunchLevelsAuto 3 500) m a1
    map blClusters (bhLevels h) `shouldBe` [12, 6, 3]
    bhStop h `shouldBe` StopTarget

  it "a requested count that cannot be reached keeps the levels found (6 asked, level 4 does not coarsen)" $ do
    let (m, a1) = pathMDG 12
        -- pairs up twice, then returns every node alone
        search cg | mdgFileCount cg > 3 = pairUp cg
                  | otherwise = [ [i] | i <- [0 .. mdgFileCount cg - 1] ]
        h = bunchHierarchyWith search (HierarchyConfig (BunchLevelsN 6) 1 500) m a1
    map blClusters (bhLevels h) `shouldBe` [12, 6, 3]
    bhStop h `shouldBe` StopNoCoarsening

  it "a level that does not coarsen is discarded and ends the hierarchy at two levels" $ do
    let (m, a1) = pathMDG 8
        search cg | mdgFileCount cg == 8 = pairUp cg
                  | otherwise = [ [i] | i <- [0 .. mdgFileCount cg - 1] ]
        h = bunchHierarchyWith search (HierarchyConfig (BunchLevelsN 5) 1 500) m a1
    length (bhLevels h) `shouldBe` 2
    bhStop h `shouldBe` StopNoCoarsening
    blParents (last (bhLevels h)) `shouldBe` Nothing

  it "the requested number of levels ends the loop" $ do
    let (m, a1) = pathMDG 16
        h = bunchHierarchyWith pairUp (HierarchyConfig (BunchLevelsN 3) 1 500) m a1
    map blClusters (bhLevels h) `shouldBe` [16, 8, 4]
    bhStop h `shouldBe` StopRequested

  it "a single cluster ends the loop" $ do
    let (m, a1) = pathMDG 4
        h = bunchHierarchyWith pairUp (HierarchyConfig BunchLevelsAuto 0 500) m a1
    map blClusters (bhLevels h) `shouldBe` [4, 2, 1]
    bhStop h `shouldBe` StopOneCluster

  it "a graph with no dependency has one level, with auto" $ do
    let m = mdgFromPairs (fileNames 12) []
        h1 = hierarchyOf BunchLevelsAuto 8 m
        h2 = hierarchyOf BunchLevelsAuto 1 m
    length (bhLevels h1) `shouldBe` 1
    length (bhLevels h2) `shouldBe` 1
    bhStop h2 `shouldBe` StopNoEdge

  it "an isolated cluster stays alone at levels 2 and 3" $ do
    -- 12 files on a path plus x.py with no edge; levels 1, 2 and 3
    let (p, _) = pathMDG 12
        m = mdgFromPairs (fileNames 12 ++ ["x.py"]) [ ((i, i + 1), 1) | i <- [0 .. 10] ]
        a1 = VU.fromList ([0 .. 11] ++ [12])
        h = bunchHierarchyWith pairUp (HierarchyConfig (BunchLevelsN 3) 1 500) m a1
        xAt l = blAssignment l VU.! 12
    mdgEdgeCount p `shouldBe` 11
    map blClusters (bhLevels h) `shouldBe` [13, 7, 4]
    forM_ (drop 1 (bhLevels h)) $ \l ->
      length (filter (== xAt l) (VU.toList (blAssignment l))) `shouldBe` 1

  it "the search is never handed an isolated node" $ do
    let m = mdgFromPairs (fileNames 12 ++ ["x.py"]) [ ((i, i + 1), 1) | i <- [0 .. 10] ]
        a1 = VU.fromList [0 .. 12]
        search cg | any (\i -> VU.null (mdgAdj cg V.! i)) [0 .. mdgFileCount cg - 1] = error "isolated node searched"
                  | otherwise = pairUp cg
        h = bunchHierarchyWith search (HierarchyConfig (BunchLevelsN 3) 1 500) m a1
    length (bhLevels h) `shouldBe` 3

-- ───────────────────────────────────────────────
-- 2.4 What level 1 does with a file that has no edge
-- ───────────────────────────────────────────────

levelOneSpec :: Spec
levelOneSpec = describe "level 1 and a file with no edge (task 2.4, pinned behaviour)" $ do
  -- two 4-cliques joined by one edge, plus z.py with no edge (index 8)
  let names = fileNames 8 ++ ["z.py"]
      cliques = [ ((i, j), 1) | b <- [0, 4], i <- [b .. b + 3], j <- [i + 1 .. b + 3] ] ++ [((3, 4), 1)]
      m = mdgFromPairs names cliques
      clusterOfZ s = head [ cl | cl <- prPartition (bunchClusterPartitioned 500 defaultBunchConfig { bcSeed = s } m), 8 `elem` cl ]

  it "the edgeless file stays where the seed's random start put it, possibly with other files" $ do
    let zs = map clusterOfZ [0 .. 15]
    -- deterministic for a seed
    map clusterOfZ [0 .. 15] `shouldBe` zs
    -- alone for some seeds, with other files for others: the placement is arbitrary
    any ((== 1) . length) zs `shouldBe` True
    any ((> 1) . length) zs `shouldBe` True

  it "an MDG with no edge at all gives every file a cluster of its own" $
    prPartition (bunchClusterPartitioned 500 defaultBunchConfig (mdgFromPairs names []))
      `shouldBe` [ [i] | i <- [0 .. 8] ]

-- ───────────────────────────────────────────────
-- 3.3 / 3.4 The cluster stage
-- ───────────────────────────────────────────────

-- | A graph of the fixture: one module node and one function node per file,
-- the module nodes joined by an import per MDG pair.
fixtureGraph :: Bool -> FileMDG -> Graph
fixtureGraph reversed m =
  let files = V.toList (mdgFiles m)
      nodes = concat [ [ fileNode f ("Module:" <> toText f) "Module", fileNode f ("Function:" <> toText f) "Function" ]
                     | f <- files ]
      edges = [ importEdge (mdgFiles m V.! u) (mdgFiles m V.! v) | ((u, v), _) <- edgesOf m ]
  in buildGraph False (extractionFromLists (if reversed then reverse nodes else nodes)
                                           (if reversed then reverse edges else edges))
  where
    fileNode f nid kind = (nodeIn (toText f) nid) { nodeKind = Just kind }
    importEdge a b = edge Imports ("Module:" <> toText a) ("Module:" <> toText b)

res :: Resolution
res = Resolution 1.0 1 MergeToNeighbor 10

withLevels :: BunchLevels -> Int -> BunchSettings
withLevels lv l = defaultBunchSettings
  { bsHierarchy = (bsHierarchy defaultBunchSettings) { hcLevels = lv }, bsClusterLevel = l }

fileCommunities :: Graph -> CommunityMap -> Map.Map ShortText [Int]
fileCommunities g comm = Map.fromListWith (++)
  [ (nodeSourceFile nd, [cid]) | (cid, nids) <- Map.toList comm, nid <- nids
  , Just nd <- [Map.lookup nid (gNodes g)] ]

clusterStageSpec :: Spec
clusterStageSpec = describe "runClustering with the level options (task 3.3, 3.4)" $ do
  let fx = head fixtures   -- the LangGraph engine
  it "the default options build no hierarchy" $ do
    (m, _) <- loadFixture fx
    let g = fixtureGraph False m
        (comm, _, q) = runClustering (BunchAlgorithm defaultBunchSettings) res g
        (comm1, _, q1) = runClustering (BunchAlgorithm (withLevels (BunchLevelsN 1) 1)) res g
    cqHierarchy q `shouldBe` Nothing
    comm1 `shouldBe` comm
    q1 `shouldBe` q

  it "level 1 of a three-level build is the one-level partition" $ do
    (m, _) <- loadFixture fx
    let g = fixtureGraph False m
        (comm, _, _) = runClustering (BunchAlgorithm defaultBunchSettings) res g
        (comm3, _, q3) = runClustering (BunchAlgorithm (withLevels (BunchLevelsN 3) 1)) res g
    comm3 `shouldBe` comm
    fmap (map hlLevel . chLevels) (cqHierarchy q3 >>= hrSection) `shouldBe` Just [1, 2, 3]

  it "communities at level 2: one community per level-2 cluster, every symbol with its file's" $ do
    (m, _) <- loadFixture fx
    let g = fixtureGraph False m
        (comm, _, q) = runClustering (BunchAlgorithm (withLevels (BunchLevelsN 3) 2)) res g
        Just h = cqHierarchy q >>= hrSection
        perFile = fileCommunities g comm
    chCommunityLevel h `shouldBe` 2
    all ((== 1) . length . nub) (Map.elems perFile) `shouldBe` True
    length (nub (concat (Map.elems perFile))) `shouldBe` hlClusters (chLevels h !! 1)
    cqClusters q `shouldBe` hlClusters (chLevels h !! 1)

  it "a level beyond the last uses the last level and logs the fallback" $ do
    (m, _) <- loadFixture fx
    let g = fixtureGraph False m
        (comm, _, q) = runClustering (BunchAlgorithm (withLevels (BunchLevelsN 3) 5)) res g
        Just run = cqHierarchy q
        Just h = hrSection run
        kept = length (chLevels h)
    kept `shouldBe` 3
    chCommunityLevel h `shouldBe` 3
    length (nub (concat (Map.elems (fileCommunities g comm)))) `shouldBe` hlClusters (last (chLevels h))
    any ("--cluster-level 5 is beyond the 3 kept levels" `T.isInfixOf`) (hrLog run) `shouldBe` True

  it "logs once how many levels were kept and which rule ended the loop" $ do
    (m, _) <- loadFixture fx
    let g = fixtureGraph False m
        (_, _, q) = runClustering (BunchAlgorithm (withLevels (BunchLevelsN 3) 1)) res g
        Just run = cqHierarchy q
    filter ("levels kept" `T.isInfixOf`) (hrLog run) `shouldSatisfy` ((== 1) . length)
    any ("3 of 3 levels kept" `T.isInfixOf`) (hrLog run) `shouldBe` True
    any ("the requested number of levels was reached" `T.isInfixOf`) (hrLog run) `shouldBe` True

  it "auto: the level options are reported as not applied when the sweep selects another algorithm" $ do
    let au = AutoSettings { auBunch = withLevels (BunchLevelsN 3) 1, auAgglomerative = defaultAgglomerativeSettings }
        auDefault = au { auBunch = defaultBunchSettings }
    fmap (T.isInfixOf "level options not applied") (autoHierarchyNote (AutoAlgorithm au) Leiden) `shouldBe` Just True
    autoHierarchyNote (AutoAlgorithm au) (BunchAlgorithm (auBunch au)) `shouldBe` Nothing
    autoHierarchyNote (AutoAlgorithm auDefault) Leiden `shouldBe` Nothing
    autoHierarchyNote (BunchAlgorithm (auBunch au)) Leiden `shouldBe` Nothing

  it "Leiden fallback: no hierarchy, and the level options are reported as not applied" $ do
    (m, _) <- loadFixture fx
    let g = fixtureGraph False m
        (_, _, q) = runClustering (BunchAlgorithm (withLevels (BunchLevelsN 3) 1) { bsMaxFiles = 10 }) res g
    cqAlgorithm q `shouldBe` "leiden"
    fmap hrSection (cqHierarchy q) `shouldBe` Just Nothing
    fmap (any ("level options not applied" `T.isInfixOf`) . hrLog) (cqHierarchy q) `shouldBe` Just True

  it "the same graph in another node order gives the same communities at every level" $ do
    (m, _) <- loadFixture fx
    let run g = runClustering (BunchAlgorithm (withLevels BunchLevelsAuto 2)) res g
        (c1, _, q1) = run (fixtureGraph False m)
        (c2, _, q2) = run (fixtureGraph True m)
    c1 `shouldBe` c2
    cqHierarchy q1 `shouldBe` cqHierarchy q2

  it "reproducible levels: the same graph twice with auto and seed 7" $ do
    (m, _) <- loadFixture fx
    let algo = BunchAlgorithm (withLevels BunchLevelsAuto 1)
                 { bsConfig = defaultBunchConfig { bcSeed = 7 } }
        (_, _, q1) = runClustering algo res (fixtureGraph False m)
        (_, _, q2) = runClustering algo res (fixtureGraph False m)
    cqHierarchy q1 `shouldBe` cqHierarchy q2
    fmap (length . chLevels) (cqHierarchy q1 >>= hrSection) `shouldSatisfy` maybe False (> 1)

-- ───────────────────────────────────────────────
-- 4.1 The community_hierarchy section
-- ───────────────────────────────────────────────

sampleHierarchy :: CommunityHierarchy
sampleHierarchy = CommunityHierarchy
  { chCommunityLevel = 1
  , chLevels =
      [ HierarchyLevel 1 45 10.5 (Just (Map.fromList [ (c, c `mod` 14) | c <- [0 .. 44] ]))
      , HierarchyLevel 2 14 3.8 (Just (Map.fromList [ (c, c `mod` 5) | c <- [0 .. 13] ]))
      , HierarchyLevel 3 5 1.4 Nothing
      ]
  }

graphJsonSpec :: Spec
graphJsonSpec = describe "community_hierarchy in graph.json (task 4.1)" $ do
  it "a graph with three levels: counts, parents below the next count, none on the last" $ do
    let Object o = toJSON sampleHierarchy
        Just (Number cl) = KM.lookup "community_level" o
        Just (Array lvls) = KM.lookup "levels" o
        level i = let Object l = lvls V.! i in l
        parentsOf i = case KM.lookup "parents" (level i) of
          Just (Object ps) -> Just [ v | Number v <- KM.elems ps ]
          _ -> Nothing
    cl `shouldBe` 1
    [ c | i <- [0 .. 2], Just (Number c) <- [KM.lookup "clusters" (level i)] ] `shouldBe` [45, 14, 5]
    fmap length (parentsOf 0) `shouldBe` Just 45
    fmap (all (< 14)) (parentsOf 0) `shouldBe` Just True
    fmap length (parentsOf 1) `shouldBe` Just 14
    fmap (all (< 5)) (parentsOf 1) `shouldBe` Just True
    parentsOf 2 `shouldBe` Nothing
    KM.member (Key.fromText "parents") (level 2) `shouldBe` False

  it "the cluster of a file at any level follows parents from its community id" $ do
    let parentAt lvl c = chLevels sampleHierarchy !! (lvl - 1) `parentOf` c
        parentOf l c = hlParents l >>= Map.lookup c
    parentAt 1 12 `shouldBe` Just 12
    (parentAt 1 12 >>= parentAt 2) `shouldBe` Just 2

  it "round-trips through the writer and the loader; an older query answers the same" $
    withSystemTempDirectory "graphos-hierarchy" $ \dir -> do
      let with = dir </> "with.json"
          without = dir </> "without.json"
      writeSmallGraph with (Just sampleHierarchy)
      writeSmallGraph without Nothing
      Right lrW <- loadGraphFromFile with
      Right lrO <- loadGraphFromFile without
      lrCommunityHierarchy lrW `shouldBe` Just sampleHierarchy
      lrCommunityHierarchy lrO `shouldBe` Nothing
      lrCommunities lrW `shouldBe` lrCommunities lrO
      queryGraphWithIndex (lrGraph lrW) (lrIndex lrW) "alpha" "bfs" 100
        `shouldBe` queryGraphWithIndex (lrGraph lrO) (lrIndex lrO) "alpha" "bfs" 100

  it "a graph with one level has no community_hierarchy key" $
    withSystemTempDirectory "graphos-hierarchy" $ \dir -> do
      let path = dir </> "graph.json"
      writeSmallGraph path Nothing
      body <- readFile path
      "community_hierarchy" `isInfix` body `shouldBe` False
      writeSmallGraph path (Just sampleHierarchy)
      body' <- readFile path
      "community_hierarchy" `isInfix` body' `shouldBe` True

  it "drops a malformed section outside strict mode and rejects it in strict mode" $
    withSystemTempDirectory "graphos-hierarchy" $ \dir -> do
      let path = dir </> "graph.json"
      writeSmallGraph path (Just sampleHierarchy)
      body <- T.pack <$> readFile path
      let broken = T.replace "\"community_level\":1" "\"community_level\":\"one\"" body
      broken `shouldNotBe` body
      writeFile (dir </> "broken.json") (T.unpack broken)
      tolerant <- loadGraphFromFile (dir </> "broken.json")
      fmap lrCommunityHierarchy tolerant `shouldBe` Right Nothing
      strict <- loadGraphFromFileStrict (dir </> "broken.json")
      case strict of
        Left e -> e `shouldSatisfy` T.isInfixOf "community_hierarchy"
        Right _ -> expectationFailure "strict load accepted a malformed community_hierarchy"

  it "persisting a mutated graph keeps the section" $
    withSystemTempDirectory "graphos-hierarchy" $ \dir -> do
      let path = dir </> "graph.json"
      writeSmallGraph path (Just sampleHierarchy)
      Right lr <- loadGraphFromFile path
      persisted <- persistMutatedGraph path lr (lrGraph lr)
      fmap (const ()) persisted `shouldBe` Right ()
      Right lr' <- loadGraphFromFile path
      lrCommunityHierarchy lr' `shouldBe` Just sampleHierarchy

  it "the one-shot exporter writes the section of the analysis, and nothing without it" $
    withSystemTempDirectory "graphos-hierarchy" $ \dir -> do
      let g = buildGraph False (extractionFromLists [ nodeIn "a.py" "alpha", nodeIn "b.py" "beta" ]
                                                    [ edge Imports "alpha" "beta" ])
          q h = ClusterQuality { cqAlgorithm = "bunch", cqMQ = 1, cqModularity = 0, cqIntraFraction = 1
                               , cqClusters = 1, cqSkip = Nothing, cqBunchRuns = Nothing
                               , cqScoredRelations = Nothing, cqHierarchy = h }
          withQ h = emptyAnalysis { analysisPartitionQuality = Just (q h) }
      exportGraph g (withQ (Just (HierarchyRun (Just sampleHierarchy) [] []))) (dir </> "with.json")
      exportGraph g (withQ (Just (HierarchyRun Nothing [] ["one level"]))) (dir </> "one.json")
      Right lrW <- loadGraphFromFile (dir </> "with.json")
      Right lrO <- loadGraphFromFile (dir </> "one.json")
      lrCommunityHierarchy lrW `shouldBe` Just sampleHierarchy
      lrCommunityHierarchy lrO `shouldBe` Nothing
  where
    isInfix needle hay = any (needle `isPrefixOf`) (tailsOf hay)
    tailsOf [] = [[]]
    tailsOf s@(_ : rest) = s : tailsOf rest

writeSmallGraph :: FilePath -> Maybe CommunityHierarchy -> IO ()
writeSmallGraph path mh = do
  iw <- Inc.openWriter path
  let nodes = [ nodeIn "a.py" "alpha", nodeIn "b.py" "beta" ]
      edges = [ edge Imports "alpha" "beta" ]
  Inc.writeNodes iw nodes
  Inc.writeEdges iw edges
  Inc.writeCommunities iw (Map.fromList [(0, ["alpha"]), (1, ["beta"])])
  Inc.writeCohesion iw (Map.fromList [(0, 1), (1, 1)])
  Inc.writeGodNodes iw []
  Inc.writeCommunityAggregates iw []
  Inc.writeCompositions iw Nothing
  Inc.writeCommunityHierarchy iw mh
  Inc.writeAnalysisTail iw Nothing
  Inc.closeWriter iw

-- ───────────────────────────────────────────────
-- Generators and helpers
-- ───────────────────────────────────────────────

sameSet :: [Int] -> [Int] -> Bool
sameSet xs ys = Map.fromListWith (+) [ (x, 1 :: Int) | x <- xs ] == Map.fromListWith (+) [ (y, 1) | y <- ys ]

fileNames :: Int -> [ShortText]
fileNames n = [ TS.pack ("f" ++ pad i ++ ".py") | i <- [0 .. n - 1] ]
  where pad i = let s = show i in replicate (3 - length s) '0' ++ s

edgesOf :: FileMDG -> [((Int, Int), Double)]
edgesOf m = [ ((mdgEdgeU m VU.! e, mdgEdgeV m VU.! e), mdgEdgeW m VU.! e) | e <- [0 .. mdgEdgeCount m - 1] ]

-- | A node count and weighted pairs: dense or sparse, with isolated nodes
-- likely on the sparse side.
genPairs :: Gen (Int, [((Int, Int), Double)])
genPairs = do
  n <- choose (1, 24)
  p <- elements [0.05, 0.15, 0.3, 0.6]
  ps <- fmap concat $ sequence
    [ do keep <- (< p) <$> choose (0, 1 :: Double)
         w <- elements [1, 1, 1, 2, 3]
         pure [ ((i, j), w) | keep ]
    | i <- [0 .. n - 1], j <- [i + 1 .. n - 1] ]
  pure (n, ps)

genMDG :: Gen FileMDG
genMDG = (\(n, ps) -> mdgFromPairs (fileNames n) ps) <$> genPairs

genMDGAndAssignment :: Gen (FileMDG, VU.Vector Int)
genMDGAndAssignment = do
  m <- genMDG
  k <- choose (1, mdgFileCount m)
  a <- vectorOf (mdgFileCount m) (choose (0, 2 * k))
  pure (m, VU.fromList a)

-- | A deterministic shuffle keyed by an integer.
shuffleBy :: Int -> [a] -> [a]
shuffleBy seed xs = map snd (sortOn fst (zip keys xs))
  where
    keys = [ ((i * 7919 + seed * 104729) `mod` 1000003, i) | i <- [1 .. length xs] ] :: [(Int, Int)]

nodeIn :: Text -> Text -> Node
nodeIn file nid = Node
  { nodeId = nid
  , nodeLabel = fromText nid
  , nodeFileType = CodeFile
  , nodeSourceFile = fromText file
  , nodeSource = Nothing
  , nodeLineStart = Just 1
  , nodeLineEnd = Nothing
  , nodeSignature = Nothing
  , nodeCommunityId = Nothing
  , nodeKind = Nothing
  , nodeDegree = Nothing
  , nodeIsBridge = Nothing
  , nodeExtra = Nothing
  , nodePresentBits = 0
  }

edge :: Relation -> Text -> Text -> Edge
edge rel u v = Edge
  { edgeId = EdgeId (u <> "->" <> v)
  , edgeSource = u
  , edgeTarget = v
  , edgeRelation = rel
  , edgeWeight = 1.0
  , edgeConfidence = Confidence 1.0
  , edgeExtra = Nothing
  }
