{-# LANGUAGE OverloadedStrings #-}
-- | graph-slice-api (progressive-graph-interface §1): caps, totals, paging,
-- truncation and hash tracking of the pure slice layer.
module Graphos.UseCase.Query.SliceSpec
  ( spec
    -- * Fixtures shared with the HTTP and group specs
  , sliceNode
  , sliceEdge
  , loadResultFrom
  , pagingFixture
  , pagingMembers
  ) where

import Test.Hspec
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Either (isLeft)
import Data.List (sort)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Short (fromText)
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM

import Graphos.Domain.Types
import Graphos.Domain.Graph (Graph, buildGraph, gNodes, gEdges)
import Graphos.Domain.Graph.Index (buildIndexWithLabels)
import Graphos.Domain.Graph.Analysis (toCachedFGL)
import Graphos.UseCase.Load (LoadResult(..))
import Graphos.UseCase.Query.Slice

-- ───────────────────────────────────────────────
-- Fixtures
-- ───────────────────────────────────────────────

sliceNode :: Maybe Int -> Text -> Node
sliceNode mComm nid = Node
  { nodeId           = nid
  , nodeLabel        = fromText nid
  , nodeFileType     = CodeFile
  , nodeSourceFile   = fromText ("src/" <> nid <> ".hs")
  , nodeSource       = Nothing
  , nodeLineStart    = Just 1
  , nodeLineEnd      = Nothing
  , nodeSignature    = Nothing
  , nodeCommunityId  = mComm
  , nodeKind         = Nothing
  , nodeDegree       = Nothing
  , nodeIsBridge     = Nothing
  , nodeExtra        = Nothing
  , nodePresentBits  = 0
  }

sliceEdge :: Text -> Text -> Edge
sliceEdge s t = Edge
  { edgeId         = EdgeId (s <> "->" <> t)
  , edgeSource     = s
  , edgeTarget     = t
  , edgeRelation   = Calls
  , edgeWeight     = 1.0
  , edgeConfidence = Confidence 1.0
  , edgeExtra      = Nothing
  }

-- | A LoadResult over a graph and its community map (no aggregates).
loadResultFrom :: Graph -> CommunityMap -> LoadResult
loadResultFrom g commMap = LoadResult
  { lrGraph               = g
  , lrIndex               = buildIndexWithLabels g commMap Map.empty
  , lrCachedFGL           = toCachedFGL g
  , lrCommunities         = commMap
  , lrCohesion            = Map.empty
  , lrGodNodes            = []
  , lrCommunityLabels     = Map.empty
  , lrCompositions        = Nothing
  , lrCommunityAggregates = []
  , lrDegradedRelations   = 0
  , lrDegradedFileTypes   = 0
  , lrSkippedNodes        = 0
  , lrSkippedEdges        = 0
  , lrCommunityHierarchy  = Nothing
  }

pagingMembers :: [Text]
pagingMembers = [ T.pack ("m" ++ pad i) | i <- [0 .. 1199 :: Int] ]
  where pad i = let s = show i in replicate (4 - length s) '0' ++ s

-- | Community 1: 1,200 members on a chain, with m0000..m0004 as hubs (each
-- linked to every 50th member). Community 2: 20 members, m0000 and m0001
-- bridge into it.
pagingFixture :: LoadResult
pagingFixture =
  let others = [ T.pack ("o" ++ show i) | i <- [0 .. 19 :: Int] ]
      nodes = map (sliceNode (Just 1)) pagingMembers ++ map (sliceNode (Just 2)) others
      chain = zipWith sliceEdge pagingMembers (drop 1 pagingMembers)
      hubs = [ sliceEdge (pagingMembers !! h) (pagingMembers !! k)
             | h <- [0 .. 4], k <- [10, 60 .. 1199], k /= h, k /= h + 1 ]
      bridges = [ sliceEdge "m0000" o | o <- take 3 others ] ++ [ sliceEdge "o5" "m0001" ]
      ring = zipWith sliceEdge others (drop 1 others)
      g = buildGraph False (extractionFromLists nodes (chain ++ hubs ++ bridges ++ ring))
  in loadResultFrom g (Map.fromList [(1, pagingMembers), (2, others)])

-- | Walk every cursor of a community.
walkCommunity :: SliceLimits -> LoadResult -> CommunityId -> Maybe Int -> [CommunityPage]
walkCommunity lim lr cid size = go Nothing (0 :: Int)
  where
    go cur n
      | n > 10000 = error "cursor walk did not terminate"
      | otherwise = case communitySlice lim lr cid size cur of
          Left e -> error (show e)
          Right p -> p : maybe [] (\c -> go (Just c) (n + 1)) (cpNextCursor p)

-- | A star: hub "h" with 30 outgoing and 30 incoming spokes, each spoke with
-- one further neighbour.
starFixture :: LoadResult
starFixture =
  let outs = [ T.pack ("out" ++ show i) | i <- [0 .. 29 :: Int] ]
      ins  = [ T.pack ("in" ++ show i)  | i <- [0 .. 29 :: Int] ]
      far  = [ T.pack ("far" ++ show i) | i <- [0 .. 29 :: Int] ]
      nodes = map (sliceNode (Just 1)) ("h" : outs ++ ins ++ far)
      edges = [ sliceEdge "h" o | o <- outs ] ++ [ sliceEdge i "h" | i <- ins ]
              ++ zipWith sliceEdge outs far
      g = buildGraph True (extractionFromLists nodes edges)
  in loadResultFrom g (Map.fromList [(1, "h" : outs ++ ins ++ far)])

-- ───────────────────────────────────────────────
-- Spec
-- ───────────────────────────────────────────────

spec :: Spec
spec = describe "graph-slice-api (pure slices)" $ do
  let lim = defaultSliceLimits

  describe "page size clamping" $ do
    it "uses the default when no size is requested" $
      clampPage 500 2000 Nothing `shouldBe` PageSize Nothing 500 False
    it "clamps a request above the cap and marks it" $
      clampPage 500 2000 (Just (10 ^ (9 :: Int))) `shouldBe` PageSize (Just (10 ^ (9 :: Int))) 2000 True
    it "never goes below one" $
      psEffective (clampPage 500 2000 (Just 0)) `shouldBe` 1

  describe "cursors" $ do
    it "round-trip against the same graph hash" $
      decodeCursor "abcdef0123456789xyz" (encodeCursor "abcdef0123456789xyz" 500) `shouldBe` Right 500
    it "are rejected as stale once the graph hash changes" $
      case decodeCursor "ffff" (encodeCursor "abcd" 500) of
        Left (SliceStaleCursor _) -> pure ()
        other -> expectationFailure ("expected a stale-cursor error, got " ++ show other)
    it "carry an in-member edge offset for community pages" $ do
      decodeCursorAt "abcd" (encodeCursorAt "abcd" 40 17) `shouldBe` Right (40, 17)
      decodeCursorAt "abcd" (encodeCursor "abcd" 40) `shouldBe` Right (40, 0)
      encodeCursorAt "abcd" 40 0 `shouldBe` encodeCursor "abcd" 40
    it "reject malformed input" $
      decodeCursor "abcd" "not-a-cursor" `shouldSatisfy` isLeft

  describe "overviewSlice" $ do
    it "carries aggregates, totals and the hash, and no node or edge objects" $ do
      let ov = overviewSlice pagingFixture
          g = lrGraph pagingFixture
      ovNodes ov `shouldBe` Map.size (gNodes g)
      ovEdges ov `shouldBe` Map.size (gEdges g)
      ovCommunities ov `shouldBe` 2
      length (ovAggregates ov) `shouldBe` 2
      case A.toJSON ov of
        A.Object o -> do
          KM.member "nodes" o `shouldBe` False
          KM.member "edges" o `shouldBe` False
          KM.member "graph_hash" o `shouldBe` True
          KM.member "totals" o `shouldBe` True
        _ -> expectationFailure "overview is not an object"

    it "serves an 8K-community overview as one response" $ do
      let ids = [ T.pack ("c" ++ show i) | i <- [0 .. 7999 :: Int] ]
          g = buildGraph False (extractionFromLists (map (sliceNode Nothing) ids) [])
          commMap = Map.fromList (zip [0 ..] (map pure ids))
          lr = loadResultFrom g commMap
          ov = overviewSlice lr
      length (ovAggregates ov) `shouldBe` 8000
      ovCommunities ov `shouldBe` 8000
      ovNodes ov `shouldBe` 8000

    it "prefers the aggregates recorded in graph.json" $ do
      let agg = CommunityAggregate "1" 1200 0.5 3 "#ff0000" "Paging" [] [] Nothing 0 0
          lr = pagingFixture { lrCommunityAggregates = [agg] }
          ov = overviewSlice lr
      ovAggregates ov `shouldBe` [agg]
      ovDerived ov `shouldBe` False

  describe "communitySlice" $ do
    it "walks a 1,200-member community in 3 pages of 500 with 1,200 distinct nodes" $ do
      let pages = walkCommunity lim pagingFixture 1 (Just 500)
          ids = concatMap (map slnId . cpNodes) pages
      length pages `shouldBe` 3
      map (length . cpNodes) pages `shouldBe` [500, 500, 200]
      Set.size (Set.fromList ids) `shouldBe` 1200
      all ((== 1200) . cpTotalMembers) pages `shouldBe` True
      cpNextCursor (last pages) `shouldBe` Nothing

    it "puts the hubs on the first page, degree-descending" $ do
      let p = ok $ communitySlice lim pagingFixture 1 (Just 500) Nothing
          firstIds = map slnId (take 5 (cpNodes p))
          degrees = map slnDegree (cpNodes p)
      sort firstIds `shouldBe` ["m0000", "m0001", "m0002", "m0003", "m0004"]
      degrees `shouldBe` reverse (sort degrees)

    it "serves every internal edge exactly once across the pages" $ do
      let pages = walkCommunity lim pagingFixture 1 (Just 500)
          served = concatMap cpEdges pages
          keys = [ (sleSource e, sleTarget e) | e <- served ]
          memberSet = Set.fromList pagingMembers
          internal = [ k | k@(s, t) <- Map.keys (gEdges (lrGraph pagingFixture))
                         , Set.member s memberSet, Set.member t memberSet ]
      length keys `shouldBe` Set.size (Set.fromList keys)
      sort keys `shouldBe` sort internal
      all ((== length internal) . cpTotalInternal) pages `shouldBe` True

    it "reports bridges by target community only" $ do
      let p = ok $ communitySlice lim pagingFixture 1 (Just 500) Nothing
          bs = cpBridges p
      sum (map brCount bs) `shouldBe` 4
      map brCommunity bs `shouldSatisfy` all (== Just 2)
      any (\n -> "o" `T.isPrefixOf` slnId n) (cpNodes p) `shouldBe` False

    it "caps the page size at the hard cap and states the effective size" $ do
      let small = lim { slMaxPageNodes = 100 }
          p = ok $ communitySlice small pagingFixture 1 (Just (10 ^ (9 :: Int))) Nothing
      length (cpNodes p) `shouldBe` 100
      psEffective (cpPageSize p) `shouldBe` 100
      psCapped (cpPageSize p) `shouldBe` True
      cpTotalMembers p `shouldBe` 1200
      cpNextCursor p `shouldSatisfy` (/= Nothing)

    it "ends the page at the member where the edge cap is reached and resumes there" $ do
      let small = lim { slMaxEdges = 10 }
          p = ok $ communitySlice small pagingFixture 1 (Just 500) Nothing
      length (cpEdges p) `shouldSatisfy` (<= 10)
      cpEdgesTruncated p `shouldBe` True
      length (cpNodes p) `shouldSatisfy` (< 500)
      cpNextCursor p `shouldSatisfy` (/= Nothing)

    it "serves every internal edge of a dense community under a small edge cap" $ do
      -- a 120-member clique: 7,140 internal edges, later members have up to
      -- 119 earlier neighbours, so caps of 500 and 50 force page cuts both
      -- between members and inside one member's edge list
      let members = [ T.pack ("k" ++ show i) | i <- [0 .. 119 :: Int] ]
          clique = [ sliceEdge a b | (i, a) <- zip [0 :: Int ..] members, b <- drop (i + 1) members ]
          g = buildGraph False (extractionFromLists (map (sliceNode (Just 7)) members) clique)
          lr = loadResultFrom g (Map.fromList [(7, members)])
          expected = sort (Map.keys (gEdges g))
      length expected `shouldBe` 7140
      mapM_ (\cap -> do
        let pages = walkCommunity lim { slMaxEdges = cap } lr 7 (Just 40)
            keys = [ (sleSource e, sleTarget e) | p <- pages, e <- cpEdges p ]
            ids = concatMap (map slnId . cpNodes) pages
        all ((<= cap) . length . cpEdges) pages `shouldBe` True
        length keys `shouldBe` Set.size (Set.fromList keys)
        sort keys `shouldBe` expected
        sort ids `shouldBe` sort members
        cpLoadedThrough (last pages) `shouldBe` 120) [500, 50]

    it "returns not-found for an unknown community" $
      communitySlice lim pagingFixture 99 Nothing Nothing
        `shouldBe` Left (SliceNotFound "community" ["99"])

  describe "neighborhoodSlice" $ do
    it "returns a depth-limited, capped neighbourhood with communities and depths" $ do
      let ns = ok $ neighborhoodSlice lim starFixture "h" (Just 2) (Just 200)
          ids = map (slnId . fst) (nsNodes ns)
      length ids `shouldBe` 91
      all ((== Just 1) . slnCommunity . fst) (nsNodes ns) `shouldBe` True
      maximum (map snd (nsNodes ns)) `shouldBe` 2
      nsTruncOut ns `shouldBe` False
      nsTruncIn ns `shouldBe` False
      nsBeyondDepth ns `shouldBe` False

    it "keeps only edges among returned nodes" $ do
      let ns = ok $ neighborhoodSlice lim starFixture "h" (Just 1) (Just 200)
          returned = Set.fromList (map (slnId . fst) (nsNodes ns))
      length (nsNodes ns) `shouldBe` 61
      all (\e -> Set.member (sleSource e) returned && Set.member (sleTarget e) returned) (nsEdges ns)
        `shouldBe` True
      length (nsEdges ns) `shouldBe` 60
      nsBeyondDepth ns `shouldBe` True

    it "flags truncation per direction when the node cap cuts the walk" $ do
      -- the hub plus its 30 outgoing spokes fill a cap of 31: only incoming
      -- neighbours are left out
      let ns = ok $ neighborhoodSlice lim starFixture "h" (Just 1) (Just 31)
      length (nsNodes ns) `shouldBe` 31
      nsTruncOut ns `shouldBe` False
      nsTruncIn ns `shouldBe` True
      let ns5 = ok $ neighborhoodSlice lim starFixture "h" (Just 1) (Just 5)
      nsTruncOut ns5 `shouldBe` True
      nsTruncIn ns5 `shouldBe` True

    it "clamps the depth and node cap to the hard limits" $ do
      let ns = ok $ neighborhoodSlice lim { slMaxDepth = 1, slMaxNeighborhoodNodes = 50 }
                       starFixture "h" (Just 9) (Just 10000)
      psEffective (nsDepth ns) `shouldBe` 1
      psCapped (nsDepth ns) `shouldBe` True
      length (nsNodes ns) `shouldBe` 50
      psCapped (nsNodeCap ns) `shouldBe` True

    it "returns not-found naming an unknown node" $
      neighborhoodSlice lim starFixture "ghost" Nothing Nothing
        `shouldBe` Left (SliceNotFound "node" ["ghost"])

-- | Unwrap a successful slice result (test helper).
ok :: Show e => Either e a -> a
ok = either (error . show) id
