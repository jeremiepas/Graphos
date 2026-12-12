-- | select-context-timing (context-selection-performance, issue #13).
--
-- Times context selection — complexity classification plus strategy
-- selection, the work @select_context@ does before formatting — on synthetic
-- graphs of 10k, 50k and 100k nodes (fixed seed), one query per complexity
-- class, with the recency boost on as the MCP server runs it. Optionally
-- times the same queries on a real @graph.json@ (@--graph FILE@).
--
-- Three arms per query: /before/ (the reference implementation, a verbatim
-- copy of the pre-change module kept for the equivalence tests), /after, per
-- call/ (the graph-taking entry point, which prepares a selection context
-- per call) and /after, prepared/ (a context prepared once per graph state,
-- as the MCP server runs it). The "same" column checks that all three return
-- identical results.
--
-- Graph loading and output formatting are outside the timed region. Each
-- run's result is forced (node ids, edges, communities, bridges) inside it.
--
-- Not built by @cabal build all@ / @cabal test@; run explicitly:
--
-- > devenv shell -- cabal bench select-context-timing
-- > devenv shell -- cabal bench select-context-timing --benchmark-options="--sizes 10000 --runs 21"
-- > devenv shell -- cabal bench select-context-timing --benchmark-options="--graph graphos-out/graph.json"
{-# OPTIONS_GHC -fno-full-laziness -fno-cse #-}
module Main (main) where

import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor)
import Data.List (sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import Data.Version (showVersion)
import qualified Data.Sequence as Seq
import qualified Data.Text as T
import Data.Text.Short (fromText)
import Data.Time (UTCTime (..), fromGregorian)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.Environment (getArgs)
import System.Info (arch, compilerName, compilerVersion, os)
import System.Mem (performGC)
import Text.Printf (printf)

import Graphos.Domain.Analysis (analyze)
import Graphos.Domain.Config.Temporal (defaultTemporalConfig)
import Graphos.Domain.Config.SemanticSearch (defaultSemanticSearchConfig)
import Graphos.Domain.Context (ContextBudget, QueryComplexity (..), SelectedContext (..), budgetForComplexity)
import Graphos.Domain.Graph (Graph, buildGraph, gAdjFwd, gEdges, gEmbeddings, gNodes)
import Graphos.Domain.Types
  ( Analysis, CommunityMap, Confidence (..), Edge (..), EdgeId (..), FileType (..), Node (..)
  , Relation (..), extractionFromLists )
import Graphos.Domain.Types.Node (setNodeExtraCapturedAt)
import Graphos.UseCase.Load (lrCohesion, lrCommunities, lrGraph, loadGraphFromFile)
import Graphos.UseCase.Port.LLMPort (cosineSimilarity)
import Graphos.UseCase.SelectContext
  ( Recency (..), SelectionContext, classifyComplexity, prepareSelection, selectContextBoundedAt
  , selectContextClassified )
import qualified Graphos.UseCase.SelectContextReference as Ref
import Graphos.UseCase.LiveGraph (nodeCommunityIndex)
import Graphos.UseCase.SemanticSearch (QueryEmbedding (..), SearchHit (..), SearchMode (..), SearchResult (..), semanticSearch)

-- ───────────────────────────────────────────────
-- Deterministic generator (splitmix64)
-- ───────────────────────────────────────────────

newtype Seed = Seed Word64

next64 :: Seed -> (Word64, Seed)
next64 (Seed s) =
  let s' = s + 0x9E3779B97F4A7C15
      z1 = (s' `xor` (s' `shiftR` 30)) * 0xBF58476D1CE4E5B9
      z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94D049BB133111EB
  in (z2 `xor` (z2 `shiftR` 31), Seed s')

-- | A uniform draw in @[0, n)@.
below :: Int -> Seed -> (Int, Seed)
below n s = let (w, s') = next64 s in (fromIntegral (w `mod` fromIntegral (max 1 n)), s')

-- | A uniform draw in @[0, 1)@.
unit :: Seed -> (Double, Seed)
unit s = let (w, s') = next64 s in (fromIntegral (w `shiftR` 11) / 9007199254740992, s')

-- ───────────────────────────────────────────────
-- Synthetic graph
-- ───────────────────────────────────────────────

vocabulary :: V.Vector T.Text
vocabulary = V.fromList
  [ "parse", "token", "render", "graph", "score", "cache", "index", "query", "build", "load"
  , "store", "fetch", "merge", "split", "trace", "check", "emit", "route", "frame", "layer"
  , "model", "view", "state", "event", "queue", "batch", "shard", "stream", "codec", "hash"
  , "lexer", "visit", "walk", "fold", "scan", "plan", "solve", "rank", "label", "group" ]

-- | Rare words planted on a fixed number of nodes so that every complexity
-- class has a query: (word, number of nodes carrying it).
markers :: [(T.Text, Int)]
markers = [("zephyrine", 1), ("quasarite", 8), ("nebulite", 6), ("pulsarite", 6)]

communitySize :: Int
communitySize = 100

mkNode :: Int -> T.Text -> Node
mkNode i label = Node
  { nodeId = nodeIdOf i, nodeLabel = fromText label, nodeFileType = CodeFile
  , nodeSourceFile = fromText (T.pack ("src/m" ++ show (i `div` communitySize) ++ ".hs"))
  , nodeSource = Nothing, nodeLineStart = Nothing, nodeLineEnd = Nothing
  , nodeCommunityId = Nothing, nodeDegree = Nothing, nodeIsBridge = Nothing
  , nodeExtra = Nothing, nodeKind = Nothing, nodeSignature = Nothing, nodePresentBits = 0 }

nodeIdOf :: Int -> T.Text
nodeIdOf i = T.pack ('n' : show i)

mkEdge :: Double -> Int -> Int -> Edge
mkEdge conf s t = Edge
  { edgeId = EdgeId (nodeIdOf s <> "->" <> nodeIdOf t), edgeSource = nodeIdOf s
  , edgeTarget = nodeIdOf t, edgeRelation = Calls, edgeConfidence = Confidence conf
  , edgeWeight = 1.0, edgeExtra = Nothing }

-- | An undirected graph of @n@ nodes in communities of 'communitySize':
-- every node links to three earlier nodes, 80% inside its community and 20%
-- to the endpoint of a random earlier edge (preferential attachment, so the
-- degree distribution is heavy-tailed and the graph connected). 1% of the
-- nodes carry a capture timestamp, so the recency boost has dated nodes to
-- weigh.
syntheticGraph :: Int -> (Graph, CommunityMap)
syntheticGraph n =
  let (labels, s1) = genLabels n (Seed 0x5EED)
      (edges, _) = genEdges n s1
      dated i nd | i `mod` 100 == 7 = setNodeExtraCapturedAt (stamp i) nd
                 | otherwise = nd
      stamp i = T.pack ("2026-" ++ pad (1 + i `mod` 12) ++ "-" ++ pad (1 + i `mod` 28) ++ "T12:00:00Z")
      pad k = (if k < 10 then "0" else "") ++ show k
      nodes = [ dated i (mkNode i l) | (i, l) <- zip [0 ..] labels ]
      g = buildGraph False (extractionFromLists nodes edges)
      comms = Map.fromListWith (flip (++))
                [ (1 + i `div` communitySize, [nodeIdOf i]) | i <- [0 .. n - 1] ]
  in (g, comms)

genLabels :: Int -> Seed -> ([T.Text], Seed)
genLabels n s0 =
  let planted = Map.fromList
        [ (i, w) | (k, (w, cnt)) <- zip [0 :: Int ..] markers
                 , j <- [0 .. cnt - 1]
                 , let i = (k * 7919 + j * (n `div` max 1 cnt) + 13) `mod` n ]
      go i s acc
        | i >= n = (reverse acc, s)
        | otherwise =
            let (a, s') = below (V.length vocabulary) s
                (b, s'') = below (V.length vocabulary) s'
                base = vocabulary V.! a <> T.toTitle (vocabulary V.! b) <> "_" <> T.pack (show i)
                label = maybe base (\w -> base <> "_" <> w) (Map.lookup i planted)
            in go (i + 1) s'' (label : acc)
  in go 0 s0 []

genEdges :: Int -> Seed -> ([Edge], Seed)
genEdges n s0 = go 1 s0 [] Seq.empty
  where
    go i s acc ends
      | i >= n = (acc, s)
      | otherwise =
          let (es, ends', s') = linksOf i s ends
          in go (i + 1) s' (es ++ acc) ends'
    linksOf i s ends =
      foldl' (\(es, en, st) _ ->
                let (r, st1) = unit st
                    (c, st2) = unit st1
                    blockStart = (i `div` communitySize) * communitySize
                    (t, st3)
                      | r < 0.8 && i > blockStart = let (k, x) = below (i - blockStart) st2 in (blockStart + k, x)
                      | Seq.null en = below i st2
                      | otherwise = let (k, x) = below (Seq.length en) st2 in (Seq.index en k, x)
                    e = mkEdge (0.5 + c / 2) i t
                in if t == i then (es, en, st3) else (e : es, en Seq.|> i Seq.|> t, st3))
             ([], ends, s) [1 .. 3 :: Int]

-- ───────────────────────────────────────────────
-- Timing
-- ───────────────────────────────────────────────

-- | Force a selection: node ids, edge ids, community keys, bridges, gods.
fingerprint :: (SelectedContext, Int) -> Int
fingerprint (sc, omitted) =
  omitted
  + sum [ T.length nid | (nid, _) <- scNodes sc ]
  + sum [ T.length (edgeSource e) + T.length (edgeTarget e) | e <- scEdges sc ]
  + Map.size (scCommunities sc) + Map.size (scCommunityLabels sc)
  + sum (map T.length (scBridgeNodes sc)) + length (scGodNodes sc)
  + round (scMatchScore sc)

timeMs :: IO a -> IO (a, Double)
timeMs act = do
  performGC
  t0 <- getMonotonicTimeNSec
  x <- act
  t1 <- getMonotonicTimeNSec
  pure (x, fromIntegral (t1 - t0) / 1e6)

median :: [Double] -> Double
median xs = let ys = sort xs; k = length ys in
  if even k then (ys !! (k `div` 2 - 1) + ys !! (k `div` 2)) / 2 else ys !! (k `div` 2)

-- | Median and best of @runs@ timed runs after two warm-up runs. The action
-- takes the run number and must build its result inside the call (the
-- module is compiled with -fno-full-laziness so nothing is shared between
-- runs).
measure :: Int -> (Int -> IO Int) -> IO (Double, Double, Int)
measure runs act = do
  _ <- act (-1)
  _ <- act 0
  samples <- mapM (timeMs . act) [1 .. runs]
  let ts = map snd samples
  pure (median ts, minimum ts, sum (map fst samples))

-- | The reference time of the recency boost (fixed, so runs are reproducible).
refTime :: UTCTime
refTime = UTCTime (fromGregorian 2026 12 1) 0

-- | The MCP server's default per-call node cap (mcp.maxRequestNodes).
requestCap :: Int
requestCap = 5000

-- | One way of running a query: classify it, then select under the budget
-- of its class (the work @select_context@ does before formatting).
type Selector = T.Text -> (QueryComplexity, (SelectedContext, Int))

recency :: Recency
recency = RecencyAt defaultTemporalConfig refTime

-- | Before this change: the reference implementation (a verbatim copy of the
-- pre-change module, tests/Graphos/UseCase/SelectContextReference.hs).
selectReference :: Graph -> CommunityMap -> Analysis -> Selector
selectReference g comms analysis q =
  let c = Ref.classifyComplexity q g
      budget = budgetForComplexity c 3000 :: ContextBudget
  in (c, Ref.selectContextBoundedAt recency requestCap False g comms analysis q budget)

-- | After, through the graph-taking entry points (a context prepared per call).
selectPerCall :: Graph -> CommunityMap -> Analysis -> Selector
selectPerCall g comms analysis q =
  let c = classifyComplexity q g
      budget = budgetForComplexity c 3000 :: ContextBudget
  in (c, selectContextBoundedAt recency requestCap False g comms analysis q budget)

-- | The prepared entry point the MCP server uses: the 'SelectionContext' is
-- built once per state change, each call classifies and selects from it.
selectPrepared :: SelectionContext -> Selector
selectPrepared sctx q =
  selectContextClassified recency requestCap False sctx q (`budgetForComplexity` 3000)

syntheticQueries :: [(QueryComplexity, T.Text)]
syntheticQueries =
  [ (Focused, "zephyrine")
  , (ModuleLevel, "quasarite")
  , (CrossModule, "nebulite pulsarite")
  , (Architectural, "how does the architecture work")
  , (Exploratory, "parse token")
  ]

realQueries :: [T.Text]
realQueries =
  [ "selectContext", "parse cypher query", "relevanceScore budget"
  , "how does the query pipeline work", "graph community analysis" ]

data Options = Options
  { optSizes :: [Int], optRuns :: Int, optGraph :: Maybe FilePath, optReference :: Bool
  , optEmbedding :: Bool }

parseOptions :: [String] -> Options
parseOptions = go (Options [10000, 50000, 100000] 11 Nothing True True)
  where
    go o ("--sizes" : rest) = let (ns, rest') = span (all (`elem` ['0' .. '9'])) rest
                              in go o { optSizes = map read ns } rest'
    go o ("--runs" : k : rest) = go o { optRuns = read k } rest
    go o ("--graph" : f : rest) = go o { optGraph = Just f } rest
    go o ("--no-reference" : rest) = go o { optReference = False } rest
    go o ("--no-embedding" : rest) = go o { optEmbedding = False } rest
    go o (_ : rest) = go o rest
    go o [] = o

main :: IO ()
main = do
  opts <- parseOptions <$> getArgs
  printf "select-context-timing — %s-%s, %s %s, %d runs (median / best, ms)\n"
    os arch compilerName (showVersion compilerVersion) (optRuns opts)
  forM_ (optSizes opts) $ \n -> do
    let (g, comms) = syntheticGraph n
    (_, tBuild) <- timeMs (evaluate (Map.size (gNodes g) + Map.size (gEdges g) + Map.size (gAdjFwd g)))
    (analysis, tAnalysis) <- timeMs (let a = analyze g comms Map.empty in evaluate (length (show a)) >> pure a)
    printf "\n== synthetic graph: %d nodes, %d edges, %d communities (build %.0f ms, analysis %.0f ms)\n"
      (Map.size (gNodes g)) (Map.size (gEdges g)) (Map.size comms) tBuild tAnalysis
    runQueries opts g comms analysis [ (Just c, q) | (c, q) <- syntheticQueries ]
    when (optEmbedding opts) $ do
      embeddingTiming (optRuns opts) n
      semanticSearchTiming (optRuns opts) g comms
  case optGraph opts of
    Nothing -> pure ()
    Just path -> do
      loaded <- loadGraphFromFile path
      case loaded of
        Left err -> printf "cannot load %s: %s\n" path (T.unpack err)
        Right lr -> do
          let g = lrGraph lr
              comms = lrCommunities lr
              analysis = analyze g comms (lrCohesion lr)
          _ <- evaluate (length (show analysis))
          printf "\n== %s: %d nodes, %d edges, %d communities\n" path
            (Map.size (gNodes g)) (Map.size (gEdges g)) (Map.size comms)
          runQueries opts g comms analysis [ (Nothing, q) | q <- realQueries ]

runQueries :: Options -> Graph -> CommunityMap -> Analysis -> [(Maybe QueryComplexity, T.Text)] -> IO ()
runQueries opts g comms analysis queries = do
  -- A fresh context pays for its lazily built structures on first use: time
  -- one first call per query, so every structure any strategy reads is built.
  (sctx, tPrep) <- timeMs (let s = prepareSelection g comms analysis
                           in evaluate (sum [ fingerprint (snd (selectPrepared s q)) | (_, q) <- queries ]) >> pure s)
  printf "   prepare (once per state change: first call of each query on a fresh context): %.1f ms\n" tPrep
  printf "   %-14s %-36s %6s %18s %18s %18s %s\n" ("class" :: String) ("query" :: String) ("nodes" :: String)
    ("before (reference)" :: String) ("after, per call" :: String) ("after, prepared" :: String)
    ("same" :: String)
  forM_ queries $ \(expected, q) -> do
    let (cP, rP) = selectPrepared sctx q
        timed sel = measure (optRuns opts) (\_ -> evaluate (fingerprint (snd (sel q))))
    (medP, bestP, _) <- timed (selectPrepared sctx)
    (medC, bestC, _) <- timed (selectPerCall g comms analysis)
    before <- if optReference opts
      then do
        (medR, bestR, _) <- timed (selectReference g comms analysis)
        pure (Just (medR, bestR, selectReference g comms analysis q == (cP, rP)
                                 && selectPerCall g comms analysis q == (cP, rP)))
      else pure Nothing
    let classMark = case expected of
          Just c | c /= cP -> " (expected " ++ show c ++ ")"
          _ -> ""
    printf "   %-14s %-36s %6d %18s %18s %18s %s%s\n" (show cP) (show q) (length (scNodes (fst rP)))
      (maybe "-" (\(m, b, _) -> fmt m b) before :: String) (fmt medC bestC) (fmt medP bestP)
      (maybe "-" (\(_, _, same) -> if same then "yes" else "NO") before :: String) classMark
  where
    fmt :: Double -> Double -> String
    fmt m b = printf "%8.2f / %7.2f" m b

-- | Brute-force embedding ranking (semantic-node-search D4 trigger): cosine
-- of a 768-dimension query vector against every node vector, top 10.
embeddingTiming :: Int -> Int -> IO ()
embeddingTiming runs n = do
  let dim = 768
      vecs = V.generate n (\i -> VU.generate dim (\j -> fst (unit (Seed (fromIntegral (i * dim + j)))) - 0.5))
      query = VU.generate dim (\j -> fst (unit (Seed (fromIntegral (n * dim + j)))) - 0.5)
  _ <- evaluate (V.foldl' (\acc v -> acc + VU.sum v) 0 vecs)
  let rankTop k =
        let q' = VU.map (+ fromIntegral k * 1e-12) query
        in take 10 (sortOn (Down . snd) [ (i, cosineSimilarity q' v) | (i, v) <- zip [0 :: Int ..] (V.toList vecs) ])
  (med, best, _) <- measure runs (\k -> evaluate (sum (map fst (rankTop k))))
  printf "   brute-force embedding ranking (%d x %d, top 10): %.1f / %.1f ms\n" n dim med best

-- | The @search_semantic@ ranking (semantic-node-search, task 4.1): hybrid
-- mode over the synthetic graph with a 768-dimension vector on every node,
-- the query vector given (the embedding request is outside the timed
-- region), ten results. Text mode on the same graph for comparison.
semanticSearchTiming :: Int -> Graph -> CommunityMap -> IO ()
semanticSearchTiming runs g0 comms = do
  let dim = 768
      ids = Map.keys (gNodes g0)
      n = length ids
      vecs = Map.fromList
        [ (nid, VU.generate dim (\j -> fst (unit (Seed (fromIntegral (i * dim + j)))) - 0.5))
        | (i, nid) <- zip [0 :: Int ..] ids ]
      g = g0 { gEmbeddings = Just vecs }
      nodeComm = nodeCommunityIndex comms
      query = VU.generate dim (\j -> fst (unit (Seed (fromIntegral (n * dim + j)))) - 0.5)
      search mode k =
        let q' = VU.map (+ fromIntegral k * 1e-12) query
            r = semanticSearch defaultSemanticSearchConfig nodeComm g mode (QueryVector q')
                  "how does the parse token cache work" 10
        in length (show (srModeUsed r)) + sum [ T.length (nodeId (shNode h)) + round (shScore h * 1000) | h <- srHits r ]
  _ <- evaluate (Map.foldl' (\acc v -> acc + VU.sum v) 0 vecs + fromIntegral (Map.size nodeComm))
  (medH, bestH, _) <- measure runs (\k -> evaluate (search HybridMode k))
  (medT, bestT, _) <- measure runs (\k -> evaluate (search TextMode k))
  printf "   search_semantic ranking (%d x %d, top 10): hybrid %.1f / %.1f ms, text %.1f / %.1f ms\n"
    n dim medH bestH medT bestT
