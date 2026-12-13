{-# LANGUAGE BangPatterns #-}
-- The measurement loops must run every time they are called: no floating or
-- sharing of a closed loop expression between examples.
{-# OPTIONS_GHC -fno-full-laziness -fno-cse #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Parity of the linked Lean critique library with the Haskell reference
-- (AVI-1677: 5.3, 6.1, 6.2, V.2c, V.3).
--
-- Compiled only with @-flean-critique@, against the release pinned in
-- @scripts/lean-critique/pin.env@. Run it with
-- @devenv shell -- scripts/lean-critique/test.sh@.
--
-- Measurements (allocation, resident memory, timings) are printed for the
-- record; the assertions only fail on a leak or a parity break, never on
-- machine speed.
module Graphos.Infrastructure.Critique.LeanParitySpec (spec) where

import Control.Exception (evaluate)
import Control.Monad (forM_, unless, when)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Text.Short (toText)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import Data.Word (Word8, Word64)
import GHC.Stats (GCDetails(..), RTSStats(..), getRTSStats, getRTSStatsEnabled)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Mem (performMajorGC)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck

import Graphos.CritiqueFixtures
import Graphos.Domain.Analysis (analyze, analyzeWith, surpriseInputs, surpriseScore, surprisingConnectionsWith)
import Graphos.Domain.Critique
import Graphos.Domain.Graph (gEdges, gNodes)
import Graphos.Domain.Types
import Graphos.Infrastructure.Critique.Backend
  ( leanCritiqueAdapterAbi, linkedLeanCritique, pinnedLeanCritiqueSemver
  , selectCritiqueBackend )
import Graphos.Infrastructure.Critique.Lean
import Graphos.UseCase.Load (LoadResult(..), loadGraphFromFile)

spec :: Spec
spec = describe "Lean critique parity (graphos-lean-critique, AVI-1677)" $ do
  describe "version checks" $ do
    it "the linked library is available" $
      leanCritiqueAvailable `shouldBe` True

    it "library ABI = header ABI = adapter ABI (0)" $ do
      lib <- leanCritiqueAbiVersion
      (lib, leanCritiqueHeaderAbiVersion) `shouldBe` (leanCritiqueAdapterAbi, leanCritiqueAdapterAbi)
      cfg <- leanCritiqueConfig
      cfg `shouldBe` (True, leanCritiqueAdapterAbi)

    it "library SemVer = header SemVer = pinned release (0.2.1)" $ do
      lib <- leanCritiqueSemver
      (lib, leanCritiqueHeaderSemver) `shouldBe` (pinnedLeanCritiqueSemver, pinnedLeanCritiqueSemver)

  describe "score parity over the C ABI domain" $ do
    it "matches the ABI model on every confidence byte x 8 flag values^3 (131072 calls)" $ do
      let flags = [0, 1, 2, 3, 127, 128, 254, 255] :: [Word8]
          bad = [ x | c <- [minBound .. maxBound], f <- flags, m <- flags, i <- flags
                    , let x = SurpriseInputs c f m i
                    , leanSurpriseScore c f m i /= abiV0ReferenceScore x ]
      take 5 bad `shouldBe` []

    prop "matches the ABI model on arbitrary uint8 arguments" $
      withMaxSuccess 100000 $ \c f m i ->
        leanSurpriseScore c f m i === abiV0ReferenceScore (SurpriseInputs c f m i)

    prop "encoded edges: Lean = reference surpriseScore" $
      withMaxSuccess 50000 $ forAll genScoringCase $ \sc ->
        fromIntegral (scoreSurpriseInputs leanSurpriseScorer (caseInputs sc)) === referenceCaseScore sc

    it "keeps the frozen fixtures 6 / 10 / 1" $
      [leanSurpriseScore 0 1 1 0, leanSurpriseScore 0 1 1 1, leanSurpriseScore 9 0 0 0]
        `shouldBe` [6, 10, 1]

  describe "golden fixtures (written by the Haskell reference)" $ do
    it "surprise-score-abi-v0.tsv" $
      goldenCheckOnly "surprise-score-abi-v0.tsv"
        (renderScoreTable (scoreSurpriseInputs leanSurpriseScorer))

    forM_ critiqueFixtures $ \fx -> do
      it (cfName fx ++ ".txt: edge scores and ranked surprises") $
        goldenCheckOnly (cfName fx ++ ".txt") (renderFixture (AbiScoring leanSurpriseScorer) fx)

      it (cfName fx ++ ": analyzeWith Lean renders the same Analysis as analyze") $
        show (analyzeWith (AbiScoring leanSurpriseScorer) (cfGraph fx) (cfCommunities fx) mempty)
          `shouldBe` show (analyze (cfGraph fx) (cfCommunities fx) mempty)

    it "real graphs from GRAPHOS_LEAN_PARITY_GRAPHS (skipped when unset)" $ do
      paths <- maybe [] (splitOn ':') <$> lookupEnv "GRAPHOS_LEAN_PARITY_GRAPHS"
      when (null paths) $ pendingWith "set GRAPHOS_LEAN_PARITY_GRAPHS=<graph.json>[:...]"
      forM_ paths realGraphParity

  describe "backend selection (rollout)" $ do
    it "auto selects Lean in a lean-critique build" $
      withBackendEnv Nothing $ do
        sel <- selectCritiqueBackend
        (cbsBackend sel, cbsWarnings sel) `shouldBe` (LeanBackend, [])

    it "GRAPHOS_CRITIQUE_BACKEND=haskell falls back to the reference" $
      withBackendEnv (Just "haskell") $
        (cbsBackend <$> selectCritiqueBackend) `shouldReturn` HaskellBackend

    it "an unknown value warns and behaves as auto" $
      withBackendEnv (Just "rust") $ do
        sel <- selectCritiqueBackend
        cbsBackend sel `shouldBe` LeanBackend
        length (cbsWarnings sel) `shouldBe` 1

    it "an ABI mismatch reported by the linked library falls back to Haskell" $ do
      Just linked <- linkedLeanCritique
      let sel = decideCritiqueBackend leanCritiqueAdapterAbi
                  (Just linked { llcLibraryAbi = llcLibraryAbi linked + 1 }) RequestLean
      cbsBackend sel `shouldBe` HaskellBackend
      T.unpack (cbsReason sel) `shouldStartWith` "fallback"

  describe "memory and performance (6.2)" $ do
    it "scoring allocates no Haskell heap per call and does not grow the RSS" $ do
      statsOn <- getRTSStatsEnabled
      unless statsOn $ pendingWith "run with +RTS -T (scripts/lean-critique/test.sh does)"
      let calls = 20000000 :: Int
      _ <- evaluate (leanLoop 0 1000)
      performMajorGC
      rss0 <- residentKiB
      a0 <- allocated
      s1 <- evaluate (leanLoop 1 calls)
      a1 <- allocated
      performMajorGC
      rss1 <- residentKiB
      s2 <- evaluate (leanLoop 2 calls)
      performMajorGC
      rss2 <- residentKiB
      live <- gcdetails_live_bytes . gc <$> getRTSStats
      let perCall = fromIntegral (a1 - a0) / fromIntegral calls :: Double
      report [ "leak check: 2 runs x " ++ show calls ++ " calls (sums " ++ show s1 ++ ", " ++ show s2 ++ ")"
             , "  allocated per call: " ++ show perCall ++ " bytes"
             , "  RSS KiB: before " ++ show rss0 ++ ", after run 1 " ++ show rss1
                 ++ ", after run 2 " ++ show rss2
             , "  live heap after GC: " ++ show live ++ " bytes" ]
      (s1, s2) `shouldBe` (modelLoop 1 calls, modelLoop 2 calls)
      perCall `shouldSatisfy` (< 1)
      (rss2 - rss1) `shouldSatisfy` (< 1024)

    it "times Lean against the reference on the golden fixtures (report only)" $ do
      let rounds = 200 :: Int
          fxs = critiqueFixtures
      tRef <- timeIt $ evaluate (sum [ length (show (surprisingConnectionsWith ReferenceScoring (cfGraph fx) (cfCommunities fx) 25)) | _ <- [1 .. rounds], fx <- fxs ])
      tLean <- timeIt $ evaluate (sum [ length (show (surprisingConnectionsWith (AbiScoring leanSurpriseScorer) (cfGraph fx) (cfCommunities fx) 25)) | _ <- [1 .. rounds], fx <- fxs ])
      let calls = 20000000 :: Int
      tCallLean <- timeIt $ evaluate (leanLoop 3 calls)
      tCallModel <- timeIt $ evaluate (modelLoop 4 calls)
      report [ "timing: surprisingConnections x" ++ show rounds ++ " over " ++ show (length fxs) ++ " fixtures"
             , "  reference " ++ ms tRef ++ ", Lean " ++ ms tLean
             , "  scalar score, " ++ show calls ++ " calls: Lean FFI " ++ ms tCallLean
                 ++ " (" ++ ns tCallLean calls ++ "/call), Haskell ABI model " ++ ms tCallModel
                 ++ " (" ++ ns tCallModel calls ++ "/call)" ]
      tLean `shouldSatisfy` (>= 0)
  where
    withBackendEnv v act = do
      old <- lookupEnv critiqueBackendEnvVar
      maybe (unsetEnv critiqueBackendEnvVar) (setEnv critiqueBackendEnvVar) v
      r <- act
      maybe (unsetEnv critiqueBackendEnvVar) (setEnv critiqueBackendEnvVar) old
      pure r
    allocated = allocated_bytes <$> getRTSStats
    report = mapM_ (putStrLn . ("      " ++))
    ms t = show (round (t * 1000) :: Int) ++ " ms"
    ns t n = show (round (t * 1e9 / fromIntegral n) :: Int) ++ " ns"

-- | Strict loop over the Lean scorer, cycling through the uint8 domain from
-- a per-run offset so no call can be hoisted or shared across runs.
{-# NOINLINE leanLoop #-}
leanLoop :: Word64 -> Int -> Word64
leanLoop offset n = scoreLoop leanSurpriseScore offset n

-- | The same loop over the Haskell ABI model (expected sums, timing baseline).
{-# NOINLINE modelLoop #-}
modelLoop :: Word64 -> Int -> Word64
modelLoop offset n = scoreLoop (\c f m i -> abiV0ReferenceScore (SurpriseInputs c f m i)) offset n

scoreLoop :: (Word8 -> Word8 -> Word8 -> Word8 -> Word64) -> Word64 -> Int -> Word64
scoreLoop score offset n = go 0 0
  where
    go !i !acc
      | i >= n = acc
      | otherwise =
          let w = fromIntegral i * 7919 + offset :: Word64
          in go (i + 1) (acc + score (fromIntegral w) (fromIntegral (w `div` 256))
                                     (fromIntegral (w `div` 65536)) (fromIntegral (w `div` 3)))
{-# INLINE scoreLoop #-}

-- | Every edge of a real graph scored by both backends, then the ranked
-- surprises at a large top-N.
realGraphParity :: FilePath -> Expectation
realGraphParity path = do
  loaded <- loadGraphFromFile path
  lr <- either (\e -> fail ("cannot load " ++ path ++ ": " ++ T.unpack e)) pure loaded
  let g = lrGraph lr
      comm = lrCommunities lr
      nodeComm = Map.fromList [ (n, c) | (c, ns) <- Map.toList comm, n <- ns ]
      src n = maybe "" (toText . nodeSourceFile) (Map.lookup n (gNodes g))
      scored = [ ( fst (surpriseScore g e nodeComm (src u) (src v) u v)
                 , fromIntegral (scoreSurpriseInputs leanSurpriseScorer (surpriseInputs e nodeComm (src u) (src v) u v)) )
               | ((u, v), e) <- Map.toList (gEdges g) ]
      mismatches = length (filter (uncurry (/=)) scored)
      histogram = Map.toList (Map.fromListWith (+) [ (s, 1 :: Int) | (s, _) <- scored ])
  t0 <- getCurrentTime
  ref <- evaluate (forceList (surprisingConnectionsWith ReferenceScoring g comm 1000))
  t1 <- getCurrentTime
  lean <- evaluate (forceList (surprisingConnectionsWith (AbiScoring leanSurpriseScorer) g comm 1000))
  t2 <- getCurrentTime
  mapM_ (putStrLn . ("      " ++))
    [ path ++ ": " ++ show (Map.size (gNodes g)) ++ " nodes, " ++ show (length scored) ++ " edges scored, "
        ++ show mismatches ++ " score mismatches"
    , "  score histogram " ++ show histogram
    , "  surprises (top 1000): " ++ show (length ref) ++ " rows, reference "
        ++ show (diffUTCTime t1 t0) ++ ", Lean " ++ show (diffUTCTime t2 t1) ]
  mismatches `shouldBe` 0
  show lean `shouldBe` show ref
  where
    forceList xs = length (show xs) `seq` xs

splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
  (a, []) -> [a | not (null a)]
  (a, _ : rest) -> [a | not (null a)] ++ splitOn c rest

residentKiB :: IO Int
residentKiB = do
  status <- readFile "/proc/self/status"
  let field = [ w | l <- lines status, "VmRSS:" : w : _ <- [words l] ]
  _ <- evaluate (length status)
  pure (case field of (w : _) -> read w; [] -> 0)

timeIt :: IO a -> IO Double
timeIt act = do
  t0 <- getCurrentTime
  _ <- act
  t1 <- getCurrentTime
  pure (realToFrac (diffUTCTime t1 t0))
