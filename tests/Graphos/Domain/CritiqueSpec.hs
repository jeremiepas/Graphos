{-# LANGUAGE OverloadedStrings #-}
-- | Critique scoring contract (AVI-1677) in the default, Lean-free build:
-- the ABI v0 encoding against the Haskell reference 'surpriseScore', the
-- golden fixtures the Lean library must reproduce, backend selection and
-- fallback, and the release pin. The library-backed half of the parity lives
-- in the @graphos-lean-parity@ suite (@-flean-critique@).
module Graphos.Domain.CritiqueSpec (spec) where

import Data.List (isPrefixOf)
import qualified Data.Text as T
import Data.Word (Word8)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck

import Graphos.CritiqueFixtures
import Graphos.Domain.Critique
import Graphos.Infrastructure.Critique.Backend
  ( leanCritiqueAdapterAbi, leanCritiqueLinked, linkedLeanCritique
  , pinnedLeanCritiqueSemver, pinnedLeanCritiqueVersion )

spec :: Spec
spec = describe "Critique scoring contract (AVI-1677)" $ do
  describe "confidenceX10" $ do
    it "buckets exactly like the reference comparisons, boundaries included" $
      -- Compare the bucket lists only: NaN is in the inputs and NaN /= NaN.
      map (bucket . confidenceX10) boundaryConfidences
        `shouldBe` map refBucket boundaryConfidences

    it "encodes NaN in the reference's 'otherwise' bucket" $
      confidenceX10 (0 / 0) `shouldBe` 10

    it "is floor (c * 10) clamped to 0..10 on the decimal grid" $
      [ confidenceX10 (fromIntegral k / 100) | k <- [0 .. 120 :: Int] ]
        `shouldBe` [ fromIntegral (min 10 (k `div` 10)) | k <- [0 .. 120 :: Int] ]

    prop "agrees with the reference buckets on any double" $ withMaxSuccess 20000 $ \c ->
      bucket (confidenceX10 c) === refBucket c

  describe "ABI v0 model" $ do
    prop "encoding + ABI model = reference surpriseScore" $
      withMaxSuccess 20000 $ forAll genScoringCase $ \sc ->
        fromIntegral (abiV0ReferenceScore (caseInputs sc)) === referenceCaseScore sc

    prop "is total over the uint8 domain, bounded by 10, normalisation-invariant" $
      \c f m i -> let x = SurpriseInputs c f m i
                  in abiV0ReferenceScore x <= 10
                     .&&. abiV0ReferenceScore x === abiV0ReferenceScore (normaliseSurpriseInputs x)

    it "covers 88 normalised inputs whose reference edges round-trip" $ do
      length abiV0Domain `shouldBe` 88
      [ snd (referenceScoreOfInputs x) | x <- abiV0Domain ] `shouldBe` abiV0Domain

    it "keeps the frozen fixtures 6 / 10 / 1" $
      map (abiV0ReferenceScore . (\(c, f, m, i) -> SurpriseInputs c f m i))
          [(0, 1, 1, 0), (0, 1, 1, 1), (9, 0, 0, 0)]
        `shouldBe` [6, 10, 1]

  describe "golden fixtures (reference writes, every backend reproduces)" $ do
    it "surprise-score-abi-v0.tsv: Haskell reference over the normalised domain" $
      goldenAcceptable "surprise-score-abi-v0.tsv"
        (renderScoreTable (fst . referenceScoreOfInputs))

    it "surprise-score-abi-v0.tsv: the ABI model agrees" $
      goldenCheckOnly "surprise-score-abi-v0.tsv" (renderScoreTable abiV0ReferenceScore)

    mapM_ (\fx -> do
      it (cfName fx ++ ".txt: Haskell reference") $
        goldenAcceptable (cfName fx ++ ".txt") (renderFixture ReferenceScoring fx)
      it (cfName fx ++ ".txt: ABI scoring path (model scorer) agrees") $
        goldenCheckOnly (cfName fx ++ ".txt") (renderFixture (AbiScoring abiModelScorer) fx))
      critiqueFixtures

  describe "backend selection" $ do
    let fakeLinked = LinkedLeanCritique
          { llcHeaderAbi = 0, llcLibraryAbi = 0
          , llcHeaderSemver = 201, llcLibrarySemver = 201, llcPinnedSemver = 201
          , llcScorer = abiModelScorer }
        decide = decideCritiqueBackend 0
        backend = cbsBackend

    it "reports a linked library exactly when built with lean-critique" $ do
      linked <- linkedLeanCritique
      maybe False (const True) linked `shouldBe` leanCritiqueLinked

    it "without the library every request serves the Haskell reference" $
      [ backend (decide Nothing r) | r <- [minBound .. maxBound] ]
        `shouldBe` [HaskellBackend, HaskellBackend, HaskellBackend]

    it "an explicit lean request without the library is a logged fallback" $
      T.unpack (cbsReason (decide Nothing RequestLean)) `shouldSatisfy` ("fallback" `isPrefixOf`)

    it "auto and lean select Lean when a compatible library is linked" $
      map (backend . decide (Just fakeLinked)) [RequestAuto, RequestLean]
        `shouldBe` [LeanBackend, LeanBackend]

    it "haskell is a kill switch even when Lean is linked" $
      backend (decide (Just fakeLinked) RequestHaskell) `shouldBe` HaskellBackend

    it "an ABI mismatch (library or header) falls back to Haskell" $ do
      let viaLib = decide (Just fakeLinked { llcLibraryAbi = 1 }) RequestLean
          viaHdr = decide (Just fakeLinked { llcHeaderAbi = 1 }) RequestAuto
      map backend [viaLib, viaHdr] `shouldBe` [HaskellBackend, HaskellBackend]
      map (T.unpack . cbsReason) [viaLib, viaHdr] `shouldSatisfy` all ("fallback" `isPrefixOf`)

    it "a release-version drift keeps Lean and warns" $ do
      let sel = decide (Just fakeLinked { llcLibrarySemver = 202 }) RequestAuto
      backend sel `shouldBe` LeanBackend
      length (cbsWarnings sel) `shouldBe` 2

    it "an invalid setting falls back to Haskell even when Lean is linked" $ do
      let sel = decideCritiqueBackendFromSetting 0 (Just fakeLinked) (Just "rust")
      backend sel `shouldBe` HaskellBackend
      T.unpack (cbsReason sel) `shouldSatisfy` ("fallback" `isPrefixOf`)

    it "parses the configuration values" $ do
      map (parseCritiqueBackendRequest . Just) ["", "auto", " Lean ", "HASKELL"]
        `shouldBe` map Right [RequestAuto, RequestAuto, RequestLean, RequestHaskell]
      parseCritiqueBackendRequest Nothing `shouldBe` Right RequestAuto
      either (const True) (const False) (parseCritiqueBackendRequest (Just "rust")) `shouldBe` True

  describe "release pin (scripts/lean-critique/pin.env)" $
    it "matches the adapter's pinned version, packed SemVer and ABI" $ do
      pin <- readPin
      lookup "LEAN_CRITIQUE_VERSION" pin `shouldBe` Just (T.unpack pinnedLeanCritiqueVersion)
      lookup "LEAN_CRITIQUE_TAG" pin `shouldBe` Just ("v" ++ T.unpack pinnedLeanCritiqueVersion)
      lookup "LEAN_CRITIQUE_SEMVER" pin `shouldBe` Just (show pinnedLeanCritiqueSemver)
      lookup "LEAN_CRITIQUE_ABI" pin `shouldBe` Just (show leanCritiqueAdapterAbi)
      packedSemverText pinnedLeanCritiqueSemver `shouldBe` pinnedLeanCritiqueVersion
      [ k | (k, v) <- pin, "_SHA256" `T.isSuffixOf` T.pack k, length v /= 64 ] `shouldBe` []
  where
    bucket :: Word8 -> Int
    bucket x | x < 3 = 3
             | x < 8 = 2
             | otherwise = 1
    refBucket :: Double -> Int
    refBucket c = if c < 0.3 then 3 else if c < 0.8 then 2 else 1
    readPin = do
      raw <- readFile "scripts/lean-critique/pin.env"
      pure [ (k, drop 1 v) | l <- lines raw, not ("#" `isPrefixOf` l)
                           , let (k, v) = break (== '=') l, not (null v) ]
