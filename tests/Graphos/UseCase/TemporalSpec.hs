{-# LANGUAGE ScopedTypeVariables #-}
-- | Recency boost and capture-timestamp parsing (temporal-context-scoring,
-- tasks 2.1 / 2.2).
module Graphos.UseCase.TemporalSpec (spec) where

import qualified Data.Text as T
import Data.Time (UTCTime(..), addUTCTime, fromGregorian, secondsToDiffTime, formatTime, defaultTimeLocale)
import Test.Hspec
import Test.QuickCheck

import Graphos.Domain.Config.Temporal (TemporalConfig(..), defaultTemporalConfig)
import Graphos.Domain.Context (ConversationNode(..), conversationNodeToNode)
import Graphos.Domain.Types (Node(..))
import Graphos.UseCase.Temporal (recencyBoost, ageHours, parseCaptureTimestamp, nodeRecencyFactor)

-- | 2026-04-17T18:00:00Z
refTime :: UTCTime
refTime = UTCTime (fromGregorian 2026 4 17) (secondsToDiffTime (18 * 3600))

-- | Any configuration the @temporal:@ validator accepts.
newtype ValidConfig = ValidConfig TemporalConfig deriving Show

instance Arbitrary ValidConfig where
  arbitrary = do
    Positive halfLife <- arbitrary
    NonNegative minB  <- arbitrary
    NonNegative extra <- arbitrary
    pure (ValidConfig (TemporalConfig halfLife (minB + extra) minB))

conv :: T.Text -> ConversationNode
conv ts = ConversationNode
  { convId = "conv_x", convQuestion = "how does scoring work", convSummary = "s"
  , convTimestamp = ts, convRelevantNodes = [], convTokensUsed = 0 }

showIso :: UTCTime -> String
showIso = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"

spec :: Spec
spec = describe "Graphos.UseCase.Temporal" $ do
  describe "recencyBoost (Decay values at the defaults)" $ do
    let boostAt = recencyBoost defaultTemporalConfig
        close expected actual = abs (actual - expected) `shouldSatisfy` (<= 0.005)
    it "is maxBoost (2.0) at age 0" $ boostAt 0 `shouldBe` 2.0
    it "is about 1.81 at 24 hours" $ close 1.81 (boostAt 24)
    it "is 1.0 at the 7-day half-life" $ close 1.0 (boostAt (7 * 24))
    it "is about 0.103 at 30 days" $ close 0.103 (boostAt (30 * 24))
    it "is clamped to minBoost (0.1) at 60 days" $ boostAt (60 * 24) `shouldBe` 0.1

  describe "recencyBoost (Future timestamp)" $ do
    it "gives maxBoost for a negative age" $
      recencyBoost defaultTemporalConfig (-48) `shouldBe` tcMaxBoost defaultTemporalConfig
    it "gives maxBoost for a node captured after the reference time" $
      property $ \(ValidConfig cfg) (Positive (h :: Double)) ->
        recencyBoost cfg (ageHours refTime (addUTCTime (realToFrac (h * 3600)) refTime))
          === tcMaxBoost cfg

  describe "recencyBoost properties" $ do
    it "never increases with age (Boost never increases with age)" $
      property $ \(ValidConfig cfg) (a :: Double) (b :: Double) ->
        let (a1, a2) = (min a b, max a b)
        in recencyBoost cfg a1 >= recencyBoost cfg a2
    it "stays within [minBoost, maxBoost]" $
      property $ \(ValidConfig cfg) (a :: Double) ->
        let v = recencyBoost cfg a
        in v >= tcMinBoost cfg .&&. v <= tcMaxBoost cfg
    it "halves over one half-life while above the floor" $
      property $ \(ValidConfig cfg) (NonNegative (a :: Double)) ->
        let hl = tcHalfLifeDays cfg * 24
            v0 = recencyBoost cfg a
            v1 = recencyBoost cfg (a + hl)
        in v1 > tcMinBoost cfg ==> abs (v1 - v0 / 2) <= 1e-9 * max 1 v0

  describe "parseCaptureTimestamp" $ do
    it "parses the ISO 8601 UTC form" $
      parseCaptureTimestamp "2026-04-17T18:00:00Z" `shouldBe` Just refTime
    it "parses the compact form add_conversation writes" $
      parseCaptureTimestamp "2026-04-17T180000Z" `shouldBe` Just refTime
    it "parses fractional seconds and an explicit offset" $ do
      parseCaptureTimestamp "2026-04-17T18:00:00.000Z" `shouldBe` Just refTime
      parseCaptureTimestamp "2026-04-17T20:00:00+02:00" `shouldBe` Just refTime
    it "rejects an unparsable string" $ do
      parseCaptureTimestamp "yesterday" `shouldBe` Nothing
      parseCaptureTimestamp "" `shouldBe` Nothing
      parseCaptureTimestamp "2026-13-45T99:99:99Z" `shouldBe` Nothing
    it "parses both forms of any whole-second instant to the same time" $
      property $ \(NonNegative (secs :: Int)) ->
        let t = addUTCTime (fromIntegral (secs `mod` (200 * 365 * 86400))) (UTCTime (fromGregorian 1970 1 1) 0)
            iso = showIso t
            compact = filter (/= ':') iso
        in parseCaptureTimestamp (T.pack iso) === Just t
           .&&. parseCaptureTimestamp (T.pack compact) === Just t

  describe "nodeRecencyFactor" $ do
    it "is exactly 1.0 for a node without a timestamp" $
      nodeRecencyFactor defaultTemporalConfig refTime
        ((conversationNodeToNode (conv "2026-04-17T180000Z")) { nodeExtra = Nothing })
        `shouldBe` 1.0
    it "is exactly 1.0 for a node with an unparsable timestamp" $
      nodeRecencyFactor defaultTemporalConfig refTime (conversationNodeToNode (conv "last tuesday"))
        `shouldBe` 1.0
    it "is the boost of the node's age for a dated node" $
      nodeRecencyFactor defaultTemporalConfig refTime (conversationNodeToNode (conv "2026-04-16T180000Z"))
        `shouldBe` recencyBoost defaultTemporalConfig 24
