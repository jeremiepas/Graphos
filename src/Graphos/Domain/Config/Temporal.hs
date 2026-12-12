-- | Recency-weighting configuration for context selection
-- (temporal-context-scoring). Pure data types — no IO.
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
module Graphos.Domain.Config.Temporal
  ( TemporalConfig(..)
  , defaultTemporalConfig
  , validateTemporalConfig
  ) where

import Data.Aeson (ToJSON(..), FromJSON(..), object, withObject, (.=), (.:?), (.!=))
import GHC.Generics (Generic)

-- | The @temporal:@ section of graphos.yaml. Every field is optional and
-- falls back to the default:
--
-- > temporal:
-- >   half_life_days: 7    # age at which a dated node's boost is maxBoost / 2
-- >   max_boost: 2.0       # boost of a node captured at the reference time
-- >   min_boost: 0.1       # floor the boost never decays below
--
-- The boost multiplies the relevance of nodes that carry a capture
-- timestamp (conversation nodes); undated nodes keep a factor of 1.0.
data TemporalConfig = TemporalConfig
  { tcHalfLifeDays :: Double  -- ^ Half-life of the decay, in days (> 0)
  , tcMaxBoost     :: Double  -- ^ Boost at age 0 (>= min_boost)
  , tcMinBoost     :: Double  -- ^ Lower bound of the boost (>= 0)
  } deriving (Eq, Show, Generic)

-- | Defaults: a 7-day half-life, a 2.0 boost for fresh nodes, a 0.1 floor.
defaultTemporalConfig :: TemporalConfig
defaultTemporalConfig = TemporalConfig
  { tcHalfLifeDays = 7
  , tcMaxBoost     = 2.0
  , tcMinBoost     = 0.1
  }

instance FromJSON TemporalConfig where
  parseJSON = withObject "TemporalConfig" $ \v -> TemporalConfig
    <$> v .:? "half_life_days" .!= tcHalfLifeDays defaultTemporalConfig
    <*> v .:? "max_boost"      .!= tcMaxBoost defaultTemporalConfig
    <*> v .:? "min_boost"      .!= tcMinBoost defaultTemporalConfig

instance ToJSON TemporalConfig where
  toJSON c = object
    [ "half_life_days" .= tcHalfLifeDays c
    , "max_boost"      .= tcMaxBoost c
    , "min_boost"      .= tcMinBoost c
    ]

-- | Check the section's invariants: @half_life_days > 0@ and
-- @0 <= min_boost <= max_boost@. 'Left' names the offending key.
validateTemporalConfig :: TemporalConfig -> Either String ()
validateTemporalConfig c
  | not (tcHalfLifeDays c > 0) =
      Left ("temporal.half_life_days must be > 0, got " ++ show (tcHalfLifeDays c))
  | not (tcMinBoost c >= 0) =
      Left ("temporal.min_boost must be >= 0, got " ++ show (tcMinBoost c))
  | not (tcMinBoost c <= tcMaxBoost c) =
      Left ("temporal.min_boost (" ++ show (tcMinBoost c)
            ++ ") must be <= temporal.max_boost (" ++ show (tcMaxBoost c) ++ ")")
  | otherwise = Right ()
