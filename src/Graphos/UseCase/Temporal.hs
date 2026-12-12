-- | Recency weighting for context selection (temporal-context-scoring).
--
-- A node that carries a capture timestamp (a conversation node, via
-- 'nodeExtraCapturedAt') has its relevance multiplied by
--
-- > max minBoost (maxBoost * exp (-ln 2 * ageHours / (halfLifeDays * 24)))
--
-- where @ageHours@ is the time from the timestamp to the selection's
-- reference time, floored at 0 (a future timestamp gets 'tcMaxBoost').
-- Undated nodes, and nodes whose timestamp does not parse, get exactly 1.0,
-- so code-only selection is unchanged.
--
-- All functions are pure: the reference time is an explicit argument, read
-- from the clock once per request by the caller.
module Graphos.UseCase.Temporal
  ( recencyBoost
  , ageHours
  , parseCaptureTimestamp
  , nodeRecencyFactor
  ) where

import Control.Applicative ((<|>))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, ZonedTime, diffUTCTime, zonedTimeToUTC)
import Data.Time.Format (defaultTimeLocale, parseTimeM)

import Graphos.Domain.Config.Temporal (TemporalConfig(..))
import Graphos.Domain.Types (Node)
import Graphos.Domain.Types.Node (nodeExtraCapturedAt)

-- | The boost of a node of the given age in hours. Negative ages (future
-- timestamps) count as 0.
recencyBoost :: TemporalConfig -> Double -> Double
recencyBoost cfg hours =
  let halfLifeHours = tcHalfLifeDays cfg * 24
      age = max 0 hours
  in max (tcMinBoost cfg) (tcMaxBoost cfg * exp (negate (log 2) * age / halfLifeHours))

-- | Hours from @captured@ to the reference time @now@ (negative when the
-- capture lies in the future).
ageHours :: UTCTime -> UTCTime -> Double
ageHours now captured = realToFrac (diffUTCTime now captured) / 3600

-- | Parse a capture timestamp. Accepted forms:
--
--   * ISO 8601 UTC: @2026-04-17T18:00:00Z@ (optional fractional seconds);
--   * ISO 8601 with an offset: @2026-04-17T20:00:00+02:00@;
--   * the compact form @add_conversation@ writes: @2026-04-17T180000Z@.
--
-- Anything else is 'Nothing' (the node then counts as undated).
parseCaptureTimestamp :: Text -> Maybe UTCTime
parseCaptureTimestamp raw =
      utc "%Y-%m-%dT%H:%M:%S%QZ"
  <|> utc "%Y-%m-%dT%H%M%S%QZ"
  <|> (zonedTimeToUTC <$> zoned "%Y-%m-%dT%H:%M:%S%Q%Ez")
  where
    s = T.unpack (T.strip raw)
    utc :: String -> Maybe UTCTime
    utc fmt = parseTimeM False defaultTimeLocale fmt s
    zoned :: String -> Maybe ZonedTime
    zoned fmt = parseTimeM False defaultTimeLocale fmt s

-- | The relevance multiplier of a node at reference time @now@: the recency
-- boost when the node carries a parsable capture timestamp, exactly 1.0
-- otherwise.
nodeRecencyFactor :: TemporalConfig -> UTCTime -> Node -> Double
nodeRecencyFactor cfg now n =
  case nodeExtraCapturedAt n >>= parseCaptureTimestamp of
    Just captured -> recencyBoost cfg (ageHours now captured)
    Nothing       -> 1.0
