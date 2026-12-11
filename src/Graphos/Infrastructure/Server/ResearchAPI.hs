{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}
-- | @GET /api/research@ — the HTTP twin of @graphos research --json@.
--
-- @/api/research?terms=a,b,c&subgraph=d,e&edges=semantic|all&budget=N
--   &label_width=N&max_nodes=N&path=GLOB@
--
-- Returns the same 'ResearchView' document as the CLI for the same inputs
-- (both go through 'researchFromLoadIO'; only @metadata.generated_at@
-- differs between two runs). Read-only, so no token is required. Every
-- request is bounded: the query string, the number and length of terms and
-- seeds, the per-term budget and node cap, and the seed expansion are all
-- capped, and malformed input is rejected with HTTP 400 before any query
-- runs. The request body is never read.
module Graphos.Infrastructure.Server.ResearchAPI
  ( handleResearch
  , ResearchParams(..)
  , parseResearchParams
    -- * Limits
  , maxQueryStringBytes
  , maxResearchTerms
  , maxResearchSeeds
  , maxTermChars
  , maxResearchBudget
  ) where

import Control.Monad (when, unless)
import Data.Aeson (encode, object, (.=))
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Types
  ( Status, Query, ResponseHeaders, status200, status400, status414, hContentType )
import Network.Wai (Application, Response, responseLBS, queryString, rawQueryString)
import Text.Read (readMaybe)

import Graphos.UseCase.Load (LoadResult)
import Graphos.UseCase.Query.Refine (EdgeMode(..))
import Graphos.UseCase.Query.Research
  ( ResearchOptions(..), defaultResearchOptions, researchFromLoadIO, normaliseTerms )

-- | Validated request parameters.
data ResearchParams = ResearchParams
  { rpTerms   :: [Text]
  , rpSeeds   :: [Text]
  , rpOptions :: ResearchOptions
  } deriving (Eq, Show)

-- | Upper bound on the raw query string, in bytes.
maxQueryStringBytes :: Int
maxQueryStringBytes = 8192

-- | Maximum number of distinct query terms per request.
maxResearchTerms :: Int
maxResearchTerms = 32

-- | Maximum number of distinct @subgraph@ seed terms per request.
maxResearchSeeds :: Int
maxResearchSeeds = 16

-- | Maximum length of a single term, in characters.
maxTermChars :: Int
maxTermChars = 200

-- | Maximum per-term token budget (and per-term @max_nodes@).
maxResearchBudget :: Int
maxResearchBudget = 20000

-- | Handle @GET /api/research@.
handleResearch :: LoadResult -> Application
handleResearch lr req respond
  | BS.length (rawQueryString req) > maxQueryStringBytes =
      respond (errorResponse status414 "query string too long")
  | otherwise = case parseResearchParams (queryString req) of
      Left err -> respond (errorResponse status400 err)
      Right rp -> do
        rv <- researchFromLoadIO (rpOptions rp) lr (rpTerms rp) (rpSeeds rp)
        respond (responseLBS status200 jsonHeaders (encode rv))

-- | Validate the query parameters. Pure, so the bounds are unit-testable.
parseResearchParams :: Query -> Either Text ResearchParams
parseResearchParams q = do
  terms <- termList "terms" =<< textParam "terms"
  when (null terms) $ Left "terms is required: a comma-separated list of at least one non-empty term"
  when (length terms > maxResearchTerms) $
    Left ("too many terms (max " <> tshow maxResearchTerms <> ")")
  seeds <- termList "subgraph" =<< textParam "subgraph"
  when (length seeds > maxResearchSeeds) $
    Left ("too many subgraph terms (max " <> tshow maxResearchSeeds <> ")")
  edges <- textParam "edges" >>= \case
    Nothing         -> Right Semantic
    Just "semantic" -> Right Semantic
    Just "all"      -> Right All
    Just other      -> Left ("invalid edges value '" <> other <> "' (expected semantic or all)")
  budget     <- intParam "budget" 1 maxResearchBudget (roBudget defaultResearchOptions)
  labelWidth <- intParam "label_width" 1 10000 (roLabelWidth defaultResearchOptions)
  maxNodes   <- textParam "max_nodes" >>= \case
    Nothing -> Right Nothing
    Just _  -> (\n -> if n == 0 then Nothing else Just n) <$> intParam "max_nodes" 0 maxResearchBudget 0
  scope <- textParam "path" >>= \case
    Nothing -> Right Nothing
    Just p | T.null (T.strip p) -> Right Nothing
           | T.length p > 512   -> Left "path glob too long (max 512 characters)"
           | otherwise          -> Right (Just p)
  pure ResearchParams
    { rpTerms = terms
    , rpSeeds = seeds
    , rpOptions = defaultResearchOptions
        { roBudget = budget
        , roEdgeMode = edges
        , roLabelWidth = labelWidth
        , roMaxNodes = maxNodes
        , roScope = scope
        }
    }
  where
    textParam :: BS.ByteString -> Either Text (Maybe Text)
    textParam key = case lookup key q of
      Nothing             -> Right Nothing
      Just Nothing        -> Right (Just "")
      Just (Just raw)     -> case TE.decodeUtf8' raw of
        Left _  -> Left (TE.decodeUtf8 key <> " is not valid UTF-8")
        Right t -> Right (Just t)

    termList :: Text -> Maybe Text -> Either Text [Text]
    termList _ Nothing = Right []
    termList name (Just raw) = do
      let ts = normaliseTerms (T.splitOn "," raw)
      unless (all ((<= maxTermChars) . T.length) ts) $
        Left (name <> ": term longer than " <> tshow maxTermChars <> " characters")
      pure ts

    intParam :: BS.ByteString -> Int -> Int -> Int -> Either Text Int
    intParam key lo hi def = textParam key >>= \case
      Nothing -> Right def
      Just t  -> case readMaybe (T.unpack t) of
        Just n | n >= lo && n <= hi -> Right n
        _ -> Left (TE.decodeUtf8 key <> " must be an integer in [" <> tshow lo <> ", " <> tshow hi <> "]")

    tshow :: Int -> Text
    tshow = T.pack . show

-- | Same headers as the other query-family routes.
jsonHeaders :: ResponseHeaders
jsonHeaders =
  [ (hContentType, "application/json; charset=utf-8")
  , ("Access-Control-Allow-Origin", "*")
  ]

-- | JSON error body @{"error": msg}@ with the given status.
errorResponse :: Status -> Text -> Response
errorResponse st msg = responseLBS st jsonHeaders (encode (object ["error" .= msg]))
