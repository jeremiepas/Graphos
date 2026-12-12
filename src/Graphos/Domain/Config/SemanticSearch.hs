-- | Weights of the hybrid node search behind the MCP @search_semantic@ tool
-- (semantic-node-search). Pure data types — no IO.
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
module Graphos.Domain.Config.SemanticSearch
  ( SemanticSearchConfig(..)
  , defaultSemanticSearchConfig
  , validateSemanticSearchConfig
  ) where

import Data.Aeson (ToJSON(..), FromJSON(..), object, withObject, (.=), (.:?), (.!=))
import GHC.Generics (Generic)

-- | The @semantic_search:@ section of graphos.yaml. Every field is optional
-- and falls back to the default:
--
-- > semantic_search:
-- >   text_weight: 1.0       # weight of the share of query terms found in the label
-- >   embedding_weight: 0.7  # weight of the cosine between query and node vectors
-- >   community_weight: 0.3  # weight of sharing a community with a top-5 hit
-- >   embed_queries: true    # false: never send the query to the embedding provider
--
-- The weights must not all be 0 (every search would return nothing).
data SemanticSearchConfig = SemanticSearchConfig
  { sscTextWeight      :: Double  -- ^ Weight of the text score (>= 0)
  , sscEmbeddingWeight :: Double  -- ^ Weight of the embedding score (>= 0)
  , sscCommunityWeight :: Double  -- ^ Weight of the community bonus (>= 0)
  , sscEmbedQueries    :: Bool
    -- ^ Embed queries at search time (one request to the configured
    -- @embedding:@ provider per call). False keeps every search on the text
    -- score, with @fallback_reason = "embeddings_disabled"@, and sends nothing.
  } deriving (Eq, Show, Generic)

-- | Defaults from issue #7: @1.0 / 0.7 / 0.3@.
defaultSemanticSearchConfig :: SemanticSearchConfig
defaultSemanticSearchConfig = SemanticSearchConfig
  { sscTextWeight      = 1.0
  , sscEmbeddingWeight = 0.7
  , sscCommunityWeight = 0.3
  , sscEmbedQueries    = True
  }

instance FromJSON SemanticSearchConfig where
  parseJSON = withObject "SemanticSearchConfig" $ \v -> SemanticSearchConfig
    <$> v .:? "text_weight"      .!= sscTextWeight defaultSemanticSearchConfig
    <*> v .:? "embedding_weight" .!= sscEmbeddingWeight defaultSemanticSearchConfig
    <*> v .:? "community_weight" .!= sscCommunityWeight defaultSemanticSearchConfig
    <*> v .:? "embed_queries"    .!= sscEmbedQueries defaultSemanticSearchConfig

instance ToJSON SemanticSearchConfig where
  toJSON c = object
    [ "text_weight"      .= sscTextWeight c
    , "embedding_weight" .= sscEmbeddingWeight c
    , "community_weight" .= sscCommunityWeight c
    , "embed_queries"    .= sscEmbedQueries c
    ]

-- | Every weight must be a finite number @>= 0@, and the weights must not
-- sum to 0. 'Left' names the offending key.
validateSemanticSearchConfig :: SemanticSearchConfig -> Either String ()
validateSemanticSearchConfig c = do
  mapM_ check weights
  if sum (map snd weights) > 0
    then Right ()
    else Left "semantic_search: text_weight, embedding_weight and community_weight sum to 0; every search would return nothing"
  where
    weights =
      [ ("text_weight", sscTextWeight c)
      , ("embedding_weight", sscEmbeddingWeight c)
      , ("community_weight", sscCommunityWeight c)
      ]
    check (key, w)
      | isNaN w || isInfinite w || w < 0 =
          Left ("semantic_search." ++ key ++ " must be a finite number >= 0, got " ++ show w)
      | otherwise = Right ()
