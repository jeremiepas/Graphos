-- | The provider that summarises conversations stored by the MCP
-- @add_conversation@ tool (conversation-summarization). Pure data types — no IO.
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
module Graphos.Domain.Config.Summarization
  ( SummarizationConfig(..)
  , defaultSummarizationConfig
  , summarizationEnabled
  , summarizationProviders
  , validateSummarizationConfig
  ) where

import Data.Aeson (ToJSON(..), FromJSON(..), object, withObject, (.=), (.:?), (.!=))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import GHC.Generics (Generic)

-- | The @summarization:@ section of graphos.yaml. Every field is optional
-- and falls back to the default:
--
-- > summarization:
-- >   provider: none          # none | ollama | openai | litellm
-- >   model: llama3.2
-- >   base_url: http://localhost:11434/v1
-- >   api_key: ${OPENAI_API_KEY}   # ${VAR} expanded at call time; ignored for ollama
-- >   headers: {}             # extra HTTP headers, ${VAR} expanded in values
-- >   max_tokens: 100         # cap of the generated summary
-- >   timeout_seconds: 10     # per add_conversation call
--
-- With @provider: none@ (the default) no answer text leaves the process:
-- the summary is the answer excerpt or the question.
data SummarizationConfig = SummarizationConfig
  { smProvider       :: String             -- ^ "none" | "ollama" | "openai" | "litellm"
  , smModel          :: String             -- ^ Chat model name
  , smBaseUrl        :: String             -- ^ OpenAI-compatible API base (…/v1)
  , smApiKey         :: String             -- ^ API key, @${VAR}@ resolved at call time
  , smHeaders        :: Map String String  -- ^ Custom HTTP headers (@${VAR}@ resolved in values)
  , smMaxTokens      :: Int                -- ^ Summary cap in tokens (>= 1)
  , smTimeoutSeconds :: Int                -- ^ Call timeout in seconds (>= 1)
  } deriving (Eq, Show, Generic)

-- | @provider: none@, a local Ollama connection ready for when it is turned
-- on, 100 tokens, 10 seconds.
defaultSummarizationConfig :: SummarizationConfig
defaultSummarizationConfig = SummarizationConfig
  { smProvider       = "none"
  , smModel          = "llama3.2"
  , smBaseUrl        = "http://localhost:11434/v1"
  , smApiKey         = ""
  , smHeaders        = Map.empty
  , smMaxTokens      = 100
  , smTimeoutSeconds = 10
  }

-- | The accepted @provider@ values.
summarizationProviders :: [String]
summarizationProviders = ["none", "ollama", "openai", "litellm"]

-- | Whether a provider is configured (anything but @none@).
summarizationEnabled :: SummarizationConfig -> Bool
summarizationEnabled c = smProvider c /= "none"

instance FromJSON SummarizationConfig where
  parseJSON = withObject "SummarizationConfig" $ \v -> SummarizationConfig
    <$> v .:? "provider"        .!= smProvider d
    <*> v .:? "model"           .!= smModel d
    <*> v .:? "base_url"        .!= smBaseUrl d
    <*> v .:? "api_key"         .!= smApiKey d
    <*> v .:? "headers"         .!= smHeaders d
    <*> v .:? "max_tokens"      .!= smMaxTokens d
    <*> v .:? "timeout_seconds" .!= smTimeoutSeconds d
    where d = defaultSummarizationConfig

instance ToJSON SummarizationConfig where
  toJSON c = object
    [ "provider"        .= smProvider c
    , "model"           .= smModel c
    , "base_url"        .= smBaseUrl c
    , "api_key"         .= smApiKey c
    , "headers"         .= smHeaders c
    , "max_tokens"      .= smMaxTokens c
    , "timeout_seconds" .= smTimeoutSeconds c
    ]

-- | The provider must be one of 'summarizationProviders', @max_tokens@ and
-- @timeout_seconds@ at least 1, and an enabled provider needs a model and a
-- base URL. 'Left' names the offending key.
validateSummarizationConfig :: SummarizationConfig -> Either String ()
validateSummarizationConfig c
  | smProvider c `notElem` summarizationProviders =
      Left ("summarization.provider must be one of " ++ show summarizationProviders
            ++ ", got " ++ show (smProvider c))
  | smMaxTokens c < 1 =
      Left ("summarization.max_tokens must be >= 1, got " ++ show (smMaxTokens c))
  | smTimeoutSeconds c < 1 =
      Left ("summarization.timeout_seconds must be >= 1, got " ++ show (smTimeoutSeconds c))
  | summarizationEnabled c && null (smModel c) =
      Left "summarization.model must not be empty when a provider is configured"
  | summarizationEnabled c && null (smBaseUrl c) =
      Left "summarization.base_url must not be empty when a provider is configured"
  | otherwise = Right ()
