-- | OpenAI-compatible LLM API client.
-- Uses curl (like Neo4j push) to call chat completion endpoints.
-- Supports OpenAI, Ollama, LiteLLM, and any OpenAI-compatible API.
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}
module Graphos.Infrastructure.LLM.OpenAI
  ( callLLM
  , ChatRequest(..)
  , chatCompletion
  , summarizeWithLLM
  , summarizationRequest
  , parseLabelsFromResponse
  , resolveEnvVars
  ) where

import Control.Exception (catch, SomeException, SomeAsyncException, fromException, throwIO)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as AesonKey
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy.Char8 as BSL8
import qualified Data.Vector as V
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import System.Environment (getEnv)
import System.IO.Unsafe (unsafePerformIO)

import Graphos.Infrastructure.Http (runCurl, CurlResult(..), withSecureTempFile)
import Graphos.Domain.Config (LabelingConfig(..), SummarizationConfig(..))
import Graphos.Domain.Types (CommunityId)

-- | One chat-completion request (conversation-summarization D2): the
-- connection, the system and user messages, and the bounds of the call.
data ChatRequest = ChatRequest
  { crProvider       :: String             -- ^ "ollama" sends no Authorization header
  , crModel          :: String
  , crBaseUrl        :: String             -- ^ API base; @/chat/completions@ is appended
  , crApiKey         :: String             -- ^ Raw key, @${VAR}@ resolved here
  , crHeaders        :: Map String String  -- ^ Custom headers, @${VAR}@ resolved in values
  , crSystemPrompt   :: Text
  , crPrompt         :: Text
  , crTemperature    :: Double
  , crMaxTokens      :: Int
  , crTimeoutSeconds :: Int                -- ^ curl @--max-time@
  } deriving (Eq)

-- | Masks the API key (and header values, which may carry tokens), so a
-- request can be logged or shown in a test failure without leaking them.
instance Show ChatRequest where
  showsPrec d r = showParen (d > 10) $ showString "ChatRequest {"
    . showString "crProvider = " . shows (crProvider r)
    . showString ", crModel = " . shows (crModel r)
    . showString ", crBaseUrl = " . shows (crBaseUrl r)
    . showString ", crApiKey = " . showString (if null (crApiKey r) then "\"\"" else "<redacted>")
    . showString ", crHeaders = " . shows (Map.map (const ("<redacted>" :: String)) (crHeaders r))
    . showString ", crSystemPrompt = " . shows (crSystemPrompt r)
    . showString ", crPrompt = " . shows (crPrompt r)
    . showString ", crTemperature = " . shows (crTemperature r)
    . showString ", crMaxTokens = " . shows (crMaxTokens r)
    . showString ", crTimeoutSeconds = " . shows (crTimeoutSeconds r)
    . showString "}"

-- | Call an OpenAI-compatible chat completion API via curl. A synchronous
-- failure (curl error, malformed response, unreadable temp file) is a
-- 'Left'; an asynchronous exception — a caller's timeout or a cancellation —
-- is re-thrown, so a caller's deadline interrupts the call.
chatCompletion :: ChatRequest -> IO (Either Text Text)
chatCompletion req = catchProviderError (do
  let apiKey = resolveEnvVars (crApiKey req)
      systemMsg :: Aeson.Object
      systemMsg = KeyMap.fromList
        [ (AesonKey.fromText "role", Aeson.String "system")
        , (AesonKey.fromText "content", Aeson.String (crSystemPrompt req))
        ]
      userMsg :: Aeson.Object
      userMsg = KeyMap.fromList
        [ (AesonKey.fromText "role", Aeson.String "user")
        , (AesonKey.fromText "content", Aeson.String (crPrompt req))
        ]
      payload = Aeson.encode $ Aeson.object
        [ "model" Aeson..= crModel req
        , "messages" Aeson..= [Aeson.Object systemMsg, Aeson.Object userMsg]
        , "temperature" Aeson..= crTemperature req
        , "max_tokens" Aeson..= crMaxTokens req
        ]
  withSecureTempFile "payload" payload $ \payloadPath -> do
    let authOpts = [("--header", "Authorization" ++ ": " ++ "Bearer " ++ apiKey)
                   | not (null apiKey) && crProvider req /= "ollama"]
        customHeaderOpts = Map.toList (crHeaders req) >>= \(k, v) -> [("--header", k ++ ": " ++ resolveEnvVars v)]
        -- All headers (including any that may carry secrets) go through the
        -- curl config file, never the argv. Custom headers are applied after
        -- auth so they win on collision; ${VAR} expansion happens in resolveEnvVars.
        secretOpts = authOpts ++ customHeaderOpts
        firstArgs = [ "-s", "--max-time", show (max 1 (crTimeoutSeconds req)), "-X", "POST"
                    , "-H", "Content-Type: application/json" ]
        lastArgs = [ "--data-binary", "@" ++ payloadPath, crBaseUrl req ++ "/chat/completions" ]
    res <- runCurl firstArgs secretOpts lastArgs
    case res of
      CurlSuccess stdout -> pure $ parseResponse stdout
      CurlFailed n err   -> pure $ Left (T.pack ("LLM API call failed (curl exit " ++ show n ++ "): " ++ T.unpack (T.take 200 err)))
  )
  where
    catchProviderError act = act `catch` \(e :: SomeException) -> case fromException e of
      Just (_ :: SomeAsyncException) -> throwIO e
      Nothing -> pure $ Left $ T.pack $ "LLM API call error: " ++ show e

-- | Call an OpenAI-compatible chat completion API for community labelling:
-- 'chatCompletion' with the labelling system prompt (JSON only),
-- temperature 0.3, 2000 tokens and a 60 s timeout.
callLLM :: LabelingConfig -> Text -> IO (Either Text Text)
callLLM cfg prompt = chatCompletion ChatRequest
  { crProvider       = labelingProvider cfg
  , crModel          = labelingModel cfg
  , crBaseUrl        = labelingBaseUrl cfg
  , crApiKey         = labelingApiKey cfg
  , crHeaders        = labelingHeaders cfg
  , crSystemPrompt   = "You are a code architecture analyst. Respond only with valid JSON."
  , crPrompt         = prompt
  , crTemperature    = 0.3
  , crMaxTokens      = 2000
  , crTimeoutSeconds = 60
  }

-- | Summarise a conversation (conversation-summarization): 'chatCompletion'
-- against the @summarization:@ provider with a plain-text system prompt,
-- temperature 0.2, the configured @max_tokens@ and @timeout_seconds@. The
-- prompt is built by "Graphos.UseCase.Conversation.summaryPrompt".
summarizeWithLLM :: SummarizationConfig -> Text -> IO (Either Text Text)
summarizeWithLLM cfg prompt = chatCompletion (summarizationRequest cfg prompt)

-- | The request 'summarizeWithLLM' sends.
summarizationRequest :: SummarizationConfig -> Text -> ChatRequest
summarizationRequest cfg prompt = ChatRequest
  { crProvider       = smProvider cfg
  , crModel          = smModel cfg
  , crBaseUrl        = smBaseUrl cfg
  , crApiKey         = smApiKey cfg
  , crHeaders        = smHeaders cfg
  , crSystemPrompt   = "You summarise questions and answers about a code base. Reply in plain text only."
  , crPrompt         = prompt
  , crTemperature    = 0.2
  , crMaxTokens      = smMaxTokens cfg
  , crTimeoutSeconds = smTimeoutSeconds cfg
  }


-- | Parse the OpenAI chat completion response to extract the assistant message content.
parseResponse :: Text -> Either Text Text
parseResponse response =
  case Aeson.decode (BSL8.fromStrict (encodeUtf8 response)) of
    Just (Aeson.Object obj) ->
      case KeyMap.lookup "choices" obj of
        Just (Aeson.Array arr)
          | not (V.null arr) ->
            case V.toList arr of
              (Aeson.Object choice:_) ->
                case KeyMap.lookup "message" choice of
                  Just (Aeson.Object msg) ->
                    case KeyMap.lookup "content" msg of
                      Just (Aeson.String content) -> Right content
                      Just other -> Right $ T.pack $ show other
                      Nothing -> Left "No 'content' in message"
                  _ -> Left "No 'message' object in choice"
              _ -> Left "First choice is not an object"
          | otherwise -> Left "Empty choices array"
        _ -> Left $ "No 'choices' in response: " <> T.take 200 response
    _ -> Left $ "Failed to parse JSON response: " <> T.take 200 response

-- | Parse community labels from LLM response text.
-- Expects JSON like: {"483": "Export Module", "484": "Config Parsing"}
parseLabelsFromResponse :: Text -> Map CommunityId Text
parseLabelsFromResponse response =
  let clean = stripCodeBlocks response
  in case Aeson.decode (BSL8.fromStrict (encodeUtf8 clean)) of
       Just (Aeson.Object obj) -> Map.fromList
         [ (read (T.unpack (AesonKey.toText k)) :: CommunityId, v)
         | (k, Aeson.String v) <- KeyMap.toList obj
         ]
       _ -> Map.empty

-- | Strip markdown code blocks from LLM response.
-- Handles ```json ... ``` and ``` ... ``` patterns, plus
-- any trailing/leading text around the JSON object.
stripCodeBlocks :: Text -> T.Text
stripCodeBlocks t =
  let -- Remove ```json and ``` markers
      step1 = T.replace "```json" "" t
      step2 = T.replace "```" "" step1
      stripped = T.strip step2
  in case T.breakOn "{" stripped of
       (_, rest) | "{" `T.isPrefixOf` rest ->
         -- Find the matching closing brace
         T.strip (extractJsonObject rest)
       _ -> stripped

-- | Extract the first complete JSON object from text starting with '{'.
extractJsonObject :: Text -> Text
extractJsonObject t =
  -- Count braces to find the end of the JSON object
  let go :: Int -> Text -> Text
      go depth txt
        | depth == 0 = ""
        | T.null txt = ""
        | T.head txt == '{' = T.cons '{' (go (depth + 1) (T.tail txt))
        | T.head txt == '}' = if depth == 1 then "}" else T.cons '}' (go (depth - 1) (T.tail txt))
        | otherwise = T.cons (T.head txt) (go depth (T.tail txt))
  in case T.uncons t of
       Just ('{', rest) -> "{" <> go 1 rest
       _ -> t

-- | Resolve environment variable references like ${VAR} in a string.
-- Uses unsafePerformIO for env var lookup in pure context.
resolveEnvVars :: String -> String
resolveEnvVars s = go s
  where
    go [] = []
    go ('$':'{':rest) = let (varName, after) = break (== '}') rest
                        in unsafeGetEnv varName ++ go (drop 1 after)
    go (c:cs) = c : go cs

    unsafeGetEnv :: String -> String
    unsafeGetEnv var = unsafePerformIO (catch (getEnv var) (\(_ :: SomeException) -> pure []))
    {-# NOINLINE unsafeGetEnv #-}