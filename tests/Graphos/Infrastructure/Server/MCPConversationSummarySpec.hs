{-# LANGUAGE ScopedTypeVariables #-}
-- | @add_conversation@ summaries end to end (conversation-summarization,
-- task 4.1): an in-process server driven with 'callTool', the provider
-- replaced by a stub 'LLMPort' (no network), the stored file read back, and
-- the summary still there after a restart.
module Graphos.Infrastructure.Server.MCPConversationSummarySpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Exception (ErrorCall(..), throwIO)
import Data.Aeson (Value(..), encode, toJSON)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BSL
import Data.IORef (IORef, newIORef, readIORef, modifyIORef')
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Text.Short (fromText)
import qualified Data.Vector as V
import GHC.Clock (getMonotonicTimeNSec)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Graphos.Domain.Config (SummarizationConfig(..), defaultSummarizationConfig
                             , defaultTemporalConfig, defaultHistoryBoostConfig)
import Graphos.Domain.Context (ConversationNode(..))
import Graphos.Domain.Graph (Graph, buildGraph)
import Graphos.Domain.Types (Node(..), FileType(..), extractionFromLists)
import Graphos.Infrastructure.FileSystem.Conversation (LoadedConversations(..), loadConversationsFromDir)
import Graphos.Infrastructure.Server.MCP
import Graphos.Infrastructure.Wiring (productionLLMPort)
import Graphos.UseCase.Conversation (ConversationOverlay(..), conversationsForNode)
import Graphos.UseCase.LiveGraph (LiveGraph(..))
import Graphos.UseCase.Port.LLMPort (LLMPort(..))

mkNode :: T.Text -> T.Text -> Node
mkNode i lbl = Node
  { nodeId = i, nodeLabel = fromText lbl
  , nodeFileType = CodeFile, nodeSourceFile = fromText "src/Auth.hs", nodeSource = Nothing
  , nodeLineStart = Nothing, nodeLineEnd = Nothing, nodeCommunityId = Nothing
  , nodeDegree = Nothing, nodeIsBridge = Nothing, nodeExtra = Nothing
  , nodeKind = Nothing, nodeSignature = Nothing, nodePresentBits = 0 }

fixtureNodes :: [Node]
fixtureNodes = [ mkNode "login" "LoginService", mkNode "session" "SessionStore" ]

fixture :: Graph
fixture = buildGraph False (extractionFromLists fixtureNodes [])

-- | A port whose summarisation call records its prompt and runs @reply@.
stubPort :: IORef [T.Text] -> IO (Either T.Text T.Text) -> LLMPort
stubPort calls reply = productionLLMPort
  { lpSummarize = \_ prompt -> modifyIORef' calls (prompt :) >> reply
  , lpGenerateEmbedding = \_ _ -> pure (Left "not used")
  , lpCallLLM = \_ _ -> pure (Left "not used") }

enabled :: SummarizationConfig
enabled = defaultSummarizationConfig { smProvider = "ollama", smTimeoutSeconds = 1 }

setupWith :: SummarizationConfig -> LLMPort -> SummarizationSetup
setupWith cfg port = SummarizationSetup cfg (Just port)

args :: [(T.Text, Value)] -> KM.KeyMap Value
args kvs = KM.fromList [ (Key.fromText k, v) | (k, v) <- kvs ]

field :: T.Text -> KM.KeyMap Value -> Maybe Value
field k = KM.lookup (Key.fromText k)

addConv :: McpServer -> [(T.Text, Value)] -> IO (KM.KeyMap Value)
addConv srv kvs = do
  out <- callTool srv "add_conversation" (args kvs)
  case out of
    ToolDone (Right (Object o)) -> pure o
    other -> expectationFailure ("unexpected result: " ++ showOutcome other) >> pure KM.empty
  where
    showOutcome (ToolDone r) = show r
    showOutcome (ToolFailed m) = "failed: " ++ T.unpack m
    showOutcome (ToolTimedOut _) = "timed out"

-- | The summaries stored in @memDir@, by conversation id.
storedSummaries :: FilePath -> IO (Map.Map T.Text T.Text)
storedSummaries memDir = do
  lc <- loadConversationsFromDir memDir
  pure (Map.fromList [ (convId c, convSummary c) | c <- lcConversations lc ])

convIdOf :: KM.KeyMap Value -> T.Text
convIdOf o = case field "conversation_id" o of
  Just (String c) -> c
  _ -> ""

-- | A fresh session server over the fixture with the given setup.
withServer :: SummarizationSetup -> (FilePath -> McpServer -> IO a) -> IO a
withServer setup act = withSystemTempDirectory "mcp-summary" $ \dir -> do
  let memDir = dir </> "memory"
  srv <- withSummarization setup <$> newSessionServer defaultMcpLimits memDir fixture Map.empty
  act memDir srv

answer500 :: T.Text
answer500 = T.pack (take 500 (cycle "The login flow calls LoginService.validate then SessionStore.put. "))

spec :: Spec
spec = describe "MCP add_conversation summaries (conversation-summarization)" $ do
  it "documents the answer argument and summary_source in the tool list" $ do
    let entries = [ (d, ps) | (n, d, ps) <- allTools, n == "add_conversation" ]
    case entries of
      [(desc, params)] -> do
        [ p | (p, _, _) <- params ] `shouldBe` ["question", "answer_summary", "answer", "source_nodes"]
        desc `shouldSatisfy` T.isInfixOf "summary_source"
      _ -> expectationFailure "add_conversation not listed once"

  it "Provided summary wins: stored as given, no provider call" $ do
    calls <- newIORef []
    withServer (setupWith enabled (stubPort calls (pure (Right "llm text")))) $ \memDir srv -> do
      o <- addConv srv [ ("question", String "How does auth work?")
                       , ("answer_summary", String "Auth is session based.")
                       , ("answer", String answer500) ]
      field "summary_source" o `shouldBe` Just (String "provided")
      field "summary" o `shouldBe` Just (String "Auth is session based.")
      readIORef calls `shouldReturn` []
      storedSummaries memDir `shouldReturn` Map.fromList [(convIdOf o, "Auth is session based.")]

  it "LLM summary: the provider's reply is stored" $ do
    calls <- newIORef []
    withServer (setupWith enabled (stubPort calls (pure (Right "Auth goes through LoginService.")))) $ \memDir srv -> do
      o <- addConv srv [ ("question", String "How does auth work?"), ("answer", String answer500)
                       , ("source_nodes", Array (V.fromList [String "login"])) ]
      field "summary_source" o `shouldBe` Just (String "llm")
      field "summary_fallback_reason" o `shouldBe` Nothing
      storedSummaries memDir `shouldReturn` Map.fromList [(convIdOf o, "Auth goes through LoginService.")]
      prompts <- readIORef calls
      length prompts `shouldBe` 1
      mapM_ (\p -> p `shouldSatisfy` (\t -> "How does auth work?" `T.isInfixOf` t
                                            && T.take 100 answer500 `T.isInfixOf` t)) prompts

  it "LLM summary: the live state (overlay, reverse index, history) holds the summary" $ do
    calls <- newIORef []
    withServer (setupWith enabled (stubPort calls (pure (Right "Auth goes through LoginService.")))) $ \_ srv -> do
      o <- addConv srv [ ("question", String "How does auth work?"), ("answer", String answer500)
                       , ("source_nodes", Array (V.fromList [String "login"])) ]
      live <- mcpLive <$> readMcpState srv
      fmap convSummary (Map.lookup (convIdOf o) (coConversations (lgOverlay live)))
        `shouldBe` Just "Auth goes through LoginService."
      map convSummary (conversationsForNode "login" (lgOverlay live))
        `shouldBe` ["Auth goes through LoginService."]
      h <- callTool srv "conversation_history" (args [("node_id", String "login")])
      case h of
        ToolDone (Right (Object ho)) -> case field "in_memory" ho of
          Just (Array xs) -> V.toList xs `shouldSatisfy`
            any (\v -> case v of String t -> "Auth goes through LoginService." `T.isInfixOf` t; _ -> False)
          other -> expectationFailure ("no in_memory: " ++ show other)
        _ -> expectationFailure "conversation_history failed"

  it "No provider configured: answer excerpt, and nothing sent" $ do
    calls <- newIORef []
    withServer (setupWith defaultSummarizationConfig (stubPort calls (pure (Right "never")))) $ \memDir srv -> do
      o <- addConv srv [ ("question", String "How does auth work?"), ("answer", String answer500) ]
      field "summary_source" o `shouldBe` Just (String "answer_excerpt")
      field "summary_fallback_reason" o `shouldBe` Nothing
      storedSummaries memDir `shouldReturn` Map.fromList [(convIdOf o, T.take 200 answer500)]
      readIORef calls `shouldReturn` []

  it "No provider configured: the default server (no port) behaves the same" $
    withSystemTempDirectory "mcp-summary" $ \dir -> do
      srv <- newSessionServer defaultMcpLimits (dir </> "memory") fixture Map.empty
      o <- addConv srv [ ("question", String "How does auth work?"), ("answer", String answer500) ]
      field "summary_source" o `shouldBe` Just (String "answer_excerpt")

  it "Provider failure: an error falls back to the excerpt and the call succeeds" $ do
    calls <- newIORef []
    withServer (setupWith enabled (stubPort calls (pure (Left "connection refused")))) $ \memDir srv -> do
      o <- addConv srv [ ("question", String "How does auth work?"), ("answer", String answer500) ]
      field "summary_source" o `shouldBe` Just (String "answer_excerpt")
      field "summary_fallback_reason" o `shouldBe` Just (String "provider_error")
      storedSummaries memDir `shouldReturn` Map.fromList [(convIdOf o, T.take 200 answer500)]

  it "Provider failure: an exception from the port is a provider error" $ do
    calls <- newIORef []
    withServer (setupWith enabled (stubPort calls (throwIO (ErrorCall "port exploded")))) $ \_ srv -> do
      o <- addConv srv [ ("question", String "How does auth work?"), ("answer", String answer500) ]
      field "summary_source" o `shouldBe` Just (String "answer_excerpt")
      field "summary_fallback_reason" o `shouldBe` Just (String "provider_error")

  it "Provider failure: a call past timeout_seconds falls back within the timeout" $ do
    calls <- newIORef []
    let slow = threadDelay 20000000 >> pure (Right "too late")
    withServer (setupWith enabled (stubPort calls slow)) $ \memDir srv -> do
      t0 <- getMonotonicTimeNSec
      o <- addConv srv [ ("question", String "How does auth work?"), ("answer", String answer500) ]
      t1 <- getMonotonicTimeNSec
      field "summary_source" o `shouldBe` Just (String "answer_excerpt")
      field "summary_fallback_reason" o `shouldBe` Just (String "timeout")
      (fromIntegral (t1 - t0) / 1e9 :: Double) `shouldSatisfy` (< 5)
      storedSummaries memDir `shouldReturn` Map.fromList [(convIdOf o, T.take 200 answer500)]

  it "Provider failure: the request timeout (requestTimeoutMs) bounds the call too" $ do
    calls <- newIORef []
    let slow = threadDelay 20000000 >> pure (Right "too late")
        patient = enabled { smTimeoutSeconds = 60 }
    withServer (setupWith patient (stubPort calls slow)) $ \_ srv -> do
      t0 <- getMonotonicTimeNSec
      o <- addConv srv [ ("question", String "How does auth work?"), ("answer", String answer500)
                       , ("requestTimeoutMs", Number 200) ]
      t1 <- getMonotonicTimeNSec
      field "summary_fallback_reason" o `shouldBe` Just (String "timeout")
      (fromIntegral (t1 - t0) / 1e9 :: Double) `shouldSatisfy` (< 5)

  it "Provider failure: a blank reply falls back to the excerpt" $ do
    calls <- newIORef []
    withServer (setupWith enabled (stubPort calls (pure (Right "  \n")))) $ \_ srv -> do
      o <- addConv srv [ ("question", String "How does auth work?"), ("answer", String answer500) ]
      field "summary_source" o `shouldBe` Just (String "answer_excerpt")
      field "summary_fallback_reason" o `shouldBe` Just (String "empty_reply")

  it "LLM summary: a long reply is capped at max_tokens (four characters per token)" $ do
    calls <- newIORef []
    let cfg = enabled { smMaxTokens = 5 }
    withServer (setupWith cfg (stubPort calls (pure (Right (T.replicate 50 "word "))))) $ \_ srv -> do
      o <- addConv srv [ ("question", String "q?"), ("answer", String answer500) ]
      field "summary_source" o `shouldBe` Just (String "llm")
      case field "summary" o of
        Just (String s) -> T.length s `shouldSatisfy` (<= 20)
        other -> expectationFailure ("no summary: " ++ show other)

  it "Question-only conversation: the question is the summary, no provider call" $ do
    calls <- newIORef []
    withServer (setupWith enabled (stubPort calls (pure (Right "never")))) $ \memDir srv -> do
      o <- addConv srv [ ("question", String "How does auth work?") ]
      field "summary_source" o `shouldBe` Just (String "question")
      storedSummaries memDir `shouldReturn` Map.fromList [(convIdOf o, "How does auth work?")]
      readIORef calls `shouldReturn` []

  it "a missing question is still an error, before any provider call" $ do
    calls <- newIORef []
    withServer (setupWith enabled (stubPort calls (pure (Right "never")))) $ \_ srv -> do
      out <- callTool srv "add_conversation" (args [("answer", String answer500)])
      case out of
        ToolDone (Left e) -> e `shouldSatisfy` T.isInfixOf "question"
        _ -> expectationFailure "expected an argument error"
      readIORef calls `shouldReturn` []

  it "the generated summary survives a restart" $
    withSystemTempDirectory "mcp-summary-restart" $ \dir -> do
      let graphPath = dir </> "graph.json"
          memDir = dir </> "memory"
      BSL.writeFile graphPath $ encode $ Object $ KM.fromList
        [ ("schema_version", String "1")
        , ("nodes", Array (V.fromList (map toJSON fixtureNodes)))
        , ("edges", Array V.empty) ]
      let open' = do
            r <- openMcpServerFromFile defaultMcpLimits defaultTemporalConfig defaultHistoryBoostConfig
                   defaultSemanticSearchSetup memDir graphPath
            either (\e -> fail ("graph did not load: " ++ T.unpack e)) (pure . fst) r
      calls <- newIORef []
      srv1 <- withSummarization (setupWith enabled (stubPort calls (pure (Right "Auth goes through LoginService."))))
                <$> open'
      o <- addConv srv1 [ ("question", String "How does auth work?"), ("answer", String answer500)
                        , ("source_nodes", Array (V.fromList [String "login"])) ]
      field "summary_source" o `shouldBe` Just (String "llm")
      -- Second session: default setup (no provider), restored from disk.
      srv2 <- open'
      live <- mcpLive <$> readMcpState srv2
      map convSummary (conversationsForNode "login" (lgOverlay live))
        `shouldBe` ["Auth goes through LoginService."]
      h <- callTool srv2 "conversation_history" (args [("query", String "auth")])
      case h of
        ToolDone (Right (Object ho)) -> case field "in_memory" ho of
          Just (Array xs) -> V.toList xs `shouldSatisfy`
            any (\v -> case v of String t -> "A: Auth goes through LoginService." `T.isInfixOf` t; _ -> False)
          other -> expectationFailure ("no in_memory: " ++ show other)
        _ -> expectationFailure "conversation_history failed"
