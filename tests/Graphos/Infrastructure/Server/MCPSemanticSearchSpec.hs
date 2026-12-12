{-# LANGUAGE ScopedTypeVariables #-}
-- | The MCP @search_semantic@ tool end to end (semantic-node-search, task
-- 3.2): an in-process server ('newSessionServer') driven with 'callTool',
-- the query embedded through a stub 'LLMPort' (no network).
module Graphos.Infrastructure.Server.MCPSemanticSearchSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Exception (ErrorCall(..), throwIO)
import GHC.Clock (getMonotonicTimeNSec)
import System.Timeout (timeout)
import Data.Aeson (Value(..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.IORef (IORef, newIORef, readIORef, modifyIORef')
import qualified Data.Map.Strict as Map
import Data.Aeson.Types (parseMaybe, parseJSON)
import qualified Data.Text as T
import Data.Text.Short (fromText)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Graphos.Domain.Config (EmbeddingConfig(..), defaultEmbeddingConfig, defaultSemanticSearchConfig
                             , SemanticSearchConfig(..))
import Graphos.Infrastructure.LLM.Embedding (catchProviderErrors)
import Graphos.Domain.Graph (Graph, buildGraph, gEmbeddings)
import Graphos.Domain.Types (Node(..), FileType(..), CommunityMap, extractionFromLists)
import Graphos.Infrastructure.Server.MCP
import Graphos.Infrastructure.Wiring (productionLLMPort)
import Graphos.UseCase.Port.LLMPort (LLMPort(..))

mkNode :: T.Text -> T.Text -> Node
mkNode i lbl = Node
  { nodeId = i, nodeLabel = fromText lbl
  , nodeFileType = CodeFile, nodeSourceFile = fromText ("src/" <> lbl <> ".hs"), nodeSource = Nothing
  , nodeLineStart = Nothing, nodeLineEnd = Nothing, nodeCommunityId = Nothing
  , nodeDegree = Nothing, nodeIsBridge = Nothing, nodeExtra = Nothing
  , nodeKind = Just (fromText "class"), nodeSignature = Nothing, nodePresentBits = 0 }

-- | Seven nodes; the authentication ones point along the first axis.
fixture :: Graph
fixture = (buildGraph False (extractionFromLists
  [ mkNode "login" "LoginService", mkNode "session" "SessionStore", mkNode "token" "TokenIssuer"
  , mkNode "csv" "CsvExporter", mkNode "pdf" "PdfRenderer", mkNode "mail" "MailSender"
  , mkNode "audit" "AuditLog" ] []))
  { gEmbeddings = Just (Map.fromList
      [ ("login", VU.fromList [1, 0, 0]), ("session", VU.fromList [0.9, 0.1, 0])
      , ("token", VU.fromList [0.8, 0.2, 0]), ("csv", VU.fromList [0, 0, 1])
      , ("pdf", VU.fromList [0, 0.5, 1]), ("mail", VU.fromList [0, 1, 0]) ]) }

fixtureComms :: CommunityMap
fixtureComms = Map.fromList [(1, ["login", "session", "token", "audit"]), (2, ["csv", "pdf", "mail"])]

-- | A port whose embedding call records its inputs and answers @reply@.
stubPort :: IORef [(EmbeddingConfig, T.Text)] -> IO (Either T.Text (VU.Vector Double)) -> LLMPort
stubPort calls reply = productionLLMPort
  { lpGenerateEmbedding = \cfg t -> modifyIORef' calls ((cfg, t) :) >> reply }

authVector :: VU.Vector Double
authVector = VU.fromList [0.95, 0.05, 0]

setupWith :: EmbeddingConfig -> Maybe LLMPort -> SemanticSearchSetup
setupWith emb port = SemanticSearchSetup defaultSemanticSearchConfig emb port

-- | Run one search_semantic call on a fresh server over @g@.
search :: Graph -> SemanticSearchSetup -> [(T.Text, Value)] -> IO (ToolOutcome (Either T.Text Value))
search g setup args = withSystemTempDirectory "mcp-semantic" $ \dir -> do
  srv <- withSemanticSearch setup <$> newSessionServer defaultMcpLimits (dir </> "memory") g fixtureComms
  callTool srv "search_semantic" (KM.fromList [ (Key.fromText k, v) | (k, v) <- args ])

okObject :: ToolOutcome (Either T.Text Value) -> IO (KM.KeyMap Value)
okObject (ToolDone (Right (Object o))) = pure o
okObject (ToolDone (Right v)) = expectationFailure ("not an object: " ++ show v) >> pure KM.empty
okObject (ToolDone (Left e)) = expectationFailure ("tool error: " ++ T.unpack e) >> pure KM.empty
okObject (ToolFailed e) = expectationFailure ("tool failed: " ++ T.unpack e) >> pure KM.empty
okObject (ToolTimedOut _) = expectationFailure "tool timed out" >> pure KM.empty

field :: T.Text -> KM.KeyMap Value -> Maybe Value
field k = KM.lookup (Key.fromText k)

results :: KM.KeyMap Value -> [KM.KeyMap Value]
results o = case field "results" o of
  Just (Array xs) -> [ r | Object r <- V.toList xs ]
  _ -> []

resultIds :: KM.KeyMap Value -> [T.Text]
resultIds o = [ i | r <- results o, Just (String i) <- [field "id" r] ]

num :: T.Text -> KM.KeyMap Value -> Maybe Double
num k o = field k o >>= parseMaybe parseJSON

spec :: Spec
spec = describe "MCP search_semantic (callTool)" $ do
  it "is listed among the tools" $
    [ n | (n, _, _) <- allTools, n == "search_semantic" ] `shouldBe` ["search_semantic"]

  it "Hybrid search through MCP: at most limit ranked nodes with per-component scores" $ do
    calls <- newIORef []
    o <- okObject =<< search fixture (setupWith defaultEmbeddingConfig (Just (stubPort calls (pure (Right authVector)))))
           [("query", String "authentication"), ("limit", Number 5)]
    field "mode_used" o `shouldBe` Just (String "hybrid")
    field "fallback_reason" o `shouldBe` Nothing
    length (results o) `shouldSatisfy` (\k -> k > 0 && k <= 5)
    take 3 (resultIds o) `shouldBe` ["login", "session", "token"]
    let keys = ["id", "label", "kind", "source_file", "community_id", "score", "text_score"
               , "embedding_score", "community_score"]
    mapM_ (\r -> [ k | k <- keys, field k r == Nothing ] `shouldBe` []) (results o)
    case results o of
      (top : _) -> do
        field "label" top `shouldBe` Just (String "LoginService")
        num "text_score" top `shouldBe` Just 0
        num "community_score" top `shouldBe` Just 1
        num "embedding_score" top `shouldSatisfy` maybe False (> 0.99)
      [] -> expectationFailure "no results"
    length <$> readIORef calls `shouldReturn` 1

  it "Query prefix applied: the port receives queryPrefix <> query, without the document prefix" $ do
    calls <- newIORef []
    let emb = defaultEmbeddingConfig { embQueryPrefix = "search_query: ", embDocPrefix = "search_document: " }
    _ <- okObject =<< search fixture (setupWith emb (Just (stubPort calls (pure (Right authVector)))))
           [("query", String "auth")]
    sent <- readIORef calls
    map snd sent `shouldBe` ["search_query: auth"]
    map (embDocPrefix . fst) sent `shouldBe` [""]

  it "Fallback reported through MCP: an unreachable provider gives text results and provider_error" $ do
    calls <- newIORef []
    o <- okObject =<< search fixture (setupWith defaultEmbeddingConfig
           (Just (stubPort calls (pure (Left "Embedding API error: connection refused")))))
           [("query", String "login service"), ("mode", String "embedding")]
    field "mode_used" o `shouldBe` Just (String "text")
    field "mode_requested" o `shouldBe` Just (String "embedding")
    field "fallback_reason" o `shouldBe` Just (String "provider_error")
    resultIds o `shouldBe` ["login"]

  it "treats an exception thrown by the port as provider_error, not a failed call" $ do
    calls <- newIORef []
    o <- okObject =<< search fixture (setupWith defaultEmbeddingConfig
           (Just (stubPort calls (throwIO (ErrorCall "socket closed")))))
           [("query", String "login")]
    field "fallback_reason" o `shouldBe` Just (String "provider_error")

  it "falls back with embeddings_disabled when the server has no query embedder" $ do
    o <- okObject =<< search fixture defaultSemanticSearchSetup [("query", String "login")]
    (field "mode_used" o, field "fallback_reason" o)
      `shouldBe` (Just (String "text"), Just (String "embeddings_disabled"))

  it "falls back with no_embeddings, without calling the provider, on a graph without vectors" $ do
    calls <- newIORef []
    o <- okObject =<< search fixture { gEmbeddings = Nothing }
           (setupWith defaultEmbeddingConfig (Just (stubPort calls (pure (Right authVector)))))
           [("query", String "login")]
    (field "mode_used" o, field "fallback_reason" o)
      `shouldBe` (Just (String "text"), Just (String "no_embeddings"))
    readIORef calls `shouldReturn` []

  it "falls back with dimension_mismatch when the query vector has another dimension" $ do
    calls <- newIORef []
    o <- okObject =<< search fixture
           (setupWith defaultEmbeddingConfig (Just (stubPort calls (pure (Right (VU.replicate 4 0.5))))))
           [("query", String "login")]
    field "fallback_reason" o `shouldBe` Just (String "dimension_mismatch")

  it "text mode never calls the provider" $ do
    calls <- newIORef []
    o <- okObject =<< search fixture (setupWith defaultEmbeddingConfig (Just (stubPort calls (pure (Right authVector)))))
           [("query", String "exporter renderer"), ("mode", String "text")]
    (field "mode_used" o, field "fallback_reason" o) `shouldBe` (Just (String "text"), Nothing)
    resultIds o `shouldBe` ["csv", "pdf"]
    readIORef calls `shouldReturn` []

  it "embed_queries: false never calls the provider and reports embeddings_disabled" $ do
    calls <- newIORef []
    let setup = SemanticSearchSetup defaultSemanticSearchConfig { sscEmbedQueries = False }
                  defaultEmbeddingConfig (Just (stubPort calls (pure (Right authVector))))
    o <- okObject =<< search fixture setup [("query", String "login")]
    (field "mode_used" o, field "fallback_reason" o)
      `shouldBe` (Just (String "text"), Just (String "embeddings_disabled"))
    resultIds o `shouldBe` ["login"]
    readIORef calls `shouldReturn` []

  it "a zero-norm query vector reports provider_error, not hybrid" $ do
    calls <- newIORef []
    o <- okObject =<< search fixture
           (setupWith defaultEmbeddingConfig (Just (stubPort calls (pure (Right (VU.replicate 3 0))))))
           [("query", String "login")]
    (field "mode_used" o, field "fallback_reason" o)
      `shouldBe` (Just (String "text"), Just (String "provider_error"))

  describe "a provider slower than the request deadline" $ do
    -- The stub blocks behind the real client's exception guard
    -- ('catchProviderErrors', the catch-all around every embedding request).
    let slowPort calls = stubPort calls
          (catchProviderErrors (threadDelay 10000000 >> pure (Right authVector)))

    it "times out in time and returns the text ranking as partial (embedding_timeout)" $ do
      calls <- newIORef []
      t0 <- getMonotonicTimeNSec
      r <- search fixture (setupWith defaultEmbeddingConfig (Just (slowPort calls)))
             [("query", String "login service"), ("requestTimeoutMs", Number 200)]
      t1 <- getMonotonicTimeNSec
      (fromIntegral (t1 - t0) / 1e9 :: Double) `shouldSatisfy` (< 5)
      case r of
        ToolTimedOut (Just (Object p)) -> do
          field "mode_used" p `shouldBe` Just (String "text")
          field "mode_requested" p `shouldBe` Just (String "hybrid")
          field "fallback_reason" p `shouldBe` Just (String "embedding_timeout")
          resultIds p `shouldBe` ["login"]
        ToolTimedOut other -> expectationFailure ("unexpected partial: " ++ show other)
        ToolDone v -> expectationFailure ("expected a timeout, got " ++ show v)
        ToolFailed e -> expectationFailure ("expected a timeout, failed: " ++ T.unpack e)
      length <$> readIORef calls `shouldReturn` 1

    it "the client guard re-throws a timeout but turns other exceptions into Left" $ do
      blocked <- timeout 100000 (catchProviderErrors (threadDelay 10000000 >> pure (Right ())))
      blocked `shouldBe` (Nothing :: Maybe (Either T.Text ()))
      failed <- catchProviderErrors (throwIO (ErrorCall "refused") :: IO (Either T.Text ()))
      either (T.isInfixOf "refused") (const False) failed `shouldBe` True

  it "Invalid mode: an error naming mode and the accepted values" $ do
    r <- search fixture defaultSemanticSearchSetup [("query", String "login"), ("mode", String "fuzzy")]
    case r of
      ToolDone (Left err) -> do
        err `shouldSatisfy` T.isInfixOf "mode"
        err `shouldSatisfy` T.isInfixOf "hybrid, text, embedding"
      _ -> expectationFailure "expected an argument error"

  it "a missing query is an error naming query" $ do
    r <- search fixture defaultSemanticSearchSetup [("mode", String "text")]
    case r of
      ToolDone (Left err) -> err `shouldSatisfy` T.isInfixOf "query"
      _ -> expectationFailure "expected an argument error"

  it "clamps limit to maxRequestNodes" $ do
    calls <- newIORef []
    o <- okObject =<< search fixture (setupWith defaultEmbeddingConfig (Just (stubPort calls (pure (Right authVector)))))
           [("query", String "x"), ("limit", Number 50), ("maxRequestNodes", Number 2)]
    length (results o) `shouldBe` 2

  it "searches the live graph after a cypher_mutate" $ withSystemTempDirectory "mcp-semantic" $ \dir -> do
    srv <- newSessionServer defaultMcpLimits (dir </> "memory") fixture fixtureComms
    _ <- callTool srv "cypher_mutate"
           (KM.fromList [("query", String "MATCH (n) WHERE n.id = 'audit' SET n.label = 'AuthenticationAudit'")])
    o <- okObject =<< callTool srv "search_semantic"
           (KM.fromList [("query", String "authentication"), ("mode", String "text")])
    resultIds o `shouldBe` ["audit"]
