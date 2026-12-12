-- | Hybrid node ranking (semantic-node-search, tasks 2.1–2.3): a hand-built
-- graph with fixed vectors, no network.
module Graphos.UseCase.SemanticSearchSpec (spec) where

import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Text.Short (fromText)
import qualified Data.Vector.Unboxed as VU
import Test.Hspec

import Graphos.Domain.Config (SemanticSearchConfig(..), defaultSemanticSearchConfig
                             , EmbeddingConfig(..), defaultEmbeddingConfig)
import Graphos.Domain.Graph (Graph, buildGraph, gEmbeddings)
import Graphos.Domain.Types (Node(..), FileType(..), NodeId, CommunityId, extractionFromLists)
import Graphos.UseCase.SemanticSearch

mkNode :: T.Text -> T.Text -> Node
mkNode i lbl = Node
  { nodeId = i, nodeLabel = fromText lbl
  , nodeFileType = CodeFile, nodeSourceFile = fromText "src/App.hs", nodeSource = Nothing
  , nodeLineStart = Nothing, nodeLineEnd = Nothing, nodeCommunityId = Nothing
  , nodeDegree = Nothing, nodeIsBridge = Nothing, nodeExtra = Nothing
  , nodeKind = Just (fromText "class"), nodeSignature = Nothing, nodePresentBits = 0 }

withVectors :: [(NodeId, [Double])] -> Graph -> Graph
withVectors vs g = g { gEmbeddings = Just (Map.fromList [ (i, VU.fromList v) | (i, v) <- vs ]) }

-- | @login@ and @session@ (community 1) are about authentication, @csv@
-- (community 2) about exporting, @audit@ (community 1) has no vector, and
-- @conv@ sits in the chat community 0.
graph :: Graph
graph = withVectors
  [ ("login",   [1, 0, 0])
  , ("session", [0.8, 0.6, 0])
  , ("csv",     [0, 0, 1])
  , ("conv",    [1, 0, 0]) ]
  (buildGraph False (extractionFromLists
    [ mkNode "login" "LoginService", mkNode "session" "SessionStore"
    , mkNode "csv" "CsvExporter", mkNode "audit" "AuditLog", mkNode "conv" "how does auth work" ]
    []))

nodeComm :: Map.Map NodeId CommunityId
nodeComm = Map.fromList [("login", 1), ("session", 1), ("audit", 1), ("csv", 2), ("conv", 0)]

-- | The embedded "how does authentication work": close to @login@.
authQuery :: VU.Vector Double
authQuery = VU.fromList [0.9, 0.1, 0.05]

ids :: [SearchHit] -> [NodeId]
ids = map (nodeId . shNode)

spec :: Spec
spec = describe "Graphos.UseCase.SemanticSearch" $ do
  describe "rankNodes (hybrid score)" $ do
    it "Conceptual match without shared words: LoginService ranks above CsvExporter" $ do
      let hits = rankNodes defaultSemanticSearchConfig nodeComm graph HybridMode (Just authQuery)
                   "how does authentication work"
      ids hits `shouldSatisfy` (\xs -> take 1 xs == ["login"])
      ids hits `shouldSatisfy` (\xs -> case (lookupIdx "login" xs, lookupIdx "csv" xs) of
                                         (Just a, Just b) -> a < b
                                         (Just _, Nothing) -> True
                                         _ -> False)
      -- neither label contains a query term
      map shTextScore hits `shouldSatisfy` all (== 0)

    it "computes each component and the weighted total" $ do
      let hits = rankNodes defaultSemanticSearchConfig nodeComm graph HybridMode (Just authQuery) "login"
          q = VU.toList authQuery
          cosLogin = (authQuery VU.! 0) / sqrt (sum (map (^ (2 :: Int)) q))
      case [ h | h <- hits, nodeId (shNode h) == "login" ] of
        [login] -> do
          shTextScore login `shouldBe` 1
          shEmbeddingScore login `shouldSatisfy` (\e -> abs (e - cosLogin) < 1e-12)
          shCommunityScore login `shouldBe` 1
          shScore login `shouldSatisfy` (\s -> abs (s - (1.0 + 0.7 * cosLogin + 0.3)) < 1e-12)
        other -> expectationFailure ("expected one login hit, got " ++ show (length other))

    it "gives the community bonus to a node without a vector that shares a top-5 community" $ do
      let hits = rankNodes defaultSemanticSearchConfig nodeComm graph HybridMode (Just authQuery) "zzz"
          audit = [ h | h <- hits, nodeId (shNode h) == "audit" ]
      map shEmbeddingScore audit `shouldBe` [0]
      map shCommunityScore audit `shouldBe` [1]
      map shScore audit `shouldBe` [0.3]

    it "clamps a negative cosine to 0" $ do
      let hits = rankNodes defaultSemanticSearchConfig nodeComm graph EmbeddingMode
                   (Just (VU.fromList [0, 0, -1])) "x"
      -- csv has cosine -1: no score on any component, so left out
      ids hits `shouldNotContain` ["csv"]
      map shEmbeddingScore hits `shouldSatisfy` all (>= 0)

    it "never ranks community 0 (conversation) nodes" $ do
      let hits = rankNodes defaultSemanticSearchConfig nodeComm graph HybridMode (Just authQuery) "how does auth work"
      ids hits `shouldNotContain` ["conv"]

    it "excludes nodes whose total is 0" $ do
      let hits = rankNodes defaultSemanticSearchConfig nodeComm graph TextMode Nothing "exporter"
      ids hits `shouldBe` ["csv"]

    it "Deterministic tie-break: equal totals are ordered by node id ascending, on every run" $ do
      let g = buildGraph False (extractionFromLists
                [ mkNode "b" "AuthB", mkNode "c" "AuthC", mkNode "a" "AuthA" ] [])
          run = ids (rankNodes defaultSemanticSearchConfig Map.empty g HybridMode Nothing "auth")
      run `shouldBe` ["a", "b", "c"]
      mapM_ (\_ -> ids (rankNodes defaultSemanticSearchConfig Map.empty g HybridMode Nothing "auth")
                     `shouldBe` run) [1 .. 5 :: Int]

    it "Text mode ignores embeddings: equals hybrid with every embedding score 0 and community weight 0" $ do
      let q = "login session store"
          textRun = rankNodes defaultSemanticSearchConfig nodeComm graph TextMode (Just authQuery) q
          noEmb = rankNodes defaultSemanticSearchConfig { sscCommunityWeight = 0 } nodeComm
                    graph { gEmbeddings = Nothing } HybridMode Nothing q
      map (\h -> (nodeId (shNode h), shScore h)) textRun
        `shouldBe` map (\h -> (nodeId (shNode h), shScore h)) noEmb
      map shEmbeddingScore textRun `shouldSatisfy` all (== 0)
      map shCommunityScore textRun `shouldSatisfy` all (== 0)

    it "honours configured weights" $ do
      let w = SemanticSearchConfig 0 1 0 True
          hits = rankNodes w nodeComm graph HybridMode (Just authQuery) "csv exporter"
      take 1 (ids hits) `shouldBe` ["login"]

  describe "text score" $ do
    it "is the share of query terms found in the label" $ do
      textScore (searchTerms "login service export") "loginservice" `shouldBe` (2 / 3)
    it "drops short words, punctuation and duplicates from the query" $
      searchTerms "How does auth, auth work?" `shouldBe` ["how", "does", "auth", "work"]

  describe "fallback (resolveMode / semanticSearch)" $ do
    it "Graph built without embeddings: hybrid equals text and reports no_embeddings" $ do
      let bare = graph { gEmbeddings = Nothing }
          r = semanticSearch defaultSemanticSearchConfig nodeComm bare HybridMode QueryNotEmbedded "login store" 10
          t = semanticSearch defaultSemanticSearchConfig nodeComm bare TextMode QueryNotEmbedded "login store" 10
      srModeUsed r `shouldBe` TextMode
      srFallback r `shouldBe` Just NoEmbeddings
      srHits r `shouldBe` srHits t
      fallbackReasonName NoEmbeddings `shouldBe` "no_embeddings"
      needsQueryEmbedding HybridMode bare `shouldBe` False

    it "embeddings disabled: falls back with embeddings_disabled" $ do
      let r = semanticSearch defaultSemanticSearchConfig nodeComm graph EmbeddingMode QueryEmbeddingDisabled "login" 10
      (srModeUsed r, srFallback r) `shouldBe` (TextMode, Just EmbeddingsDisabled)
      fallbackReasonName EmbeddingsDisabled `shouldBe` "embeddings_disabled"

    it "provider error: falls back with provider_error" $ do
      let r = semanticSearch defaultSemanticSearchConfig nodeComm graph HybridMode
                (QueryEmbeddingFailed "connection refused") "login" 10
      (srModeUsed r, srFallback r) `shouldBe` (TextMode, Just ProviderError)
      ids (srHits r) `shouldBe` ["login"]
      fallbackReasonName ProviderError `shouldBe` "provider_error"

    it "Model mismatch: 768-dimension vectors and a 1024-dimension query fall back with dimension_mismatch" $ do
      let g768 = withVectors [("login", replicate 768 0.1)] graph
          r = semanticSearch defaultSemanticSearchConfig nodeComm g768 HybridMode
                (QueryVector (VU.replicate 1024 0.1)) "login" 10
      storedDimension g768 `shouldBe` Just 768
      (srModeUsed r, srFallback r) `shouldBe` (TextMode, Just DimensionMismatch)
      fallbackReasonName DimensionMismatch `shouldBe` "dimension_mismatch"

    it "a zero-norm query vector falls back with provider_error" $ do
      let r = semanticSearch defaultSemanticSearchConfig nodeComm graph HybridMode
                (QueryVector (VU.replicate 3 0)) "login" 10
      (srModeUsed r, srFallback r) `shouldBe` (TextMode, Just ProviderError)
      ids (srHits r) `shouldBe` ["login"]

    it "a query vector with a non-finite component falls back with provider_error" $ do
      let nan = 0 / 0 :: Double
          inf = 1 / 0 :: Double
      mapM_ (\v -> resolveMode HybridMode graph (QueryVector (VU.fromList v)) `shouldBe` Left ProviderError)
        [[nan, 0, 0], [1, inf, 0], [1, 0, negate inf]]

    it "a pending query embedding resolves to embedding_timeout" $ do
      let r = semanticSearch defaultSemanticSearchConfig nodeComm graph HybridMode QueryEmbeddingPending "login" 10
      (srModeUsed r, srFallback r) `shouldBe` (TextMode, Just EmbeddingTimeout)
      fallbackReasonName EmbeddingTimeout `shouldBe` "embedding_timeout"

    it "uses the requested mode when the query vector fits" $ do
      let r = semanticSearch defaultSemanticSearchConfig nodeComm graph HybridMode (QueryVector authQuery) "x" 2
      (srModeUsed r, srFallback r) `shouldBe` (HybridMode, Nothing)
      length (srHits r) `shouldBe` 2

    it "text mode never needs the query embedded" $ do
      needsQueryEmbedding TextMode graph `shouldBe` False
      needsQueryEmbedding EmbeddingMode graph `shouldBe` True
      resolveMode TextMode graph QueryNotEmbedded `shouldBe` Right (TextMode, Nothing)

  describe "modes" $ do
    it "parses the three mode names and rejects others" $ do
      map parseSearchMode ["text", "embedding", "hybrid", "Hybrid"]
        `shouldBe` map Just [TextMode, EmbeddingMode, HybridMode, HybridMode]
      parseSearchMode "fuzzy" `shouldBe` Nothing

  describe "Query prefix applied" $
    it "sends queryPrefix <> query and clears the document prefix" $ do
      let cfg = defaultEmbeddingConfig { embQueryPrefix = "search_query: ", embDocPrefix = "search_document: " }
          (cfg', text) = queryEmbeddingInput cfg "auth"
      text `shouldBe` "search_query: auth"
      embDocPrefix cfg' `shouldBe` ""
  where
    lookupIdx x xs = lookup x (zip xs [0 :: Int ..])
