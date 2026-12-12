-- | The @summarization:@ section of graphos.yaml (conversation-summarization,
-- task 1.1).
module Graphos.Domain.Config.SummarizationSpec (spec) where

import Data.Aeson (Value)
import qualified Data.ByteString.Char8 as BC
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Yaml as Yaml
import System.Environment (setEnv, unsetEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Graphos.Domain.Config
import Graphos.Infrastructure.Config (loadConfigFrom, loadConfigLayered)
import Graphos.Infrastructure.LLM.OpenAI (ChatRequest(..), resolveEnvVars, summarizationRequest, summarizeWithLLM)

-- | Validation errors of a YAML document (as the loader computes them).
yamlErrors :: String -> [String]
yamlErrors doc = case Yaml.decodeEither' (BC.pack doc) :: Either Yaml.ParseException Value of
  Right v  -> configSectionErrors v
  Left err -> ["unparsable test document: " ++ show err]

loadYaml :: String -> IO GraphosConfig
loadYaml doc = withSystemTempDirectory "summarization-config" $ \dir -> do
  let path = dir </> "graphos.yaml"
  writeFile path doc
  loadConfigFrom path

-- | Merge a global and a project graphos.yaml as the CLI does.
layered :: String -> String -> IO GraphosConfig
layered globalDoc projectDoc = withSystemTempDirectory "summarization-layered" $ \dir -> do
  let g = dir </> "global.yaml"
      p = dir </> "graphos.yaml"
  writeFile g globalDoc
  writeFile p projectDoc
  loadConfigLayered False g p

spec :: Spec
spec = describe "Graphos.Domain.Config.Summarization" $ do
  describe "global + project merge (data-egress sections win by presence)" $ do
    it "a project provider: none beats a global provider" $ do
      cfg <- layered "summarization:\n  provider: openai\n  model: gpt-4o-mini\n"
                     "summarization:\n  provider: none\n"
      smProvider (gcSummarization cfg) `shouldBe` "none"

    it "the global section applies when the project has none" $ do
      cfg <- layered "summarization:\n  provider: openai\n  model: gpt-4o-mini\n" "output: out\n"
      smProvider (gcSummarization cfg) `shouldBe` "openai"

    it "a project embedding.enabled: false beats a global enabled embedding" $ do
      cfg <- layered "embedding:\n  enabled: true\n  baseUrl: https://remote.example.test/v1\n"
                     "embedding:\n  enabled: false\n"
      embEnabled (gcEmbedding cfg) `shouldBe` False
      embBaseUrl (gcEmbedding cfg) `shouldBe` embBaseUrl defaultEmbeddingConfig

    it "a project labeling section equal to the local default beats a global remote one" $ do
      cfg <- layered "labeling:\n  provider: openai\n  baseUrl: https://remote.example.test/v1\n"
                     "labeling:\n  provider: ollama\n"
      gcLabeling cfg `shouldBe` defaultLabelingConfig

    it "a project vision.enabled: false beats a global enabled vision" $ do
      cfg <- layered "vision:\n  enabled: true\n" "vision:\n  enabled: false\n"
      vcEnabled (gcVision cfg) `shouldBe` False

    it "a project semantic_search section beats a global embed_queries: false or true" $ do
      optOut <- layered "semantic_search:\n  text_weight: 2\n" "semantic_search:\n  embed_queries: false\n"
      sscEmbedQueries (gcSemanticSearch optOut) `shouldBe` False
      explicitDefault <- layered "semantic_search:\n  embed_queries: false\n" "semantic_search:\n  embed_queries: true\n"
      sscEmbedQueries (gcSemanticSearch explicitDefault) `shouldBe` True

    it "every data-egress section falls back to the global one when the project omits it" $ do
      cfg <- layered "embedding:\n  enabled: true\nvision:\n  enabled: true\n" "output: out\n"
      embEnabled (gcEmbedding cfg) `shouldBe` True
      vcEnabled (gcVision cfg) `shouldBe` True

    it "other sections keep the equality-with-default rule" $ do
      let g = defaultGraphosConfig { gcSummarization = defaultSummarizationConfig { smProvider = "openai" } }
      smProvider (gcSummarization (mergeGraphosConfig g defaultGraphosConfig)) `shouldBe` "openai"
      smProvider (gcSummarization (mergeGraphosConfigPresent ["summarization"] g defaultGraphosConfig))
        `shouldBe` "none"
      egressSections `shouldBe` ["summarization", "embedding", "labeling", "vision", "semantic_search"]

  it "shows a chat request without its API key or header values" $ do
    let cfg = defaultSummarizationConfig
          { smProvider = "openai", smApiKey = "sk-live-secret"
          , smHeaders = Map.fromList [("X-Token", "hdr-secret")] }
        shown = show (summarizationRequest cfg "p")
    shown `shouldSatisfy` (not . ("sk-live-secret" `isInfixOf`))
    shown `shouldSatisfy` (not . ("hdr-secret" `isInfixOf`))
    shown `shouldSatisfy` ("<redacted>" `isInfixOf`)
    shown `shouldSatisfy` ("X-Token" `isInfixOf`)

  it "defaults to provider none, 100 tokens and 10 seconds" $ do
    smProvider defaultSummarizationConfig `shouldBe` "none"
    smMaxTokens defaultSummarizationConfig `shouldBe` 100
    smTimeoutSeconds defaultSummarizationConfig `shouldBe` 10
    summarizationEnabled defaultSummarizationConfig `shouldBe` False
    validateSummarizationConfig defaultSummarizationConfig `shouldBe` Right ()

  it "uses the defaults when the section is absent" $ do
    yamlErrors "output: out\n" `shouldBe` []
    cfg <- loadYaml "output: out\n"
    gcSummarization cfg `shouldBe` defaultSummarizationConfig

  it "parses provider: none as disabled" $ do
    let doc = "summarization:\n  provider: none\n"
    yamlErrors doc `shouldBe` []
    cfg <- loadYaml doc
    gcSummarization cfg `shouldBe` defaultSummarizationConfig
    summarizationEnabled (gcSummarization cfg) `shouldBe` False

  it "parses a fully specified section" $ do
    let doc = unlines
          [ "summarization:"
          , "  provider: openai"
          , "  model: gpt-4o-mini"
          , "  base_url: https://api.example.test/v1"
          , "  api_key: ${GRAPHOS_TEST_SUMMARY_KEY}"
          , "  headers:"
          , "    X-Team: ${GRAPHOS_TEST_SUMMARY_TEAM}"
          , "  max_tokens: 60"
          , "  timeout_seconds: 4"
          ]
    yamlErrors doc `shouldBe` []
    cfg <- gcSummarization <$> loadYaml doc
    cfg `shouldBe` SummarizationConfig
      { smProvider = "openai", smModel = "gpt-4o-mini", smBaseUrl = "https://api.example.test/v1"
      , smApiKey = "${GRAPHOS_TEST_SUMMARY_KEY}"
      , smHeaders = Map.fromList [("X-Team", "${GRAPHOS_TEST_SUMMARY_TEAM}")]
      , smMaxTokens = 60, smTimeoutSeconds = 4 }
    summarizationEnabled cfg `shouldBe` True

  it "keeps ${VAR} in api_key literal in the config and expands it at call time" $ do
    cfg <- gcSummarization <$> loadYaml
      "summarization:\n  provider: litellm\n  api_key: \"${GRAPHOS_TEST_SUMMARY_KEY}\"\n"
    smApiKey cfg `shouldBe` "${GRAPHOS_TEST_SUMMARY_KEY}"
    setEnv "GRAPHOS_TEST_SUMMARY_KEY" "sk-test-123"
    resolveEnvVars (crApiKey (summarizationRequest cfg "p")) `shouldBe` "sk-test-123"
    unsetEnv "GRAPHOS_TEST_SUMMARY_KEY"

  it "sends the configured bounds and connection in the chat request" $ do
    let cfg = defaultSummarizationConfig { smProvider = "ollama", smMaxTokens = 42, smTimeoutSeconds = 3 }
        req = summarizationRequest cfg "the prompt"
    crMaxTokens req `shouldBe` 42
    crTimeoutSeconds req `shouldBe` 3
    crProvider req `shouldBe` "ollama"
    crBaseUrl req `shouldBe` smBaseUrl cfg
    crPrompt req `shouldBe` "the prompt"

  it "turns an unreachable provider into a Left, not an exception (local refused port, no network)" $ do
    let cfg = defaultSummarizationConfig
          { smProvider = "ollama", smBaseUrl = "http://127.0.0.1:1/v1", smTimeoutSeconds = 2 }
    r <- summarizeWithLLM cfg "prompt"
    r `shouldSatisfy` either (const True) (const False)

  it "rejects an unknown provider, naming the key" $
    yamlErrors "summarization:\n  provider: claude\n"
      `shouldSatisfy` any ("summarization.provider" `isInfixOf`)

  it "rejects max_tokens and timeout_seconds below 1" $ do
    yamlErrors "summarization:\n  max_tokens: 0\n"
      `shouldSatisfy` any ("summarization.max_tokens" `isInfixOf`)
    yamlErrors "summarization:\n  timeout_seconds: 0\n"
      `shouldSatisfy` any ("summarization.timeout_seconds" `isInfixOf`)

  it "rejects a mistyped field" $
    yamlErrors "summarization:\n  max_tokens: many\n"
      `shouldSatisfy` any ("summarization" `isInfixOf`)

  it "rejects an enabled provider without a model" $
    yamlErrors "summarization:\n  provider: ollama\n  model: \"\"\n"
      `shouldSatisfy` any ("summarization.model" `isInfixOf`)
