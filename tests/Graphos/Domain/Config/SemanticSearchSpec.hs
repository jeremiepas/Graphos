-- | The @semantic_search:@ section of graphos.yaml (semantic-node-search, task 1.1).
module Graphos.Domain.Config.SemanticSearchSpec (spec) where

import Data.Aeson (Value, decode, encode)
import qualified Data.ByteString.Char8 as BC
import Data.List (isInfixOf)
import qualified Data.Yaml as Yaml
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Graphos.Domain.Config
import Graphos.Infrastructure.Config (loadConfigFrom)

-- | Validation errors of a YAML document (as the loader computes them).
yamlErrors :: String -> [String]
yamlErrors doc = case Yaml.decodeEither' (BC.pack doc) :: Either Yaml.ParseException Value of
  Right v  -> configSectionErrors v
  Left err -> ["unparsable test document: " ++ show err]

loadYaml :: String -> IO GraphosConfig
loadYaml doc = withSystemTempDirectory "semantic-search-config" $ \dir -> do
  let path = dir </> "graphos.yaml"
  writeFile path doc
  loadConfigFrom path

spec :: Spec
spec = describe "Graphos.Domain.Config.SemanticSearch" $ do
  it "defaults to weights 1.0 / 0.7 / 0.3" $
    defaultSemanticSearchConfig `shouldBe` SemanticSearchConfig 1.0 0.7 0.3 True

  it "uses the defaults when the section is absent" $ do
    yamlErrors "output: out\n" `shouldBe` []
    cfg <- loadYaml "output: out\n"
    gcSemanticSearch cfg `shouldBe` defaultSemanticSearchConfig

  it "parses a partial section, defaulting the missing weights" $ do
    let doc = "semantic_search:\n  embedding_weight: 2\n"
    yamlErrors doc `shouldBe` []
    cfg <- loadYaml doc
    gcSemanticSearch cfg `shouldBe` SemanticSearchConfig 1.0 2 0.3 True

  it "parses a complete section" $ do
    let doc = "semantic_search:\n  text_weight: 0.5\n  embedding_weight: 1.5\n  community_weight: 0\n"
    yamlErrors doc `shouldBe` []
    cfg <- loadYaml doc
    gcSemanticSearch cfg `shouldBe` SemanticSearchConfig 0.5 1.5 0 True

  it "rejects a negative weight, naming the key" $
    yamlErrors "semantic_search:\n  community_weight: -1\n"
      `shouldSatisfy` any ("semantic_search.community_weight" `isInfixOf`)

  it "rejects a mistyped weight" $
    yamlErrors "semantic_search:\n  text_weight: high\n"
      `shouldSatisfy` any ("semantic_search" `isInfixOf`)

  it "rejects weights that sum to 0" $ do
    yamlErrors "semantic_search:\n  text_weight: 0\n  embedding_weight: 0\n  community_weight: 0\n"
      `shouldSatisfy` any ("sum to 0" `isInfixOf`)
    validateSemanticSearchConfig (SemanticSearchConfig 0 0 0 True) `shouldSatisfy` either (const True) (const False)
    validateSemanticSearchConfig (SemanticSearchConfig 0 0 0.1 True) `shouldBe` Right ()

  it "embed_queries defaults to true and parses false" $ do
    sscEmbedQueries defaultSemanticSearchConfig `shouldBe` True
    let doc = "semantic_search:\n  embed_queries: false\n"
    yamlErrors doc `shouldBe` []
    cfg <- loadYaml doc
    gcSemanticSearch cfg `shouldBe` defaultSemanticSearchConfig { sscEmbedQueries = False }

  it "rejects a mistyped embed_queries" $
    yamlErrors "semantic_search:\n  embed_queries: sometimes\n"
      `shouldSatisfy` any ("semantic_search" `isInfixOf`)

  it "round-trips through JSON" $
    (decode (encode (SemanticSearchConfig 0.2 0.4 0.6 False)) :: Maybe SemanticSearchConfig)
      `shouldBe` Just (SemanticSearchConfig 0.2 0.4 0.6 False)

  it "merges project over global when the project section is non-default" $ do
    let global = defaultGraphosConfig { gcSemanticSearch = SemanticSearchConfig 2 0 0 True }
        project = defaultGraphosConfig { gcSemanticSearch = SemanticSearchConfig 1 1 1 True }
    gcSemanticSearch (mergeGraphosConfig global project) `shouldBe` SemanticSearchConfig 1 1 1 True
    gcSemanticSearch (mergeGraphosConfig global defaultGraphosConfig) `shouldBe` SemanticSearchConfig 2 0 0 True
