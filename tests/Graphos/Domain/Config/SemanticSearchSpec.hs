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
    defaultSemanticSearchConfig `shouldBe` SemanticSearchConfig 1.0 0.7 0.3

  it "uses the defaults when the section is absent" $ do
    yamlErrors "output: out\n" `shouldBe` []
    cfg <- loadYaml "output: out\n"
    gcSemanticSearch cfg `shouldBe` defaultSemanticSearchConfig

  it "parses a partial section, defaulting the missing weights" $ do
    let doc = "semantic_search:\n  embedding_weight: 2\n"
    yamlErrors doc `shouldBe` []
    cfg <- loadYaml doc
    gcSemanticSearch cfg `shouldBe` SemanticSearchConfig 1.0 2 0.3

  it "parses a complete section" $ do
    let doc = "semantic_search:\n  text_weight: 0.5\n  embedding_weight: 1.5\n  community_weight: 0\n"
    yamlErrors doc `shouldBe` []
    cfg <- loadYaml doc
    gcSemanticSearch cfg `shouldBe` SemanticSearchConfig 0.5 1.5 0

  it "rejects a negative weight, naming the key" $
    yamlErrors "semantic_search:\n  community_weight: -1\n"
      `shouldSatisfy` any ("semantic_search.community_weight" `isInfixOf`)

  it "rejects a mistyped weight" $
    yamlErrors "semantic_search:\n  text_weight: high\n"
      `shouldSatisfy` any ("semantic_search" `isInfixOf`)

  it "round-trips through JSON" $
    (decode (encode (SemanticSearchConfig 0.2 0.4 0.6)) :: Maybe SemanticSearchConfig)
      `shouldBe` Just (SemanticSearchConfig 0.2 0.4 0.6)

  it "merges project over global when the project section is non-default" $ do
    let global = defaultGraphosConfig { gcSemanticSearch = SemanticSearchConfig 2 0 0 }
        project = defaultGraphosConfig { gcSemanticSearch = SemanticSearchConfig 1 1 1 }
    gcSemanticSearch (mergeGraphosConfig global project) `shouldBe` SemanticSearchConfig 1 1 1
    gcSemanticSearch (mergeGraphosConfig global defaultGraphosConfig) `shouldBe` SemanticSearchConfig 2 0 0
