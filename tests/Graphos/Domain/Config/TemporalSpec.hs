{-# LANGUAGE ScopedTypeVariables #-}
-- | The @temporal:@ section of graphos.yaml (temporal-context-scoring, task 1.1).
module Graphos.Domain.Config.TemporalSpec (spec) where

import Data.Aeson (Value, decode, encode)
import qualified Data.ByteString.Char8 as BC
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
loadYaml doc = withSystemTempDirectory "temporal-config" $ \dir -> do
  let path = dir </> "graphos.yaml"
  writeFile path doc
  loadConfigFrom path

spec :: Spec
spec = describe "Graphos.Domain.Config.Temporal" $ do
  it "defaults to a 7-day half-life, max_boost 2.0 and min_boost 0.1" $
    defaultTemporalConfig `shouldBe` TemporalConfig 7 2.0 0.1

  it "uses the defaults when the section is absent" $ do
    yamlErrors "output: out\n" `shouldBe` []
    cfg <- loadYaml "output: out\n"
    gcTemporal cfg `shouldBe` defaultTemporalConfig

  it "parses a valid section, defaulting missing keys" $ do
    let doc = "temporal:\n  half_life_days: 14\n  max_boost: 3\n"
    yamlErrors doc `shouldBe` []
    cfg <- loadYaml doc
    gcTemporal cfg `shouldBe` TemporalConfig 14 3 0.1

  it "rejects half_life_days: 0" $
    yamlErrors "temporal:\n  half_life_days: 0\n"
      `shouldSatisfy` any (\e -> "temporal.half_life_days" `isIn` e)

  it "rejects min_boost > max_boost" $
    yamlErrors "temporal:\n  min_boost: 3\n  max_boost: 2\n"
      `shouldSatisfy` any (\e -> "temporal.min_boost" `isIn` e)

  it "rejects a negative min_boost" $
    yamlErrors "temporal:\n  min_boost: -0.5\n"
      `shouldSatisfy` any (\e -> "temporal.min_boost" `isIn` e)

  it "rejects a mistyped value" $
    yamlErrors "temporal:\n  half_life_days: soon\n"
      `shouldSatisfy` any (\e -> "temporal" `isIn` e)

  it "validateTemporalConfig accepts the defaults and min_boost == max_boost" $ do
    validateTemporalConfig defaultTemporalConfig `shouldBe` Right ()
    validateTemporalConfig (TemporalConfig 1 1 1) `shouldBe` Right ()

  it "round-trips through JSON" $
    (decode (encode (TemporalConfig 3.5 1.5 0.2)) :: Maybe TemporalConfig)
      `shouldBe` Just (TemporalConfig 3.5 1.5 0.2)

  it "merges project over global when the project section is non-default" $ do
    let global = defaultGraphosConfig { gcTemporal = TemporalConfig 30 2 0.1 }
        project = defaultGraphosConfig { gcTemporal = TemporalConfig 1 2 0.1 }
    gcTemporal (mergeGraphosConfig global project) `shouldBe` TemporalConfig 1 2 0.1
    gcTemporal (mergeGraphosConfig global defaultGraphosConfig) `shouldBe` TemporalConfig 30 2 0.1
  where
    isIn :: String -> String -> Bool
    isIn needle hay = any (\i -> take (length needle) (drop i hay) == needle) [0 .. length hay]
