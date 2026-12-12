-- | The @history_boost:@ section of graphos.yaml (conversation-reverse-index,
-- task 2.1).
module Graphos.Domain.Config.HistoryBoostSpec (spec) where

import Data.Aeson (Value, decode, encode)
import qualified Data.ByteString.Char8 as BC
import Data.List (isInfixOf)
import qualified Data.Yaml as Yaml
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Graphos.Domain.Config
import Graphos.Infrastructure.Config (loadConfigFrom)

yamlErrors :: String -> [String]
yamlErrors doc = case Yaml.decodeEither' (BC.pack doc) :: Either Yaml.ParseException Value of
  Right v  -> configSectionErrors v
  Left err -> ["unparsable test document: " ++ show err]

loadYaml :: String -> IO GraphosConfig
loadYaml doc = withSystemTempDirectory "history-boost-config" $ \dir -> do
  let path = dir </> "graphos.yaml"
  writeFile path doc
  loadConfigFrom path

spec :: Spec
spec = describe "Graphos.Domain.Config history_boost" $ do
  it "defaults to weight 0.25 and cap 2.0" $
    defaultHistoryBoostConfig `shouldBe` HistoryBoostConfig 0.25 2.0

  it "uses the defaults when the section is absent" $ do
    yamlErrors "output: out\n" `shouldBe` []
    cfg <- loadYaml "output: out\n"
    gcHistoryBoost cfg `shouldBe` defaultHistoryBoostConfig

  it "parses an explicit section, defaulting a missing key" $ do
    yamlErrors "history_boost:\n  weight: 0.5\n  cap: 3\n" `shouldBe` []
    cfg <- loadYaml "history_boost:\n  weight: 0.5\n  cap: 3\n"
    gcHistoryBoost cfg `shouldBe` HistoryBoostConfig 0.5 3
    cfg' <- loadYaml "history_boost:\n  cap: 1.5\n"
    gcHistoryBoost cfg' `shouldBe` HistoryBoostConfig 0.25 1.5

  it "rejects cap < 1" $
    yamlErrors "history_boost:\n  cap: 0.5\n" `shouldSatisfy` any ("history_boost.cap" `isInfixOf`)

  it "rejects a negative weight and a mistyped value" $ do
    yamlErrors "history_boost:\n  weight: -1\n" `shouldSatisfy` any ("history_boost.weight" `isInfixOf`)
    yamlErrors "history_boost:\n  weight: lots\n" `shouldSatisfy` any ("history_boost" `isInfixOf`)

  it "rejects an infinite cap or weight" $ do
    validateHistoryBoostConfig (HistoryBoostConfig 0.25 (1 / 0)) `shouldSatisfy` either ("history_boost.cap" `isInfixOf`) (const False)
    validateHistoryBoostConfig (HistoryBoostConfig (1 / 0) 2) `shouldSatisfy` either ("history_boost.weight" `isInfixOf`) (const False)
    yamlErrors "history_boost:\n  cap: .inf\n" `shouldSatisfy` any ("history_boost" `isInfixOf`)

  it "accepts cap == 1 (boost disabled)" $
    validateHistoryBoostConfig (HistoryBoostConfig 0.25 1) `shouldBe` Right ()

  it "round-trips through JSON" $
    (decode (encode (HistoryBoostConfig 0.4 1.75)) :: Maybe HistoryBoostConfig)
      `shouldBe` Just (HistoryBoostConfig 0.4 1.75)

  it "merges project over global when the project section is non-default" $ do
    let global = defaultGraphosConfig { gcHistoryBoost = HistoryBoostConfig 1 4 }
        project = defaultGraphosConfig { gcHistoryBoost = HistoryBoostConfig 0.1 1.2 }
    gcHistoryBoost (mergeGraphosConfig global project) `shouldBe` HistoryBoostConfig 0.1 1.2
    gcHistoryBoost (mergeGraphosConfig global defaultGraphosConfig) `shouldBe` HistoryBoostConfig 1 4
