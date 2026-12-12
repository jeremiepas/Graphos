-- | The @mcp.recluster_after@ key of graphos.yaml (mcp-graph-mutation-tools,
-- task 2.1).
module Graphos.Domain.Config.MCPReclusterSpec (spec) where

import Data.Aeson (Value, decode, encode)
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy.Char8 as BLC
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
loadYaml doc = withSystemTempDirectory "mcp-recluster-config" $ \dir -> do
  let path = dir </> "graphos.yaml"
  writeFile path doc
  loadConfigFrom path

spec :: Spec
spec = describe "Graphos.Domain.Config mcp.recluster_after" $ do
  it "defaults to 50" $
    mcReclusterAfter defaultMCPConfig `shouldBe` 50

  it "uses the default when the key is absent" $ do
    cfg <- loadYaml "mcp:\n  requestTimeout: 10\n"
    mcReclusterAfter (gcMcp cfg) `shouldBe` 50
    mcRequestTimeout (gcMcp cfg) `shouldBe` 10

  it "accepts 0, which disables re-clustering" $ do
    cfg <- loadYaml "mcp:\n  recluster_after: 0\n"
    mcReclusterAfter (gcMcp cfg) `shouldBe` 0

  it "parses an explicit value, in either spelling" $ do
    snake <- loadYaml "mcp:\n  recluster_after: 3\n"
    camel <- loadYaml "mcp:\n  reclusterAfter: 7\n"
    mcReclusterAfter (gcMcp snake) `shouldBe` 3
    mcReclusterAfter (gcMcp camel) `shouldBe` 7

  it "lets the project value override the global one" $ do
    let global = defaultMCPConfig { mcReclusterAfter = 10 }
    mcReclusterAfter (mergeMCPConfig global defaultMCPConfig) `shouldBe` 10
    mcReclusterAfter (mergeMCPConfig global defaultMCPConfig { mcReclusterAfter = 0 }) `shouldBe` 0

  it "rejects a negative value at load" $ do
    validateMCPConfig defaultMCPConfig { mcReclusterAfter = -1 }
      `shouldSatisfy` either ("mcp.recluster_after" `isInfixOf`) (const False)
    validateMCPConfig defaultMCPConfig { mcReclusterAfter = 0 } `shouldBe` Right ()
    yamlErrors "mcp:\n  recluster_after: -5\n" `shouldSatisfy` any ("mcp.recluster_after" `isInfixOf`)
    yamlErrors "mcp:\n  recluster_after: 5\n" `shouldBe` []

  it "round-trips through JSON" $
    decode (encode defaultMCPConfig { mcReclusterAfter = 9 })
      `shouldBe` Just defaultMCPConfig { mcReclusterAfter = 9 }

  it "is written as reclusterAfter" $
    BLC.unpack (encode defaultMCPConfig) `shouldContain` "\"reclusterAfter\":50"
