{-# LANGUAGE OverloadedStrings #-}
module Graphos.Infrastructure.LSP.ClientSpec where

import Test.Hspec

import Graphos.Domain.Config (LSPServerConfig(..), defaultLSPServers)
import Graphos.Infrastructure.LSP.Client (languageServerCommands)
import Graphos.Infrastructure.LSP.ServerMap (languageIdFromExt)
import qualified Data.Map.Strict as Map

spec :: Spec
spec = do
  describe "languageServerCommands" $ do
    it "contains entries for major languages" $ do
      Map.member ".ts" languageServerCommands `shouldBe` True
      Map.member ".py" languageServerCommands `shouldBe` True
      Map.member ".go" languageServerCommands `shouldBe` True
      Map.member ".rs" languageServerCommands `shouldBe` True
      Map.member ".hs" languageServerCommands `shouldBe` True

    it "has at least 20 language entries" $ do
      Map.size languageServerCommands `shouldSatisfy` (>= 20)

  -- cobol-language-support, lsp-extraction "Default language server for COBOL"
  describe "COBOL language server" $ do
    let cobolExts = [".cob", ".cbl", ".cpy"]

    it "maps the three COBOL extensions to superbol-free lsp" $
      mapM_ (\e -> Map.lookup e languageServerCommands `shouldBe` Just ("superbol-free", ["lsp"])) cobolExts

    it "uses the language id cobol" $
      mapM_ (\e -> languageIdFromExt e `shouldBe` "cobol") cobolExts

    it "is in the defaults graphos.yaml merges over, one command for all three" $
      mapM_ (\e -> fmap (\c -> (lspCommand c, lspArgs c, lspLanguageId c)) (Map.lookup e defaultLSPServers)
                     `shouldBe` Just ("superbol-free", ["lsp"], "cobol")) cobolExts
