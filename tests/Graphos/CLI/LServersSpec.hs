{-# LANGUAGE OverloadedStrings #-}
-- | @graphos lservers@ rows (lsp-unusable-server 2.4): a server that
-- advertises no @documentSymbolProvider@ reads @unusable (no documentSymbol)@.
module Graphos.CLI.LServersSpec (spec) where

import Data.List (isInfixOf)
import Test.Hspec

import Graphos.CLI.LServers (LServerRow(..), ServerProbe(..), renderLServerRow)
import Graphos.LSP.Protocol (ServerCapabilities(..), ServerInfo(..))

spec :: Spec
spec = describe "graphos lservers rows (lsp-unusable-server 2.4)" $ do
  let row = LServerRow "typescript-language-server" "/usr/bin/typescript-language-server" [".ts", ".tsx"]
      none = ServerCapabilities False False False False False

  it "reads unusable (no documentSymbol) for a server that advertises nothing" $
    renderLServerRow (row (ProbeAdvertised none (Just (ServerInfo "typescript-language-server" (Just "4.3.3")))))
      `shouldBe` "    typescript-language-server (/usr/bin/typescript-language-server) [\".ts\",\".tsx\"]"
                 ++ " - unusable (no documentSymbol) [typescript-language-server 4.3.3]"

  it "reads unusable even when other capabilities are advertised" $
    renderLServerRow (row (ProbeAdvertised none { scpReferencesProvider = True } Nothing))
      `shouldSatisfy` ("- unusable (no documentSymbol)" `isInfixOf`)

  it "lists the advertised capabilities of a usable server" $
    renderLServerRow (row (ProbeAdvertised none { scpDocumentSymbolProvider = True, scpReferencesProvider = True } Nothing))
      `shouldSatisfy` ("- usable (documentSymbol, references)" `isInfixOf`)

  it "says why a server could not be asked" $
    renderLServerRow (row (ProbeFailed "LSP initialize failed: Timeout (30s) waiting for LSP response"))
      `shouldSatisfy` ("- not started: LSP initialize failed" `isInfixOf`)
