{-# LANGUAGE OverloadedStrings #-}
-- | consumable-graph-outputs §2: cypher output-format dispatch and the
-- RFC 4180 CSV renderer.
module Graphos.UseCase.Query.CypherFormatSpec (spec) where

import Data.Aeson (Value(..), object, (.=))
import qualified Data.Text as T
import Test.Hspec

import Graphos.Domain.Query.Cypher.Eval (CypherResult(..))
import Graphos.UseCase.Query.Render

spec :: Spec
spec = do
  describe "resolveCypherFormat (dispatch table)" $ do
    it "no flag -> tsv (backward compatible default)" $
      resolveCypherFormat False Nothing `shouldBe` Right CypherTSV
    it "--json -> json" $
      resolveCypherFormat True Nothing `shouldBe` Right CypherJSON
    it "--format X -> X" $
      map (resolveCypherFormat False . Just) [minBound .. maxBound]
        `shouldBe` map Right [CypherTSV, CypherJSON, CypherCSV]
    it "--json --format json is accepted" $
      resolveCypherFormat True (Just CypherJSON) `shouldBe` Right CypherJSON
    it "--json with a different --format is rejected" $ do
      resolveCypherFormat True (Just CypherCSV) `shouldSatisfy` either (T.isInfixOf "conflicts") (const False)
      resolveCypherFormat True (Just CypherTSV) `shouldSatisfy` either (T.isInfixOf "--format tsv") (const False)
    it "parseCypherFormat reads json|csv|tsv and rejects the rest" $ do
      map parseCypherFormat ["json", "csv", "tsv"] `shouldBe` map Right [CypherJSON, CypherCSV, CypherTSV]
      parseCypherFormat "xml" `shouldSatisfy` either (const True) (const False)

  describe "csvField (RFC 4180 quoting)" $ do
    it "leaves plain fields alone" $
      csvField "plain" `shouldBe` "plain"
    it "quotes a field containing a comma" $
      csvField "a,b" `shouldBe` "\"a,b\""
    it "quotes and doubles embedded quotes" $
      csvField "say \"hi\"" `shouldBe` "\"say \"\"hi\"\"\""
    it "quotes fields containing CR or LF" $ do
      csvField "a\nb" `shouldBe` "\"a\nb\""
      csvField "a\rb" `shouldBe` "\"a\rb\""

  describe "renderCypherResultCSV" $ do
    let cr = CypherResult ["n.label", "n.degree", "extra"]
               [ [String "parse, render", Number 3, Null]
               , [String "plain", Bool True, object ["k" .= (1 :: Int)]] ]
               False
    it "writes a header record then one CRLF-terminated record per row" $
      renderCypherResultCSV cr `shouldBe` T.concat
        [ "n.label,n.degree,extra\r\n"
        , "\"parse, render\",3,\r\n"
        , "plain,true,\"{\"\"k\"\":1}\"\r\n" ]
    it "renders an empty result as the header only" $
      renderCypherResultCSV (CypherResult ["a"] [] False) `shouldBe` "a\r\n"
