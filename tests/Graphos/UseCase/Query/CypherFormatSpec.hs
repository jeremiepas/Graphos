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
    it "no flag -> the text table (backward compatible default)" $
      resolveCypherFormat False Nothing `shouldBe` Right CypherText
    it "--json -> json" $
      resolveCypherFormat True Nothing `shouldBe` Right CypherJSON
    it "--format X -> X" $
      map (resolveCypherFormat False . Just) [minBound .. maxBound]
        `shouldBe` map Right [CypherText, CypherJSON, CypherCSV, CypherTSV]
    it "--json --format json is accepted" $
      resolveCypherFormat True (Just CypherJSON) `shouldBe` Right CypherJSON
    it "--json with a different --format is rejected" $ do
      resolveCypherFormat True (Just CypherCSV) `shouldSatisfy` either (T.isInfixOf "conflicts") (const False)
      resolveCypherFormat True (Just CypherTSV) `shouldSatisfy` either (T.isInfixOf "--format tsv") (const False)
    it "parseCypherFormat reads text|json|csv|tsv and rejects the rest" $ do
      map parseCypherFormat ["text", "json", "csv", "tsv"] `shouldBe` map Right [CypherText, CypherJSON, CypherCSV, CypherTSV]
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
    it "quotes a CRLF value as one field" $
      csvField "line1\r\nline2" `shouldBe` "\"line1\r\nline2\""
    it "leaves a tab unquoted (not a CSV separator)" $
      csvField "a\tb" `shouldBe` "a\tb"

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
    it "keeps tab and CRLF values inside one record" $
      renderCypherResultCSV (CypherResult ["v"] [[String "a\tb"], [String "x\r\ny"]] False)
        `shouldBe` "v\r\na\tb\r\n\"x\r\ny\"\r\n"

  describe "tsvField / renderCypherResultTSV" $ do
    it "escapes backslash, tab, LF and CR" $
      tsvField "a\\b\tc\nd\re" `shouldBe` "a\\\\b\\tc\\nd\\re"
    it "writes a header line then tab-joined plain values, no summary" $
      renderCypherResultTSV (CypherResult ["n.label", "n.degree", "extra"]
          [ [String "has\ttab", Number 3, Null]
          , [String "two\r\nlines", Bool True, object ["k" .= (1 :: Int)]] ] True)
        `shouldBe` T.concat
          [ "n.label\tn.degree\textra\n"
          , "has\\ttab\t3\t\n"
          , "two\\r\\nlines\ttrue\t{\"k\":1}\n" ]
    it "every record is exactly one line" $
      length (T.lines (renderCypherResultTSV (CypherResult ["a"] [[String "x\ny"], [String "z"]] False))) `shouldBe` 3
