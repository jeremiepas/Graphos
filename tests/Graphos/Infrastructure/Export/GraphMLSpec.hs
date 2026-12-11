{-# LANGUAGE OverloadedStrings #-}
-- | consumable-graph-outputs §3.2: GraphML escaping and well-formedness.
module Graphos.Infrastructure.Export.GraphMLSpec (spec) where

import Data.Char (ord)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import Test.Hspec

import Graphos.ConsumableFixtures
import Graphos.Domain.Graph (buildGraph)
import Graphos.Domain.Types
import Graphos.Infrastructure.Export.GraphML (generateGraphML)

-- | Minimal well-formedness check: every '<' opens a tag whose name is
-- balanced by a matching close (or self-closes), and no raw '&' outside an
-- entity.
balanced :: T.Text -> Bool
balanced doc = go [] (tags doc)
  where
    tags t = case T.breakOn "<" t of
      (_, rest) | T.null rest -> []
      (_, rest) -> let (tag, rest2) = T.breakOn ">" (T.drop 1 rest) in tag : tags (T.drop 1 rest2)
    go st [] = null st
    go st (t : ts)
      | "?" `T.isPrefixOf` t = go st ts
      | "/" `T.isPrefixOf` t = case st of
          (n : rest) | n == T.drop 1 t -> go rest ts
          _ -> False
      | "/" `T.isSuffixOf` t = go st ts
      | otherwise = go (T.takeWhile (/= ' ') t : st) ts

spec :: Spec
spec = describe "generateGraphML" $ do
  let nasty = "a & b < c > d \" e ' f\1g\tTAB"
      g = buildGraph False (extractionFromLists
            [ mkNode "id&<1>" nasty "Function" "src/\"q\".hs" Nothing (Just 1)
            , mkNode "plain" "plain" "Function" "src/p.hs" Nothing (Just 2) ]
            [ mkEdge "id&<1>" "plain" Calls ])
      doc = TL.toStrict (generateGraphML g)
  it "escapes & < > \" ' in labels, ids, paths and edge endpoints" $ do
    doc `shouldSatisfy` T.isInfixOf "a &amp; b &lt; c &gt; d &quot; e &apos; f"
    doc `shouldSatisfy` T.isInfixOf "id=\"id&amp;&lt;1&gt;\""
    doc `shouldSatisfy` T.isInfixOf "src/&quot;q&quot;.hs"
    doc `shouldSatisfy` T.isInfixOf "source=\"id&amp;&lt;1&gt;\""
  it "drops XML-illegal control characters but keeps tab" $ do
    T.any (\c -> ord c < 32 && c `notElem` ("\t\n\r" :: String)) doc `shouldBe` False
    doc `shouldSatisfy` T.isInfixOf "fg\tTAB"
  it "has no raw ampersand outside an entity" $
    all (\seg -> any (`T.isPrefixOf` seg) ["amp;", "lt;", "gt;", "quot;", "apos;"])
        (drop 1 (T.splitOn "&" doc)) `shouldBe` True
  it "is tag-balanced with one node element per node and one edge per edge" $ do
    balanced doc `shouldBe` True
    T.count "<node " doc `shouldBe` 2
    T.count "<edge " doc `shouldBe` 1
