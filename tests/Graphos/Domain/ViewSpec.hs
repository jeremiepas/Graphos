-- | Normalization of graph-description JSON views (json-view-ingest).
module Graphos.Domain.ViewSpec (spec) where

import Test.Hspec
import Data.Aeson (encode)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BSL
import Data.Maybe (isJust, isNothing)
import qualified Data.Text as T

import Graphos.Domain.View

vid :: ViewId
vid = maybe (error "fixture id") id (mkViewId "hypothesis-1")

norm :: BS.ByteString -> Either ViewError ViewGraph
norm = normalizeView defaultViewLimits vid

-- | The error message of a failing normalization.
errOf :: BS.ByteString -> T.Text
errOf b = either viewErrorMessage (const "<no error>") (norm b)

shouldMention :: T.Text -> [T.Text] -> Expectation
shouldMention msg parts = mapM_ (\p -> (p, p `T.isInfixOf` msg) `shouldBe` (p, True)) parts

ok :: BS.ByteString -> IO ViewGraph
ok b = either (\e -> fail ("unexpected error: " <> T.unpack (viewErrorMessage e))) pure (norm b)

spec :: Spec
spec = describe "Graphos.Domain.View" $ do
  describe "mkViewId" $ do
    it "accepts safe file stems" $
      mapM_ (\t -> (t, isJust (mkViewId t)) `shouldBe` (t, True))
        ["auth-hypothesis_v2", "a", "A.b-c_d", "9lives", T.replicate 128 "x"]
    it "refuses traversal and unsafe identifiers" $
      mapM_ (\t -> (t, isNothing (mkViewId t)) `shouldBe` (t, True))
        [ "../graph", "..", "a/b", "a\\b", "/etc/passwd", ".hidden", "", T.replicate 129 "x"
        , "a..b", "a b", "a\0b", "a\nb", "-dash", "_under", "caf\233", "a%2Fb" ]

  describe "jsonNestingDepth" $ do
    it "counts nesting and ignores brackets in strings" $ do
      jsonNestingDepth "[[[]]]" `shouldBe` 3
      jsonNestingDepth "{\"a\":\"[[[[[[\"}" `shouldBe` 1
      jsonNestingDepth "{\"a\":\"\\\"[[[[\"}" `shouldBe` 1
      jsonNestingDepth "{\"a\":[{\"b\":[]}]}" `shouldBe` 4

  describe "bounds" $ do
    it "refuses a file over the byte limit before decoding" $ do
      let lim = defaultViewLimits { vlMaxBytes = 100 }
          big = BS8.pack ("{\"nodes\":[{\"id\":\"" <> replicate 200 'a' <> "\"}]}")
      normalizeView lim vid big `shouldBe` Left (ViewTooLarge (BS.length big) 100)
    it "refuses nesting deeper than 64 and accepts 64" $ do
      let nested n = "{\"nodes\":[{\"id\":\"a\",\"x\":" <> BS8.replicate n '[' <> BS8.replicate n ']' <> "}]}"
      -- the object, the nodes array and the node object add three levels
      norm (nested 61) `shouldSatisfy` either (const False) (const True)
      norm (nested 65) `shouldBe` Left (ViewTooDeep 64)
      viewErrorMessage (ViewTooDeep 64) `shouldMention` ["64"]
    it "refuses more nodes than the limit, naming limit and count" $ do
      let lim = defaultViewLimits { vlMaxNodes = 2 }
          b = "{\"nodes\":[{\"id\":\"a\"},{\"id\":\"b\"},{\"id\":\"c\"}]}"
      either viewErrorMessage (const "") (normalizeView lim vid b) `shouldMention` ["3 nodes", "limit is 2"]
    it "refuses more edges than the limit" $ do
      let lim = defaultViewLimits { vlMaxEdges = 1 }
          b = "{\"nodes\":[{\"id\":\"a\"}],\"edges\":[{\"from\":\"a\",\"to\":\"a\"},{\"from\":\"a\",\"to\":\"a\"}]}"
      either viewErrorMessage (const "") (normalizeView lim vid b) `shouldMention` ["2 edges", "limit is 1"]
    it "refuses an over-long id and label" $ do
      let longId = BS8.replicate 1025 'x'
      errOf ("{\"nodes\":[{\"id\":\"" <> longId <> "\"}]}") `shouldMention` ["nodes[0].id", "1025", "1024"]
      errOf ("{\"nodes\":[{\"id\":\"a\",\"label\":\"" <> BS8.replicate 4097 'y' <> "\"}]}")
        `shouldMention` ["nodes[0].label", "4096"]

  describe "vis-network canonical shape" $ do
    it "accepts nodes, edges and title" $ do
      g <- ok "{\"title\":\"Auth\",\"nodes\":[{\"id\":\"Login\",\"label\":\"Login form\"},{\"id\":\"Session\"}],\"edges\":[{\"from\":\"Login\",\"to\":\"Session\",\"relation\":\"creates\"}]}"
      viewGraphTitle g `shouldBe` "Auth"
      map viewNodeId (viewGraphNodes g) `shouldBe` ["Login", "Session"]
      map viewNodeLabel (viewGraphNodes g) `shouldBe` ["Login form", "Session"]
      viewGraphEdges g `shouldBe` [ViewEdge "Login" "Session" "creates" Nothing]
    it "treats missing or null edges as no edges" $ do
      g <- ok "{\"nodes\":[{\"id\":\"A\"}]}"
      viewGraphEdges g `shouldBe` []
      g' <- ok "{\"nodes\":[{\"id\":\"A\"}],\"edges\":null}"
      viewGraphEdges g' `shouldBe` []
    it "keeps display fields and coerces scalar groups" $ do
      g <- ok "{\"nodes\":[{\"id\":\"a\",\"group\":3,\"title\":\"T\",\"kind\":\"Module\",\"source_file\":\"src/A.hs\",\"x\":1}]}"
      viewGraphNodes g `shouldBe` [ViewNode "a" "a" (Just "T") (Just "3") (Just "Module") (Just "src/A.hs")]
    it "accepts the graphos-studio scope export (extra color/community_id ignored)" $ do
      g <- ok "{\"title\":\"scope\",\"nodes\":[{\"id\":\"a\",\"label\":\"A\",\"color\":\"#fff\",\"community_id\":3},{\"id\":\"b\",\"label\":\"B\",\"color\":\"hsl(0,0%,53%)\"}],\"edges\":[{\"from\":\"a\",\"to\":\"b\",\"relation\":\"calls\"}]}"
      map viewNodeLabel (viewGraphNodes g) `shouldBe` ["A", "B"]
      viewGraphEdges g `shouldBe` [ViewEdge "a" "b" "calls" Nothing]
    it "accepts names with spaces and punctuation as ids" $ do
      g <- ok "{\"nodes\":[{\"id\":\"Auth Service (v2)\"},{\"id\":\"../not-a-path\"}],\"edges\":[{\"from\":\"Auth Service (v2)\",\"to\":\"../not-a-path\"}]}"
      length (viewGraphEdges g) `shouldBe` 1

  describe "defaults" $ do
    it "label defaults to id, also when empty" $ do
      g <- ok "{\"nodes\":[{\"id\":\"Session\"},{\"id\":\"B\",\"label\":\"\"}]}"
      map viewNodeLabel (viewGraphNodes g) `shouldBe` ["Session", "B"]
    it "relation defaults to related" $ do
      g <- ok "{\"nodes\":[{\"id\":\"A\"},{\"id\":\"B\"}],\"edges\":[{\"from\":\"A\",\"to\":\"B\"},{\"from\":\"B\",\"to\":\"A\",\"relation\":\"\"}]}"
      map viewEdgeRelation (viewGraphEdges g) `shouldBe` ["related", "related"]
    it "title defaults to the view id" $ do
      g <- ok "{\"nodes\":[{\"id\":\"A\"}]}"
      viewGraphTitle g `shouldBe` "hypothesis-1"

  describe "Cytoscape.js elements" $ do
    let canonical = "{\"nodes\":[{\"id\":\"a\",\"label\":\"A\"},{\"id\":\"b\"}],\"edges\":[{\"from\":\"a\",\"to\":\"b\",\"relation\":\"calls\"}]}"
    it "normalizes a flat elements array" $ do
      g <- ok "{\"elements\":[{\"data\":{\"id\":\"a\",\"label\":\"A\"}},{\"data\":{\"id\":\"b\"}},{\"data\":{\"id\":\"e1\",\"source\":\"a\",\"target\":\"b\",\"relation\":\"calls\"}}]}"
      c <- ok canonical
      g `shouldBe` c
    it "normalizes the grouped elements object, parent becoming group" $ do
      g <- ok "{\"elements\":{\"nodes\":[{\"data\":{\"id\":\"a\"}},{\"data\":{\"id\":\"b\",\"parent\":\"g1\"}}],\"edges\":[{\"data\":{\"source\":\"a\",\"target\":\"b\"}}]}}"
      viewGraphNodes g `shouldBe` [ViewNode "a" "a" Nothing Nothing Nothing Nothing, ViewNode "b" "b" Nothing (Just "g1") Nothing Nothing]
      viewGraphEdges g `shouldBe` [ViewEdge "a" "b" "related" Nothing]
    it "uses the element group field and classes" $ do
      g <- ok "{\"elements\":[{\"group\":\"nodes\",\"classes\":\"svc\",\"data\":{\"id\":\"a\"}},{\"group\":\"edges\",\"data\":{\"source\":\"a\",\"target\":\"a\"}}]}"
      map viewNodeGroup (viewGraphNodes g) `shouldBe` [Just "svc"]
      length (viewGraphEdges g) `shouldBe` 1
    it "normalizes to a shape that re-normalizes to itself" $ do
      g <- ok "{\"elements\":[{\"data\":{\"id\":\"a\",\"label\":\"A\"}},{\"data\":{\"id\":\"b\"}},{\"data\":{\"source\":\"a\",\"target\":\"b\"}}]}"
      g' <- ok (BSL.toStrict (encode g))
      g' `shouldBe` g
    it "joins a classes array and maps data.name to label when label is absent" $ do
      g <- ok "{\"elements\":[{\"classes\":[\"svc\",\"hot\"],\"data\":{\"id\":\"a\",\"name\":\"Alpha\"}},{\"data\":{\"id\":\"b\",\"name\":\"Beta\",\"label\":\"B\"}}]}"
      map viewNodeGroup (viewGraphNodes g) `shouldBe` [Just "svc hot", Nothing]
      map viewNodeLabel (viewGraphNodes g) `shouldBe` ["Alpha", "B"]
    it "names the classes field in its error" $
      errOf "{\"elements\":[{\"classes\":[1],\"data\":{\"id\":\"a\"}}]}" `shouldMention` ["elements[0].classes[0]"]
    it "names data.parent in its error" $
      errOf "{\"elements\":[{\"data\":{\"id\":\"a\",\"parent\":{}}}]}" `shouldMention` ["elements[0].data.parent"]
    it "refuses a document with both shapes" $
      errOf "{\"nodes\":[{\"id\":\"a\"}],\"elements\":[]}" `shouldMention` ["either nodes/edges or elements"]
    it "names the element position of a bad endpoint" $
      errOf "{\"elements\":[{\"data\":{\"id\":\"a\"}},{\"data\":{\"source\":\"a\",\"target\":\"zz\"}}]}"
        `shouldMention` ["elements[1].data.target", "\"zz\""]
    it "refuses an element without data" $
      errOf "{\"elements\":[{\"id\":\"a\"}]}" `shouldMention` ["elements[0].data must be an object"]

  describe "malformed views" $ do
    it "not JSON" $ errOf "{\"nodes\": [" `shouldMention` ["not valid JSON"]
    it "does not echo the bytes of a non-JSON file" $ do
      let msg = errOf "root:x:0:0:root:/root:/bin/bash"
      msg `shouldMention` ["not valid JSON"]
      ("root:" `T.isInfixOf` msg) `shouldBe` False
    it "top level not an object" $ errOf "[1,2]" `shouldMention` ["top level", "object"]
    it "neither shape present" $ errOf "{\"vertices\":[]}" `shouldMention` ["\"nodes\" array", "\"elements\" key"]
    it "empty nodes" $ errOf "{\"nodes\":[]}" `shouldMention` ["at least one node"]
    it "nodes not an array" $ errOf "{\"nodes\":{}}" `shouldMention` ["nodes must be an array"]
    it "node not an object" $ errOf "{\"nodes\":[\"a\"]}" `shouldMention` ["nodes[0] must be an object"]
    it "numeric id refused with its position" $
      errOf "{\"nodes\":[{\"id\":\"a\"},{\"id\":7}]}" `shouldMention` ["nodes[1].id", "non-empty string"]
    it "missing id" $ errOf "{\"nodes\":[{\"label\":\"x\"}]}" `shouldMention` ["nodes[0].id is missing"]
    it "empty id" $ errOf "{\"nodes\":[{\"id\":\"\"}]}" `shouldMention` ["nodes[0].id must be a non-empty string"]
    it "dangling edge" $
      errOf "{\"nodes\":[{\"id\":\"a\"}],\"edges\":[{\"from\":\"a\",\"to\":\"ghost\"}]}" `shouldMention` ["edges[0].to", "\"ghost\""]
    it "missing edge endpoint" $
      errOf "{\"nodes\":[{\"id\":\"a\"}],\"edges\":[{\"from\":\"a\"}]}" `shouldMention` ["edges[0].to is missing"]
    it "duplicate id" $
      errOf "{\"nodes\":[{\"id\":\"a\"},{\"id\":\"b\"},{\"id\":\"a\"}]}" `shouldMention` ["nodes[2].id", "duplicates", "\"a\""]
    it "object label refused" $
      errOf "{\"nodes\":[{\"id\":\"a\",\"label\":{}}]}" `shouldMention` ["nodes[0].label must be a string"]
