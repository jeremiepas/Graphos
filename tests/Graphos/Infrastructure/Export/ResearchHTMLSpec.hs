module Graphos.Infrastructure.Export.ResearchHTMLSpec where

import Test.Hspec
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Text.Short (fromText)

import Graphos.Domain.Types
import Graphos.Domain.Graph (buildGraph)
import Graphos.Domain.Graph.Index (buildIndexWithLabels)
import Graphos.Domain.Community (CommunityComposition(..))
import Graphos.UseCase.Query.Research (buildResearchView)
import Graphos.UseCase.Query.Refine (EdgeMode (Semantic))
import Graphos.Infrastructure.Export.HTML (renderResearchHtml, renderResearchHtmlTitled)
import Graphos.Domain.Query.Research (ResearchView(..), ResearchNode(..))
import Graphos.Domain.HexColor (assignTermColors, unHexColor)
import Data.Aeson (Value(..), eitherDecodeStrict)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Set as Set
import Data.Text.Encoding (encodeUtf8)
import qualified Data.Vector as V

testNode :: T.Text -> Node
testNode nid = Node
  { nodeId = nid
  , nodeLabel = fromText nid
  , nodeFileType = CodeFile
  , nodeSourceFile = fromText "test.hs"
,   nodeSource = Nothing
  , nodeLineStart = Nothing
  , nodeLineEnd = Nothing
  , nodeSignature = Nothing
  , nodeCommunityId = Nothing
  , nodeKind = Nothing
  , nodeDegree = Nothing
  , nodeIsBridge = Nothing
  , nodeExtra = Nothing
  , nodePresentBits = 0
  }

spec :: Spec
spec = do
  describe "renderResearchHtml" $ do
    it "embeds the research view as a JSON data blob" $ do
      let ext = extractionFromLists [testNode "AuthModule"] []
          g = buildGraph False ext
          idx = buildIndexWithLabels g (Map.empty :: CommunityMap) Map.empty
          rv = buildResearchView g idx (Map.empty :: CommunityMap)
            (Map.empty :: Map CommunityId CommunityComposition)
            [T.pack "Auth"] [] (Just Semantic)
          html = renderResearchHtml rv
      T.isInfixOf "<script type='application/json' id='research-data'>" html `shouldBe` True

    it "contains the legend and detail panels" $ do
      let ext = extractionFromLists [testNode "AuthModule"] []
          g = buildGraph False ext
          idx = buildIndexWithLabels g (Map.empty :: CommunityMap) Map.empty
          rv = buildResearchView g idx (Map.empty :: CommunityMap)
            (Map.empty :: Map CommunityId CommunityComposition)
            [T.pack "Auth"] [] (Just Semantic)
          html = renderResearchHtml rv
      T.isInfixOf "id='legend'" html `shouldBe` True
      T.isInfixOf "id='research-detail'" html `shouldBe` True

    it "embeds the node label inside the payload" $ do
      let ext = extractionFromLists [testNode "AuthModule"] []
          g = buildGraph False ext
          idx = buildIndexWithLabels g (Map.empty :: CommunityMap) Map.empty
          rv = buildResearchView g idx (Map.empty :: CommunityMap)
            (Map.empty :: Map CommunityId CommunityComposition)
            [T.pack "Auth"] [] (Just Semantic)
          html = renderResearchHtml rv
      T.isInfixOf "AuthModule" html `shouldBe` True

    it "loads vis-network from the CDN" $ do
      let ext = extractionFromLists [testNode "AuthModule"] []
          g = buildGraph False ext
          idx = buildIndexWithLabels g (Map.empty :: CommunityMap) Map.empty
          rv = buildResearchView g idx (Map.empty :: CommunityMap)
            (Map.empty :: Map CommunityId CommunityComposition)
            [T.pack "Auth"] [] (Just Semantic)
          html = renderResearchHtml rv
      T.isInfixOf "unpkg.com/vis-network@10.1.1" html `shouldBe` True

    it "titles the document with the query terms" $ do
      let ext = extractionFromLists [testNode "AuthModule"] []
          g = buildGraph False ext
          idx = buildIndexWithLabels g (Map.empty :: CommunityMap) Map.empty
          rv = buildResearchView g idx (Map.empty :: CommunityMap)
            (Map.empty :: Map CommunityId CommunityComposition)
            [T.pack "Auth", T.pack "Database"] [] (Just Semantic)
          html = renderResearchHtml rv
      T.isInfixOf "Auth" html `shouldBe` True
      T.isInfixOf "Database" html `shouldBe` True

    let mkRv terms = buildResearchView
          (buildGraph False (extractionFromLists [testNode "PhaseWork", testNode "PhaseOnly", testNode "BlockStore"] []))
          (buildIndexWithLabels (buildGraph False (extractionFromLists [testNode "PhaseWork", testNode "PhaseOnly", testNode "BlockStore"] [])) (Map.empty :: CommunityMap) Map.empty)
          (Map.empty :: CommunityMap) (Map.empty :: Map CommunityId CommunityComposition)
          terms [] (Just Semantic)
        between open close t = fst (T.breakOn close (snd (T.breakOnEnd open t)))

    it "embedded research-data blob parses and contains every node id" $ do
      let rv = mkRv ["phase", "work", "block"]
          blob = between "id='research-data'>" "</script>" (renderResearchHtml rv)
          ids = Set.fromList [ nodeId (rnNode n) | n <- rvNodes rv ]
      Set.size ids `shouldBe` 3
      case eitherDecodeStrict (encodeUtf8 blob) of
        Right (Object o) -> case KM.lookup "nodes" o of
          Just (Array ns) -> Set.fromList [ i | Object n <- V.toList ns, Just (String i) <- [KM.lookup "id" n] ] `shouldBe` ids
          other -> expectationFailure ("nodes: " ++ show other)
        other -> expectationFailure ("blob: " ++ show other)

    it "embeds one distinct legend color per term" $ do
      let html = renderResearchHtml (mkRv ["phase", "work", "block"])
          colors = assignTermColors ["phase", "work", "block"]
      mapM_ (\(t, c) -> T.isInfixOf ("\"" <> t <> "\":\"" <> unHexColor c <> "\"") html `shouldBe` True) (Map.toList colors)
      Set.size (Set.fromList (map unHexColor (Map.elems colors))) `shouldBe` 3
      T.isInfixOf "rv.terms.forEach" html `shouldBe` True

    it "colors a node by its first discovering term and shows discovery details" $ do
      let html = renderResearchHtml (mkRv ["phase"])
      T.isInfixOf "termColors[n.discovered_by[0]]" html `shouldBe` True
      mapM_ (\k -> T.isInfixOf k html `shouldBe` True)
        ["n.discovered_by", "n.best_score", "n.scores", "n.source_file", "n.community", "hoverNode"]

    it "titles the document with --label when given" $ do
      let html = renderResearchHtmlTitled (Just "solario-phases") (mkRv ["phase"])
      T.isInfixOf "<title>Research View — solario-phases</title>" html `shouldBe` True

    it "HTML-escapes terms and labels in the markup" $ do
      let html = renderResearchHtmlTitled (Just "<script>x</script>") (mkRv ["phase"])
          html2 = renderResearchHtml (mkRv ["<b>phase</b>"])
      T.isInfixOf "<script>x</script>" html `shouldBe` False
      T.isInfixOf "&lt;script&gt;x&lt;/script&gt;" html `shouldBe` True
      T.isInfixOf "<title>Research View — &lt;b&gt;phase&lt;/b&gt;</title>" html2 `shouldBe` True
      T.isInfixOf "<b>phase</b>" html2 `shouldBe` False

    it "is a single self-contained HTML document" $ do
      let html = renderResearchHtml (mkRv ["phase"])
      length (T.breakOnAll "<html" html) `shouldBe` 1
      length (T.breakOnAll "</html>" html) `shouldBe` 1

    -- Found by the 7.3 headless-browser check: vis-network rejected two
    -- unknown options (console errors), the page grew past the viewport so
    -- nodes below the fold could not be hovered, and the media query left
    -- its block unclosed.
    it "passes only options vis-network knows" $ do
      let html = renderResearchHtml (mkRv ["phase"])
      T.isInfixOf "forceAtlas2BasedCentroid" html `shouldBe` False
      T.isInfixOf "tooltipOnHover" html `shouldBe` False

    it "keeps the canvas inside the viewport and balances its CSS" $ do
      let html = renderResearchHtml (mkRv ["phase"])
          css = between "<style>" "</style>" html
      T.isInfixOf "height: 100vh; overflow: hidden;" css `shouldBe` True
      T.count "{" css `shouldBe` T.count "}" css

    it "falls back to the selected node when the hover leaves" $ do
      let html = renderResearchHtml (mkRv ["phase"])
      T.isInfixOf "updateDetail({ nodes: network.getSelectedNodes() })" html `shouldBe` True

    it "keeps the term colour on a hovered or selected node" $ do
      let html = renderResearchHtml (mkRv ["phase"])
      T.isInfixOf "highlight: { background: c" html `shouldBe` True
      T.isInfixOf "hover: { background: c" html `shouldBe` True
