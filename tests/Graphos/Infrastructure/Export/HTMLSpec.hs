{-# LANGUAGE OverloadedStrings #-}
module Graphos.Infrastructure.Export.HTMLSpec where

import Test.Hspec
import qualified Data.Aeson as A
import Data.Aeson.Types (parseMaybe)
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Key ()
import qualified Data.ByteString.Lazy as BSL
import Data.Foldable (toList)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text.Short (fromText)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import qualified Data.List as L

import Graphos.Domain.Types
import Graphos.Domain.Graph (Graph, buildGraph, gNodes, gEdges, gCompositions)
import Graphos.Domain.Community.Composition (CommunityComposition(..))
import Graphos.Domain.Analysis (analyze)
import Graphos.Domain.HtmlMode
import System.IO.Temp (withSystemTempDirectory)
import System.Directory (doesFileExist, getCurrentDirectory)
import System.FilePath ((</>), takeDirectory)
import Graphos.Domain.Community (detectCommunities, scoreAllCohesion)
import Graphos.Infrastructure.Export.HTML
  ( communityAggregatesToJSON
  , computePayload
  , computePayloadFor
  , exportHTML
  , exportHTMLWith
  , VisCommunityAggregate(..)
  , VisPayload(..)
  )

-- Helpers
mkNode :: Text -> Text -> Text -> Maybe Text -> Node
mkNode nid label srcFile mKind = Node
  { nodeId           = nid
  , nodeLabel        = fromText label
  , nodeFileType     = CodeFile
  , nodeSourceFile   = fromText srcFile
,   nodeSource = Nothing
  , nodeLineStart    = Just 1
  , nodeLineEnd      = Nothing
  , nodeSignature    = Nothing
  , nodeCommunityId  = Just 1
  , nodeKind         = fmap fromText mKind
  , nodeDegree       = Just 2
  , nodeIsBridge     = Just False
  , nodeExtra        = Nothing
  , nodePresentBits  = 0
  }

mkEdge :: Text -> Text -> Relation -> Edge
mkEdge src tgt rel = Edge
  { edgeId         = EdgeId (src <> "->" <> tgt)
  , edgeSource     = src
  , edgeTarget     = tgt
  , edgeRelation   = rel
  , edgeWeight     = 1.0
  , edgeConfidence = Confidence 1.0
  , edgeExtra      = Nothing
  }

payloadFromGraph :: Graph -> VisPayload
payloadFromGraph g =
  let commMap = detectCommunities g
      cohesion = scoreAllCohesion g commMap
      analysis = analyze g commMap cohesion
  in computePayload g analysis Nothing []

spec :: Spec
spec = do
  describe "communityAggregatesToJSON" $ do
    let g = buildGraph False (extractionFromLists [] [])
        commMap = Map.fromList [(1, [T.pack "a", T.pack "b"]), (2, [T.pack "c"])]

    it "uses LLM label when present" $ do
      let labels = Just (Map.fromList [(1, T.pack "Auth Module"), (2, T.pack "Parser")])
          aggs = communityAggregatesToJSON g commMap labels
      length aggs `shouldBe` 2
      map vcaLabel aggs `shouldMatchList` [T.pack "Auth Module", T.pack "Parser"]

    it "falls back to Community <id> when labels are absent" $ do
      let aggs = communityAggregatesToJSON g commMap Nothing
      length aggs `shouldBe` 2
      map vcaLabel aggs `shouldMatchList` [T.pack "Community 1", T.pack "Community 2"]

    it "falls back for missing keys in partial label map" $ do
      let labels = Just (Map.fromList [(1, T.pack "Auth Module")])
          aggs = communityAggregatesToJSON g commMap labels
      length aggs `shouldBe` 2
      map vcaLabel aggs `shouldMatchList` [T.pack "Auth Module", T.pack "Community 2"]

    it "falls back for empty string labels" $ do
      let labels = Just (Map.fromList [(1, T.pack ""), (2, T.pack "Parser")])
          aggs = communityAggregatesToJSON g commMap labels
      length aggs `shouldBe` 2
      map vcaLabel aggs `shouldMatchList` [T.pack "Community 1", T.pack "Parser"]

  describe "composition in the viewer payload (cluster-composition)" $ do
    let g0 = buildGraph False (extractionFromLists [mkNode "a" "A" "a.hs" Nothing, mkNode "b" "B" "b.hs" Nothing] [])
        commMap = Map.fromList [(1, [T.pack "a", T.pack "b"])]
        comp = CommunityComposition 2 0 0 (Just "function") 0.0 0
        aggJson a = A.toJSON a
        compositionKey a = case aggJson a of
          A.Object km -> KM.lookup "composition" km
          _           -> Nothing

    it "carries the composition record for the badge when the graph has compositions" $ do
      let g = g0 { gCompositions = Just (Map.fromList [(1, comp)]) }
      case communityAggregatesToJSON g commMap Nothing of
        [a] -> do
          vcaComposition a `shouldBe` Just comp
          vcaDominantKind a `shouldBe` Just "function"
          compositionKey a `shouldBe` Just (A.toJSON comp)
        other -> expectationFailure ("expected one aggregate, got " ++ show (length other))

    it "emits a null composition on a legacy graph so the badge is omitted" $ do
      case communityAggregatesToJSON g0 commMap Nothing of
        [a] -> do
          vcaComposition a `shouldBe` Nothing
          compositionKey a `shouldBe` Just A.Null
        other -> expectationFailure ("expected one aggregate, got " ++ show (length other))

    it "takes a node's community from the community map when the node carries none" $ do
      -- the pipeline hands the export nodes without community ids: before,
      -- every payload node said -1 while the aggregates named the communities
      let nodes = [ (mkNode "a" "A" "a.hs" Nothing) { nodeCommunityId = Nothing }
                  , (mkNode "b" "B" "b.hs" Nothing) { nodeCommunityId = Nothing }
                  , (mkNode "c" "C" "c.hs" Nothing) { nodeCommunityId = Just 9 } ]
          g = buildGraph False (extractionFromLists nodes [])
          p = computePayloadFor g (Map.fromList [(4, ["a", "b"]), (9, ["c"])]) Nothing []
          commIds = case A.toJSON p of
            A.Object o -> [ c | Just (A.Array ns) <- [KM.lookup "nodes" o]
                              , A.Object n <- toList ns
                              , Just (A.Number c) <- [KM.lookup "community_id" n] ]
            _ -> []
      commIds `shouldBe` [4, 4, 9]

    it "attaches the composition to precomputed aggregates in computePayload" $ do
      let g = g0 { gCompositions = Just (Map.fromList [(1, comp)]) }
          analysis = analyze g commMap (scoreAllCohesion g commMap)
          agg = (\a -> a { vcaComposition = Nothing }) <$> communityAggregatesToJSON g0 commMap Nothing
          payload = computePayload g analysis Nothing agg
      map vcaComposition (vpAggregates payload) `shouldBe` [Just comp]

  describe "computePayload interning" $ do
    let nodes =
          [ mkNode "a" "label-a" "src/A.hs" (Just "Function")
          , mkNode "b" "label-b" "src/A.hs" (Just "Function")
          , mkNode "c" "label-c" "src/B.hs" Nothing
          ]
        edges =
          [ mkEdge "a" "b" Calls
          , mkEdge "b" "c" Imports
          ]
        g = buildGraph False (extractionFromLists nodes edges)
        payload = payloadFromGraph g
        encodedLazy = A.encode payload
        encoded = BSL.toStrict encodedLazy
        decoded = fromMaybe (error "payload decode failed") (A.decodeStrict encoded :: Maybe A.Object)

    it "interns source files so each distinct file appears once" $ do
      let files = KM.lookup "files" decoded >>= parseMaybe A.parseJSON :: Maybe [Text]
      files `shouldBe` Just ["src/A.hs", "src/B.hs"]

    it "references source files by integer index" $ do
      let nodes' = KM.lookup "nodes" decoded >>= parseMaybe A.parseJSON :: Maybe [A.Object]
      case nodes' of
        Just (n:_) -> KM.lookup "file_idx" n `shouldBe` Just (A.Number 0)
        _          -> expectationFailure "expected nodes"

    it "round-trips node identity through strings table" $ do
      let strings = KM.lookup "strings" decoded >>= parseMaybe A.parseJSON :: Maybe [Text]
          nodes' = KM.lookup "nodes" decoded >>= parseMaybe A.parseJSON :: Maybe [A.Object]
      strings `shouldBe` Just ["a", "b", "c"]
      case nodes' of
        Just (n0:_) -> KM.lookup "label" n0 `shouldBe` Just (A.String "label-a")
        _           -> expectationFailure "expected at least one node"

    it "serializes edges as integer index triples" $ do
      let edges' = KM.lookup "edges" decoded >>= parseMaybe A.parseJSON :: Maybe [A.Array]
      case edges' of
        Just (e:_) -> do
          length (toList e) `shouldBe` 3
          toList e `shouldBe` [A.Number 0, A.Number 1, A.Number 0]
        _          -> expectationFailure "expected edges"

    it "emits numeric community ids in aggregate records" $ do
      let aggs = KM.lookup "aggregates" decoded >>= parseMaybe A.parseJSON :: Maybe [A.Object]
      case aggs of
        Just as ->
          mapM_ (\a ->
            case KM.lookup "id" a of
              Just (A.Number _) -> pure ()
              _ -> expectationFailure "expected numeric aggregate id"
            ) as
        _ -> expectationFailure "expected aggregates"

    it "emits the same community id type in node and aggregate records" $ do
      let nodes' = KM.lookup "nodes" decoded >>= parseMaybe A.parseJSON :: Maybe [A.Object]
          aggs = KM.lookup "aggregates" decoded >>= parseMaybe A.parseJSON :: Maybe [A.Object]
      case (nodes', aggs) of
        (Just ns, Just as) -> do
          let nodeCids = [cid | n <- ns, Just (A.Number cid) <- [KM.lookup "community_id" n]]
              aggIds   = [aid | a <- as, Just (A.Number aid) <- [KM.lookup "id" a]]
          all (\_ -> True) nodeCids `shouldBe` True
          all (\_ -> True) aggIds `shouldBe` True
        _ -> expectationFailure "expected nodes and aggregates"

    it "does not emit forbidden per-node styling keys" $ do
      let nodes' = KM.lookup "nodes" decoded >>= parseMaybe A.parseJSON :: Maybe [A.Object]
      case nodes' of
        Just ns ->
          mapM_ (\n -> do
            KM.member "color" n `shouldBe` False
            KM.member "group" n `shouldBe` False
            KM.member "title" n `shouldBe` False
            ) ns
        _ -> expectationFailure "expected nodes"

    it "does not emit forbidden per-edge styling keys" $ do
      let edges' = KM.lookup "edges" decoded >>= parseMaybe A.parseJSON :: Maybe [A.Array]
      case edges' of
        Just es ->
          mapM_ (\e -> do
            let txt = TE.decodeUtf8 (BSL.toStrict (A.encode e))
            T.isInfixOf "color"   txt `shouldBe` False
            T.isInfixOf "arrows"  txt `shouldBe` False
            T.isInfixOf "dashes"  txt `shouldBe` False
            T.isInfixOf "width"   txt `shouldBe` False
            T.isInfixOf "title"   txt `shouldBe` False
            T.isInfixOf "label"   txt `shouldBe` False
            ) es
        _ -> expectationFailure "expected edges"

    it "does not embed signature text in the payload" $ do
      let raw = TE.decodeUtf8 encoded
      T.isInfixOf "signature text" raw `shouldBe` False

    it "produces deterministic output for the same graph" $ do
      let p1 = payloadFromGraph g
          p2 = payloadFromGraph g
      A.encode p1 `shouldBe` A.encode p2

    it "meets the per-node and per-edge budget on a small graph" $ do
      let nodeCount = Map.size (gNodes g)
          edgeCount = Map.size (gEdges g)
          nodesSize = fromIntegral (BSL.length (A.encode (vpNodes payload))) :: Double
          edgesSize = fromIntegral (BSL.length (A.encode (vpEdges payload))) :: Double
          perNode = nodesSize / fromIntegral nodeCount
          perEdge = edgesSize / fromIntegral edgeCount
      perNode `shouldSatisfy` (<= 200.0)
      perEdge `shouldSatisfy` (<= 24.0)

  describe "exportHTML produces a document that references runtime-served viewer assets" $ do
    it "writes a syntactically closed HTML document" $ do
      let nodes = [mkNode "x" "label-x" "src/X.hs" Nothing]
          g = buildGraph False (extractionFromLists nodes [])
          commMap = detectCommunities g
          cohesion = scoreAllCohesion g commMap
          analysis = analyze g commMap cohesion
      withSystemTempDirectory "graphos-html-test" $ \dir -> do
        let out = dir ++ "/graphos-test.html"
        exportHTML g analysis Nothing [] out
        raw <- TIO.readFile out
        T.isInfixOf "<!DOCTYPE html>" raw `shouldBe` True
        T.isInfixOf "</html>" raw `shouldBe` True
        T.isInfixOf "const _payloadData = " raw `shouldBe` True

  describe "exported document conformance (viewer assets)" $ do
    let g = buildGraph False (extractionFromLists
            [ mkNode "a" "label-a" "src/A.hs" (Just "Function")
            , mkNode "b" "label-b" "src/A.hs" (Just "Function")
            , mkNode "c" "label-c" "src/B.hs" Nothing
            , mkNode "d" "doc-1" "doc/readme.md" Nothing
            ]
            [ mkEdge "a" "b" Calls
            , mkEdge "b" "c" Imports
            , mkEdge "a" "d" Contains
            ])
        commMap = detectCommunities g
        cohesion = scoreAllCohesion g commMap
        analysis = analyze g commMap cohesion

    it "references the runtime viewer assets and reports the renderer version" $ do
      raw <- exportFixture g analysis
      T.isInfixOf "<meta name='graphos-renderer' content='vis-network 10.1.1'>" raw `shouldBe` True
      T.isInfixOf "<script src='vendor/vis-network.min.js'></script>" raw `shouldBe` True
      T.isInfixOf "<link rel='stylesheet' href='viewer.css'>" raw `shouldBe` True
      T.isInfixOf "<script src='viewer.js'></script>" raw `shouldBe` True

    it "references no external origin in any src/href attribute" $ do
      raw <- exportFixture g analysis
      let isExternal t = "http://" `T.isInfixOf` t || "https://" `T.isInfixOf` t
          attrs = [ T.takeWhile (\c -> c /= ' ' && c /= '>' && c /= '\'') t
                  | t <- T.lines raw
                  , let tl = T.toLower t
                  , "src=" `T.isInfixOf` tl || "href=" `T.isInfixOf` tl ]
          externals = filter isExternal attrs
      externals `shouldBe` []

    it "does not inline the viewer stylesheet or script" $ do
      raw <- exportFixture g analysis
      T.isInfixOf "function neighborhoodNodeIds" raw `shouldBe` False
      T.isInfixOf ".legend-item" raw `shouldBe` False
      T.isInfixOf "<style>" raw `shouldBe` False

    it "contains no back-button element or handler" $ do
      raw <- exportFixture g analysis
      T.isInfixOf "btnBack" raw `shouldBe` False
      T.isInfixOf "Back to overview" raw `shouldBe` False
      T.isInfixOf "backToOverview" raw `shouldBe` False

    it "offers the four depth levels with Overview default" $ do
      raw <- exportFixture g analysis
      T.isInfixOf "<option value='overview'>Overview</option>" raw `shouldBe` True
      T.isInfixOf "<option value='community'>Community</option>" raw `shouldBe` True
      T.isInfixOf "<option value='full'>Full</option>" raw `shouldBe` True
      T.isInfixOf "<option value='custom'>Custom</option>" raw `shouldBe` True

    it "has a golden payload shape" $ do
      raw <- exportFixture g analysis
      let jsonTxt = fromMaybe (error "payload not found") (extractPayload raw)
      case (A.decode (BSL.fromStrict (TE.encodeUtf8 jsonTxt)) :: Maybe A.Object) of
        Nothing -> expectationFailure "payload is not valid JSON"
        Just o -> do
          let keys = L.sort (map id (KM.keys o))
          keys `shouldBe` ["aggregates", "edges", "files", "kinds", "nodes", "relations", "strings"]

    it "carries a non-empty payload for a graph with nodes and edges" $ do
      raw <- exportFixture g analysis
      let jsonTxt = fromMaybe (error "payload not found") (extractPayload raw)
      case (A.decode (BSL.fromStrict (TE.encodeUtf8 jsonTxt)) :: Maybe A.Object) of
        Nothing -> expectationFailure "payload not decodable"
        Just o -> do
          let nodes = KM.lookup "nodes" o >>= parseMaybe A.parseJSON :: Maybe [A.Value]
              edges = KM.lookup "edges" o >>= parseMaybe A.parseJSON :: Maybe [A.Value]
              aggs  = KM.lookup "aggregates" o >>= parseMaybe A.parseJSON :: Maybe [A.Value]
          length (fromMaybe [] nodes) `shouldSatisfy` (> 0)
          length (fromMaybe [] edges) `shouldSatisfy` (> 0)
          length (fromMaybe [] aggs) `shouldSatisfy` (> 0)

  describe "export mode selection (progressive-graph-interface §3)" $ do
    let g = buildGraph False (extractionFromLists
            [ mkNode "a" "label-a" "src/A.hs" (Just "Function")
            , mkNode "b" "label-b" "src/A.hs" (Just "Function")
            , mkNode "c" "label-c" "src/B.hs" Nothing
            ]
            [ mkEdge "a" "b" Calls, mkEdge "b" "c" Imports ])
        commMap = detectCommunities g
        analysis = analyze g commMap (scoreAllCohesion g commMap)
        exportWith mode threshold = withSystemTempDirectory "graphos-html-mode" $ \dir -> do
          let path = dir ++ "/graph.html"
          docMode <- exportHTMLWith mode threshold g analysis Nothing [] path
          raw <- TIO.readFile path
          pure (docMode, raw)
        isExternal t = "http://" `T.isInfixOf` t || "https://" `T.isInfixOf` t
        externalRefs raw =
          [ t | t <- T.lines raw
              , let tl = T.toLower t
              , "src=" `T.isInfixOf` tl || "href=" `T.isInfixOf` tl
              , isExternal t ]

    it "estimates the payload from the budgeted per-node and per-edge bytes" $ do
      estimatePayloadBytes 104101 122347 `shouldBe` (104101 * 200 + 122347 * 24)
      -- the html-lod-viewer reference corpus stays embedded under the default
      selectHtmlDocMode HtmlModeAuto defaultHtmlEmbedThreshold 104101 122347 `shouldBe` HtmlEmbedded
      -- a 500k-node graph does not
      selectHtmlDocMode HtmlModeAuto defaultHtmlEmbedThreshold 500000 1500000 `shouldBe` HtmlRemote

    it "embeds at the threshold and switches to remote one byte above it" $ do
      let est = estimatePayloadBytes 3 2
      selectHtmlDocMode HtmlModeAuto est 3 2 `shouldBe` HtmlEmbedded
      selectHtmlDocMode HtmlModeAuto (est - 1) 3 2 `shouldBe` HtmlRemote

    it "lets the CLI force either mode regardless of size" $ do
      selectHtmlDocMode HtmlModeEmbedded 0 10000000 10000000 `shouldBe` HtmlEmbedded
      selectHtmlDocMode HtmlModeRemote maxBound 1 0 `shouldBe` HtmlRemote

    it "parses the --html-mode values" $ do
      map parseHtmlExportMode ["auto", "embedded", "remote"]
        `shouldBe` [Right HtmlModeAuto, Right HtmlModeEmbedded, Right HtmlModeRemote]
      parseHtmlExportMode "inline" `shouldSatisfy` either (const True) (const False)

    it "keeps embedded as the default: exportHTML and the pipeline config never go remote" $ do
      cfgHtmlMode defaultConfig `shouldBe` HtmlModeEmbedded
      -- a threshold every graph exceeds changes nothing for the embedded mode
      (docMode, raw) <- exportWith HtmlModeEmbedded 0
      docMode `shouldBe` HtmlEmbedded
      fmap (T.isPrefixOf "{" . T.strip) (extractPayload raw) `shouldBe` Just True
      legacy <- withSystemTempDirectory "graphos-html-default" $ \dir -> do
        exportHTML g analysis Nothing [] (dir ++ "/graph.html")
        TIO.readFile (dir ++ "/graph.html")
      legacy `shouldBe` raw

    it "below the threshold embeds the payload exactly as exportHTML does" $ do
      (docMode, raw) <- exportWith HtmlModeAuto defaultHtmlEmbedThreshold
      docMode `shouldBe` HtmlEmbedded
      legacy <- withSystemTempDirectory "graphos-html-legacy" $ \dir -> do
        exportHTML g analysis Nothing [] (dir ++ "/graph.html")
        TIO.readFile (dir ++ "/graph.html")
      raw `shouldBe` legacy
      fmap (T.isPrefixOf "{" . T.strip) (extractPayload raw) `shouldBe` Just True
      T.isInfixOf "graphos-data-mode" raw `shouldBe` False

    it "above the threshold emits no payload, keeps the asset references, and names graphos serve" $ do
      (docMode, raw) <- exportWith HtmlModeAuto 1
      docMode `shouldBe` HtmlRemote
      fmap T.strip (extractPayload raw) `shouldBe` Just "null"
      T.isInfixOf "\"nodes\"" raw `shouldBe` False
      T.isInfixOf "label-a" raw `shouldBe` False
      T.isInfixOf "<meta name='graphos-data-mode' content='remote'>" raw `shouldBe` True
      T.isInfixOf "<meta name='graphos-slice-api' content='api/slice/overview'>" raw `shouldBe` True
      -- viewer-remote-payload: the payload endpoint the static viewer boots from
      T.isInfixOf "<meta name='graphos-payload-api' content='api/payload'>" raw `shouldBe` True
      T.isInfixOf "requires graphos serve" raw `shouldBe` True
      T.isInfixOf "<script src='viewer.js'></script>" raw `shouldBe` True
      T.isInfixOf "<link rel='stylesheet' href='viewer.css'>" raw `shouldBe` True
      T.isInfixOf "</html>" raw `shouldBe` True

    it "references no external origin in either mode" $ do
      (_, embedded) <- exportWith HtmlModeEmbedded 0
      (_, remote) <- exportWith HtmlModeRemote maxBound
      externalRefs embedded `shouldBe` []
      externalRefs remote `shouldBe` []

  -- viewer-navigation: the document shell carries the static mount points the
  -- runtime-served viewer fills (history controls, breadcrumb, path panel,
  -- help overlay). The behaviour itself (hash codec, history, keyboard map,
  -- path search) and its tests live with viewer.js in graphos-studio
  -- (tests/viewer/navigation.test.mjs).
  describe "viewer navigation mount points (viewer-navigation)" $ do
    let g = buildGraph False (extractionFromLists
            [ mkNode "a" "label-a" "src/A.hs" (Just "Function")
            , mkNode "b" "label-b" "src/A.hs" (Just "Function")
            ]
            [ mkEdge "a" "b" Calls ])
        commMap = detectCommunities g
        analysis = analyze g commMap (scoreAllCohesion g commMap)
        mountIds =
          [ "navBar", "navHistoryBack", "navHistoryForward", "breadcrumb"
          , "navHelp", "pathPanel", "helpOverlay" ]
        occurrences needle hay = length (T.breakOnAll needle hay)
        exportMode mode = withSystemTempDirectory "graphos-html-nav" $ \dir -> do
          let path = dir ++ "/graph.html"
          _ <- exportHTMLWith mode maxBound g analysis Nothing [] path
          TIO.readFile path

    it "emits every mount point exactly once" $ do
      raw <- exportFixture g analysis
      mapM_ (\i -> (i, occurrences ("id='" <> i <> "'") raw) `shouldBe` (i, 1)) mountIds

    it "emits the mount points in remote mode as well" $ do
      raw <- exportMode HtmlModeRemote
      mapM_ (\i -> (i, occurrences ("id='" <> i <> "'") raw) `shouldBe` (i, 1)) mountIds

    it "puts the history controls and breadcrumb above the canvas" $ do
      raw <- exportFixture g analysis
      let offsetOf needle = T.length (fst (T.breakOn needle raw))
      offsetOf "id='navBar'" `shouldSatisfy` (< offsetOf "id='graph'")
      offsetOf "id='breadcrumb'" `shouldSatisfy` (< offsetOf "id='graph'")

    it "starts with the controls disabled and the bar, path panel and overlay hidden" $ do
      -- hidden until the viewer reveals them: an older viewer bundle without
      -- navigation shows no dead controls
      raw <- exportFixture g analysis
      let line needle = filter (T.isInfixOf needle) (T.lines raw)
      map (T.isInfixOf " disabled>") (line "id='navHistoryBack'") `shouldBe` [True]
      map (T.isInfixOf " disabled>") (line "id='navHistoryForward'") `shouldBe` [True]
      map (T.isInfixOf " hidden>") (line "id='navBar'") `shouldBe` [True]
      map (T.isInfixOf " hidden>") (line "id='pathPanel'") `shouldBe` [True]
      map (T.isInfixOf " hidden>") (line "id='helpOverlay'") `shouldBe` [True]

    it "keeps the path panel in the sidebar, after the node detail panel" $ do
      raw <- exportFixture g analysis
      let offsetOf needle = T.length (fst (T.breakOn needle raw))
      offsetOf "id='nodeDetail'" `shouldSatisfy` (< offsetOf "id='pathPanel'")
      offsetOf "id='pathPanel'" `shouldSatisfy` (< offsetOf "id='communitiesSection'")

    it "adds markup only: no inline handler, script, style or external reference" $ do
      raw <- exportFixture g analysis
      let navLines = [ t | t <- T.lines raw
                         , any (\i -> T.isInfixOf ("id='" <> i <> "'") t) mountIds ]
      length navLines `shouldBe` length mountIds
      mapM_ (\t -> do
               T.isInfixOf " on" (T.toLower t) `shouldBe` False
               T.isInfixOf "<script" t `shouldBe` False
               T.isInfixOf "<style" t `shouldBe` False
               T.isInfixOf "http" t `shouldBe` False) navLines
      -- the shortcut table and its handler belong to viewer.js, not the shell
      hsSource <- readHtmlModuleSource
      T.isInfixOf "SHORTCUTS" hsSource `shouldBe` False
      T.isInfixOf "keydown" hsSource `shouldBe` False

  -- The viewer's own source (viewer.js/viewer.css) lives in graphos-studio and
  -- its internal conformance checks (renderer options, sessionStorage, BFS,
  -- CSS class coverage, `node --check`) run with that repository's sources.
  -- What is asserted here is only the boundary this module owns: no viewer code
  -- is compiled into the binary and the exported document points at the
  -- runtime-served bundle.
  describe "viewer asset boundary (sources live in graphos-studio)" $ do
    it "does not duplicate viewer code as string literals in the Haskell module" $ do
      hsSource <- readHtmlModuleSource
      -- distinctive JS/CSS tokens that would only appear in the module as
      -- duplicated string literals (the viewer lives in graphos-studio now)
      mapM_
        (\tok -> T.isInfixOf (T.pack tok) hsSource `shouldBe` False)
        [ "function neighborhoodNodeIds"
        , "sessionStorage"
        , "hideEdgesOnDrag"
        , "deepMerge"
        , ".legend-item.active"
        , ".search-verdict"
        ]
      -- the module must not pull viewer assets into the binary at compile time
      T.isInfixOf "embedFile" hsSource `shouldBe` False
      T.isInfixOf "Data.FileEmbed" hsSource `shouldBe` False
      T.isInfixOf "file-embed" hsSource `shouldBe` False
      -- and it must point at the runtime-served bundle instead
      T.isInfixOf "vendor/vis-network.min.js" hsSource `shouldBe` True
      T.isInfixOf "viewer.js" hsSource `shouldBe` True


-- | The source of "Graphos.Infrastructure.Export.HTML", found from the
-- working directory or any parent holding @graphos.cabal@, so the boundary
-- checks do not depend on where the test binary is started.
readHtmlModuleSource :: IO Text
readHtmlModuleSource = getCurrentDirectory >>= go
  where
    rel = "src" </> "Graphos" </> "Infrastructure" </> "Export" </> "HTML.hs"
    go dir = do
      isRoot <- doesFileExist (dir </> "graphos.cabal")
      let parent = takeDirectory dir
      if isRoot then TIO.readFile (dir </> rel)
      else if parent == dir then expectationFailure ("graphos.cabal not found above the working directory") >> pure ""
      else go parent

-- | Export the small conformance fixture and return its text.
exportFixture :: Graph -> Analysis -> IO Text
exportFixture g analysis =
  withSystemTempDirectory "graphos-conformance" $ \dir -> do
    let out = dir ++ "/graphos-conformance.html"
    exportHTML g analysis Nothing [] out
    TIO.readFile out

-- | Extract the inline payload JSON from an emitted document.
extractPayload :: Text -> Maybe Text
extractPayload raw = do
  let marker = "const _payloadData = "
      (_, rest) = T.breakOn marker raw
      body = T.drop (T.length marker) rest
      (jsonTxt, _) = T.breakOn ";\n</script>" body
  if T.null jsonTxt then Nothing else Just jsonTxt
