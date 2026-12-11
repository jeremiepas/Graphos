{-# LANGUAGE OverloadedStrings #-}
-- | explorer-queries: the explorer post-filter ('ExplorerFilter' /
-- 'applyExplorerFilter'), the @around@ and @cluster@ orchestrations, their
-- JSON and text renderings, and their behaviour on a legacy graph (no
-- compositions).
module Graphos.UseCase.Query.ExplorerSpec (spec) where

import Test.Hspec
import Data.Aeson (Value(..), decode)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BSL
import Data.Either (isLeft)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Short (fromText, toText)
import qualified Data.Vector as V
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

import Graphos.Domain.Types
import Graphos.Domain.Graph (Graph, buildGraph, gNodes)
import Graphos.Domain.Graph.Index (buildIndex)
import Graphos.Domain.Graph.Score (ScoredNode(..), QueryResponse(..), MatchVerdict(..), resultHash)
import Graphos.Domain.Community (computeCompositions)
import Graphos.Domain.Community.Composition (CommunityComposition(..), CompositionMap)
import Graphos.Domain.Query.Explorer
import Graphos.UseCase.Load (loadGraphFromFile)
import Graphos.UseCase.Query (NeighborsResult(..), SymbolResult(..), neighborhoodExpansion)
import Graphos.UseCase.Query.Refine
import Graphos.UseCase.Query.Explorer

-- ───────────────────────────────────────────────
-- Fixture
--
--   community 1 (mixed: 2 code, 1 doc)     community 2 (pure code)
--     mod_Auth   "Auth"         module       mod_Config "Config"     module
--     fn_verify  "verifyToken"  function     fn_load    "loadConfig" function
--     sec_jwt    "JWT validation" section (doc)
--   fn_orphan "orphanHelper" — no community
--
--   mod_Config -imports-> mod_Auth      sec_jwt -references-> mod_Auth
--   mod_Auth -contains-> fn_verify      sec_jwt -references-> fn_verify
--   fn_load -calls-> mod_Config         fn_orphan -calls-> fn_load
-- ───────────────────────────────────────────────

mkNode :: NodeId -> Text -> FileType -> Maybe Text -> Maybe Int -> Node
mkNode nid lbl ft kind cid = Node
  { nodeId = nid, nodeLabel = fromText lbl, nodeFileType = ft
  , nodeSourceFile = fromText (nid <> ".src"), nodeSource = Nothing
  , nodeLineStart = Just 1, nodeLineEnd = Just 2, nodeSignature = Nothing
  , nodeCommunityId = cid, nodeKind = fmap fromText kind, nodeDegree = Nothing
  , nodeIsBridge = Nothing, nodeExtra = Nothing, nodePresentBits = 0 }

mkEdge :: NodeId -> NodeId -> Relation -> Edge
mkEdge s t r = Edge
  { edgeId = EdgeId (s <> "->" <> t), edgeSource = s, edgeTarget = t
  , edgeRelation = r, edgeConfidence = Confidence 0.9, edgeWeight = 1.0, edgeExtra = Nothing }

fixtureNodes :: [Node]
fixtureNodes =
  [ mkNode "mod_Auth"   "Auth"           CodeFile (Just "module")   (Just 1)
  , mkNode "fn_verify"  "verifyToken"    CodeFile (Just "function") (Just 1)
  , mkNode "sec_jwt"    "JWT validation" DocFile  (Just "section")  (Just 1)
  , mkNode "mod_Config" "Config"         CodeFile (Just "module")   (Just 2)
  , mkNode "fn_load"    "loadConfig"     CodeFile (Just "function") (Just 2)
  , mkNode "fn_orphan"  "orphanHelper"   CodeFile Nothing           Nothing
  ]

fixtureGraph :: Graph
fixtureGraph = buildGraph False $ extractionFromLists fixtureNodes
  [ mkEdge "mod_Config" "mod_Auth"  Imports
  , mkEdge "sec_jwt"    "mod_Auth"  References
  , mkEdge "mod_Auth"   "fn_verify" Contains
  , mkEdge "sec_jwt"    "fn_verify" References
  , mkEdge "fn_load"    "mod_Config" Calls
  , mkEdge "fn_orphan"  "fn_load"   Calls
  ]

fixtureCommunities :: CommunityMap
fixtureCommunities = Map.fromList
  [ (1, ["mod_Auth", "fn_verify", "sec_jwt"])
  , (2, ["mod_Config", "fn_load"]) ]

fixtureComps :: CompositionMap
fixtureComps = computeCompositions fixtureGraph fixtureCommunities

ctxWith :: CompositionMap -> ExplorerContext
ctxWith comps = ExplorerContext
  { ecGraph = fixtureGraph
  , ecIndex = buildIndex fixtureGraph fixtureCommunities
  , ecCommunities = fixtureCommunities
  , ecLabels = Map.fromList [(1, "Authentication")]
  , ecCompositions = comps
  }

ctx, legacyCtx :: ExplorerContext
ctx = ctxWith fixtureComps
legacyCtx = ctxWith Map.empty

withFilter :: ExplorerFilter -> ExplorerOpts
withFilter ef = defaultExplorerOpts { eoFilter = ef }

docFilter, mixedFilter :: ExplorerFilter
docFilter = emptyExplorerFilter { efFiletype = Just DocFile }
mixedFilter = emptyExplorerFilter { efMixedOnly = True }

-- | A scored response over every fixture node, edges named by label (as the
-- scored query path names them).
fullResponse :: QueryResponse
fullResponse = QueryResponse
  { qrespVerdict = Strong, qrespBestScore = 1, qrespHash = resultHash (map nodeId fixtureNodes)
  , qrespNodes = [ ScoredNode (nodeId n) (toText (nodeLabel n)) 1 "" (nodeCommunityId n) Nothing | n <- fixtureNodes ]
  , qrespEdges = [ ("Config", "Auth", "imports", 0.9), ("JWT validation", "Auth", "references", 0.9)
                 , ("Auth", "verifyToken", "contains", 0.9), ("loadConfig", "Config", "calls", 0.9) ]
  , qrespSuggestions = [], qrespOmittedNodes = 0, qrespOmittedEdges = 0 }

ids :: QueryResponse -> [NodeId]
ids = sort . map snNodeId . qrespNodes

filterResp :: ExplorerFilter -> CompositionMap -> QueryResponse
filterResp ef comps = applyExplorerFilter ef (gNodes fixtureGraph) (ecIndex ctx) comps fullResponse

aroundOk :: ExplorerOpts -> Text -> AroundResponse
aroundOk opts arg = either (error . show) id (aroundNode ctx opts arg)

neighbourIds :: [AroundEdge] -> [NodeId]
neighbourIds = sort . map (nodeId . aeNode)

jsonObject :: Text -> KM.KeyMap Value
jsonObject t = case decode (BSL.fromStrict (TE.encodeUtf8 t)) of
  Just (Object o) -> o
  other           -> error ("not a JSON object: " ++ show other)

keysOf :: KM.KeyMap Value -> [Text]
keysOf = sort . map Key.toText . KM.keys

field :: Text -> KM.KeyMap Value -> Value
field k o = maybe Null id (KM.lookup (Key.fromText k) o)

arrayLength :: Value -> Int
arrayLength (Array a) = V.length a
arrayLength _         = -1

-- ───────────────────────────────────────────────

spec :: Spec
spec = do
  describe "ExplorerFilter" $ do
    it "the empty filter is inactive and applyExplorerFilter is the identity" $ do
      isExplorerFilterActive emptyExplorerFilter `shouldBe` False
      filterResp emptyExplorerFilter fixtureComps `shouldBe` fullResponse

    it "round-trips through the flag record" $ do
      resolveExplorerFilter emptyExplorerFilterOpts `shouldBe` Right emptyExplorerFilter
      resolveExplorerFilter emptyExplorerFilterOpts { efoFiletype = Just PaperFile, efoKind = Just "function", efoMixedOnly = True }
        `shouldBe` Right (ExplorerFilter (Just PaperFile) (Just "function") True)

    it "--code-only / --doc-only are --filetype code / doc" $ do
      resolveExplorerFilter emptyExplorerFilterOpts { efoCodeOnly = True }
        `shouldBe` Right emptyExplorerFilter { efFiletype = Just CodeFile }
      resolveExplorerFilter emptyExplorerFilterOpts { efoDocOnly = True }
        `shouldBe` Right emptyExplorerFilter { efFiletype = Just DocFile }
      resolveExplorerFilter emptyExplorerFilterOpts { efoCodeOnly = True, efoFiletype = Just CodeFile }
        `shouldBe` Right emptyExplorerFilter { efFiletype = Just CodeFile }

    it "rejects contradictory shorthands with a message naming both flags" $ do
      resolveExplorerFilter emptyExplorerFilterOpts { efoCodeOnly = True, efoFiletype = Just PaperFile }
        `shouldBe` Left "--code-only conflicts with --filetype paper"
      resolveExplorerFilter emptyExplorerFilterOpts { efoCodeOnly = True, efoDocOnly = True }
        `shouldSatisfy` isLeft
      resolveExplorerFilter emptyExplorerFilterOpts { efoDocOnly = True, efoFiletype = Just CodeFile }
        `shouldSatisfy` isLeft

    it "parses every graph.json file-type name and nothing else" $ do
      map (parseFileTypeName . fst) fileTypeNames `shouldBe` map (Just . snd) fileTypeNames
      parseFileTypeName "DOC" `shouldBe` Just DocFile
      parseFileTypeName "pdf" `shouldBe` Nothing

    it "--filetype narrows the nodes and recomputes the hash" $ do
      let r = filterResp docFilter fixtureComps
      ids r `shouldBe` ["sec_jwt"]
      qrespHash r `shouldBe` resultHash ["sec_jwt"]

    it "--kind narrows by exact nodeKind (kind-less nodes are dropped)" $
      ids (filterResp emptyExplorerFilter { efKind = Just "function" } fixtureComps)
        `shouldBe` ["fn_load", "fn_verify"]

    it "--mixed-only drops pure communities and keeps nodes without a community" $
      ids (filterResp mixedFilter fixtureComps)
        `shouldBe` sort ["mod_Auth", "fn_verify", "sec_jwt", "fn_orphan"]

    it "--mixed-only is a no-op with a warning when compositions are absent" $ do
      filterResp mixedFilter Map.empty `shouldBe` fullResponse { qrespHash = qrespHash fullResponse }
      ids (filterResp mixedFilter Map.empty) `shouldBe` ids fullResponse
      mixedOnlyWarning mixedFilter Map.empty `shouldSatisfy` maybe False ("--mixed-only ignored: no community compositions available" `T.isPrefixOf`)
      mixedOnlyWarning mixedFilter fixtureComps `shouldBe` Nothing
      mixedOnlyWarning emptyExplorerFilter Map.empty `shouldBe` Nothing

    it "drops the edges touching a dropped node" $ do
      let r = filterResp mixedFilter fixtureComps
      qrespEdges r `shouldBe` [("JWT validation", "Auth", "references", 0.9), ("Auth", "verifyToken", "contains", 0.9)]

  describe "aroundNode" $ do
    it "returns the node, its in/out edges with neighbours, community and depth" $ do
      let r = aroundOk defaultExplorerOpts "mod_Auth"
      nodeId (arNode r) `shouldBe` "mod_Auth"
      neighbourIds (arInEdges r) `shouldBe` ["mod_Config", "sec_jwt"]
      neighbourIds (arOutEdges r) `shouldBe` ["fn_verify"]
      map (edgeTarget . aeEdge) (arInEdges r) `shouldBe` ["mod_Auth", "mod_Auth"]
      map aeDistance (arInEdges r ++ arOutEdges r) `shouldBe` [1, 1, 1]
      fmap acId (arCommunity r) `shouldBe` Just 1
      (arCommunity r >>= acLabel) `shouldBe` Just "Authentication"
      fmap acSize (arCommunity r) `shouldBe` Just 3
      fmap ccMixedRatio (arCommunity r >>= acComposition) `shouldBe` Just 0.5
      arDepth r `shouldBe` 1
      (arInTruncated r, arOutTruncated r) `shouldBe` (False, False)

    it "an unknown node is NodeNotFound" $
      aroundNode ctx defaultExplorerOpts "nonexistent" `shouldBe` Left (NodeNotFound "nonexistent")

    it "resolves a display label like the node id" $
      aroundNode ctx defaultExplorerOpts "Auth" `shouldBe` aroundNode ctx defaultExplorerOpts "mod_Auth"

    it "--depth 2 includes 2-hop neighbours with their distance" $ do
      let r = aroundOk defaultExplorerOpts { eoDepth = 2 } "mod_Auth"
      neighbourIds (arInEdges r) `shouldBe` ["fn_load", "mod_Config", "sec_jwt"]
      [ aeDistance ae | ae <- arInEdges r, nodeId (aeNode ae) == "fn_load" ] `shouldBe` [2]
      arDepth r `shouldBe` 2

    it "the filter narrows the edges to matching neighbours" $ do
      let r = aroundOk (withFilter docFilter) "mod_Auth"
      neighbourIds (arInEdges r) `shouldBe` ["sec_jwt"]
      arOutEdges r `shouldBe` []

    it "--mixed-only drops neighbours of pure communities" $
      neighbourIds (arInEdges (aroundOk (withFilter mixedFilter) "mod_Auth")) `shouldBe` ["sec_jwt"]

    it "the community is Nothing when the node is unassigned" $ do
      let r = aroundOk defaultExplorerOpts "fn_orphan"
      arCommunity r `shouldBe` Nothing
      arBridges r `shouldBe` []
      neighbourIds (arOutEdges r) `shouldBe` ["fn_load"]

    it "caps each direction at eoMaxItems and says so" $ do
      let r = aroundOk defaultExplorerOpts { eoMaxItems = 1 } "mod_Auth"
      length (arInEdges r) `shouldBe` 1
      arInTruncated r `shouldBe` True
      arOutTruncated r `shouldBe` False

    it "elides labels to eoLabelWidth" $ do
      let r = aroundOk defaultExplorerOpts { eoLabelWidth = 5 } "sec_jwt"
      T.length (labelText (arNode r)) `shouldSatisfy` (<= 6)

  describe "around work bounds" $ do
    it "the scan limit counts every examined adjacency entry, rejected ones included" $ do
      let g = buildGraph False $ extractionFromLists
                [ mkNode "s" "subject" CodeFile Nothing Nothing
                , mkNode "a_any" "any" CodeFile Nothing Nothing
                , mkNode "b_none" "none" CodeFile Nothing Nothing
                , mkNode "c_real" "realTarget" CodeFile Nothing Nothing ]
                [ mkEdge "s" "a_any" Contains, mkEdge "s" "b_none" Contains, mkEdge "s" "c_real" Calls ]
          c = ExplorerContext g (buildIndex g Map.empty) Map.empty Map.empty Map.empty
          run n = either (error . show) id
                    (aroundNode c defaultExplorerOpts { eoLimits = defaultExplorerLimits { elScan = n } } "s")
      -- the two trivia contains edges are examined and rejected (semantic mode)
      (neighbourIds (arOutEdges (run 2)), arOutTruncated (run 2)) `shouldBe` ([], True)
      (neighbourIds (arOutEdges (run 3)), arOutTruncated (run 3)) `shouldBe` (["c_real"], False)
    it "the scan limit counts entries whose neighbour the filter drops" $ do
      let r = aroundOk (withFilter docFilter) { eoLimits = defaultExplorerLimits { elScan = 1 } } "mod_Auth"
      (arInEdges r, arInTruncated r) `shouldBe` ([], True)
    it "skips bridges above the member cap or the edge cap (bridges_skipped)" $ do
      let byMembers = aroundOk defaultExplorerOpts { eoLimits = defaultExplorerLimits { elBridgeMembers = 2 } } "mod_Auth"
          byEdges = aroundOk defaultExplorerOpts { eoLimits = defaultExplorerLimits { elBridgeEdges = 1 } } "mod_Auth"
      arBridgesSkipped byMembers `shouldBe` True
      arBridgesSkipped byEdges `shouldBe` True
      arBridgesSkipped (aroundOk defaultExplorerOpts "mod_Auth") `shouldBe` False
      field "bridges_skipped" (jsonObject (renderAroundJSON byEdges)) `shouldBe` Bool True

  describe "communityBridges" $ do
    it "finds the articulation points of the community's induced subgraph" $ do
      let g = buildGraph False $ extractionFromLists
                [ mkNode n n CodeFile Nothing (Just 7) | n <- ["a", "b", "c", "d"] ]
                [ mkEdge "a" "b" Calls, mkEdge "b" "c" Calls, mkEdge "d" "a" Calls ]
      communityBridges defaultExplorerLimits g ["a", "b", "c"] `shouldBe` Just ["b"]
      communityBridges defaultExplorerLimits g ["a", "b", "c", "d"] `shouldBe` Just ["a", "b"]
    it "a triangle has no bridge" $
      communityBridges defaultExplorerLimits fixtureGraph ["mod_Auth", "fn_verify", "sec_jwt"] `shouldBe` Just []

  describe "AroundResponse JSON" $ do
    it "has the design's fields and a community object" $ do
      let o = jsonObject (renderAroundJSON (aroundOk defaultExplorerOpts "mod_Auth"))
      keysOf o `shouldBe` sort ["node", "in_edges", "out_edges", "community", "bridges", "bridges_skipped", "depth", "truncated"]
      arrayLength (field "in_edges" o) `shouldBe` 2
      arrayLength (field "out_edges" o) `shouldBe` 1
      case field "community" o of
        Object c -> keysOf c `shouldBe` sort ["id", "label", "composition", "size"]
        other    -> expectationFailure ("community: " ++ show other)
    it "community is null when unassigned" $
      field "community" (jsonObject (renderAroundJSON (aroundOk defaultExplorerOpts "fn_orphan"))) `shouldBe` Null
    it "the text rendering reports the JSON's counts" $ do
      let r = aroundOk defaultExplorerOpts { eoDepth = 2 } "mod_Auth"
          txt = renderAroundText 100000 r
      txt `shouldSatisfy` T.isInfixOf "In-edges: 3   Out-edges: 1"
      txt `shouldSatisfy` T.isInfixOf "Community: 1 \"Authentication\" (3 members"
      txt `shouldSatisfy` T.isInfixOf "Bridges: 0"

  describe "clusterDetail" $ do
    it "returns composition, members grouped by kind and cross-type edges" $ do
      let r = either (error . show) id (clusterDetail ctx defaultExplorerOpts 1)
      crLabel r `shouldBe` Just "Authentication"
      fmap ccCodeCount (crComposition r) `shouldBe` Just 2
      crMembersByKind r `shouldBe` Map.fromList
        [("function", ["fn_verify"]), ("module", ["mod_Auth"]), ("section", ["sec_jwt"])]
      crMemberCount r `shouldBe` 3
      sort [ (edgeSource e, edgeTarget e) | e <- crCrossTypeEdges r ]
        `shouldBe` [("sec_jwt", "fn_verify"), ("sec_jwt", "mod_Auth")]
      crBridges r `shouldBe` []
    it "an unknown community is CommunityNotFound" $
      clusterDetail ctx defaultExplorerOpts 9999 `shouldBe` Left (CommunityNotFound 9999)
    it "the filter narrows the members" $ do
      let r = either (error . show) id (clusterDetail ctx (withFilter docFilter) 1)
      crMembersByKind r `shouldBe` Map.fromList [("section", ["sec_jwt"])]
      crMemberCount r `shouldBe` 1
    it "the filter also drops the cross-type edges to dropped members" $ do
      let r = either (error . show) id (clusterDetail ctx (withFilter emptyExplorerFilter { efFiletype = Just CodeFile }) 1)
      crMembersByKind r `shouldBe` Map.fromList [("function", ["fn_verify"]), ("module", ["mod_Auth"])]
      crCrossTypeEdges r `shouldBe` []
      crOmittedCrossTypeEdges r `shouldBe` 0
    it "scans at most elScan members, counts the rest and skips bridges" $ do
      let r = either (error . show) id
                (clusterDetail ctx defaultExplorerOpts { eoLimits = defaultExplorerLimits { elScan = 2 } } 1)
      crUnscannedMembers r `shouldBe` 1
      crMemberCount r `shouldBe` 2
      crBridgesSkipped r `shouldBe` True
      case field "omitted" (jsonObject (renderClusterJSON r)) of
        Object o -> field "unscanned_members" o `shouldBe` Number 1
        other    -> expectationFailure (show other)
    it "--mixed-only is a no-op on cluster" $
      clusterDetail ctx (withFilter mixedFilter) 2 `shouldBe` clusterDetail ctx defaultExplorerOpts 2
    it "kind-less members are grouped under \"unknown\"" $ do
      let ctx' = ctx { ecCommunities = Map.insert 3 ["fn_orphan"] fixtureCommunities }
      fmap crMembersByKind (clusterDetail ctx' defaultExplorerOpts 3)
        `shouldBe` Right (Map.fromList [("unknown", ["fn_orphan"])])
    it "caps the members and counts the omitted ones" $ do
      let r = either (error . show) id (clusterDetail ctx defaultExplorerOpts { eoMaxItems = 2 } 1)
      sum (map length (Map.elems (crMembersByKind r))) `shouldBe` 2
      crOmittedMembers r `shouldBe` 1
    it "composition is Nothing (JSON null) without compositions" $ do
      let r = either (error . show) id (clusterDetail legacyCtx defaultExplorerOpts 1)
      crComposition r `shouldBe` Nothing
      let o = jsonObject (renderClusterJSON r)
      field "composition" o `shouldBe` Null
      arrayLength (field "cross_type_edges" o) `shouldBe` 2
    it "JSON has the design's fields" $ do
      let o = jsonObject (renderClusterJSON (either (error . show) id (clusterDetail ctx defaultExplorerOpts 1)))
      keysOf o `shouldBe` sort ["id", "label", "composition", "member_count", "members_by_kind", "bridges", "bridges_skipped", "cross_type_edges", "omitted"]
    it "the text rendering reports the JSON's counts" $ do
      let txt = renderClusterText 100000 (either (error . show) id (clusterDetail ctx defaultExplorerOpts 1))
      txt `shouldSatisfy` T.isInfixOf "Members: 3"
      txt `shouldSatisfy` T.isInfixOf "Cross-type edges: 2"

  describe "filters on symbols / neighbors" $ do
    it "neighbors keeps the centre and drops non-matching nodes" $ do
      let nr = neighborhoodExpansion "mod_Auth" 1 fixtureGraph (ecIndex ctx)
          nr' = filterNeighborsResult ctx docFilter nr
      sort (map snNodeId (nrNodes nr')) `shouldBe` ["mod_Auth", "sec_jwt"]
      filterNeighborsResult ctx emptyExplorerFilter nr `shouldBe` nr
    it "symbols narrows the matches" $ do
      let sr = SymbolResult [ ScoredNode n n 1 "" Nothing Nothing | n <- ["mod_Auth", "sec_jwt"] ] False []
      map snNodeId (srFound (filterSymbolResult ctx docFilter sr)) `shouldBe` ["sec_jwt"]

  describe "legacy graph (no compositions)" $ do
    it "loads; around/cluster work with a null composition; --mixed-only is a no-op" $
      withSystemTempDirectory "graphos-explorer" $ \dir -> do
        let path = dir </> "graph.json"
        writeFile path legacyGraphJson
        res <- loadGraphFromFile path
        case res of
          Left e -> expectationFailure (T.unpack e)
          Right lr -> do
            let c = explorerContext lr
            Map.null (ecCompositions c) `shouldBe` True
            case aroundNode c (withFilter mixedFilter) "a" of
              Left e -> expectationFailure (show e)
              Right r -> do
                fmap acComposition (arCommunity r) `shouldBe` Just Nothing
                neighbourIds (arOutEdges r) `shouldBe` ["b"]
                field "composition" (case field "community" (jsonObject (renderAroundJSON r)) of
                                       Object o -> o
                                       _        -> KM.empty) `shouldBe` Null
            fmap crComposition (clusterDetail c defaultExplorerOpts 0) `shouldBe` Right Nothing
            mixedOnlyWarning mixedFilter (ecCompositions c) `shouldSatisfy` (/= Nothing)

labelText :: Node -> Text
labelText = toText . nodeLabel

legacyGraphJson :: String
legacyGraphJson =
  "{\"nodes\":[{\"id\":\"a\",\"label\":\"A\",\"file_type\":\"code\",\"source_file\":\"a.hs\"},"
  ++ "{\"id\":\"b\",\"label\":\"B\",\"file_type\":\"doc\",\"source_file\":\"b.md\"}],"
  ++ "\"edges\":[{\"id\":\"e1\",\"source\":\"a\",\"target\":\"b\",\"relation\":\"references\",\"weight\":1.0,\"confidence\":0.9}],"
  ++ "\"communities\":{\"0\":[\"a\",\"b\"]}}"
