module Graphos.Domain.Query.ResearchSpec where

import Test.Hspec
import Data.Aeson (Value(..), encode, decode, toJSON)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.Key as Key
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Text.Short (fromText)
import Data.Time (UTCTime(..), fromGregorian)
import qualified Data.Vector as V

import Graphos.Domain.Types
import Graphos.Domain.Community (CommunityComposition(..))
import Graphos.Domain.HexColor (assignTermColors, unHexColor, d3Palette)
import Graphos.Domain.Query.Research

node :: T.Text -> Maybe Int -> Node
node nid cid = Node
  { nodeId = nid, nodeLabel = fromText nid, nodeFileType = CodeFile
  , nodeSourceFile = fromText "src/Auth.hs", nodeSource = Nothing
  , nodeLineStart = Nothing, nodeLineEnd = Nothing, nodeSignature = Nothing
  , nodeCommunityId = cid, nodeKind = Nothing, nodeDegree = Nothing
  , nodeIsBridge = Nothing, nodeExtra = Nothing, nodePresentBits = 0 }

sampleView :: Maybe CommunityComposition -> ResearchView
sampleView comp = ResearchView
  { rvTerms = ["phase", "work"]
  , rvNodes =
      [ ResearchNode (node "B" (Just 483)) ["phase", "work"] 0.8 [("phase", 0.8), ("work", 0.5)]
      , ResearchNode (node "A" Nothing) ["phase"] 0.9 [("phase", 0.9), ("work", 0)]
      ]
  , rvEdges =
      [ Edge { edgeId = EdgeId "B->A", edgeSource = "B", edgeTarget = "A"
             , edgeRelation = Calls, edgeConfidence = Confidence 0.7
             , edgeWeight = 0.7, edgeExtra = Nothing } ]
  , rvCommunities = Map.fromList [(483, ResearchCommunity (Just "Auth") comp 12)]
  , rvMetadata = ResearchMetadata
      { rmGeneratedAt = UTCTime (fromGregorian 2026 12 11) 0
      , rmGraphHash = "a3f29c01", rmNodeCount = 2, rmEdgeCount = 1 }
  }

obj :: Value -> KM.KeyMap Value
obj (Object o) = o
obj v = error ("expected object, got " ++ show v)

arr :: Value -> [Value]
arr (Array a) = V.toList a
arr v = error ("expected array, got " ++ show v)

field :: T.Text -> Value -> Value
field k v = maybe (error ("missing " ++ T.unpack k)) id (KM.lookup (Key.fromText k) (obj v))

nth :: Int -> [Value] -> Value
nth i xs = case drop i xs of
  (x:_) -> x
  []    -> error ("no element " ++ show i)

keys :: Value -> Set.Set T.Text
keys v = Set.fromList (map Key.toText (KM.keys (obj v)))

spec :: Spec
spec = do
  describe "ResearchView ToJSON (research-view 1.1)" $ do
    let v = toJSON (sampleView Nothing)

    it "has exactly the top-level fields terms/nodes/edges/communities/metadata" $
      keys v `shouldBe` Set.fromList ["terms", "nodes", "edges", "communities", "metadata"]

    it "serialises the terms in input order" $
      field "terms" v `shouldBe` toJSON (["phase", "work"] :: [T.Text])

    it "serialises each node with id/label/source_file/community/discovered_by/best_score/scores" $ do
      let n = nth 0 (arr (field "nodes" v))
      keys n `shouldBe` Set.fromList
        ["id", "label", "source_file", "community", "discovered_by", "best_score", "scores"]
      field "id" n `shouldBe` String "B"
      field "source_file" n `shouldBe` String "src/Auth.hs"
      field "community" n `shouldBe` Number 483
      field "discovered_by" n `shouldBe` toJSON (["phase", "work"] :: [T.Text])
      field "best_score" n `shouldBe` Number 0.8
      map (field "term") (arr (field "scores" n)) `shouldBe` [String "phase", String "work"]
      map (field "score") (arr (field "scores" n)) `shouldBe` [Number 0.8, Number 0.5]

    it "a node without community serialises community as null and zero scores as 0" $ do
      let n = nth 1 (arr (field "nodes" v))
      field "community" n `shouldBe` Null
      map (field "score") (arr (field "scores" n)) `shouldBe` [Number 0.9, Number 0]

    it "serialises each edge with source/target/type/confidence" $ do
      let e = nth 0 (arr (field "edges" v))
      keys e `shouldBe` Set.fromList ["source", "target", "type", "confidence"]
      field "type" e `shouldBe` String "calls"
      field "confidence" e `shouldBe` Number 0.7

    it "keys communities by id with label/composition/member_count" $ do
      let c = field "483" (field "communities" v)
      keys c `shouldBe` Set.fromList ["label", "composition", "member_count"]
      field "label" c `shouldBe` String "Auth"
      field "member_count" c `shouldBe` Number 12

    it "composition is null for a legacy graph" $
      field "composition" (field "483" (field "communities" v)) `shouldBe` Null

    it "composition is an object when the graph carries compositions" $ do
      let comp = CommunityComposition 3 1 0 Nothing (1/3) 2
          v' = toJSON (sampleView (Just comp))
      field "composition" (field "483" (field "communities" v')) `shouldSatisfy` isObject

    it "metadata has generated_at (ISO 8601), graph_hash, node_count, edge_count" $ do
      let m = field "metadata" v
      keys m `shouldBe` Set.fromList ["generated_at", "graph_hash", "node_count", "edge_count"]
      field "generated_at" m `shouldBe` String "2026-12-11T00:00:00Z"
      field "graph_hash" m `shouldBe` String "a3f29c01"
      field "node_count" m `shouldBe` Number 2
      field "edge_count" m `shouldBe` Number 1

    it "round-trips through Aeson as a JSON value (encode . decode . encode is stable)" $ do
      let bytes = encode (sampleView Nothing)
      fmap encode (decode bytes :: Maybe Value) `shouldBe` Just bytes

  describe "lookupResearchNode" $ do
    it "finds a node by id and misses unknown ids" $ do
      fmap rnBestScore (lookupResearchNode "A" (sampleView Nothing)) `shouldBe` Just 0.9
      fmap rnBestScore (lookupResearchNode "Z" (sampleView Nothing)) `shouldBe` Nothing

  describe "assignTermColors (research-view 1.2)" $ do
    it "is deterministic: same terms give the same colors" $
      assignTermColors ["phase", "work", "block"] `shouldBe` assignTermColors ["phase", "work", "block"]

    it "gives distinct terms distinct colors" $ do
      let cs = Map.elems (assignTermColors ["phase", "work", "block", "governance"])
      length cs `shouldBe` 4
      Set.size (Set.fromList (map unHexColor cs)) `shouldBe` 4

    it "cycles the palette once the terms outnumber it" $ do
      let n = length d3Palette
          terms = [ T.pack ("t" ++ pad i) | i <- [0 .. n] ]
          pad i = let s = show i in replicate (3 - length s) '0' ++ s
          colors = assignTermColors terms
      Map.size colors `shouldBe` n + 1
      Map.lookup (T.pack ("t" ++ pad n)) colors `shouldBe` Map.lookup "t000" colors
  where
    isObject (Object _) = True
    isObject _ = False
