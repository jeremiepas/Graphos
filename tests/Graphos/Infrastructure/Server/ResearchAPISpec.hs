module Graphos.Infrastructure.Server.ResearchAPISpec where

import Test.Hspec
import Data.Aeson (Value(..), eitherDecode, encode, toJSON)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BSL
import Data.IORef (newIORef, modifyIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Text.Short (fromText)
import Network.HTTP.Types
  ( Status, Method, statusCode, methodGet, methodPost, decodePathSegments, parseQuery )
import Network.Wai
import Network.Wai.Internal (ResponseReceived(..))

import Graphos.Domain.Types
import Graphos.Domain.Graph (Graph, buildGraph)
import Graphos.Domain.Graph.Index (buildIndexWithLabels)
import Graphos.Domain.Graph.Analysis (toCachedFGL)
import Graphos.UseCase.Load (LoadResult(..))
import Graphos.UseCase.Query.Refine (EdgeMode(..))
import Graphos.UseCase.Query.Research (ResearchOptions(..), defaultResearchOptions, researchFromLoad)
import Graphos.Infrastructure.Server.QueryAPI (apiApp)
import Graphos.Infrastructure.Server.ResearchAPI

testNode :: NodeId -> Node
testNode nid = Node
  { nodeId = nid, nodeLabel = fromText nid, nodeFileType = CodeFile
  , nodeSourceFile = fromText "test.hs", nodeSource = Nothing
  , nodeCommunityId = Nothing, nodeDegree = Nothing, nodeIsBridge = Nothing
  , nodeExtra = Nothing, nodeLineStart = Just 1, nodeLineEnd = Nothing
  , nodeKind = Nothing, nodeSignature = Nothing, nodePresentBits = 0 }

testEdge :: NodeId -> NodeId -> Edge
testEdge s t = Edge
  { edgeId = EdgeId (s <> "->" <> t), edgeSource = s, edgeTarget = t
  , edgeRelation = Imports, edgeConfidence = Confidence 1.0
  , edgeWeight = 1.0, edgeExtra = Nothing }

fixtureGraph :: Graph
fixtureGraph = buildGraph False $ extractionFromLists
  [ testNode "PhaseRunner", testNode "PhaseWorkPlanner", testNode "WorkQueue"
  , testNode "HelperUtil", testNode "Database" ]
  [ testEdge "PhaseRunner" "PhaseWorkPlanner"
  , testEdge "PhaseWorkPlanner" "WorkQueue"
  , testEdge "HelperUtil" "Database"
  , testEdge "WorkQueue" "Database" ]

fixtureLoad :: LoadResult
fixtureLoad =
  let g = fixtureGraph
  in LoadResult
       { lrGraph = g, lrIndex = buildIndexWithLabels g Map.empty Map.empty
       , lrCachedFGL = toCachedFGL g, lrCommunities = Map.empty
       , lrCohesion = Map.empty, lrGodNodes = [], lrCommunityLabels = Map.empty
       , lrCompositions = Nothing, lrCommunityAggregates = []
       , lrDegradedRelations = 0, lrDegradedFileTypes = 0
       , lrSkippedNodes = 0, lrSkippedEdges = 0, lrCommunityHierarchy = Nothing }

runApi :: Method -> BS.ByteString -> IO (Status, BSL.ByteString)
runApi method path = do
  let (rawPath, rawQuery) = BS8.break (== '?') path
      req = defaultRequest
        { requestMethod = method
        , rawPathInfo = rawPath
        , rawQueryString = rawQuery
        , pathInfo = decodePathSegments rawPath
        , queryString = parseQuery (BS8.drop 1 rawQuery)
        }
  ref <- newIORef Nothing
  _ <- apiApp fixtureLoad req $ \resp -> do
    let (status, _headers, withStream) = responseToStream resp
    bodyRef <- newIORef []
    withStream $ \stream -> stream (\b -> modifyIORef bodyRef (B.toLazyByteString b :)) (return ())
    body <- BSL.concat . reverse <$> readIORef bodyRef
    writeIORef ref (Just (status, body))
    return ResponseReceived
  readIORef ref >>= maybe (fail "no response") pure

-- | Drop @metadata.generated_at@, the only field that differs between runs.
withoutTimestamp :: Value -> Value
withoutTimestamp (Object o) = Object (maybe o (\m -> KM.insert "metadata" (strip m) o) (KM.lookup "metadata" o))
  where strip (Object m) = Object (KM.delete "generated_at" m)
        strip v = v
withoutTimestamp v = v

decodeV :: BSL.ByteString -> Value
decodeV b = either error id (eitherDecode b)

-- | What @graphos research TERMS --json@ prints for the same graph/options.
cliJson :: ResearchOptions -> [T.Text] -> [T.Text] -> Value
cliJson opts ts seeds = decodeV (encode (researchFromLoad opts fixtureLoad ts seeds))

isLeft' :: Either a b -> Bool
isLeft' = either (const True) (const False)

spec :: Spec
spec = do
  describe "GET /api/research (research-view 6.1)" $ do
    it "returns the same ResearchView as the CLI --json path (modulo generated_at)" $ do
      (st, body) <- runApi methodGet "/api/research?terms=phase,work&edges=semantic"
      statusCode st `shouldBe` 200
      withoutTimestamp (decodeV body)
        `shouldBe` withoutTimestamp (cliJson defaultResearchOptions ["phase", "work"] [])

    it "parity holds for --edges all, --subgraph seeds and --budget" $ do
      (st, body) <- runApi methodGet "/api/research?terms=phase&subgraph=helper&edges=all&budget=500"
      statusCode st `shouldBe` 200
      withoutTimestamp (decodeV body)
        `shouldBe` withoutTimestamp
          (cliJson defaultResearchOptions { roEdgeMode = All, roBudget = 500 } ["phase"] ["helper"])

    it "parses terms as a comma-separated list (trimmed, deduplicated)" $ do
      (_, body) <- runApi methodGet "/api/research?terms=%20phase%20,work,,phase"
      case decodeV body of
        Object o -> KM.lookup "terms" o `shouldBe` Just (toJSON (["phase", "work"] :: [T.Text]))
        other -> expectationFailure (show other)

    it "empty terms returns 400 with a clear message" $ do
      (st, body) <- runApi methodGet "/api/research?terms="
      statusCode st `shouldBe` 400
      BSL.toStrict body `shouldSatisfy` BS.isInfixOf "terms is required"

    it "missing terms returns 400" $ do
      (st, _) <- runApi methodGet "/api/research"
      statusCode st `shouldBe` 400

    it "rejects an unknown edges mode with 400" $ do
      (st, _) <- runApi methodGet "/api/research?terms=phase&edges=bogus"
      statusCode st `shouldBe` 400

    it "rejects too many terms with 400" $ do
      let many' = BS8.intercalate "," [ BS8.pack ("t" ++ show i) | i <- [1 .. maxResearchTerms + 1] ]
      (st, _) <- runApi methodGet ("/api/research?terms=" <> many')
      statusCode st `shouldBe` 400

    it "rejects an over-long term with 400" $ do
      (st, _) <- runApi methodGet ("/api/research?terms=" <> BS8.replicate (maxTermChars + 1) 'a')
      statusCode st `shouldBe` 400

    it "rejects an out-of-range budget with 400" $ do
      (st1, _) <- runApi methodGet "/api/research?terms=phase&budget=0"
      (st2, _) <- runApi methodGet "/api/research?terms=phase&budget=999999999"
      (st3, _) <- runApi methodGet "/api/research?terms=phase&budget=abc"
      map statusCode [st1, st2, st3] `shouldBe` [400, 400, 400]

    it "rejects an over-long query string with 414" $ do
      (st, _) <- runApi methodGet ("/api/research?terms=phase&pad=" <> BS8.replicate maxQueryStringBytes 'x')
      statusCode st `shouldBe` 414

    it "is read-only: POST is rejected with 405" $ do
      (st, _) <- runApi methodPost "/api/research?terms=phase"
      statusCode st `shouldBe` 405

  describe "parseResearchParams" $ do
    it "applies the defaults" $
      fmap rpOptions (parseResearchParams (parseQuery "terms=a,b"))
        `shouldBe` Right defaultResearchOptions
    it "reads every option" $ do
      let r = parseResearchParams (parseQuery "terms=a&subgraph=s1,s2&edges=all&budget=10&label_width=30&max_nodes=4&path=src/**")
      fmap rpSeeds r `shouldBe` Right ["s1", "s2"]
      fmap (\p -> let o = rpOptions p in (roEdgeMode o, roBudget o, roLabelWidth o, roMaxNodes o, roScope o)) r
        `shouldBe` Right (All, 10, 30, Just 4, Just "src/**")
    it "max_nodes=0 means unlimited" $
      fmap (roMaxNodes . rpOptions) (parseResearchParams (parseQuery "terms=a&max_nodes=0"))
        `shouldBe` Right Nothing
    it "rejects too many subgraph seeds" $ do
      let seeds = BS8.intercalate "," [ BS8.pack ("s" ++ show i) | i <- [1 .. maxResearchSeeds + 1] ]
      parseResearchParams (parseQuery ("terms=a&subgraph=" <> seeds)) `shouldSatisfy` isLeft'
    it "rejects invalid UTF-8" $
      parseResearchParams [("terms", Just "\xff\xfe")] `shouldSatisfy` isLeft'
