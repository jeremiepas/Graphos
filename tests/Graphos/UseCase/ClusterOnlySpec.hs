{-# LANGUAGE OverloadedStrings #-}
-- | @--cluster-only@ persists its result (checkpoint-and-cluster-only-controls).
--
-- The cluster-only entry point loads @graph.checkpoint.json@, re-runs
-- clustering and analysis, and must write the clustered @graph.json@ (with
-- @metadata.graphos.communities@ filled) and, under @--community-graph@,
-- @community_graph.json@. It previously computed the communities, logged
-- their count and exited without writing anything.
module Graphos.UseCase.ClusterOnlySpec (spec) where

import Data.Aeson (Value(..), decode)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BSL
import qualified Data.Text as T
import Data.Text.Short (fromText)
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

import Test.Hspec

import Graphos.Domain.Types
import qualified Data.Map.Strict as Map
import Graphos.Domain.Graph (buildGraph, gCompositions, gNodes)
import Data.Char (isDigit)
import Data.Maybe (fromMaybe)
import Graphos.Domain.Community.Composition (CommunityComposition(..))
import Graphos.UseCase.Load (LoadResult(..), loadGraphFromFile)
import Graphos.Domain.Config (defaultOtelConfig)
import Graphos.Infrastructure.Logging (LogLevel(..))
import Graphos.Infrastructure.Observability.SDK (initObservability, ObservabilityEnv(..))
import Graphos.Infrastructure.Wiring (productionAppEnvWithConfig)
import qualified Graphos.Infrastructure.Export.JSON as ExportJSON
import Graphos.UseCase.Pipeline (runClusterOnlyPipeline, runPipeline)
import Graphos.UseCase.AppEnv (AppEnv(..))
import Graphos.UseCase.Port.LoggingPort (LoggingPort(..))
import Data.IORef (IORef, newIORef, modifyIORef', readIORef)
import System.Directory (makeAbsolute)

-- | A logging port that records every line, at every level.
capturingLP :: IORef [T.Text] -> LoggingPort
capturingLP ref = LoggingPort
  { lpLogTrace = add, lpLogDebug = add, lpLogInfo = add, lpLogWarn = add, lpLogError = add }
  where add t = modifyIORef' ref (t :)

-- | Run the full pipeline on the example corpus and return its log lines.
pipelineLogs :: Bool -> IO [T.Text]
pipelineLogs fresh = withSystemTempDirectory "graphos-ckpt-log" $ \tmp -> do
  input <- makeAbsolute "example/ts-lsp-test"
  ref <- newIORef []
  obsEnv <- initObservability LogError defaultOtelConfig Nothing (tmp </> "traces")
  let appEnv = (productionAppEnvWithConfig (otelLogEnv obsEnv) obsEnv defaultGraphosConfig)
                 { loggingPort = capturingLP ref }
      config = defaultConfig
        { cfgInputPath = input, cfgOutputDir = tmp </> "out", cfgNoViz = True
        , cfgNoCluster = True, cfgFresh = fresh, cfgMetricsPort = Nothing
        , cfgNoObservability = True }
  _ <- runPipeline appEnv config
  readIORef ref

spec :: Spec
spec = do
 htmlCommunitySpec
 describe "checkpoint decision logging (checkpoint-and-cluster-only-controls 2.3)" $ do
  it "logs a full extraction under --fresh" $ do
    logs <- pipelineLogs True
    logs `shouldSatisfy` any (T.isInfixOf "Full extraction (--fresh")
  it "logs a full extraction when no checkpoint exists" $ do
    logs <- pipelineLogs False
    logs `shouldSatisfy` any (T.isInfixOf "Full extraction (no checkpoint found)")
 describe "runClusterOnlyPipeline" $
  it "writes graph.json with communities and community_graph.json from the checkpoint" $
    withSystemTempDirectory "graphos-cluster-only" $ \out -> do
      let graph = buildGraph True (extractionFromLists fixtureNodes fixtureEdges)
          graphPath = out </> "graph.json"
          checkpointPath = out </> "graph.checkpoint.json"
      ExportJSON.saveCheckpoint graph checkpointPath (T.pack out)
      obsEnv <- initObservability LogError defaultOtelConfig Nothing (out </> "traces")
      let appEnv = productionAppEnvWithConfig (otelLogEnv obsEnv) obsEnv defaultGraphosConfig
          config = defaultConfig
            { cfgOutputDir = out
            , cfgInputPath = out
            , cfgDirected = True
            , cfgNoViz = True
            , cfgCommunityGraph = True
            , cfgClusterOnly = True
            }
      result <- runClusterOnlyPipeline appEnv config
      result `shouldSatisfy` either (const False) (> 0)
      doesFileExist graphPath `shouldReturn` True
      doesFileExist (out </> "community_graph.json") `shouldReturn` True
      -- The checkpoint is kept so clustering can be re-run with other settings.
      doesFileExist checkpointPath `shouldReturn` True
      bs <- BSL.readFile graphPath
      communityCount (decode bs) `shouldSatisfy` (> 0)
      -- cluster-composition: the clustered graph.json carries one composition
      -- per community, and the loader puts them back on the graph.
      loaded <- loadGraphFromFile graphPath
      case loaded of
        Left e -> expectationFailure (T.unpack e)
        Right lr -> case gCompositions (lrGraph lr) of
          Nothing -> expectationFailure "graph.json has no compositions"
          Just comps -> do
            Map.keys comps `shouldBe` Map.keys (lrCommunities lr)
            sum (map ccCodeCount (Map.elems comps)) `shouldBe` length fixtureNodes
            sum (map ccDocCount (Map.elems comps)) `shouldBe` 0

-- | GH #404: the @graph.html@ a run writes carries, node for node, the
-- community ids of the @graph.json@ it writes. The HTML payload lists its
-- nodes in node-id order (the order of the loaded graph's node map), and a
-- node without a community is @-1@ there.
htmlCommunitySpec :: Spec
htmlCommunitySpec = describe "graph.html community ids (GH #404)" $ do
  it "graph.html carries the same community ids as graph.json (--cluster-only)" $
    withSystemTempDirectory "graphos-html-comm" $ \out -> do
      let graph = buildGraph True (extractionFromLists fixtureNodes fixtureEdges)
      ExportJSON.saveCheckpoint graph (out </> "graph.checkpoint.json") (T.pack out)
      obsEnv <- initObservability LogError defaultOtelConfig Nothing (out </> "traces")
      let appEnv = productionAppEnvWithConfig (otelLogEnv obsEnv) obsEnv defaultGraphosConfig
          config = defaultConfig
            { cfgOutputDir = out, cfgInputPath = out, cfgDirected = True
            , cfgNoViz = False, cfgClusterOnly = True }
      result <- runClusterOnlyPipeline appEnv config
      result `shouldSatisfy` either (const False) (> 0)
      assertHtmlMatchesJson out
  it "graph.html carries the same community ids as graph.json (full build)" $
    withSystemTempDirectory "graphos-html-comm-full" $ \tmp -> do
      input <- makeAbsolute "example/ts-lsp-test"
      obsEnv <- initObservability LogError defaultOtelConfig Nothing (tmp </> "traces")
      let appEnv = productionAppEnvWithConfig (otelLogEnv obsEnv) obsEnv defaultGraphosConfig
          out = tmp </> "out"
          config = defaultConfig
            { cfgInputPath = input, cfgOutputDir = out, cfgNoViz = False
            , cfgFresh = True, cfgMetricsPort = Nothing, cfgNoObservability = True }
      result <- runPipeline appEnv config
      either (expectationFailure . T.unpack) (const (pure ())) result
      assertHtmlMatchesJson out

-- | Compare the per-node community ids of @out/graph.json@ with those of the
-- payload embedded in @out/graph.html@; at least one node must be clustered.
assertHtmlMatchesJson :: FilePath -> IO ()
assertHtmlMatchesJson out = do
  loaded <- loadGraphFromFile (out </> "graph.json")
  case loaded of
    Left e -> expectationFailure (T.unpack e)
    Right lr -> do
      let jsonIds = [ fromMaybe (-1) (nodeCommunityId n) | n <- Map.elems (gNodes (lrGraph lr)) ]
      html <- BSL.readFile (out </> "graph.html")
      let htmlIds = payloadCommunityIds (T.pack (map (toEnum . fromEnum) (BSL.unpack html)))
      jsonIds `shouldSatisfy` any (>= 0)
      htmlIds `shouldBe` jsonIds

-- | Every @"community_id":N@ value of an embedded payload, in order.
payloadCommunityIds :: T.Text -> [Int]
payloadCommunityIds html =
  [ read (T.unpack (sign <> digits))
  | chunk <- drop 1 (T.splitOn "\"community_id\":" html)
  , let (sign, rest) = T.span (== '-') chunk
        digits = T.takeWhile isDigit rest
  , not (T.null digits) ]

-- | Number of entries under @graph.metadata.graphos.communities@.
communityCount :: Maybe Value -> Int
communityCount mv = maybe 0 size $ do
  Object top <- mv
  Object g   <- KM.lookup (Key.fromText "graph") top
  Object md  <- KM.lookup (Key.fromText "metadata") g
  Object gm  <- KM.lookup (Key.fromText "graphos") md
  KM.lookup (Key.fromText "communities") gm
  where
    size (Object km) = KM.size km
    size _           = 0

-- | Two files, each a module containing four symbols, linked by one import.
fixtureNodes :: [Node]
fixtureNodes =
  [ node nid sf | (nid, sf) <- [("a", "src/a.ts"), ("b", "src/b.ts")] ]
  ++ [ node (m <> "_" <> T.pack (show i)) sf
     | (m, sf) <- [("a", "src/a.ts"), ("b", "src/b.ts")], i <- [1 .. 4 :: Int] ]
  where
    node nid sf = Node nid (fromText nid) CodeFile (fromText sf) Nothing
      (Just 1) Nothing Nothing Nothing Nothing Nothing Nothing Nothing 0

fixtureEdges :: [Edge]
fixtureEdges =
  [ edge m (m <> "_" <> T.pack (show i)) Contains | m <- ["a", "b"], i <- [1 .. 4 :: Int] ]
  ++ [ edge "a" "b" Imports ]
  where
    edge s t r = Edge (EdgeId (s <> "->" <> t)) s t r 1.0 (Confidence 1.0) Nothing
