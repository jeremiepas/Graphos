module Graphos.UseCase.ExportSpec where

import Test.Hspec
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.IORef (newIORef, readIORef, modifyIORef)
import System.IO.Temp (withSystemTempDirectory)
import Data.List (isInfixOf)

import Graphos.Domain.Types hiding (PushMode(..))
import Graphos.Domain.Graph (buildGraph)
import Graphos.Domain.HtmlMode (HtmlExportMode(..), HtmlDocMode(..))
import Graphos.UseCase.Port.ExportPort
import Graphos.UseCase.Export (exportAll)
import Graphos.Infrastructure.Export.JSON (exportGraph)

spec :: Spec
spec = describe "exportAll" $ do
  it "passes mLabels and the HTML mode/threshold to epExportHTML" $ do
    withSystemTempDirectory "graphos-export-test" $ \tmpDir -> do
      ref <- newIORef Nothing
      modeRef <- newIORef Nothing
      let g = buildGraph False (extractionFromLists [] [])
          analysis = Analysis
            { analysisCommunities   = Map.empty
            , analysisNullModel     = DefaultNullModel
            , analysisCohesion      = Map.empty
            , analysisGodNodes      = []
            , analysisSurprises     = []
            , analysisQuestions     = []
            , analysisArticulation  = []
            , analysisBccCount      = 0
            , analysisPartitionQuality = Nothing
            , analysisClusterEval = Nothing
            }
          detection = Detection
            { detectionTotalFiles = 0
            , detectionTotalWords = 0
            , detectionNeedsGraph = True
            , detectionWarning = Nothing
            , detectionFiles = Map.empty
            , detectionClassification = Map.empty
            , detectionExclusions = emptyExclusionCounts
            , detectionScriptExtensions = Map.empty
            }
          labels = Just (Map.fromList [(1 :: Int, T.pack "Auth")])
          port = ExportPort
            { epExportHTML = \mode threshold _g _analysis mLbl _aggregates _path -> do
                modifyIORef ref (const (Just mLbl))
                modifyIORef modeRef (const (Just (mode, threshold)))
                pure HtmlRemote
            , epExportObsidian = \_ _ _ -> pure ()
            , epExportReport = \_ _ -> pure ()
            , epExportClusterEval = \_ _ -> pure ()
            , epExportCypher = \_ _ -> pure ()
            , epExportMemgraphCypher = \_ _ -> pure ()
            , epPushToNeo4jFull = \_ _ _ _ _ _ -> pure ("", 0, 0)
            , epPushToNeo4jSubgraph = \_ _ _ _ _ _ _ _ -> pure ("", 0, 0)
            , epPushToNeo4jCommunity = \_ _ _ _ _ _ -> pure ("", 0, 0)
            , epPushEdgeRepair = \_ _ _ _ -> pure ("", 0, 0)
            , epPushToMemgraphFull = \_ _ _ _ _ _ -> pure ("", 0, 0)
            , epPushToMemgraphSubgraph = \_ _ _ _ _ _ _ _ -> pure ("", 0, 0)
            , epPushToMemgraphCommunity = \_ _ _ _ _ _ -> pure ("", 0, 0)
            , epOpenIncrementalWriter = \_ -> pure undefined
            , epWriteNodes = \_ _ -> pure ()
            , epWriteEdges = \_ _ -> pure ()
            , epWriteCommunities = \_ _ -> pure ()
            , epWriteCohesion = \_ _ -> pure ()
            , epWriteGodNodes = \_ _ -> pure ()
            , epWriteAnalysisTail = \_ _ -> pure ()
            , epWriteCommunityAggregates = \_ _ -> pure ()
            , epWriteCompositions = \_ _ -> pure ()
            , epWriteCommunityHierarchy = \_ _ -> pure ()
            , epWriteEmbeddingsPath = \_ _ -> pure ()
            , epFlushWriter = \_ -> pure ()
            , epCloseWriter = \_ -> pure ()
            , epAbortWriter = \_ -> pure ()
            , epExportCommunityGraph = \_ _ _ -> pure ()
            , epSaveCheckpoint = \_ _ _ -> pure ()
            , epLoadCheckpoint = \_ -> pure (Left "no checkpoint")
            , epExportAll = undefined
            }
          config = defaultConfig { cfgOutputDir = tmpDir, cfgNoViz = False
                                 , cfgHtmlMode = HtmlModeRemote, cfgHtmlEmbedThreshold = 1234 }
      _ <- exportAll port g analysis config detection [] labels []
      recorded <- readIORef ref
      recorded `shouldBe` Just labels
      readIORef modeRef >>= (`shouldBe` Just (HtmlModeRemote, 1234))

  describe "JSON null-model export (AF-5)" $ do
    it "records the chosen null model in graph.json" $ do
      withSystemTempDirectory "graphos-nullmodel-test" $ \tmpDir -> do
        let g = buildGraph False (extractionFromLists [] [])
            analysis = Analysis
              { analysisCommunities   = Map.empty
              , analysisNullModel     = DefaultNullModel
              , analysisCohesion      = Map.empty
              , analysisGodNodes      = []
              , analysisSurprises     = []
              , analysisQuestions     = []
              , analysisArticulation  = []
              , analysisBccCount      = 0
              , analysisPartitionQuality = Nothing
              , analysisClusterEval = Nothing
              }
            path = tmpDir ++ "/graph.json"
        exportGraph g analysis path
        contents <- readFile path
        ("\"null_model\"" `isInfixOf` contents) `shouldBe` True
