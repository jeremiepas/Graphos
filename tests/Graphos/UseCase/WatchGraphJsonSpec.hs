{-# LANGUAGE OverloadedStrings #-}
-- | Every watch tick writes @graph.json@ (GH #370): through the full
-- build's writer, so MCP, @serve@ and the next tick's retained graph see
-- the tick's graph, and in the full build's format. The tests drive
-- 'runIncrementalPipeline' itself, as the watch loop of @app/Main.hs@ calls
-- it after the initial 'runPipeline'.
module Graphos.UseCase.WatchGraphJsonSpec (spec) where

import Test.Hspec
import Data.Aeson (Value(..), eitherDecodeFileStrict)
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Text.Short (toText)
import System.Directory (canonicalizePath, createDirectoryIfMissing, listDirectory, makeAbsolute)
import System.FilePath ((</>), isAbsolute, takeDirectory, takeFileName)
import System.IO.Temp (withSystemTempDirectory, withTempDirectory)

import Graphos.Domain.Config (defaultOtelConfig)
import Graphos.Domain.Graph (Graph, gEdges, gNodes)
import Graphos.Domain.Logging (LogLevel(..))
import Graphos.Domain.Types (Edge(..), Node(..), Relation(..))
import Graphos.Domain.Types.Pipeline (PipelineConfig(..), defaultConfig)
import Graphos.Infrastructure.Logging (defaultLogEnv)
import Graphos.Infrastructure.Observability.SDK (initObservability)
import Graphos.Infrastructure.Wiring (productionAppEnv)
import Graphos.UseCase.AppEnv (AppEnv)
import Graphos.UseCase.Load (LoadResult(..), loadGraphFromFile)
import Graphos.UseCase.Pipeline (PipelineResult(..), runPipeline, runIncrementalPipeline)

-- | A test corpus under @root@: an application environment and a config
-- builder for an output directory.
data Fixture = Fixture
  { fxEnv   :: AppEnv
  , fxInput :: FilePath
  , fxCfg   :: Bool -> FilePath -> PipelineConfig  -- ^ clustered?, output dir
  }

withFixture :: FilePath -> (Fixture -> IO a) -> IO a
withFixture root k = do
  logEnv <- defaultLogEnv LogError
  obsEnv <- initObservability LogError defaultOtelConfig Nothing (root </> "debug")
  let input = root </> "repo"
      cfg clustered out = defaultConfig
        { cfgInputPath = input, cfgOutputDir = out, cfgNoViz = True
        , cfgNoCluster = not clustered, cfgFresh = True, cfgMetricsPort = Nothing
        , cfgNoObservability = True }
  createDirectoryIfMissing True input
  k (Fixture (productionAppEnv logEnv obsEnv) input cfg)

write :: Fixture -> FilePath -> [Text] -> IO ()
write fx rel body = do
  createDirectoryIfMissing True (takeDirectory (fxInput fx </> rel))
  TIO.writeFile (fxInput fx </> rel) (T.unlines body)

seed :: Fixture -> IO ()
seed fx = do
  write fx "pkg/a.py" [ "def alpha():", "    return 1" ]
  write fx "pkg/b.py" [ "from pkg.a import alpha", "", "def beta():", "    return alpha()" ]

fullBuild :: Fixture -> PipelineConfig -> IO FilePath
fullBuild fx c = runPipeline (fxEnv fx) c >>= \r -> case r of
  Left err -> expectationFailure ("full build failed: " ++ T.unpack err) >> error "unreachable"
  Right res -> pure (prGraphPath res)

tick :: Fixture -> PipelineConfig -> [FilePath] -> IO ()
tick fx c changed = runIncrementalPipeline (fxEnv fx) c changed >>= \r -> case r of
  Left err -> expectationFailure ("watch tick failed: " ++ T.unpack err)
  Right _ -> pure ()

loadOut :: FilePath -> IO Graph
loadOut out = loadGraphFromFile (out </> "graph.json")
  >>= either (\e -> expectationFailure (T.unpack e) >> error "unreachable") (pure . lrGraph)

labels :: Graph -> Set.Set (Text, Text)
labels g = Set.fromList
  [ (T.pack (takeFileName (T.unpack (toText (nodeSourceFile n)))), toText (nodeLabel n))
  | n <- Map.elems (gNodes g) ]

-- | The extracted (not inferred) edges, by endpoint ids.
extractedEdges :: Graph -> Set.Set (Text, Text, Relation)
extractedEdges g = Set.fromList
  [ (edgeSource e, edgeTarget e, edgeRelation e)
  | e <- Map.elems (gEdges g), edgeRelation e /= Inferred ]

-- | The keys of @graph.metadata.graphos@ of a graph.json.
graphosKeys :: FilePath -> IO (Set.Set Text)
graphosKeys path = do
  v <- eitherDecodeFileStrict path >>= either (\e -> expectationFailure e >> error "unreachable") pure
  pure $ case v of
    Object top
      | Just (Object g) <- KM.lookup "graph" top
      , Just (Object m) <- KM.lookup "metadata" g
      , Just (Object gr) <- KM.lookup "graphos" m -> Set.fromList (map K.toText (KM.keys gr))
    _ -> Set.empty

spec :: Spec
spec = describe "watch mode writes graph.json (GH #370)" $ do
  it "keeps each tick's changes in graph.json, for the next tick and for readers" $
    withSystemTempDirectory "graphos-watch-json" $ \tmp0 -> do
      tmp <- makeAbsolute tmp0
      withFixture tmp $ \fx -> do
        let out = tmp </> "out"
            c = fxCfg fx True out
        seed fx
        _ <- fullBuild fx c
        initial <- BS.readFile (out </> "graph.json")

        -- Tick 1: a new file appears in graph.json.
        write fx "pkg/new.py" [ "def gamma():", "    return 3" ]
        tick fx c [fxInput fx </> "pkg/new.py"]
        after1 <- BS.readFile (out </> "graph.json")
        after1 `shouldNotBe` initial
        g1 <- loadOut out
        labels g1 `shouldSatisfy` Set.member ("new.py", "gamma")

        -- Tick 2: another file changes; the tick reads tick 1's graph.json,
        -- so the file tick 1 added is still there.
        write fx "pkg/a.py" [ "def alpha():", "    return 1", "", "def delta():", "    return 4" ]
        tick fx c [fxInput fx </> "pkg/a.py"]
        g2 <- loadOut out
        labels g2 `shouldSatisfy` Set.member ("new.py", "gamma")
        labels g2 `shouldSatisfy` Set.member ("a.py", "delta")

        -- Same nodes and extracted edges as a full build of the tree, and
        -- the same metadata sections; every node is in a community.
        let fullOut = tmp </> "full"
        fullPath <- fullBuild fx (fxCfg fx True fullOut)
        gf <- loadOut fullOut
        Map.keysSet (gNodes g2) `shouldBe` Map.keysSet (gNodes gf)
        extractedEdges g2 `shouldBe` extractedEdges gf
        keysTick <- graphosKeys (out </> "graph.json")
        keysFull <- graphosKeys fullPath
        keysTick `shouldBe` keysFull
        keysTick `shouldSatisfy` Set.member "communities"
        filter ((== Nothing) . nodeCommunityId) (Map.elems (gNodes g2)) `shouldBe` []
        -- the atomic write leaves no temp file behind
        leftovers <- filter (\f -> f /= "graph.json" && "graph.json" `T.isPrefixOf` T.pack f
                                   && not ("checkpoint" `T.isInfixOf` T.pack f))
                       <$> listDirectory out
        leftovers `shouldBe` []

  it "writes the graph.json a full build writes for the same tree" $
    withSystemTempDirectory "graphos-watch-json-eq" $ \tmp0 -> do
      tmp <- makeAbsolute tmp0
      withFixture tmp $ \fx -> do
        let out = tmp </> "out"
            c = fxCfg fx False out
        seed fx
        _ <- fullBuild fx c
        write fx "pkg/new.py" [ "from pkg.b import beta", "", "def gamma():", "    return beta()" ]
        tick fx c [fxInput fx </> "pkg/new.py"]
        write fx "pkg/a.py" [ "def alpha():", "    return 2", "", "def delta():", "    return alpha()" ]
        tick fx c [fxInput fx </> "pkg/a.py"]
        fullPath <- fullBuild fx (fxCfg fx False (tmp </> "full"))
        watched <- BS.readFile (out </> "graph.json")
        full <- BS.readFile fullPath
        -- graph.json carries no timestamp: the files are byte-identical.
        watched `shouldBe` full

  -- The watcher reports absolute paths while a build with a relative
  -- --input spells its files relative to the working directory: the changed
  -- file must replace its nodes, not be extracted a second time beside them.
  it "takes absolute watcher paths under a relative input as the full build's files" $
    withTempDirectory "dist-newstyle" "graphos-watch-json-rel" $ \tmp -> do
      isAbsolute tmp `shouldBe` False
      withFixture tmp $ \fx -> do
        let out = tmp </> "out"
            c = fxCfg fx False out
        seed fx
        _ <- fullBuild fx c
        write fx "pkg/a.py" [ "def alpha():", "    return 1", "", "def delta():", "    return 4" ]
        write fx "pkg/new.py" [ "def gamma():", "    return 3" ]
        changed <- mapM (canonicalizePath . (fxInput fx </>)) ["pkg/a.py", "pkg/new.py"]
        all isAbsolute changed `shouldBe` True
        tick fx c changed
        g <- loadOut out
        let files = Set.fromList (map (T.unpack . toText . nodeSourceFile) (Map.elems (gNodes g)))
        filter isAbsolute (Set.toList files) `shouldBe` []
        fullPath <- fullBuild fx (fxCfg fx False (tmp </> "full"))
        gf <- loadOut (tmp </> "full")
        Map.keysSet (gNodes g) `shouldBe` Map.keysSet (gNodes gf)
        watched <- BS.readFile (out </> "graph.json")
        full <- BS.readFile fullPath
        watched `shouldBe` full
