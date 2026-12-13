{-# LANGUAGE LambdaCase, OverloadedStrings, ScopedTypeVariables #-}
-- | Every watch tick writes @graph.json@ (GH #370): through the full
-- build's writer and in its format, so the next tick's retained graph and
-- any reader that loads the file see the tick's graph. The tests drive
-- 'runIncrementalPipeline' itself, as the watch loop of @app/Main.hs@ calls
-- it after the initial 'runPipeline', with the paths a watcher reports.
module Graphos.UseCase.WatchGraphJsonSpec (spec) where

import Test.Hspec
import Control.Exception (SomeException, throwIO, try)
import Data.Aeson (Value(..), eitherDecodeFileStrict, encodeFile)
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import Data.Either (isLeft)
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Text.Short (toText)
import System.Directory
  ( canonicalizePath, createDirectoryIfMissing, createDirectoryLink, createFileLink
  , doesFileExist, listDirectory, makeAbsolute, removeFile )
import System.FilePath ((</>), isAbsolute, takeDirectory, takeFileName)
import System.IO.Temp (withSystemTempDirectory, withTempDirectory)

import Graphos.Domain.Config (SourceConfig(..), defaultOtelConfig)
import Graphos.Domain.Graph (Graph, gEdges, gNodes)
import Graphos.Domain.Logging (LogLevel(..))
import Graphos.Domain.Types (Edge(..), GraphosConfig(..), Node(..), Relation(..))
import Graphos.Domain.Types.Pipeline (PipelineConfig(..), defaultConfig)
import Graphos.Infrastructure.FileSystem.Watcher (resolveWatchPaths)
import Graphos.Infrastructure.Logging (defaultLogEnv)
import Graphos.Infrastructure.Observability.SDK (initObservability)
import Graphos.Infrastructure.Wiring (productionAppEnvWithConfig)
import Graphos.UseCase.AppEnv (AppEnv(..))
import Graphos.UseCase.Cluster (ClusterAlgorithm(..))
import Graphos.UseCase.Extract.Core (respellWatchPaths)
import Graphos.UseCase.Load (LoadResult(..), loadGraphFromFile)
import Graphos.UseCase.Pipeline (PipelineResult(..), runPipeline, runIncrementalPipeline, dropOutputPaths)
import Graphos.UseCase.Pipeline.Core (writeGraphJson)
import Graphos.UseCase.Pipeline.Incremental (carriedLabels, tickClusterOutput)
import Graphos.UseCase.Port.ExportPort (ExportPort(..))

-- | A test corpus: files are written under 'fxRoot'; the build reads them
-- through the config's input (or sources), spelled as the test chooses.
data Fixture = Fixture
  { fxEnv  :: AppEnv
  , fxRoot :: FilePath
  , fxCfg  :: Bool -> FilePath -> PipelineConfig  -- ^ clustered?, output dir
  }

-- | A fixture whose files live under @root@ and whose build reads @input@,
-- with @sources@ as the @sources:@ roots (none for a single-root build).
withFixture :: FilePath -> FilePath -> FilePath -> [SourceConfig] -> (Fixture -> IO a) -> IO a
withFixture tmp root input sources k = do
  logEnv <- defaultLogEnv LogError
  obsEnv <- initObservability LogError defaultOtelConfig Nothing (tmp </> "debug")
  let gcfg = (cfgGraphosConfig defaultConfig) { gcSources = sources }
      cfg clustered out = defaultConfig
        { cfgInputPath = input, cfgOutputDir = out, cfgNoViz = True
        , cfgNoCluster = not clustered, cfgFresh = True, cfgMetricsPort = Nothing
        , cfgNoObservability = True, cfgGraphosConfig = gcfg }
  createDirectoryIfMissing True root
  k (Fixture (productionAppEnvWithConfig logEnv obsEnv gcfg) root cfg)

-- | The usual fixture: files under @tmp/repo@, read through that path.
withRepo :: FilePath -> (Fixture -> IO a) -> IO a
withRepo tmp = withFixture tmp (tmp </> "repo") (tmp </> "repo") []

write :: Fixture -> FilePath -> [Text] -> IO ()
write fx rel body = do
  createDirectoryIfMissing True (takeDirectory (fxRoot fx </> rel))
  TIO.writeFile (fxRoot fx </> rel) (T.unlines body)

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

loadResult :: FilePath -> IO LoadResult
loadResult out = loadGraphFromFile (out </> "graph.json")
  >>= either (\e -> expectationFailure (T.unpack e) >> error "unreachable") pure

loadOut :: FilePath -> IO Graph
loadOut out = lrGraph <$> loadResult out

-- | The tick's graph.json equals a fresh full build's of the same tree.
sameAsFullBuild :: Fixture -> FilePath -> FilePath -> IO ()
sameAsFullBuild fx out fullOut = do
  fullPath <- fullBuild fx (fxCfg fx False fullOut)
  g <- loadOut out
  gf <- loadOut fullOut
  Map.keysSet (gNodes g) `shouldBe` Map.keysSet (gNodes gf)
  watched <- BS.readFile (out </> "graph.json")
  full <- BS.readFile fullPath
  -- graph.json carries no timestamp: the files are byte-identical.
  watched `shouldBe` full

sourceFiles :: Graph -> [FilePath]
sourceFiles g = Set.toList (Set.fromList (map (T.unpack . toText . nodeSourceFile) (Map.elems (gNodes g))))

labels :: Graph -> Set.Set (Text, Text)
labels g = Set.fromList
  [ (T.pack (takeFileName (T.unpack (toText (nodeSourceFile n)))), toText (nodeLabel n))
  | n <- Map.elems (gNodes g) ]

-- | The extracted (not inferred) edges, by endpoint ids.
extractedEdges :: Graph -> Set.Set (Text, Text, Relation)
extractedEdges g = Set.fromList
  [ (edgeSource e, edgeTarget e, edgeRelation e)
  | e <- Map.elems (gEdges g), edgeRelation e /= Inferred ]

-- | @graph.metadata.graphos@ of a graph.json.
graphosSection :: FilePath -> IO (KM.KeyMap Value)
graphosSection path = do
  v <- eitherDecodeFileStrict path >>= either (\e -> expectationFailure e >> error "unreachable") pure
  pure $ case v of
    Object top
      | Just (Object g) <- KM.lookup "graph" top
      , Just (Object m) <- KM.lookup "metadata" g
      , Just (Object gr) <- KM.lookup "graphos" m -> gr
    _ -> KM.empty

-- | Rewrite @graph.metadata.graphos.community_labels@ of a graph.json.
setLabels :: FilePath -> Map.Map Int Text -> IO ()
setLabels path ls = do
  v <- eitherDecodeFileStrict path >>= either (\e -> expectationFailure e >> error "unreachable") pure
  let labelsValue = Object (KM.fromList [ (K.fromText (T.pack (show c)), String l) | (c, l) <- Map.toList ls ])
      at k f (Object o) = Object (maybe o (\x -> KM.insert k (f x) o) (KM.lookup k o))
      at _ _ other = other
  encodeFile path (at "graph" (at "metadata" (at "graphos" (\case
      Object o -> Object (KM.insert "community_labels" labelsValue o)
      other -> other))) (v :: Value))

-- | Temp files the atomic writer may leave beside graph.json.
graphTemps :: FilePath -> IO [FilePath]
graphTemps out = filter (\f -> "graph.json" `isPrefixOf` f && ".tmp" `isInfixOf` f) <$> listDirectory out

spec :: Spec
spec = describe "Watch mode writes graph.json (GH #370)" $ do
  it "keeps each tick's changes in graph.json, for the next tick and for readers" $
    withSystemTempDirectory "graphos-watch-json" $ \tmp0 -> do
      tmp <- makeAbsolute tmp0
      withRepo tmp $ \fx -> do
        let out = tmp </> "out"
            c = fxCfg fx True out
        seed fx
        _ <- fullBuild fx c
        initial <- BS.readFile (out </> "graph.json")

        -- Tick 1: a new file appears in graph.json.
        write fx "pkg/new.py" [ "def gamma():", "    return 3" ]
        tick fx c [fxRoot fx </> "pkg/new.py"]
        after1 <- BS.readFile (out </> "graph.json")
        after1 `shouldNotBe` initial
        g1 <- loadOut out
        labels g1 `shouldSatisfy` Set.member ("new.py", "gamma")

        -- Tick 2: another file changes; the tick reads tick 1's graph.json,
        -- so the file tick 1 added is still there.
        write fx "pkg/a.py" [ "def alpha():", "    return 1", "", "def delta():", "    return 4" ]
        tick fx c [fxRoot fx </> "pkg/a.py"]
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
        keysTick <- KM.keys <$> graphosSection (out </> "graph.json")
        keysFull <- KM.keys <$> graphosSection fullPath
        keysTick `shouldBe` keysFull
        keysTick `shouldSatisfy` elem "communities"
        filter ((== Nothing) . nodeCommunityId) (Map.elems (gNodes g2)) `shouldBe` []
        graphTemps out >>= (`shouldBe` [])

  it "writes the graph.json a full build writes for the same tree" $
    withSystemTempDirectory "graphos-watch-json-eq" $ \tmp0 -> do
      tmp <- makeAbsolute tmp0
      withRepo tmp $ \fx -> do
        let out = tmp </> "out"
            c = fxCfg fx False out
        seed fx
        _ <- fullBuild fx c
        write fx "pkg/new.py" [ "from pkg.b import beta", "", "def gamma():", "    return beta()" ]
        tick fx c [fxRoot fx </> "pkg/new.py"]
        write fx "pkg/a.py" [ "def alpha():", "    return 2", "", "def delta():", "    return alpha()" ]
        tick fx c [fxRoot fx </> "pkg/a.py"]
        sameAsFullBuild fx out (tmp </> "full")

  -- The watcher reports absolute paths while a build with a relative
  -- --input spells its files relative to the working directory: the changed
  -- file must replace its nodes, not be extracted a second time beside them.
  -- A deleted file takes the same spelling as a modified one.
  it "takes absolute watcher paths under a relative input as the full build's files" $
    withTempDirectory "dist-newstyle" "graphos-watch-json-rel" $ \tmp -> do
      isAbsolute tmp `shouldBe` False
      withRepo tmp $ \fx -> do
        let out = tmp </> "out"
            c = fxCfg fx False out
        seed fx
        write fx "pkg/c.py" [ "def kappa():", "    return 5" ]
        _ <- fullBuild fx c
        changed <- mapM (canonicalizePath . (fxRoot fx </>)) ["pkg/a.py", "pkg/new.py", "pkg/c.py"]
        write fx "pkg/a.py" [ "def alpha():", "    return 1", "", "def delta():", "    return 4" ]
        write fx "pkg/new.py" [ "def gamma():", "    return 3" ]
        removeFile (fxRoot fx </> "pkg/c.py")
        all isAbsolute changed `shouldBe` True
        respelled <- respellWatchPaths c changed
        respelled `shouldBe` map (fxRoot fx </>) ["pkg/a.py", "pkg/new.py", "pkg/c.py"]
        tick fx c changed
        g <- loadOut out
        filter isAbsolute (sourceFiles g) `shouldBe` []
        labels g `shouldSatisfy` (not . Set.member ("c.py", "kappa"))
        sameAsFullBuild fx out (tmp </> "full")

  -- An absolute input reached through a symlink: fsnotify reports the
  -- canonical path, the build spells files under the input as given. A
  -- symlinked file inside the input keeps its own name (it is not resolved
  -- to its target), and a deleted file is spelled like a modified one.
  it "takes canonical watcher paths under a symlinked input, symlinked and deleted files as the full build's" $
    withSystemTempDirectory "graphos-watch-json-link" $ \tmp0 -> do
      tmp <- canonicalizePath tmp0
      createDirectoryIfMissing True (tmp </> "real/repo")
      createDirectoryLink (tmp </> "real") (tmp </> "alias")
      let input = tmp </> "alias/repo"
      withFixture tmp input input [] $ \fx -> do
        let out = tmp </> "out"
            c = fxCfg fx False out
            canon rel = tmp </> "real/repo" </> rel
        seed fx
        write fx "shared/real.py" [ "def shared():", "    return 0" ]
        write fx "pkg/c.py" [ "def kappa():", "    return 5" ]
        _ <- fullBuild fx c
        write fx "pkg/a.py" [ "def alpha():", "    return 1", "", "def delta():", "    return 4" ]
        createFileLink "../shared/real.py" (fxRoot fx </> "pkg/link.py")
        removeFile (fxRoot fx </> "pkg/c.py")
        let changed = map canon ["pkg/a.py", "pkg/link.py", "pkg/c.py"]
        respelled <- respellWatchPaths c changed
        respelled `shouldBe` map (input </>) ["pkg/a.py", "pkg/link.py", "pkg/c.py"]
        tick fx c changed
        g <- loadOut out
        filter ((tmp </> "real") `isPrefixOf`) (sourceFiles g) `shouldBe` []
        labels g `shouldSatisfy` (not . Set.member ("c.py", "kappa"))
        sameAsFullBuild fx out (tmp </> "full")

  -- A sources: build reads files under each canonical root and tags them
  -- "<source>/<path>"; the watcher rejoins events onto the configured root
  -- ('resolveWatchPaths'). With the default input "." and the roots under
  -- the working directory, the paths must not be respelled relative to the
  -- input, and the tick must tag its nodes as the build did.
  it "keeps the canonical spelling of a sources: build" $
    withTempDirectory "dist-newstyle" "graphos-watch-json-src" $ \tmpRel -> do
      tmp <- makeAbsolute tmpRel
      canonTmp <- canonicalizePath tmp
      createDirectoryIfMissing True (canonTmp </> "real/svc")
      createDirectoryLink (canonTmp </> "real") (canonTmp </> "alias")
      let configured = tmpRel </> "alias/svc"
          srcs = [SourceConfig "svc" configured []]
      withFixture tmp (canonTmp </> "real/svc") "." srcs $ \fx -> do
        let out = tmp </> "out"
            c = fxCfg fx False out
        seed fx
        _ <- fullBuild fx c
        g0 <- loadOut out
        -- the build tags each file with its source: "svc/<path below the root>"
        sourceFiles g0 `shouldSatisfy` all (\f -> "svc/" `isPrefixOf` f || "external:" `isPrefixOf` f)
        write fx "pkg/a.py" [ "def alpha():", "    return 1", "", "def delta():", "    return 4" ]
        write fx "pkg/new.py" [ "def gamma():", "    return 3" ]
        let reported = resolveWatchPaths srcs [(Just "svc", "pkg/a.py"), (Just "svc", "pkg/new.py")]
            canonical = map ((canonTmp </> "real/svc") </>) ["pkg/a.py", "pkg/new.py"]
        respellWatchPaths c reported >>= (`shouldBe` canonical)
        respellWatchPaths c canonical >>= (`shouldBe` canonical)
        tick fx c reported
        sameAsFullBuild fx out (tmp </> "full")

  it "carries the labels of the communities a tick keeps" $
    withSystemTempDirectory "graphos-watch-json-labels" $ \tmp0 -> do
      tmp <- makeAbsolute tmp0
      withRepo tmp $ \fx -> do
        let out = tmp </> "out"
            c = fxCfg fx True out
        seed fx
        _ <- fullBuild fx c
        prior <- loadResult out
        let oldP = lrCommunities prior
            given = Map.fromList [ (cid, "L" <> T.pack (show cid)) | cid <- Map.keys oldP ]
        setLabels (out </> "graph.json") given
        -- An isolated new file touches no existing community.
        write fx "pkg/new.py" [ "def gamma():", "    return 3" ]
        tick fx c [fxRoot fx </> "pkg/new.py"]
        later <- loadResult out
        let kept = lrCommunityLabels later
        kept `shouldNotBe` Map.empty
        Map.toList kept `shouldSatisfy` all (\(cid, l) -> Map.lookup cid given == Just l)
        Map.keysSet kept `shouldSatisfy` (`Set.isSubsetOf` Map.keysSet (lrCommunities later))

  it "carries a label only to a community the tick kept" $ do
    let oldP = Map.fromList [(0, ["a", "b"]), (1, ["c"]), (2, ["d"])]
        oldL = Map.fromList [(0, "zero"), (1, "one"), (2, "two")]
        -- 0 loses a member, 1 is re-used for another community, 2 is gone
        newP = Map.fromList [(0, ["a"]), (1, ["e"]), (3, ["c", "d"])]
    carriedLabels oldP oldL newP `shouldBe` Just (Map.fromList [(0, "zero")])
    carriedLabels oldP Map.empty newP `shouldBe` Nothing

  it "refreshes graph.checkpoint.json only when the output has one" $
    withSystemTempDirectory "graphos-watch-json-ckpt" $ \tmp0 -> do
      tmp <- makeAbsolute tmp0
      withRepo tmp $ \fx -> do
        let out = tmp </> "out"
            c = fxCfg fx True out
            ckpt = out </> "graph.checkpoint.json"
        seed fx
        _ <- fullBuild fx c
        doesFileExist ckpt >>= (`shouldBe` True)
        write fx "pkg/new.py" [ "def gamma():", "    return 3" ]
        tick fx c [fxRoot fx </> "pkg/new.py"]
        body <- TIO.readFile ckpt
        body `shouldSatisfy` T.isInfixOf "gamma"
        -- like a full build's checkpoint: the graph before clustering
        body `shouldSatisfy` (not . T.isInfixOf "community_id")
        removeFile ckpt
        write fx "pkg/new.py" [ "def gamma():", "    return 4" ]
        tick fx c [fxRoot fx </> "pkg/new.py"]
        doesFileExist ckpt >>= (`shouldBe` False)

  it "drops the output directory's files from the watcher's changes" $
    withTempDirectory "dist-newstyle" "graphos-watch-json-out" $ \tmp -> do
      let out = tmp </> "repo/graphos-out"
          c = defaultConfig { cfgInputPath = tmp </> "repo", cfgOutputDir = out }
      createDirectoryIfMissing True out
      canonOut <- canonicalizePath out
      canonRepo <- canonicalizePath (tmp </> "repo")
      kept <- dropOutputPaths c
        [ canonOut </> "graph.json", canonOut </> "graph.json12345.tmp"
        , out </> "GRAPH_REPORT.md", canonRepo </> "graphos-out-other/x.py"
        , canonRepo </> "a.py" ]
      kept `shouldBe` [canonRepo </> "graphos-out-other/x.py", canonRepo </> "a.py"]

  it "leaves no temp file and the previous graph.json when a write fails" $
    withSystemTempDirectory "graphos-watch-json-fail" $ \tmp0 -> do
      tmp <- makeAbsolute tmp0
      withRepo tmp $ \fx -> do
        let out = tmp </> "out"
        seed fx
        _ <- fullBuild fx (fxCfg fx False out)
        previous <- BS.readFile (out </> "graph.json")
        g <- loadOut out
        let ep = (exportPort (fxEnv fx)) { epWriteEdges = \_ _ -> throwIO (userError "disk full") }
        r <- try (writeGraphJson ep (out </> "graph.json") (tickClusterOutput Leiden Nothing g Map.empty) Nothing)
        (r :: Either SomeException ()) `shouldSatisfy` isLeft
        BS.readFile (out </> "graph.json") >>= (`shouldBe` previous)
        graphTemps out >>= (`shouldBe` [])
