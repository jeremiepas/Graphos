{-# LANGUAGE OverloadedStrings #-}
-- | Watch mode on a COBOL corpus gives the graph a full build gives
-- (cobol-language-support, import-resolution "Watch mode re-resolves every
-- COBOL file"): a new copybook resolves the COPY of an unchanged file, a new
-- homonym program makes an unchanged caller's CALL ambiguous, a format-
-- neutral copybook takes the corpus majority, and upper-case extensions are
-- read as COBOL.
--
-- The incremental run is the extract-and-resolve part of
-- 'Graphos.UseCase.Pipeline.Incremental.runIncrementalPipeline' (the
-- extraction set, the changed files' extraction, the corpus of the retained
-- graph and the corpus passes), compared with a full build's graph.json.
module Graphos.UseCase.CobolWatchSpec (spec) where

import Test.Hspec
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Text.Short (toText)
import System.Directory (canonicalizePath, createDirectoryIfMissing, makeAbsolute)
import System.FilePath ((</>), isAbsolute, normalise, takeDirectory, takeFileName)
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
import Graphos.UseCase.Build (buildGraphFromExtractions)
import Graphos.UseCase.Extract.Core (extractChangedFiles, watchExtractionSet)
import Graphos.UseCase.Pipeline (PipelineResult(..), runPipeline)
import Graphos.UseCase.Pipeline.Core (resolveCorpus)
import Graphos.UseCase.Pipeline.Incremental (incrementalCorpus)

-- | (source file name, target file name, relation, source label, target
-- label) of the COBOL edges of a graph: ids differ only by the directory
-- hash, which is the same in both builds, but names read better.
cobolEdges :: Graph -> Set.Set (Text, Text, Relation, Text, Text)
cobolEdges g = Set.fromList
  [ (fileOf s, fileOf t, edgeRelation e, toText (nodeLabel s), toText (nodeLabel t))
  | e <- Map.elems (gEdges g)
  , edgeRelation e `elem` [Calls, References, Imports, Contains]
  , Just s <- [Map.lookup (edgeSource e) (gNodes g)]
  , Just t <- [Map.lookup (edgeTarget e) (gNodes g)] ]
  where fileOf = T.pack . takeFileName . T.unpack . toText . nodeSourceFile

nodeIds :: Graph -> Set.Set Text
nodeIds = Set.fromList . Map.keys . gNodes

spec :: Spec
spec = describe "COBOL in watch mode" $ do
  it "re-resolves unchanged COBOL files as a full build does" $
    withSystemTempDirectory "graphos-cobol-watch" $ \tmp0 -> do
      tmp <- makeAbsolute tmp0
      let input = tmp </> "repo"
          write rel body = do
            createDirectoryIfMissing True (takeDirectory (input </> rel))
            TIO.writeFile (input </> rel) (T.unlines body)
      logEnv <- defaultLogEnv LogError
      obsEnv <- initObservability LogError defaultOtelConfig Nothing (tmp </> "debug")
      let appEnv = productionAppEnv logEnv obsEnv
          cfg out = defaultConfig
            { cfgInputPath = input, cfgOutputDir = out, cfgNoViz = True
            , cfgNoCluster = True, cfgFresh = True, cfgMetricsPort = Nothing
            , cfgNoObservability = True }
          watchOut = tmp </> "watch"
      -- Free-format corpus: CALL "Helper" names one program, COPY NEWBOOK none.
      write "src/a.cob"
        [ "IDENTIFICATION DIVISION.", "PROGRAM-ID. A.", "DATA DIVISION."
        , "WORKING-STORAGE SECTION.", "    COPY NEWBOOK.", "PROCEDURE DIVISION."
        , "    CALL \"Helper\".", "    GOBACK.", "END PROGRAM A." ]
      write "lib/b.cob"
        [ "IDENTIFICATION DIVISION.", "PROGRAM-ID. Helper.", "PROCEDURE DIVISION."
        , "    GOBACK.", "END PROGRAM Helper." ]
      full0 <- pipeline appEnv (cfg watchOut)
      cobolEdges full0 `shouldSatisfy` Set.member ("a.cob", "b.cob", Calls, "A", "Helper")

      -- Tick 1: a homonym program, the missing copybook (upper-case
      -- extension) and a format-neutral copybook (columns 1-6 blank) that
      -- copies it; a.cob does not change.
      write "lib2/c.cob"
        [ "IDENTIFICATION DIVISION.", "PROGRAM-ID. Helper.", "PROCEDURE DIVISION."
        , "    GOBACK.", "END PROGRAM Helper." ]
      write "copy/NEWBOOK.CPY" [ "       01 NEW-ITEM PIC 9." ]
      write "copy/neutral.cpy" [ "      COPY NEWBOOK." ]
      watch1 <- incremental appEnv (cfg watchOut) full0
                  (map (input </>) ["lib2/c.cob", "copy/NEWBOOK.CPY", "copy/neutral.cpy"])
      full1 <- pipeline appEnv (cfg (tmp </> "full1"))
      let e1 = cobolEdges full1
      e1 `shouldSatisfy` Set.member ("a.cob", "NEWBOOK.CPY", Imports, "a.cob", "NEWBOOK.CPY")
      e1 `shouldSatisfy` Set.member ("neutral.cpy", "NEWBOOK.CPY", Imports, "neutral.cpy", "NEWBOOK.CPY")
      e1 `shouldSatisfy` (not . any (\(_, _, r, s, _) -> r == Calls && s == "A"))
      cobolEdges watch1 `shouldBe` e1
      nodeIds watch1 `shouldBe` nodeIds full1

      -- Tick 2: only a.cob changes; the files added by tick 1 are still
      -- part of the COBOL corpus the watch resolves against.
      write "src/a.cob"
        [ "IDENTIFICATION DIVISION.", "PROGRAM-ID. A.", "DATA DIVISION."
        , "WORKING-STORAGE SECTION.", "    COPY NEWBOOK.", "PROCEDURE DIVISION."
        , "    CALL \"Helper\".", "    CALL \"Other\".", "    GOBACK.", "END PROGRAM A." ]
      watch2 <- incremental appEnv (cfg watchOut) watch1 [input </> "src/a.cob"]
      full2 <- pipeline appEnv (cfg (tmp </> "full2"))
      cobolEdges watch2 `shouldBe` cobolEdges full2
      cobolEdges watch2 `shouldSatisfy` Set.member ("a.cob", "NEWBOOK.CPY", Imports, "a.cob", "NEWBOOK.CPY")

  -- The watcher reports absolute paths (fsnotify canonicalises the watched
  -- directory), while a build with a relative --input spells its files
  -- relative to the working directory. A changed COBOL file must be
  -- extracted once, under the spelling of the full build.
  it "takes absolute watcher paths under a relative input as the full build's files" $
    withTempDirectory "dist-newstyle" "graphos-cobol-watch-rel" $ \tmp -> do
      isAbsolute tmp `shouldBe` False
      let input = tmp </> "repo"
          write rel body = do
            createDirectoryIfMissing True (takeDirectory (input </> rel))
            TIO.writeFile (input </> rel) (T.unlines body)
      logEnv <- defaultLogEnv LogError
      obsEnv <- initObservability LogError defaultOtelConfig Nothing (tmp </> "debug")
      let appEnv = productionAppEnv logEnv obsEnv
          cfg out = defaultConfig
            { cfgInputPath = input, cfgOutputDir = out, cfgNoViz = True
            , cfgNoCluster = True, cfgFresh = True, cfgMetricsPort = Nothing
            , cfgNoObservability = True }
          watchOut = tmp </> "watch"
      write "src/a.cob"
        [ "IDENTIFICATION DIVISION.", "PROGRAM-ID. A.", "PROCEDURE DIVISION."
        , "    CALL \"Helper\".", "    GOBACK.", "END PROGRAM A." ]
      write "lib/b.cob"
        [ "IDENTIFICATION DIVISION.", "PROGRAM-ID. Helper.", "PROCEDURE DIVISION."
        , "    GOBACK.", "END PROGRAM Helper." ]
      full0 <- pipeline appEnv (cfg watchOut)
      write "src/a.cob"
        [ "IDENTIFICATION DIVISION.", "PROGRAM-ID. A.", "PROCEDURE DIVISION."
        , "    CALL \"Helper\".", "    CALL \"Other\".", "    GOBACK.", "END PROGRAM A." ]
      write "lib2/new.cpy" [ "       01 X PIC 9." ]
      absChanged <- mapM (canonicalizePath . (input </>)) ["src/a.cob", "lib2/new.cpy"]
      changed <- watchExtractionSet (cfg watchOut) absChanged
      -- every COBOL file once, in the full build's spelling
      changed `shouldMatchList` map (input </>) ["src/a.cob", "lib2/new.cpy", "lib/b.cob"]
      watch1 <- incremental appEnv (cfg watchOut) full0 absChanged
      full1 <- pipeline appEnv (cfg (tmp </> "full1"))
      nodeIds watch1 `shouldBe` nodeIds full1
      cobolEdges watch1 `shouldBe` cobolEdges full1
  where
    pipeline :: AppEnv -> PipelineConfig -> IO Graph
    pipeline appEnv c = runPipeline appEnv c >>= loaded
    incremental :: AppEnv -> PipelineConfig -> Graph -> [FilePath] -> IO Graph
    incremental appEnv c retained changed0 = do
      changed <- watchExtractionSet c changed0
      ex <- extractChangedFiles appEnv c changed
      let removed = Set.fromList
            [ nodeId n | n <- Map.elems (gNodes retained)
            , normalise (T.unpack (toText (nodeSourceFile n))) `elem` map normalise changed ]
          (resolved, _, _) = resolveCorpus [] (incrementalCorpus removed (Just retained) ex)
      pure (buildGraphFromExtractions True [resolved])
    loaded r = case r of
      Left err -> expectationFailure ("pipeline failed: " ++ T.unpack err) >> error "unreachable"
      Right res -> loadGraphFromFile (prGraphPath res)
                     >>= either (\e -> expectationFailure (T.unpack e) >> error "unreachable") (pure . lrGraph)
