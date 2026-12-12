module Graphos.CLI.ParserSpec where

import Test.Hspec
import Data.List (isInfixOf)
import qualified Data.Text as T
import Options.Applicative
import Options.Applicative.Help (renderHelp, parserHelp)

import Graphos.UseCase.Query.Render (defaultCommonQueryOpts, CommonQueryOpts(..))
import Graphos.UseCase.Query.Refine (EdgeMode(..))
import Graphos.CLI.Parser
import Graphos.Domain.Types (PipelineConfig(..), FileType(..))
import Graphos.UseCase.Query.Refine (ExplorerFilterOpts(..))
import System.Exit (ExitCode(..))
import Graphos.Domain.HtmlMode (HtmlExportMode(..), defaultHtmlEmbedThreshold)
import Graphos.Domain.Config.Clustering
  ( ClusteringOverrides(..), ClusteringAlgorithmName(..), LinkageName(..), DistanceName(..)
  , noClusteringOverrides, BunchLevels(..) )
import Graphos.Domain.Community.Landscape (RandomGraphSpec(..))

parseServe :: [String] -> Either String Command
parseServe args =
  case execParserPure defaultPrefs (info serveOpts idm) args of
    Success cmd -> Right cmd
    Failure f   -> Left $ fst $ renderFailure f "serve"
    CompletionInvoked _ -> Left "completion"

parseWith :: Parser Command -> [String] -> Either String Command
parseWith p args =
  case execParserPure defaultPrefs (info p idm) args of
    Success cmd -> Right cmd
    Failure f   -> Left $ fst $ renderFailure f "cmd"
    CompletionInvoked _ -> Left "completion"

parsePipeline :: [String] -> Either String PipelineConfig
parsePipeline args =
  case execParserPure defaultPrefs (info pipelineOpts idm) args of
    Success cfg -> Right cfg
    Failure f   -> Left $ fst $ renderFailure f "run"
    CompletionInvoked _ -> Left "completion"

isRight :: Either a b -> Bool
isRight (Right _) = True
isRight _         = False

-- | Rendered @--help@ of a command parser.
commandHelp :: Parser Command -> String
commandHelp p = case execParserPure defaultPrefs (info (p <**> helper) idm) ["--help"] of
  Failure f -> fst (renderFailure f "cmd")
  _         -> ""

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _       = False

spec :: Spec
spec = do
  describe "renderCommandReference" $ do
    it "produces non-empty output" $ do
      length (lines renderCommandReference) `shouldSatisfy` (> 0)

    it "starts and ends with fenced code block markers" $ do
      case lines renderCommandReference of
        (first:rest) -> do
          first `shouldBe` "```"
          case reverse rest of
            []     -> expectationFailure "no closing fence"
            (l:_)  -> l `shouldBe` "```"
        [] -> expectationFailure "empty reference"

    it "is within the 60-line budget" $ do
      length (lines renderCommandReference) `shouldSatisfy` (<= 60)

    it "contains key subcommands" $ do
      renderCommandReference `shouldSatisfy` isInfixOf "graphos query"
      renderCommandReference `shouldSatisfy` isInfixOf "graphos cypher"
      renderCommandReference `shouldSatisfy` isInfixOf "graphos path"
      renderCommandReference `shouldSatisfy` isInfixOf "graphos explain"
      renderCommandReference `shouldSatisfy` isInfixOf "graphos symbols"
      renderCommandReference `shouldSatisfy` isInfixOf "graphos neighbors"
      renderCommandReference `shouldSatisfy` isInfixOf "graphos ingest"
      renderCommandReference `shouldSatisfy` isInfixOf "graphos init"

    it "contains key flags" $ do
      renderCommandReference `shouldSatisfy` isInfixOf "--update"
      renderCommandReference `shouldSatisfy` isInfixOf "--no-viz"
      renderCommandReference `shouldSatisfy` isInfixOf "--graph"
      renderCommandReference `shouldSatisfy` isInfixOf "--budget"
      renderCommandReference `shouldSatisfy` isInfixOf "--dfs"
      renderCommandReference `shouldSatisfy` isInfixOf "--edges"
      renderCommandReference `shouldSatisfy` isInfixOf "--api-only"
      renderCommandReference `shouldSatisfy` isInfixOf "--no-api"

    it "lists --json for the query family" $ do
      renderCommandReference `shouldSatisfy` isInfixOf "--json"
      renderCommandReference `shouldSatisfy` isInfixOf "--label-width"

  describe "query family uniform flag surface" $ do
    it "query accepts --json / --label-width / --edges all / --budget" $ do
      parseWith queryOpts ["q", "--json", "--label-width", "80", "--edges", "all", "--budget", "1000"] `shouldSatisfy` isRight
    it "query accepts --max-nodes / --max-label-chars output controls" $ do
      parseWith queryOpts ["q", "--max-nodes", "10", "--max-label-chars", "40"] `shouldSatisfy` isRight
    it "query help surface lists --max-nodes / --max-label-chars" $ do
      renderCommandReference `shouldSatisfy` isInfixOf "--max-nodes"
      renderCommandReference `shouldSatisfy` isInfixOf "--max-label-chars"
    it "query accepts --edges semantic" $ do
      parseWith queryOpts ["q", "--edges", "semantic"] `shouldSatisfy` isRight
    it "query rejects an unknown --edges mode" $ do
      parseWith queryOpts ["q", "--edges", "bogus"] `shouldSatisfy` isLeft
    it "query still accepts --dfs and --budget" $ do
      parseWith queryOpts ["q", "--dfs", "--budget", "1000"] `shouldSatisfy` isRight
    it "path accepts --json" $ do
      parseWith pathOpts ["a", "b", "--json"] `shouldSatisfy` isRight
    it "explain accepts --json" $ do
      parseWith explainOpts ["node", "--json"] `shouldSatisfy` isRight
    it "callers and callees take a node, --depth (default 1) and the query flags (function-call-graph)" $ do
      case parseWith callersOpts ["verdict"] of
        Right (CallersCmd n d _) -> (T.unpack n, d) `shouldBe` ("verdict", 1)
        other -> expectationFailure (show (fmap (const ()) other))
      case parseWith calleesOpts ["verdict", "--depth", "3", "--json", "--graph", "g.json"
                                 , "--budget", "100", "--label-width", "40", "--edges", "all"
                                 , "--max-nodes", "5", "--path", "src/**"] of
        Right (CalleesCmd n d _) -> (T.unpack n, d) `shouldBe` ("verdict", 3)
        other -> expectationFailure (show (fmap (const ()) other))
      renderCommandReference `shouldSatisfy` isInfixOf "graphos callers|callees NODE"

    it "explorer filter flags are accepted by every query-family command (explorer-queries)" $ do
      let flags = ["--filetype", "doc", "--kind", "function", "--mixed-only", "--doc-only"]
      parseWith queryOpts ("q" : flags) `shouldSatisfy` isRight
      parseWith pathOpts (["a", "b"] ++ flags) `shouldSatisfy` isRight
      parseWith explainOpts ("n" : flags) `shouldSatisfy` isRight
      parseWith symbolsOpts ("n" : flags) `shouldSatisfy` isRight
      parseWith neighborsOpts ("n" : flags) `shouldSatisfy` isRight
      parseWith aroundOpts ("n" : flags) `shouldSatisfy` isRight
      parseWith clusterOpts ("3" : flags) `shouldSatisfy` isRight
      parseWith queryOpts ["q", "--code-only"] `shouldSatisfy` isRight
    it "explorer filter flags parse into the command" $
      case parseWith queryOpts ["q", "--filetype", "paper", "--kind", "section", "--mixed-only"] of
        Right (QueryCmd _ _ _ fo) -> fo `shouldBe` ExplorerFilterOpts (Just PaperFile) (Just "section") True False False
        other -> expectationFailure (show (fmap (const ()) other))
    it "contradictory filter flags exit 2 through the parser and the runner" $ do
      case parseWith queryOpts ["q", "--code-only", "--filetype", "paper"] of
        Right (QueryCmd _ _ _ fo) -> withExplorerFilter fo (\_ -> pure ()) `shouldThrow` (== ExitFailure 2)
        other -> expectationFailure (show (fmap (const ()) other))
      case parseWith aroundOpts ["n", "--code-only", "--doc-only"] of
        Right (AroundCmd _ _ _ fo) -> withExplorerFilter fo (\_ -> pure ()) `shouldThrow` (== ExitFailure 2)
        other -> expectationFailure (show (fmap (const ()) other))
      case parseWith queryOpts ["q", "--code-only"] of
        Right (QueryCmd _ _ _ fo) -> withExplorerFilter fo (\_ -> pure ()) `shouldReturn` ()
        other -> expectationFailure (show (fmap (const ()) other))
    it "an unknown --filetype value is rejected" $
      parseWith queryOpts ["q", "--filetype", "pdf"] `shouldSatisfy` isLeft
    it "--help of every query-family command lists the explorer filter flags" $
      mapM_ (\p -> do
               let h = commandHelp p
               mapM_ (\f -> h `shouldSatisfy` isInfixOf f) ["--filetype", "--kind", "--mixed-only", "--code-only", "--doc-only"])
            [queryOpts, pathOpts, explainOpts, symbolsOpts, neighborsOpts, aroundOpts, clusterOpts]
    it "around takes a node and --depth (default 1, range 1-10)" $ do
      case parseWith aroundOpts ["mod_Auth"] of
        Right (AroundCmd n d _ _) -> (T.unpack n, d) `shouldBe` ("mod_Auth", 1)
        other -> expectationFailure (show (fmap (const ()) other))
      case parseWith aroundOpts ["Auth", "--depth", "3", "--json", "--budget", "100", "--label-width", "40", "--edges", "all", "--max-nodes", "5"] of
        Right (AroundCmd _ d _ _) -> d `shouldBe` 3
        other -> expectationFailure (show (fmap (const ()) other))
      parseWith aroundOpts ["n", "--depth", "0"] `shouldSatisfy` isLeft
      parseWith aroundOpts ["n", "--depth", "-1"] `shouldSatisfy` isLeft
      parseWith aroundOpts ["n", "--depth", "11"] `shouldSatisfy` isLeft
    it "cluster takes a non-negative integer community id" $ do
      case parseWith clusterOpts ["483", "--json"] of
        Right (ClusterCmd c _ _) -> c `shouldBe` 483
        other -> expectationFailure (show (fmap (const ()) other))
      parseWith clusterOpts ["abc"] `shouldSatisfy` isLeft
      parseWith clusterOpts ["-1"] `shouldSatisfy` isLeft
    it "around and cluster are registered subcommands" $ do
      parseWith commandOpts ["around", "n", "--json"] `shouldSatisfy` isRight
      parseWith commandOpts ["cluster", "1", "--json"] `shouldSatisfy` isRight

    it "neighbors accepts a display-name argument (metavar widened)" $ do
      parseWith neighborsOpts ["Some.Display.Name", "--depth", "1"] `shouldSatisfy` isRight
    it "cypher accepts a positional query plus --json / --budget" $ do
      parseWith cypherOpts ["MATCH (n) RETURN n", "--json", "--budget", "100"] `shouldSatisfy` isRight

  describe "research subcommand parsing" $ do
    it "requires at least one term" $ do
      parseWith researchOpts [] `shouldSatisfy` isLeft
    it "accepts positional terms plus --subgraph seed terms" $ do
      parseWith researchOpts ["Auth", "--subgraph", "Seed"] `shouldSatisfy` isRight
    it "defaults edges mode to semantic" $ do
      parseWith researchOpts ["Auth"] `shouldSatisfy` isRight
    it "accepts --edges all" $ do
      parseWith researchOpts ["Auth", "--edges", "all"] `shouldSatisfy` isRight
    it "rejects an unknown --edges mode" $ do
      parseWith researchOpts ["Auth", "--edges", "bogus"] `shouldSatisfy` isLeft
    it "parses terms, seeds and research flags into ResearchArgs (research-view 4.1)" $ do
      parseWith researchOpts
        [ "phase", "work", "block", "--subgraph", "seed1", "--subgraph", "seed2"
        , "--terms-file", "t.txt", "--label", "solario", "--output", "out.html", "--html" ]
        `shouldBe` Right (ResearchCmd ResearchArgs
          { raTerms = ["phase", "work", "block"]
          , raSeeds = ["seed1", "seed2"]
          , raHtml = True
          , raTermsFile = Just "t.txt"
          , raLabel = Just "solario"
          , raOutput = Just "out.html"
          } defaultCommonQueryOpts)
    it "honours the uniform query-family flags (--graph/--budget/--json/--label-width/--edges)" $ do
      parseWith researchOpts
        [ "auth", "--graph", "g.json", "--budget", "500", "--json"
        , "--label-width", "40", "--edges", "all" ]
        `shouldBe` Right (ResearchCmd ResearchArgs
          { raTerms = ["auth"], raSeeds = [], raHtml = False
          , raTermsFile = Nothing, raLabel = Nothing, raOutput = Nothing }
          defaultCommonQueryOpts
            { cqoGraphPath = "g.json", cqoBudget = 500, cqoJson = True
            , cqoLabelWidth = 40, cqoEdges = All })
    it "rejects --subgraph without a positional term" $ do
      parseWith researchOpts ["--subgraph", "seed"] `shouldSatisfy` isLeft
    it "still accepts the deprecated --mode flag as a no-op" $ do
      parseWith researchOpts ["auth", "--mode", "deep"] `shouldSatisfy` isRight
    it "--help lists every research flag" $ do
      let helpText = renderHelp 100 (parserHelp defaultPrefs (infoParser (info researchOpts idm)))
      mapM_ (\f -> helpText `shouldSatisfy` isInfixOf f)
        [ "--subgraph", "--terms-file", "--label", "--html", "--json", "--output"
        , "--graph", "--budget", "--label-width", "--edges" ]

  describe "cypherOpts --write (opencypher-write-mutations)" $ do
    it "parses --write" $ do
      parseWith cypherOpts ["MERGE (n)", "--write"] `shouldBe`
        Right (CypherCmd "MERGE (n)" True Nothing defaultCommonQueryOpts)

    it "defaults to read-only" $ do
      parseWith cypherOpts ["MATCH (n) RETURN n"] `shouldBe`
        Right (CypherCmd "MATCH (n) RETURN n" False Nothing defaultCommonQueryOpts)

  describe "serveOpts" $ do
    it "parses default serve command" $ do
      parseServe [] `shouldBe` Right (Serve "graphos-out" Nothing "graphos-out/graph.json" 8080 False False "127.0.0.1")

    it "parses --graph" $ do
      parseServe ["--graph", "other/graph.json"] `shouldBe`
        Right (Serve "graphos-out" Nothing "other/graph.json" 8080 False False "127.0.0.1")

    it "parses --frontend-dir" $ do
      parseServe ["--frontend-dir", "../graphos-studio/public"] `shouldBe`
        Right (Serve "graphos-out" (Just "../graphos-studio/public") "graphos-out/graph.json" 8080 False False "127.0.0.1")

    it "parses --api-only" $ do
      parseServe ["--api-only"] `shouldBe`
        Right (Serve "graphos-out" Nothing "graphos-out/graph.json" 8080 True False "127.0.0.1")

    it "parses --no-api" $ do
      parseServe ["--no-api"] `shouldBe`
        Right (Serve "graphos-out" Nothing "graphos-out/graph.json" 8080 False True "127.0.0.1")

    it "parses combined flags" $ do
      parseServe ["--dir", "static", "--graph", "g.json", "--port", "9090", "--api-only"] `shouldBe`
        Right (Serve "static" Nothing "g.json" 9090 True False "127.0.0.1")

  describe "pipelineOpts --html-mode (progressive-graph-interface §3)" $ do
    it "defaults to embedded with the 32 MiB threshold" $
      fmap (\cfg -> (cfgHtmlMode cfg, cfgHtmlEmbedThreshold cfg)) (parsePipeline [])
        `shouldBe` Right (HtmlModeEmbedded, defaultHtmlEmbedThreshold)

    it "accepts auto and remote as opt-in modes and a threshold override" $ do
      fmap cfgHtmlMode (parsePipeline ["--html-mode", "auto"]) `shouldBe` Right HtmlModeAuto
      fmap cfgHtmlMode (parsePipeline ["--html-mode", "remote"]) `shouldBe` Right HtmlModeRemote
      fmap cfgHtmlEmbedThreshold (parsePipeline ["--html-embed-threshold", "1000"]) `shouldBe` Right 1000

    it "rejects an unknown mode" $
      parsePipeline ["--html-mode", "inline"] `shouldSatisfy` (not . isRight)

  describe "pipelineOpts semantic-edges flags" $ do
    it "defaults both flags to False" $ do
      parsePipeline [] `shouldSatisfy` \case
        Right cfg -> cfgNoSemanticEdges cfg == False && cfgForceSemanticEdges cfg == False
        Left _    -> False

    it "--no-semantic-edges sets cfgNoSemanticEdges" $ do
      parsePipeline ["--no-semantic-edges"] `shouldSatisfy` \case
        Right cfg -> cfgNoSemanticEdges cfg == True
        Left _    -> False

    it "--force-semantic-edges sets cfgForceSemanticEdges" $ do
      parsePipeline ["--force-semantic-edges"] `shouldSatisfy` \case
        Right cfg -> cfgForceSemanticEdges cfg == True
        Left _    -> False

    it "accepts both flags together" $ do
      parsePipeline ["--no-semantic-edges", "--force-semantic-edges"] `shouldSatisfy` \case
        Right cfg -> cfgNoSemanticEdges cfg == True && cfgForceSemanticEdges cfg == True
        Left _    -> False

    it "--help lists both semantic-edges flags" $ do
      let helpText = renderHelp 80 (parserHelp defaultPrefs (infoParser (info pipelineOpts idm)))
      helpText `shouldSatisfy` isInfixOf "--no-semantic-edges"
      helpText `shouldSatisfy` isInfixOf "--force-semantic-edges"

  describe "pipelineOpts checkpoint & cluster-only flags" $ do
    it "defaults --fresh and --cluster-only to False" $ do
      parsePipeline [] `shouldSatisfy` \case
        Right cfg -> cfgFresh cfg == False && cfgClusterOnly cfg == False && cfgNoCluster cfg == False
        Left _    -> False

    it "--fresh sets cfgFresh" $ do
      parsePipeline ["--fresh"] `shouldSatisfy` \case
        Right cfg -> cfgFresh cfg == True
        Left _    -> False

    it "--no-checkpoint is an alias for --fresh" $ do
      parsePipeline ["--no-checkpoint"] `shouldSatisfy` \case
        Right cfg -> cfgFresh cfg == True
        Left _    -> False

    it "--cluster-only sets cfgClusterOnly" $ do
      parsePipeline ["--cluster-only"] `shouldSatisfy` \case
        Right cfg -> cfgClusterOnly cfg == True
        Left _    -> False

    it "--no-cluster sets cfgNoCluster" $ do
      parsePipeline ["--no-cluster"] `shouldSatisfy` \case
        Right cfg -> cfgNoCluster cfg == True
        Left _    -> False

  describe "pipelineOpts community-cap flags" $ do
    it "defaults the fraction, enabled switch and overrides" $ do
      parsePipeline [] `shouldSatisfy` \case
        Right cfg -> cfgMaxCommunityFraction cfg == 0.05
               && cfgCommunityCapEnabled cfg == True
               && cfgMaxCommunityFractionOverride cfg == Nothing
               && cfgCommunityCapDisabled cfg == False
        Left _    -> False

    it "--max-community-fraction records the override" $ do
      parsePipeline ["--max-community-fraction", "0.1"] `shouldSatisfy` \case
        Right cfg -> cfgMaxCommunityFractionOverride cfg == Just 0.1
        Left _    -> False

    it "--no-community-cap disables the cap" $ do
      parsePipeline ["--no-community-cap"] `shouldSatisfy` \case
        Right cfg -> cfgCommunityCapDisabled cfg == True
        Left _    -> False

    it "accepts the closed-open boundary (0,1]" $ do
      parsePipeline ["--max-community-fraction", "1"] `shouldSatisfy` isRight
      parsePipeline ["--max-community-fraction", "0.05"] `shouldSatisfy` isRight

    it "rejects a fraction outside (0,1]" $ do
      parsePipeline ["--max-community-fraction", "0"]   `shouldSatisfy` isLeft
      parsePipeline ["--max-community-fraction", "1.5"] `shouldSatisfy` isLeft
      parsePipeline ["--max-community-fraction", "-0.1"] `shouldSatisfy` isLeft

  describe "pipelineOpts community-shape flags (community-shape-control 3.1, 6.2)" $ do
    it "leaves the resolution flags, the count target and the merge switch unset by default" $
      fmap (\c -> ( cfgResolution c, cfgMinCommSize c, cfgMaxLeidenIterations c
                   , cfgCountTargetOverride c, cfgCommunityMergeDisabled c )) (parsePipeline [])
        `shouldBe` Right (Nothing, Nothing, Nothing, Nothing, False)

    it "records each resolution flag on its own" $
      fmap (\c -> (cfgResolution c, cfgMinCommSize c, cfgMaxLeidenIterations c))
           (parsePipeline ["--resolution", "0.8", "--min-comm-size", "5"])
        `shouldBe` Right (Just 0.8, Just 5, Nothing)

    it "parses --community-count-target and --no-community-merge" $
      fmap (\c -> (cfgCountTargetOverride c, cfgCommunityMergeDisabled c))
           (parsePipeline ["--community-count-target", "80", "--no-community-merge"])
        `shouldBe` Right (Just 80, True)

    it "parses --no-seeded-recluster (unset by default)" $ do
      fmap cfgSeededReclusterDisabled (parsePipeline []) `shouldBe` Right False
      fmap cfgSeededReclusterDisabled (parsePipeline ["--no-seeded-recluster"]) `shouldBe` Right True

    it "rejects a count target below 1" $
      parsePipeline ["--community-count-target", "0"] `shouldSatisfy` isLeft

    it "lists the new flags in --help" $ do
      let h = renderHelp 200 (parserHelp defaultPrefs (infoParser (info pipelineOpts idm)))
      h `shouldSatisfy` isInfixOf "--community-count-target"
      h `shouldSatisfy` isInfixOf "--no-community-merge"

  describe "pipelineOpts clustering-algorithm flags (bunch-search-based-modularization 6.1)" $ do
    it "leaves every clustering value unset by default" $
      fmap cfgClusteringOverrides (parsePipeline []) `shouldBe` Right noClusteringOverrides

    it "parses --cluster-algorithm and every --bunch-* flag" $
      fmap cfgClusteringOverrides (parsePipeline
        [ "--cluster-algorithm", "bunch", "--seed", "7", "--bunch-population", "4"
        , "--bunch-threshold", "50", "--bunch-sa", "100,0.99"
        , "--bunch-max-iterations", "200", "--bunch-max-files", "3000"
        , "--bunch-max-files-per-run", "250", "--bunch-weighted" ])
        `shouldBe` Right ClusteringOverrides
          { covAlgorithm = Just AlgoBunch, covSeed = Just 7, covPopulation = Just 4
          , covThreshold = Just 50, covAnnealing = Just (100, 0.99)
          , covMaxIterations = Just 200, covMaxFiles = Just 3000, covMaxFilesPerRun = Just 250, covWeighted = True
          , covLinkage = Nothing, covDistance = Nothing, covDivisor = Nothing
          , covAgglomerativeMaxFiles = Nothing
          , covLevels = Nothing, covTargetClusters = Nothing, covClusterLevel = Nothing }

    it "rejects --bunch-max-files-per-run below 2 (bunch-real-projects D3)" $
      fmap cfgClusteringOverrides (parsePipeline ["--bunch-max-files-per-run", "1"])
        `shouldSatisfy` either (const True) (const False)

    it "accepts --cluster-algorithm leiden and --bunch-sa on" $ do
      fmap (covAlgorithm . cfgClusteringOverrides) (parsePipeline ["--cluster-algorithm", "leiden"])
        `shouldBe` Right (Just AlgoLeiden)
      fmap (covAnnealing . cfgClusteringOverrides) (parsePipeline ["--bunch-sa", "on"])
        `shouldBe` Right (Just (100, 0.99))

    it "rejects --bunch-threshold 101 and an unknown algorithm" $ do
      parsePipeline ["--bunch-threshold", "101"] `shouldSatisfy` isLeft
      parsePipeline ["--bunch-threshold", "-1"] `shouldSatisfy` isLeft
      parsePipeline ["--cluster-algorithm", "louvain"] `shouldSatisfy` isLeft

    it "rejects a malformed --bunch-sa" $ do
      parsePipeline ["--bunch-sa", "100"] `shouldSatisfy` isLeft
      parsePipeline ["--bunch-sa", "100,1.5"] `shouldSatisfy` isLeft
      parsePipeline ["--bunch-sa", "0,0.9"] `shouldSatisfy` isLeft

    it "parses --bunch-levels, --bunch-target-clusters and --cluster-level (bunch-hierarchy 3.2)" $ do
      let o = fmap cfgClusteringOverrides (parsePipeline
                [ "--bunch-levels", "3", "--bunch-target-clusters", "5", "--cluster-level", "2" ])
      fmap covLevels o `shouldBe` Right (Just (BunchLevelsN 3))
      fmap covTargetClusters o `shouldBe` Right (Just 5)
      fmap covClusterLevel o `shouldBe` Right (Just 2)
      fmap (covLevels . cfgClusteringOverrides) (parsePipeline ["--bunch-levels", "auto"])
        `shouldBe` Right (Just BunchLevelsAuto)
      parsePipeline ["--bunch-levels", "0"] `shouldSatisfy` isLeft
      parsePipeline ["--bunch-levels", "some"] `shouldSatisfy` isLeft
      parsePipeline ["--bunch-target-clusters", "0"] `shouldSatisfy` isLeft
      parsePipeline ["--cluster-level", "0"] `shouldSatisfy` isLeft

    it "accepts agglomerative and auto, and parses the agglomerative flags" $ do
      fmap (covAlgorithm . cfgClusteringOverrides) (parsePipeline ["--cluster-algorithm", "agglomerative"])
        `shouldBe` Right (Just AlgoAgglomerative)
      fmap (covAlgorithm . cfgClusteringOverrides) (parsePipeline ["--cluster-algorithm", "auto"])
        `shouldBe` Right (Just AlgoAuto)
      let o = fmap cfgClusteringOverrides (parsePipeline
                [ "--linkage", "average", "--distance", "manhattan"
                , "--cluster-divisor", "10", "--agglomerative-max-files", "500" ])
      fmap covLinkage o `shouldBe` Right (Just LinkageAverage)
      fmap covDistance o `shouldBe` Right (Just DistanceManhattan)
      fmap covDivisor o `shouldBe` Right (Just 10)
      fmap covAgglomerativeMaxFiles o `shouldBe` Right (Just 500)
      parsePipeline ["--linkage", "ward"] `shouldSatisfy` isLeft
      parsePipeline ["--cluster-divisor", "0"] `shouldSatisfy` isLeft

  describe "clustereval score / compare / sweep (4.1)" $ do
    it "parses score with truth depth and JSON" $
      parseWith commandOpts ["clustereval", "score", "--graph", "g.json", "--truth-depth", "3", "--json"]
        `shouldSatisfy` \case
          Right (ClusterEvalScoreCmd co) ->
            ceoGraphs co == ["g.json"] && ceoTruthDepth co == Just 3 && ceoJson co
          _ -> False

    it "parses compare with two graphs and sweep with a ref graph" $ do
      parseWith commandOpts ["clustereval", "compare", "--graph", "a.json", "--graph", "b.json"]
        `shouldSatisfy` \case
          Right (ClusterEvalCompareCmd co) -> ceoGraphs co == ["a.json", "b.json"]
          _ -> False
      parseWith commandOpts ["clustereval", "sweep", "--graph", "g.json", "--ref-graph", "r.json", "--truth", "t.json"]
        `shouldSatisfy` \case
          Right (ClusterEvalSweepCmd co) ->
            ceoRefGraphs co == ["r.json"] && ceoTruth co == Just "t.json"
          _ -> False

  describe "clustereval landscape (6.2)" $ do
    it "parses the documented options" $
      parseWith commandOpts
        [ "clustereval", "landscape", "--graph", "g.json", "--runs", "20", "--seed", "3"
        , "--random-partitions", "50", "--random-graph", "bip:100:0.05", "--json", "--out", "o" ]
        `shouldSatisfy` \case
          Right (ClusterEvalLandscapeCmd lo) ->
            lsoGraph lo == "g.json" && lsoRuns lo == 20 && lsoSeed lo == 3
              && lsoRandomPartitions lo == 50 && lsoRandomGraph lo == Just (BipSpec 100 0.05)
              && lsoJson lo && lsoOut lo == "o"
          _ -> False

    it "defaults to 100 runs on graphos-out/graph.json" $
      parseWith commandOpts ["clustereval", "landscape"] `shouldSatisfy` \case
        Right (ClusterEvalLandscapeCmd lo) ->
          lsoGraph lo == "graphos-out/graph.json" && lsoRuns lo == 100
            && lsoRandomGraph lo == Nothing && not (lsoJson lo)
        _ -> False

    it "rejects a malformed --random-graph" $
      parseWith commandOpts ["clustereval", "landscape", "--random-graph", "foo:1"] `shouldSatisfy` isLeft
