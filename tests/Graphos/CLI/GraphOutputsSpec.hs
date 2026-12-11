{-# LANGUAGE OverloadedStrings #-}
-- | consumable-graph-outputs: end-to-end contract of @graphos subgraph@ and
-- @graphos diff@ through their runners (files, stdout, stderr, exit code).
module Graphos.CLI.GraphOutputsSpec (spec) where

import Data.Aeson (Value, eitherDecodeStrict)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import System.Directory (doesFileExist)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO (Handle, IOMode(..), withFile)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Graphos.CLI.GraphOutputs
import Graphos.CLI.Cypher (runCypher)
import Graphos.UseCase.Query.Render (CypherFormat(..), CommonQueryOpts(..), defaultCommonQueryOpts)
import Graphos.CLI.Parser (SubgraphArgs(..), DiffArgs(..))
import Graphos.ConsumableFixtures
import Graphos.Domain.Graph (gNodes)
import Graphos.Domain.Query.Cypher.Eval (CypherResult(..), evaluate)
import Graphos.Domain.Query.Cypher.Parser (parseQuery)
import Graphos.Infrastructure.Export.JSON (exportSubgraphJSON)
import Graphos.UseCase.Load (loadGraphFromFile, LoadResult(..))
import Graphos.UseCase.Subgraph (toLabeledGraph)

-- | Run an action with stdout/stderr captured into files; returns
-- (exit code, stdout, stderr).
captured :: FilePath -> (Handle -> Handle -> IO ExitCode) -> IO (ExitCode, Text, Text)
captured dir act = do
  let o = dir </> "stdout.txt"
      e = dir </> "stderr.txt"
  code <- withFile o WriteMode $ \ho -> withFile e WriteMode $ \he -> act ho he
  (,,) code <$> TIO.readFile o <*> TIO.readFile e

baseArgs :: FilePath -> FilePath -> SubgraphArgs
baseArgs graph out = SubgraphArgs
  { sgGraph = graph, sgConfig = Nothing, sgOut = out, sgBoundaryHops = 1, sgNoDerive = False
  , sgPaths = [], sgSeedsFile = Nothing, sgHops = 1, sgGraphML = False, sgCanvas = Nothing }

-- | A stdin reader that must not be consulted: stdin is read only for
-- @--seeds -@, so an open, silent pipe can never block a run.
noStdin :: IO Text
noStdin = ioError (userError "stdin was read without --seeds -")

writeGraphs :: FilePath -> IO (FilePath, FilePath)
writeGraphs dir = do
  let o = dir </> "old.json"
      n = dir </> "new.json"
  exportSubgraphJSON (toLabeledGraph oldGraph) o
  exportSubgraphJSON (toLabeledGraph newGraph) n
  pure (o, n)

spec :: Spec
spec = do
  describe "graphos subgraph (seed mode)" $ do
    it "extracts, prints the summary last, and the output round-trips into cypher" $
      withSystemTempDirectory "sub" $ \dir -> do
        (_, g) <- writeGraphs dir
        let out = dir </> "plan-sub.json"
        (code, so, _) <- captured dir $ \ho he ->
          runSubgraph ho he noStdin (baseArgs g out) { sgPaths = ["src/other/util.ts"] }
        code `shouldBe` ExitSuccess
        last (T.lines so) `shouldBe` subgraphSummaryLine 6 5 out 11
        last (T.lines so) `shouldSatisfy` T.isInfixOf "(54.5% of 11 source nodes)"
        -- round trip: the sub-graph loads with the standard loader and
        -- answers `MATCH (n) RETURN n.label` without conversion
        loaded <- loadGraphFromFile out
        case loaded of
          Left e -> expectationFailure (T.unpack e)
          Right lr -> do
            Map.size (gNodes (lrGraph lr)) `shouldBe` 6
            case parseQuery "MATCH (n) RETURN n.label" of
              Left e -> expectationFailure (T.unpack e)
              Right q -> length (crRows (evaluate 2000 q (lrGraph lr) (lrIndex lr))) `shouldBe` 6

    it "path, seed-file and stdin seeds produce byte-identical outputs" $
      withSystemTempDirectory "sub" $ \dir -> do
        (_, g) <- writeGraphs dir
        TIO.writeFile (dir </> "seeds.txt") "# plan files\nsrc/domain/design/plan*\n"
        let viaPath  = (baseArgs g (dir </> "a.json")) { sgPaths = ["src/domain/design/plan*"] }
            viaFile  = (baseArgs g (dir </> "b.json")) { sgSeedsFile = Just (dir </> "seeds.txt") }
            viaStdin = (baseArgs g (dir </> "c.json")) { sgSeedsFile = Just "-" }
        mapM_ (\(rd, a) -> captured dir (\ho he -> runSubgraph ho he rd a))
          [ (noStdin, viaPath), (noStdin, viaFile), (pure "src/domain/design/plan*\n", viaStdin) ]
        a <- BS.readFile (dir </> "a.json")
        b <- BS.readFile (dir </> "b.json")
        c <- BS.readFile (dir </> "c.json")
        (a == b, b == c) `shouldBe` (True, True)

    it "writes --graphml and --canvas next to the sub-graph" $
      withSystemTempDirectory "sub" $ \dir -> do
        (_, g) <- writeGraphs dir
        let args = (baseArgs g (dir </> "s.json"))
              { sgPaths = ["src/other/*"], sgGraphML = True, sgCanvas = Just (dir </> "s.canvas") }
        (code, _, _) <- captured dir $ \ho he -> runSubgraph ho he noStdin args
        code `shouldBe` ExitSuccess
        mapM doesFileExist [dir </> "s.graphml", dir </> "s.canvas"] `shouldReturn` [True, True]
        gml <- TIO.readFile (dir </> "s.graphml")
        T.count "<node " gml `shouldBe` 6

    it "a seedless invocation fails naming all four seed forms without reading stdin, stdout empty" $
      withSystemTempDirectory "sub" $ \dir -> do
        (_, g) <- writeGraphs dir
        (code, so, se) <- captured dir $ \ho he -> runSubgraph ho he noStdin (baseArgs g (dir </> "x.json"))
        code `shouldBe` ExitFailure 1
        so `shouldBe` ""
        mapM_ (\f -> se `shouldSatisfy` T.isInfixOf f) ["--path", "--seeds FILE", "--seeds -", "--config"]

    it "--seeds - with empty stdin is seedless" $
      withSystemTempDirectory "sub" $ \dir -> do
        (_, g) <- writeGraphs dir
        (code, _, se) <- captured dir $ \ho he ->
          runSubgraph ho he (pure "# only a comment\n") (baseArgs g (dir </> "x.json")) { sgSeedsFile = Just "-" }
        code `shouldBe` ExitFailure 1
        se `shouldSatisfy` T.isInfixOf "no seeds given"

    it "refuses outputs that would overwrite each other, before loading anything" $
      withSystemTempDirectory "sub" $ \dir -> do
        let base = (baseArgs (dir </> "missing-graph.json") (dir </> "s.json")) { sgPaths = ["src/*"] }
            clashes =
              [ base { sgCanvas = Just (dir </> "s.json") }
              , base { sgCanvas = Just (dir </> "./s.json") }
              , base { sgGraphML = True, sgCanvas = Just (dir </> "s.graphml") }
              , base { sgOut = dir </> "s.graphml", sgGraphML = True } ]
        mapM_ (\a -> do
                 (code, so, se) <- captured dir $ \ho he -> runSubgraph ho he noStdin a
                 code `shouldBe` ExitFailure 1
                 so `shouldBe` ""
                 se `shouldSatisfy` T.isInfixOf "would both write") clashes
        doesFileExist (dir </> "s.json") `shouldReturn` False

    it "patterns matching nothing fail with guidance instead of writing an empty file" $
      withSystemTempDirectory "sub" $ \dir -> do
        (_, g) <- writeGraphs dir
        (code, _, se) <- captured dir $ \ho he ->
          runSubgraph ho he noStdin (baseArgs g (dir </> "x.json")) { sgPaths = ["nowhere/*"] }
        code `shouldBe` ExitFailure 1
        se `shouldSatisfy` T.isInfixOf "no node's source_file matches"
        doesFileExist (dir </> "x.json") `shouldReturn` False

    it "an unreadable --seeds file explains the inline alternatives" $
      withSystemTempDirectory "sub" $ \dir -> do
        (_, g) <- writeGraphs dir
        (code, _, se) <- captured dir $ \ho he ->
          runSubgraph ho he noStdin (baseArgs g (dir </> "x.json")) { sgSeedsFile = Just "a,b" }
        code `shouldBe` ExitFailure 1
        se `shouldSatisfy` T.isInfixOf "--path PATTERN"

  describe "graphos diff" $ do
    let diffArgs o n = DiffArgs o n [] False Nothing 50
    it "identical inputs: zero differences, exit 0" $
      withSystemTempDirectory "diff" $ \dir -> do
        (_, n) <- writeGraphs dir
        (code, so, _) <- captured dir $ \ho he -> runDiff ho he (diffArgs n n)
        code `shouldBe` ExitSuccess
        so `shouldSatisfy` T.isInfixOf "No differences."

    it "--json is exactly one JSON document on stdout" $
      withSystemTempDirectory "diff" $ \dir -> do
        (o, n) <- writeGraphs dir
        (code, so, _) <- captured dir $ \ho he -> runDiff ho he (diffArgs o n) { dfJson = True }
        code `shouldBe` ExitSuccess
        (eitherDecodeStrict (TE.encodeUtf8 so) :: Either String Value) `shouldSatisfy` either (const False) (const True)

    it "markdown lists the three changed files" $
      withSystemTempDirectory "diff" $ \dir -> do
        (o, n) <- writeGraphs dir
        (_, so, _) <- captured dir $ \ho he -> runDiff ho he (diffArgs o n)
        mapM_ (\f -> so `shouldSatisfy` T.isInfixOf f)
          ["### `src/domain/design/plan.ts`", "### `src/extra/fresh.ts`", "### `src/other/util.ts`", "| changed | `runPlan` | Function | signature |"]

    it "--canvas writes the changed-files canvas" $
      withSystemTempDirectory "diff" $ \dir -> do
        (o, n) <- writeGraphs dir
        _ <- captured dir $ \ho he -> runDiff ho he (diffArgs o n) { dfCanvas = Just (dir </> "c.canvas") }
        doesFileExist (dir </> "c.canvas") `shouldReturn` True

    it "a non-contract input fails on stderr with nothing on stdout" $
      withSystemTempDirectory "diff" $ \dir -> do
        (_, n) <- writeGraphs dir
        TIO.writeFile (dir </> "bad.json") "{\"foo\": 1}"
        (code, so, se) <- captured dir $ \ho he -> runDiff ho he (diffArgs (dir </> "bad.json") n)
        code `shouldBe` ExitFailure 1
        so `shouldBe` ""
        se `shouldSatisfy` T.isInfixOf "cannot load OLD"

  describe "graphos cypher (runner)" $ do
    let opts g = defaultCommonQueryOpts { cqoGraphPath = g }
    it "a parse error under --json: exit 1, error on stderr, stdout empty" $
      withSystemTempDirectory "cy" $ \dir -> do
        (_, n) <- writeGraphs dir
        (code, so, se) <- captured dir $ \ho he -> runCypher ho he "MATCH (n RETURN" False Nothing (opts n) { cqoJson = True }
        code `shouldBe` ExitFailure 1
        so `shouldBe` ""
        se `shouldSatisfy` T.isInfixOf "Cypher error"
    it "an unloadable graph: exit 1, stdout empty (every format)" $
      withSystemTempDirectory "cy" $ \dir ->
        mapM_ (\f -> do
          (code, so, _) <- captured dir $ \ho he -> runCypher ho he "MATCH (n) RETURN n" False f (opts (dir </> "nope.json"))
          (code, so) `shouldBe` (ExitFailure 1, "")) [Nothing, Just CypherJSON, Just CypherCSV, Just CypherTSV]
    it "a write statement without --write: exit 1, stdout empty" $
      withSystemTempDirectory "cy" $ \dir -> do
        (_, n) <- writeGraphs dir
        (code, so, se) <- captured dir $ \ho he -> runCypher ho he "CREATE (n:Function {id: 'x'})" False (Just CypherCSV) (opts n)
        (code, so) `shouldBe` (ExitFailure 1, "")
        se `shouldSatisfy` T.isInfixOf "--write"
    it "conflicting --json and --format: exit 1 before loading" $
      withSystemTempDirectory "cy" $ \dir -> do
        (code, so, se) <- captured dir $ \ho he -> runCypher ho he "MATCH (n) RETURN n" False (Just CypherTSV) (opts (dir </> "nope.json")) { cqoJson = True }
        (code, so) `shouldBe` (ExitFailure 1, "")
        se `shouldSatisfy` T.isInfixOf "conflicts"
    it "--json success is one JSON document on stdout" $
      withSystemTempDirectory "cy" $ \dir -> do
        (_, n) <- writeGraphs dir
        (code, so, _) <- captured dir $ \ho he -> runCypher ho he "MATCH (n) RETURN n.label" False Nothing (opts n) { cqoJson = True }
        code `shouldBe` ExitSuccess
        (eitherDecodeStrict (TE.encodeUtf8 so) :: Either String Value) `shouldSatisfy` either (const False) (const True)
    it "--format tsv success: header + one line per node, no summary" $
      withSystemTempDirectory "cy" $ \dir -> do
        (_, n) <- writeGraphs dir
        (code, so, _) <- captured dir $ \ho he -> runCypher ho he "MATCH (n) RETURN n.id" False (Just CypherTSV) (opts n)
        code `shouldBe` ExitSuccess
        length (T.lines so) `shouldBe` 1 + 11
        so `shouldNotSatisfy` T.isInfixOf "OK (no changes)"
    it "default (no format) keeps the text table" $
      withSystemTempDirectory "cy" $ \dir -> do
        (_, n) <- writeGraphs dir
        (_, so, _) <- captured dir $ \ho he -> runCypher ho he "MATCH (n) RETURN n.id" False Nothing (opts n)
        so `shouldSatisfy` T.isPrefixOf "OK (no changes)"
