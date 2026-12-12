{-# LANGUAGE OverloadedStrings #-}
-- | consumable-graph-outputs §1 (cli-subcommand-help) and the new
-- subgraph / diff / cypher --format parser surface.
module Graphos.CLI.SubcommandHelpSpec (spec) where

import Control.Monad (forM_)
import Data.List (isInfixOf, isPrefixOf, sort)
import qualified Data.Text as T
import Options.Applicative
import System.Exit (ExitCode(..))
import Test.Hspec

import Graphos.CLI.Parser
import Graphos.UseCase.Query.Render (CypherFormat(..))

topInfo :: ParserInfo Command
topInfo = info (commandOpts <**> helper) idm

-- | Run the real top-level parser; a help request comes back as
-- @Left (text, exit code)@.
run :: [String] -> Either (String, ExitCode) Command
run args = case execParserPure defaultPrefs topInfo args of
  Success c -> Right c
  Failure f -> Left (renderFailure f "graphos")
  CompletionInvoked _ -> Left ("completion", ExitFailure 99)

-- | Subcommand names listed under "Available commands:" of the top-level
-- help: the registrations as the parser itself reports them.
registeredCommands :: [String]
registeredCommands = case run ["--help"] of
  Left (txt, _) ->
    [ takeWhile (/= ' ') (drop 2 l)
    | l <- takeWhile (not . null) (drop 1 (dropWhile (/= "Available commands:") (lines txt)))
    , "  " `isPrefixOf` l, take 1 (drop 2 l) /= " " ]
  Right _ -> []

spec :: Spec
spec = do
  describe "every registered subcommand answers --help with its own text" $ do
    it "the registrations are exactly subcommandNames" $
      sort registeredCommands `shouldBe` sort (map T.unpack subcommandNames)
    forM_ registeredCommands $ \name ->
      it (name ++ " --help shows its own usage and an example, exit 0") $
        case run [name, "--help"] of
          Left (txt, code) -> do
            code `shouldBe` ExitSuccess
            txt `shouldSatisfy` isInfixOf ("Usage: graphos " ++ name)
            txt `shouldSatisfy` isInfixOf "Example: graphos "
            txt `shouldNotSatisfy` isInfixOf "Available commands:\n  query"
          Right c -> expectationFailure ("parsed instead of help: " ++ show c)
    forM_ [["view", "changes"], ["view", "diff"], ["clustereval", "score"]] $ \path ->
      it (unwords path ++ " --help is a nested help, exit 0") $
        fmap snd (either Just (const Nothing) (run (path ++ ["--help"]))) `shouldBe` Just ExitSuccess

  describe "help content" $ do
    let helpOf n = either fst (const "") (run [n, "--help"])
    it "subgraph help lists seeds, paths, hops, config, out, canvas with defaults" $ do
      let h = helpOf "subgraph"
      forM_ ["--path", "--seeds", "--hops", "--config", "--out", "--canvas", "--graphml", "(default: 1", "Example: graphos subgraph"] $ \f ->
        h `shouldSatisfy` isInfixOf f
    it "cypher help documents --json/--format alongside --write and the query flags" $ do
      let h = helpOf "cypher"
      forM_ ["--json", "--format", "json|csv|tsv", "--write", "--graph", "--budget"] $ \f ->
        h `shouldSatisfy` isInfixOf f
    it "diff help documents --scope/--json/--canvas" $ do
      let h = helpOf "diff"
      forM_ ["OLD", "NEW", "--scope", "--json", "--canvas", "--max-rows"] $ \f ->
        h `shouldSatisfy` isInfixOf f

  describe "cypher --format" $ do
    it "parses --format csv" $
      fmap (\c -> case c of CypherCmd _ _ f _ -> f; _ -> Nothing) (run ["cypher", "MATCH (n) RETURN n", "--format", "csv"])
        `shouldBe` Right (Just CypherCSV)
    it "rejects an unknown format" $
      fmap (const ()) (run ["cypher", "q", "--format", "xml"]) `shouldSatisfy` either ((/= ExitSuccess) . snd) (const False)

  describe "subgraph seed flags" $ do
    let parsed args = case run ("subgraph" : args) of
          Right (SubgraphCmd sa) -> Just sa
          _ -> Nothing
    it "defaults: --hops 1, no seeds, no extras" $
      fmap (\sa -> (sgHops sa, sgPaths sa, sgSeedsFile sa, sgGraphML sa, sgCanvas sa)) (parsed [])
        `shouldBe` Just (1, [], Nothing, False, Nothing)
    it "positional patterns and repeatable --path merge" $
      fmap sgPaths (parsed ["src/a", "--path", "src/b/*", "--path", "src/c"]) `shouldBe` Just ["src/a", "src/b/*", "src/c"]
    it "reads --seeds, --hops, --graphml and --canvas" $
      fmap (\sa -> (sgSeedsFile sa, sgHops sa, sgGraphML sa, sgCanvas sa))
        (parsed ["--seeds", "s.txt", "--hops", "2", "--graphml", "--canvas", "p.canvas"])
        `shouldBe` Just (Just "s.txt", 2, True, Just "p.canvas")
    it "keeps --config subsystem mode" $
      fmap (\sa -> (sgConfig sa, sgBoundaryHops sa, sgNoDerive sa)) (parsed ["--config", "c.json", "--boundary-hops", "3", "--no-derive"])
        `shouldBe` Just (Just "c.json", 3, True)

  describe "diff arguments" $ do
    it "parses OLD NEW with repeatable --scope, --json and --canvas" $
      run ["diff", "a.json", "b.json", "--scope", "src/*", "--scope", "lib/**", "--json", "--canvas", "c.canvas"]
        `shouldBe` Right (DiffCmd (DiffArgs "a.json" "b.json" ["src/*", "lib/**"] True (Just "c.canvas") 50))
    it "requires both graphs" $
      fmap (const ()) (run ["diff", "a.json"]) `shouldSatisfy` either ((/= ExitSuccess) . snd) (const False)
