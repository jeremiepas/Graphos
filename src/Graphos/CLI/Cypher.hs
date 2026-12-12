{-# LANGUAGE OverloadedStrings #-}
-- | @graphos cypher@ runner (consumable-graph-outputs, cypher-query), kept
-- out of @app/Main.hs@ so its output discipline is testable: the rendered
-- result is the only content of the stdout handle in every format; errors,
-- the truncation warning and @--write@ notes go to the stderr handle, and
-- errors return a non-zero exit code.
module Graphos.CLI.Cypher
  ( runCypher
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Exit (ExitCode(..))
import System.IO (Handle)

import Graphos.Domain.Query.Cypher.AST (CypherStatement(..))
import Graphos.Domain.Query.Cypher.Eval (MutationResult(..), CypherResult(..), evaluateStatement)
import Graphos.Domain.Query.Cypher.Parser (parseStatement)
import Graphos.Infrastructure.Export.PersistMutation (persistMutatedGraph)
import Graphos.UseCase.Load (loadGraphFromFile, loadGraphFromFileStrict, LoadResult(..))
import Graphos.UseCase.Query.Render

-- | Run one cypher statement: query text, @--write@, @--format@, the
-- query-family options.
runCypher :: Handle -> Handle -> Text -> Bool -> Maybe CypherFormat -> CommonQueryOpts -> IO ExitCode
runCypher out err queryText allowWrite mFormat copts =
  case resolveCypherFormat (cqoJson copts) mFormat of
    Left e -> failWith ("Cypher error: " <> e)
    Right fmt -> do
      loaded0 <- (if cqoStrictGraph copts then loadGraphFromFileStrict else loadGraphFromFile) graphPath
      case loaded0 of
        Left e -> failWith ("Error: " <> e)
        Right loaded -> case parseStatement queryText of
          Left e -> failWith ("Cypher error: " <> e)
          Right st -> case st of
            MutStatement _ | not allowWrite ->
              failWith "Cypher error: Write statements require --write (or cypher_mutate MCP / POST /api/cypher/mutate); this surface is read-only"
            _ -> case evaluateStatement budget st (lrGraph loaded) (lrIndex loaded) of
              Left e -> failWith ("Cypher error: " <> e)
              Right mr -> do
                render fmt mr
                case st of
                  MutStatement _ | allowWrite -> do
                    res <- persistMutatedGraph graphPath loaded (mrGraph mr)
                    case res of
                      Left e -> failWith ("Persist error: " <> e)
                      Right backup -> do
                        TIO.hPutStrLn err ("Persisted to " <> T.pack graphPath <> " (backup: " <> T.pack backup <> ")")
                        TIO.hPutStrLn err "Note: the next extraction run overwrites graph.json and discards mutations."
                        pure ExitSuccess
                  _ -> pure ExitSuccess
  where
    graphPath = cqoGraphPath copts
    budget    = cqoBudget copts
    failWith msg = TIO.hPutStrLn err msg >> pure (ExitFailure 1)
    truncWarning cr =
      if crTruncated cr
        then TIO.hPutStrLn err ("[graphos] cypher: more matches than --budget " <> T.pack (show budget) <> "; the result is truncated")
        else pure ()
    render fmt mr = case fmt of
      CypherText -> TIO.hPutStrLn out (renderMutationResultText budget mr)
      CypherJSON -> TIO.hPutStrLn out (renderMutationResultJSON mr)
      CypherCSV  -> TIO.hPutStr out (renderCypherResultCSV (mrResult mr)) >> truncWarning (mrResult mr)
      CypherTSV  -> TIO.hPutStr out (renderCypherResultTSV (mrResult mr)) >> truncWarning (mrResult mr)
