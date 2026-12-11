{-# LANGUAGE OverloadedStrings #-}
-- | Runners of @graphos subgraph@ and @graphos diff@
-- (consumable-graph-outputs), kept out of @app/Main.hs@ so their output
-- contract is testable: every runner takes the stdout / stderr handles and
-- returns its exit code instead of exiting.
--
-- Output rules:
--
-- * @subgraph@: the sub-graph file(s); stdout's final line is the summary
--   (nodes, edges, path, % of source nodes retained); progress on stderr.
-- * @diff@: the markdown report (default) or one JSON document (@--json@)
--   on stdout; errors on stderr with a non-zero exit and nothing on stdout.
module Graphos.CLI.GraphOutputs
  ( -- * subgraph
    runSubgraph
  , resolveSeedPatterns
  , seedlessError
  , subgraphSummaryLine
  , stdinSeeds
  , subgraphOutputs
    -- * diff
  , runDiff
  ) where

import Control.Exception (IOException, try)
import qualified Data.ByteString.Lazy as BL
import Data.Aeson (eitherDecode)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Maybe (isJust)
import Numeric (showFFloat)
import System.Directory (createDirectoryIfMissing, makeAbsolute)
import System.Exit (ExitCode(..))
import System.FilePath (takeDirectory, replaceExtension, normalise)
import System.IO (Handle, stdin)

import Graphos.CLI.Parser (SubgraphArgs(..), DiffArgs(..))
import Graphos.Domain.Graph.Core (Graph(..))
import qualified Graphos.Domain.Types.Graph as LG
import Graphos.Domain.Types (Edge(..))
import Graphos.Infrastructure.Export.Canvas (subgraphCanvas, diffCanvas, writeCanvas)
import Graphos.Infrastructure.Export.GraphML (exportGraphML)
import Graphos.Infrastructure.Export.JSON (exportSubgraphJSON)
import Graphos.UseCase.Diff
import Graphos.UseCase.Load (loadGraphFromFile, LoadResult(..))
import Graphos.UseCase.Subgraph
  ( extractSubgraph, SubgraphConfig(..), parseSeedLines, SeedExtraction(..)
  , extractSeeded, toLabeledGraph )

-- ───────────────────────────────────────────────
-- subgraph
-- ───────────────────────────────────────────────

-- | The error of a seedless invocation: names all four accepted forms.
seedlessError :: Text
seedlessError = T.unlines
  [ "subgraph: no seeds given. Use one of:"
  , "  --path PATTERN    glob over node source_file (repeatable, or as arguments), e.g. --path \"src/domain/*\""
  , "  --seeds FILE      one pattern per line, # comments ignored"
  , "  --seeds -         the same, read from stdin, e.g. echo src/app.ts | graphos subgraph --seeds -"
  , "  --config CONFIG   JSON config of named subsystems (subsystem mode)"
  ]

-- | Seed text from stdin (read only for @--seeds -@, so an open but silent
-- pipe never blocks an invocation that did not ask for stdin).
stdinSeeds :: IO Text
stdinSeeds = TIO.hGetContents stdin

-- | Collect seed patterns: positional / @--path@ values plus the @--seeds@
-- source (@-@ = stdin, through the given reader). @Right []@ means seedless.
resolveSeedPatterns :: IO Text -> SubgraphArgs -> IO (Either Text [Text])
resolveSeedPatterns readStdin sa = do
  fromFile <- case sgSeedsFile sa of
    Nothing  -> pure (Right [])
    Just "-" -> Right . parseSeedLines <$> readStdin
    Just f   -> do
      r <- try (TIO.readFile f) :: IO (Either IOException Text)
      pure $ case r of
        Left e   -> Left ("subgraph: cannot read --seeds " <> T.pack f <> ": " <> T.pack (show e)
                       <> "\n--seeds takes a FILE of patterns (or - for stdin); pass inline patterns with --path PATTERN (repeatable) or as arguments")
        Right tx -> Right (parseSeedLines tx)
  pure $ fmap (filter (not . T.null) (map T.strip (sgPaths sa)) ++) fromFile

-- | The files a subgraph run writes, by flag: @-o@, @--graphml@ (OUT with a
-- @.graphml@ extension) and @--canvas@.
subgraphOutputs :: SubgraphArgs -> [(Text, FilePath)]
subgraphOutputs sa =
     [ ("-o/--out", sgOut sa) ]
  ++ [ ("--graphml", replaceExtension (sgOut sa) ".graphml") | sgGraphML sa ]
  ++ [ ("--canvas", c) | Just c <- [sgCanvas sa] ]

-- | An error when two outputs resolve to the same file (one would silently
-- overwrite the other).
outputCollision :: SubgraphArgs -> IO (Maybe Text)
outputCollision sa = do
  resolved <- mapM (\(flag, p) -> (,) flag <$> makeAbsolute (normalise p)) (subgraphOutputs sa)
  pure $ case [ (f1, f2, p) | ((f1, p), i) <- zip resolved [0 :: Int ..]
                            , ((f2, q), j) <- zip resolved [0 ..], i < j, p == q ] of
    [] -> Nothing
    ((f1, f2, p) : _) -> Just ("subgraph: " <> f1 <> " and " <> f2 <> " would both write " <> T.pack p
                               <> "; give them different paths")

-- | The summary line printed last on stdout.
subgraphSummaryLine :: Int -> Int -> FilePath -> Int -> Text
subgraphSummaryLine nodes edges out sourceNodes =
  "Subgraph: " <> tshow nodes <> " nodes, " <> tshow edges <> " edges -> " <> T.pack out
    <> " (" <> T.pack (showFFloat (Just 1) pct "") <> "% of " <> tshow sourceNodes <> " source nodes)"
  where
    pct :: Double
    pct = if sourceNodes == 0 then 0 else 100 * fromIntegral nodes / fromIntegral sourceNodes

-- | Run @graphos subgraph@. @readStdin@ is consulted only for @--seeds -@.
runSubgraph :: Handle -> Handle -> IO Text -> SubgraphArgs -> IO ExitCode
runSubgraph out err readStdin sa = do
  clash <- outputCollision sa
  case clash of
    Just msg -> failWith msg
    Nothing  -> dispatch
  where
    dispatch
      | sgHops sa < 0 = failWith "subgraph: --hops must be >= 0"
      | otherwise = case sgConfig sa of
          Just cfgPath
            | not (null (sgPaths sa)) || isJust (sgSeedsFile sa) ->
                failWith "subgraph: --config (subsystem mode) cannot be combined with --path/--seeds"
            | otherwise -> configMode cfgPath
          Nothing -> do
            pats <- resolveSeedPatterns readStdin sa
            case pats of
              Left e   -> failWith e
              Right [] -> failWith seedlessError
              Right ps -> seedMode ps

    failWith msg = TIO.hPutStrLn err (T.stripEnd msg) >> pure (ExitFailure 1)

    load = do
      TIO.hPutStrLn err ("[graphos] subgraph: loading " <> T.pack (sgGraph sa))
      loadGraphFromFile (sgGraph sa)

    seedMode ps = do
      loaded <- load
      case loaded of
        Left e -> failWith ("Error: " <> e)
        Right lr -> do
          let g  = lrGraph lr
              SeedExtraction seeds sub = extractSeeded ps (sgHops sa) g
          if Set.null seeds
            then failWith ("subgraph: no node's source_file matches "
                           <> T.intercalate ", " (map (\p -> "\"" <> p <> "\"") ps)
                           <> "\n(globs are case-insensitive; * stays within one path segment, ** crosses segments)")
            else do
              TIO.hPutStrLn err ("[graphos] subgraph: " <> tshow (Set.size seeds) <> " seed nodes, "
                                 <> tshow (sgHops sa) <> " hop(s)")
              writeOutputs sub
              TIO.hPutStrLn out (subgraphSummaryLine (Map.size (gNodes sub)) (Map.size (gEdges sub))
                                   (sgOut sa) (Map.size (gNodes g)))
              pure ExitSuccess

    configMode cfgPath = do
      loaded <- load
      case loaded of
        Left e -> failWith ("Error: " <> e)
        Right lr -> do
          raw <- try (BL.readFile cfgPath) :: IO (Either IOException BL.ByteString)
          case raw >>= either (Left . userError') Right . eitherDecode of
            Left e -> failWith ("subgraph: failed to parse config " <> T.pack cfgPath <> ": " <> T.pack (show e))
            Right cfg -> do
              let subCfg = cfg { scMaxHops = sgBoundaryHops sa, scIncludeDerived = not (sgNoDerive sa) }
                  sub = extractSubgraph (toLabeledGraph (lrGraph lr)) subCfg
              ensureDir (sgOut sa)
              exportSubgraphJSON sub (sgOut sa)
              -- GraphML/canvas take the core 'Graph'; rebuild its pair-keyed edge map.
              let asGraph = (lrGraph lr)
                    { gNodes = LG.gNodes sub
                    , gEdges = Map.fromList [ ((edgeSource e, edgeTarget e), e) | e <- Map.elems (LG.gEdges sub) ]
                    , gAdjFwd = LG.gAdjFwd sub
                    , gAdjBack = LG.gAdjBack sub }
              writeExtras asGraph
              TIO.hPutStrLn out (subgraphSummaryLine (Map.size (LG.gNodes sub)) (Map.size (LG.gEdges sub))
                                   (sgOut sa) (Map.size (gNodes (lrGraph lr))))
              pure ExitSuccess

    writeOutputs sub = do
      ensureDir (sgOut sa)
      exportSubgraphJSON (toLabeledGraph sub) (sgOut sa)
      writeExtras sub

    writeExtras sub = do
      if sgGraphML sa
        then do
          let gml = replaceExtension (sgOut sa) ".graphml"
          exportGraphML sub gml
          TIO.hPutStrLn err ("[graphos] subgraph: GraphML written to " <> T.pack gml)
        else pure ()
      case sgCanvas sa of
        Nothing -> pure ()
        Just c -> do
          ensureDir c
          writeCanvas c (subgraphCanvas sub)
          TIO.hPutStrLn err ("[graphos] subgraph: canvas written to " <> T.pack c)

-- ───────────────────────────────────────────────
-- diff
-- ───────────────────────────────────────────────

-- | Run @graphos diff OLD NEW@.
runDiff :: Handle -> Handle -> DiffArgs -> IO ExitCode
runDiff out err da = do
  eOld <- loadGraphFromFile (dfOld da)
  case eOld of
    Left e -> failWith ("diff: cannot load OLD " <> T.pack (dfOld da) <> ": " <> e)
    Right old -> do
      eNew <- loadGraphFromFile (dfNew da)
      case eNew of
        Left e -> failWith ("diff: cannot load NEW " <> T.pack (dfNew da) <> ": " <> e)
        Right new -> do
          let og = lrGraph old
              ng = lrGraph new
              report = (computeDiff (dfScope da) og ng)
                         { drOld = T.pack (dfOld da), drNew = T.pack (dfNew da) }
          if dfJson da
            then TIO.hPutStrLn out (renderDiffJSON report)
            else TIO.hPutStr out (renderDiffMarkdown (dfMaxRows da) report)
          case dfCanvas da of
            Nothing -> pure ()
            Just c -> do
              ensureDir c
              writeCanvas c (diffCanvas og ng (fileStatuses og ng report))
              TIO.hPutStrLn err ("[graphos] diff: canvas written to " <> T.pack c)
          pure ExitSuccess
  where
    failWith msg = TIO.hPutStrLn err msg >> pure (ExitFailure 1)

-- ───────────────────────────────────────────────
-- helpers
-- ───────────────────────────────────────────────

ensureDir :: FilePath -> IO ()
ensureDir = createDirectoryIfMissing True . takeDirectory

userError' :: String -> IOException
userError' = userError

tshow :: Show a => a -> Text
tshow = T.pack . show
