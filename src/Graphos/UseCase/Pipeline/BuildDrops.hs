{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Reporting of the edges Stage 3 Build drops for an unknown endpoint
-- (build-drop-diagnostics): the summary line, a breakdown by relation and
-- missing end, one DEBUG line per dropped edge, and @cache/build-drops.jsonl@.
module Graphos.UseCase.Pipeline.BuildDrops
  ( BuildDropReport(..)
  , buildDropReport
  , reportBuildDrops
  , buildDropsPath
  , majorityDropped
  ) where

import Control.Exception (SomeException, catch)
import Control.Monad (when)
import Data.Aeson (encode)
import qualified Data.ByteString.Lazy.Char8 as BSL8
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (doesFileExist, removeFile)
import System.FilePath ((</>))

import Graphos.Domain.Types (EdgeId(..), relationToText)
import Graphos.Infrastructure.FileSystem.AtomicWrite (withAtomicHandle)
import Graphos.UseCase.Build (DroppedEdge(..), MissingEnd(..), dropBreakdown, missingEndText)
import Graphos.UseCase.Port.LoggingPort (LoggingPort(..))

-- | The log lines of one Build, before they are sent to a logging port.
data BuildDropReport = BuildDropReport
  { bdrWarn    :: !Bool
    -- ^ More than half of the edges handed to Build were dropped (D4): the
    -- summary and breakdown are logged at WARN rather than INFO.
  , bdrSummary :: ![Text]
    -- ^ The @Build drops:@ line followed by the breakdown rows.
  , bdrDebug   :: ![Text]
    -- ^ One line per dropped edge, logged at DEBUG (@--verbose@).
  } deriving (Eq, Show)

-- | WARN threshold (D4): strictly more than one half of the edges handed to
-- Build. A constant, not an option.
majorityDropped :: Int -> Int -> Bool
majorityDropped handed dropped = handed > 0 && 2 * dropped > handed

-- | The report for a Build that was handed @handed@ edges, collapsed
-- @duplicates@ (source,target) keys and dropped @drops@.
buildDropReport :: Int -> Int -> [DroppedEdge] -> BuildDropReport
buildDropReport handed duplicates drops =
  BuildDropReport
    { bdrWarn    = majorityDropped handed n
    , bdrSummary = summary : map row (dropBreakdown drops)
    , bdrDebug   = map debugLine drops
    }
  where
    n = length drops
    summary = T.pack $
      "  Build drops: " ++ show n ++ " edges with unknown endpoints"
        ++ (if handed > 0 then " (of " ++ show handed ++ " handed to Build)" else "")
        ++ ", " ++ show duplicates ++ " collapsed duplicate (source,target) keys"
    row (rel, m, c, EdgeId ex) =
      "    " <> relationToText rel <> " / " <> missingEndText m <> " missing: "
        <> T.pack (show c) <> " (e.g. " <> ex <> ")"
    debugLine d =
      let EdgeId i = deId d
      in "  Dropped edge " <> i <> ": " <> relationToText (deRelation d)
           <> " " <> deSource d <> " -> " <> deTarget d
           <> " (" <> missingLabel (deMissing d) <> " missing; from " <> deSourceFile d <> ")"
    missingLabel = \case
      MissingBoth -> "source and target"
      m           -> missingEndText m

-- | Path of the JSONL record under an output directory.
buildDropsPath :: FilePath -> FilePath
buildDropsPath outDir = outDir </> "cache" </> "build-drops.jsonl"

-- | Log the report of one Build and write (or remove) @cache/build-drops.jsonl@
-- under @outDir@. The file is written through the atomic writer, one JSON
-- object per line, replacing any previous file; when nothing was dropped the
-- previous file is removed so the file always follows the last build.
reportBuildDrops :: LoggingPort -> FilePath -> Int -> Int -> [DroppedEdge] -> IO ()
reportBuildDrops lp outDir handed duplicates drops = do
  let rep = buildDropReport handed duplicates drops
      logAt = if bdrWarn rep then lpLogWarn lp else lpLogInfo lp
  mapM_ logAt (bdrSummary rep)
  mapM_ (lpLogDebug lp) (bdrDebug rep)
  let path = buildDropsPath outDir
  if null drops
    then do
      exists <- doesFileExist path
      when exists $
        removeFile path `catch` \(e :: SomeException) ->
          lpLogWarn lp (T.pack ("  Could not remove " ++ path ++ ": " ++ show e))
    else
      (withAtomicHandle path $ \h -> mapM_ (BSL8.hPutStrLn h . encode) drops)
        `catch` \(e :: SomeException) ->
          lpLogWarn lp (T.pack ("  Could not write " ++ path ++ ": " ++ show e))
