-- | Change listing for @graphos view changes@ (openspec change
-- @openspec-view@, capability @openspec-change-list@).
--
-- Task counting comes from the base reader package @openspec-view@
-- ('OpenSpecView.ChangeList'). The @lastModified@ timestamp is recomputed
-- here ('lastModifiedOf'): the base package pads the millisecond field on
-- the wrong side (32 ms prints as @.320@), which also skews the ordering.
-- This module adds the @archived@ status (changes under @<root>/archive/@),
-- the status filter, and the text and JSON renderings, all in the shape of
-- @openspec list --json@.
module Graphos.UseCase.OpenSpecView.Changes
  ( ChangeStatus(..)
  , allChangeStatuses
  , changeStatusName
  , parseChangeStatus
  , ChangeRow(..)
  , changeRowFromInfo
  , sortChangeRows
  , listChanges
  , filterByStatus
  , selectStatuses
  , renderChangeRows
  , changeRowsJSON
  , parseLastModified
  , formatLastModified
  , lastModifiedOf
  ) where

import Data.Aeson (Value, object, (.=))
import Data.List (intercalate, nub, sortBy)
import Data.Maybe (fromMaybe)
import Data.Ord (Down(..), comparing)
import Control.Monad (forM)
import Data.Time (UTCTime, defaultTimeLocale, formatTime, parseTimeM)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import System.Directory (doesDirectoryExist, getModificationTime, listDirectory)
import System.FilePath ((</>))

import OpenSpecView.ChangeList (ChangeInfo(..), readAllChangeInfos)

import Graphos.UseCase.OpenSpecView.Common (lpad, rpad)

-- | Lifecycle status of a change.
data ChangeStatus
  = InProgress  -- ^ some tasks are still open
  | Complete    -- ^ every task is checked
  | Archived    -- ^ moved under @archive/@
  | NoTasks     -- ^ no task checkbox at all
  deriving (Eq, Ord, Show, Enum, Bounded)

allChangeStatuses :: [ChangeStatus]
allChangeStatuses = [minBound .. maxBound]

-- | The wire name, identical to the @status@ field of @openspec list --json@.
changeStatusName :: ChangeStatus -> String
changeStatusName = \case
  InProgress -> "in-progress"
  Complete   -> "complete"
  Archived   -> "archived"
  NoTasks    -> "no-tasks"

parseChangeStatus :: String -> Either String ChangeStatus
parseChangeStatus s =
  case [st | st <- allChangeStatuses, changeStatusName st == s] of
    (st : _) -> Right st
    [] -> Left ("unknown status '" ++ s ++ "' (expected one of: "
                ++ intercalate ", " (map changeStatusName allChangeStatuses) ++ ")")

-- | One change in the listing.
data ChangeRow = ChangeRow
  { crName         :: String
  , crStatus       :: ChangeStatus
  , crCompleted    :: Int
  , crTotal        :: Int
  , crLastModified :: Maybe String  -- ^ ISO 8601, millisecond precision, UTC
  , crPath         :: FilePath      -- ^ the change directory
  } deriving (Eq, Show)

-- | Lift a base-package 'ChangeInfo' read from @dir@.
changeRowFromInfo :: FilePath -> ChangeInfo -> ChangeRow
changeRowFromInfo dir ci = ChangeRow
  { crName         = changeName ci
  , crStatus       = fromBaseStatus (changeStatus ci)
  , crCompleted    = changeCompleted ci
  , crTotal        = changeTotal ci
  , crLastModified = changeLastModified ci
  , crPath         = dir </> changeName ci
  }
  where
    fromBaseStatus = \case
      "complete" -> Complete
      "no-tasks" -> NoTasks
      _          -> InProgress

-- | Most recently modified first; ties broken by name, as @openspec list@ does.
-- A change without any file (no @lastModified@) comes last.
sortChangeRows :: [ChangeRow] -> [ChangeRow]
sortChangeRows = sortBy (comparing (recency . crLastModified) <> comparing crName)
  where
    recency :: Maybe String -> (Bool, Down String)
    recency = maybe (True, Down "") (\t -> (False, Down t))

-- | Read every change under @root@; with @withArchive@ also every change under
-- @root/archive@, reported with status 'Archived'. A missing root is an error.
listChanges :: Bool -> FilePath -> IO (Either String [ChangeRow])
listChanges withArchive root = do
  rootExists <- doesDirectoryExist root
  if not rootExists
    then pure (Left ("changes root not found: " ++ root))
    else do
      active <- readRows root
      archived <- if withArchive then readArchived else pure []
      pure (Right (sortChangeRows (active ++ archived)))
  where
    archiveDir = root </> "archive"
    readRows dir = do
      infos <- readAllChangeInfos dir
      forM infos $ \ci -> do
        let row = changeRowFromInfo dir ci
        stamp <- lastModifiedOf (crPath row)
        pure row { crLastModified = stamp }
    readArchived = do
      exists <- doesDirectoryExist archiveDir
      if not exists
        then pure []
        else map (\r -> r { crStatus = Archived }) <$> readRows archiveDir

-- | Keep rows whose status is one of the given ones; an empty filter keeps all.
filterByStatus :: [ChangeStatus] -> [ChangeRow] -> [ChangeRow]
filterByStatus [] = id
filterByStatus sts = filter ((`elem` sts) . crStatus)

-- | The statuses to keep and whether to read the archive, from the
-- @--status@ filter and the @--archived@ switch. @--archived@ is additive: it
-- adds the archived changes to whatever the filter keeps.
selectStatuses :: [ChangeStatus] -> Bool -> ([ChangeStatus], Bool)
selectStatuses statuses withArchive =
  ( if withArchive && not (null statuses) then nub (statuses ++ [Archived]) else statuses
  , withArchive || Archived `elem` statuses )

-- | The latest modification time of any file under a directory (recursive),
-- formatted by 'formatLastModified'; Nothing for a directory without files.
lastModifiedOf :: FilePath -> IO (Maybe String)
lastModifiedOf dir = do
  stamps <- mtimes dir
  pure (if null stamps then Nothing else Just (formatLastModified (maximum stamps)))
  where
    mtimes d = do
      entries <- listDirectory d
      concat <$> forM entries (\e -> do
        let p = d </> e
        isDir <- doesDirectoryExist p
        if isDir then mtimes p else (: []) <$> getModificationTime p)

-- | ISO 8601 UTC with milliseconds, as @openspec list --json@ prints it
-- (Node rounds a file's mtime to the nearest millisecond):
-- @2026-12-11T22:51:40.032Z@.
formatLastModified :: UTCTime -> String
formatLastModified t =
  formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S" rounded ++ "." ++ lpad0 (show (totalMs `mod` 1000)) ++ "Z"
  where
    totalMs = round (utcTimeToPOSIXSeconds t * 1000) :: Integer
    rounded = posixSecondsToUTCTime (fromIntegral totalMs / 1000)
    lpad0 s = replicate (3 - length s) '0' ++ s

-- | Parse a 'crLastModified' value.
parseLastModified :: String -> Maybe UTCTime
parseLastModified = parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ"

-- | Plain-text table: name, status, completed/total tasks, last modified.
renderChangeRows :: [ChangeRow] -> String
renderChangeRows rows =
  unlines $
    [ "OpenSpec Changes (" ++ show (length rows) ++ ")"
    , "----------------"
    , ""
    ]
    ++ body
  where
    nameW = maximum (length ("NAME" :: String) : map (length . crName) rows)
    statusW = maximum (length ("STATUS" :: String) : map (length . changeStatusName . crStatus) rows)
    tally r = show (crCompleted r) ++ "/" ++ show (crTotal r)
    tallyW = maximum (length ("TASKS" :: String) : map (length . tally) rows)
    line :: String -> String -> String -> String -> String
    line n s t m = trimR (rpad nameW n ++ "  " ++ rpad statusW s ++ "  " ++ lpad tallyW t ++ "  " ++ m)
    trimR = reverse . dropWhile (== ' ') . reverse
    body
      | null rows = ["No changes match."]
      | otherwise =
          line "NAME" "STATUS" "TASKS" "LAST MODIFIED"
            : [ line (crName r) (changeStatusName (crStatus r)) (tally r) (fromMaybe "-" (crLastModified r))
              | r <- rows ]

-- | JSON in the shape of @openspec list --json@:
-- @{"changes":[{"name","completedTasks","totalTasks","lastModified","status"}]}@.
changeRowsJSON :: [ChangeRow] -> Value
changeRowsJSON rows = object ["changes" .= map rowJSON rows]
  where
    rowJSON r = object
      [ "name"           .= crName r
      , "completedTasks" .= crCompleted r
      , "totalTasks"     .= crTotal r
      , "lastModified"   .= crLastModified r
      , "status"         .= changeStatusName (crStatus r)
      ]
