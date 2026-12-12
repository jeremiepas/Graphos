-- | State dashboard for @graphos view dashboard@ (openspec change
-- @openspec-view@, capability @openspec-state-dashboard@).
--
-- Aggregates the active changes (their task counts from
-- "Graphos.UseCase.OpenSpecView.Changes" and their artifact statuses from
-- "Graphos.UseCase.OpenSpecView.Artifacts") plus the number of archived
-- changes, and lists risks. The aggregation is pure: the current time and
-- the staleness threshold are parameters.
module Graphos.UseCase.OpenSpecView.Dashboard
  ( RiskKind(..)
  , riskKindName
  , Risk(..)
  , DashboardRow(..)
  , Dashboard(..)
  , defaultStaleDays
  , behindThresholdPct
  , buildDashboard
  , changeRisks
  , readDashboard
  , renderDashboard
  ) where

import Control.Monad (filterM, forM)
import Data.List (intercalate, sortOn)
import Data.Maybe (fromMaybe)
import Data.Time (UTCTime, diffUTCTime, nominalDay)
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath ((</>))

import Graphos.UseCase.OpenSpecView.Artifacts
import Graphos.UseCase.OpenSpecView.Changes
import Graphos.UseCase.OpenSpecView.Common (lpad, rpad, trimEnd)

data RiskKind
  = TasksWithoutArtifacts  -- ^ tasks defined, but no proposal, design or spec
  | ArtifactsWithoutTasks  -- ^ proposal, design or specs, but no task
  | StaleChange            -- ^ not modified for the staleness threshold
  | MissingArtifacts       -- ^ at least one pending artifact
  | BehindSchedule         -- ^ in progress with under 'behindThresholdPct' of tasks done
  deriving (Eq, Ord, Show, Enum, Bounded)

riskKindName :: RiskKind -> String
riskKindName = \case
  TasksWithoutArtifacts -> "tasks-without-artifacts"
  ArtifactsWithoutTasks -> "artifacts-without-tasks"
  StaleChange           -> "stale"
  MissingArtifacts      -> "missing-artifacts"
  BehindSchedule        -> "behind"

data Risk = Risk
  { riskChange :: String
  , riskKind   :: RiskKind
  , riskDetail :: String
  } deriving (Eq, Show)

data DashboardRow = DashboardRow
  { drChange    :: ChangeRow
  , drArtifacts :: ArtifactView
  } deriving (Eq, Show)

data Dashboard = Dashboard
  { dbRows              :: [DashboardRow]  -- ^ active changes, by name
  , dbStatusCounts      :: [(ChangeStatus, Int)]
  , dbSpecs             :: Int             -- ^ delta specs present across active changes
  , dbTasksDone         :: Int
  , dbTasksTotal        :: Int
  , dbArtifactsComplete :: Int             -- ^ changes with no pending artifact
  , dbArtifactsPending  :: Int             -- ^ changes with a pending artifact
  , dbRisks             :: [Risk]
  , dbStaleDays         :: Int
  } deriving (Eq, Show)

defaultStaleDays :: Int
defaultStaleDays = 30

-- | Completion percentage under which an in-progress change is behind (the
-- threshold of the base package's @isAtRisk@).
behindThresholdPct :: Double
behindThresholdPct = 10

-- | Aggregate active rows and the archived-change count.
buildDashboard :: UTCTime -> Int -> [DashboardRow] -> Int -> Dashboard
buildDashboard now staleDays rows archivedCount = Dashboard
  { dbRows = ordered
  , dbStatusCounts = [ (st, countStatus st) | st <- allChangeStatuses ]
  , dbSpecs = length [ () | r <- rows, e <- specEntries (drArtifacts r), aeStatus e == ArtifactDone ]
  , dbTasksDone = sum (map (crCompleted . drChange) rows)
  , dbTasksTotal = sum (map (crTotal . drChange) rows)
  , dbArtifactsComplete = length complete
  , dbArtifactsPending = length rows - length complete
  , dbRisks = concatMap (changeRisks now staleDays) ordered
  , dbStaleDays = staleDays
  }
  where
    ordered = sortOn (crName . drChange) rows
    countStatus Archived = archivedCount
    countStatus st = length [ () | r <- rows, crStatus (drChange r) == st ]
    complete = [ r | r <- rows, null (pendingArtifacts (drArtifacts r)) ]

-- | The risks of one change.
changeRisks :: UTCTime -> Int -> DashboardRow -> [Risk]
changeRisks now staleDays (DashboardRow c v) =
  concat
    [ [ Risk name TasksWithoutArtifacts (show (crTotal c) ++ " task(s), but no proposal, design or spec")
      | crTotal c > 0, not anyArtifact ]
    , [ Risk name ArtifactsWithoutTasks "artifacts exist, but tasks.md defines no task"
      | anyArtifact, crTotal c == 0 ]
    , [ Risk name StaleChange ("last modified " ++ show age ++ " day(s) ago")
      | Just age <- [ageDays], age >= staleDays ]
    , [ Risk name MissingArtifacts ("pending: " ++ intercalate ", " (map artifactLabel pending))
      | not (null pending) ]
    , [ Risk name BehindSchedule (show (crCompleted c) ++ "/" ++ show (crTotal c) ++ " tasks done")
      | crStatus c == InProgress, pct < behindThresholdPct ]
    ]
  where
    name = crName c
    pending = pendingArtifacts v
    anyArtifact = or [ aeStatus e == ArtifactDone | e <- avEntries v, aeKind e /= KindTasks ]
    ageDays = do
      t <- crLastModified c >>= parseLastModified
      pure (floor (diffUTCTime now t / nominalDay) :: Int)
    pct :: Double
    pct = if crTotal c <= 0 then 0 else 100 * fromIntegral (crCompleted c) / fromIntegral (crTotal c)

-- | Read the active changes under a changes root, their artifacts and the
-- archived-change count.
readDashboard :: UTCTime -> Int -> FilePath -> IO (Either String Dashboard)
readDashboard now staleDays root = do
  listed <- listChanges False root
  case listed of
    Left err -> pure (Left err)
    Right changes -> do
      rows <- forM changes $ \c -> DashboardRow c <$> readArtifactView (crPath c)
      let archive = root </> "archive"
      hasArchive <- doesDirectoryExist archive
      archived <- if hasArchive
                    then length <$> (listDirectory archive >>= filterM (doesDirectoryExist . (archive </>)))
                    else pure 0
      pure (Right (buildDashboard now staleDays rows archived))

renderDashboard :: Dashboard -> String
renderDashboard d = unlines $
  [ "OpenSpec State Dashboard"
  , "========================"
  , ""
  , "Summary"
  , "-------"
  , "Changes: " ++ show activeCount ++ " active, " ++ show (statusCount Archived) ++ " archived"
  ]
  ++ [ "  " ++ rpad 13 (changeStatusName st ++ ":") ++ show (statusCount st) | st <- allChangeStatuses ]
  ++
  [ "Specs: " ++ show (dbSpecs d)
  , "Tasks: " ++ show (dbTasksDone d) ++ " / " ++ show (dbTasksTotal d) ++ " completed"
  , "Artifacts: " ++ show (dbArtifactsComplete d) ++ " change(s) complete, "
      ++ show (dbArtifactsPending d) ++ " with pending artifacts"
  , ""
  , "Per-change progress"
  , "-------------------"
  , "Artifacts: P proposal, S specs done/expected, D design, T tasks;"
  , "  '!' pending, '-' not applicable."
  , ""
  ]
  ++ table
  ++ [ ""
     , "Risks"
     , "-----"
     ]
  ++ (if null (dbRisks d)
        then ["No risks identified."]
        else [ "[!] " ++ riskChange r ++ "  " ++ riskKindName (riskKind r) ++ ": " ++ riskDetail r
             | r <- dbRisks d ])
  ++ [ "", "(stale threshold: " ++ show (dbStaleDays d) ++ " days)" ]
  where
    statusCount st = fromMaybe 0 (lookup st (dbStatusCounts d))
    activeCount = length (dbRows d)
    rows = dbRows d
    nameW = maximum (length ("NAME" :: String) : map (length . crName . drChange) rows)
    statusW = maximum (length ("STATUS" :: String) : map (length . changeStatusName . crStatus . drChange) rows)
    tally c = show (crCompleted c) ++ "/" ++ show (crTotal c)
    tallyW = maximum (length ("TASKS" :: String) : map (length . tally . drChange) rows)
    artW = maximum (length ("ARTIFACTS" :: String) : map (length . artifactsCell . drArtifacts) rows)
    line :: String -> String -> String -> String -> String -> String
    line a b c' e f = trimEnd (rpad nameW a ++ "  " ++ rpad statusW b ++ "  " ++ lpad tallyW c'
                               ++ "  " ++ rpad artW e ++ "  " ++ f)
    table
      | null rows = ["No active change."]
      | otherwise =
          line "NAME" "STATUS" "TASKS" "ARTIFACTS" "LAST MODIFIED"
            : [ line (crName c) (changeStatusName (crStatus c)) (tally c)
                     (artifactsCell (drArtifacts r)) (fromMaybe "-" (crLastModified c))
              | r <- rows, let c = drChange r ]

-- | Compact artifact cell, e.g. @P S2/2 D- T@ or @P! S0/1 D T!@.
artifactsCell :: ArtifactView -> String
artifactsCell v = unwords [cell "P" KindProposal, specsCell, cell "D" KindDesign, cell "T" KindTasks]
  where
    entries = avEntries v
    cell letter k = case [ aeStatus e | e <- entries, aeKind e == k ] of
      (ArtifactDone : _)          -> letter
      (ArtifactNotApplicable : _) -> letter ++ "-"
      _                           -> letter ++ "!"
    specs = specEntries v
    specsCell
      | null specs = "S-"
      | otherwise = "S" ++ show (length [ () | e <- specs, aeStatus e == ArtifactDone ])
                    ++ "/" ++ show (length specs)
