-- | Spec diff for @graphos view diff@ (openspec change @openspec-view@,
-- capability @openspec-spec-diff@).
--
-- A delta spec is read the way @openspec archive@ applies it: requirements
-- under @## ADDED Requirements@, @## MODIFIED Requirements@,
-- @## REMOVED Requirements@ and @## RENAMED Requirements@ are operations on
-- the main spec; a main requirement the delta does not mention is unchanged.
-- A delta without any operation section is compared as a full replacement of
-- the main spec, and every main requirement it lacks is reported as silently
-- dropped.
--
-- Requirement ids are the position in the main spec (@R1@, @R2@, ...); a
-- requirement new to the main spec gets the id it will take once appended.
-- Each report carries a validation list of structural mismatches.
module Graphos.UseCase.OpenSpecView.SpecDiff
  ( Requirement(..)
  , DeltaOp(..)
  , DeltaSpec(..)
  , parseRequirements
  , parseDeltaSpec
  , DiffKind(..)
  , diffKindName
  , DiffEntry(..)
  , SpecDiffReport(..)
  , diffSpec
  , lineDiff
  , diffSpecFiles
  , diffChangeSpecs
  , renderSpecDiffReport
  , renderSpecDiffReports
  ) where

import Control.Monad (filterM, forM)
import Data.Array (Array, listArray, (!), array)
import Data.Char (isSpace, toLower)
import Data.List (isPrefixOf, nub, sort, (\\))
import Data.Maybe (fromMaybe, isNothing)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>), takeDirectory, takeFileName)

import Graphos.UseCase.OpenSpecView.Common

-- | One @### Requirement:@ block.
data Requirement = Requirement
  { reqName      :: String
  , reqLines     :: [String]  -- ^ the block, heading included, blank edges trimmed
  , reqScenarios :: Int       -- ^ number of @#### Scenario:@ headings
  , reqSection   :: String    -- ^ the enclosing level-2 heading ("" when none)
  } deriving (Eq, Show)

data DeltaOp = OpAdded | OpModified | OpRemoved | OpRenamed
  deriving (Eq, Show, Enum, Bounded)

data DeltaSpec = DeltaSpec
  { dsHasOps   :: Bool                    -- ^ any operation section present
  , dsOps      :: [(DeltaOp, Requirement)]
  , dsRenames  :: [(String, String)]      -- ^ (from, to)
  , dsLoose    :: [Requirement]           -- ^ requirements outside any operation section
  } deriving (Eq, Show)

-- | Every requirement block of a spec, in document order.
parseRequirements :: String -> [Requirement]
parseRequirements content = go "" (classifyLines (lines content))
  where
    go _ [] = []
    go sec ((l, mh) : rest) = case mh of
      Just h
        | headingLevel h <= 2 -> go (headingText h) rest
        | headingLevel h == 3, Just name <- requirementName (headingText h) ->
            let (body, rest') = break endsBlock rest
                block = trimBlankLines (map (trimEnd . fst) ((l, mh) : body))
                scenarios = length [ () | (_, Just h') <- body, headingLevel h' == 4
                                        , "scenario" `isPrefixOf` map toLower (headingText h') ]
            in Requirement name block scenarios sec : go sec rest'
      _ -> go sec rest
    endsBlock (_, mh) = maybe False ((<= 3) . headingLevel) mh

requirementName :: String -> Maybe String
requirementName t =
  let s = dropWhile isSpace t
  in if "requirement:" `isPrefixOf` map toLower s
       then Just (trim (drop (length ("requirement:" :: String)) s))
       else Nothing

opOfSection :: String -> Maybe DeltaOp
opOfSection sec = case words (map toLower sec) of
  ["added", "requirements"]    -> Just OpAdded
  ["modified", "requirements"] -> Just OpModified
  ["removed", "requirements"]  -> Just OpRemoved
  ["renamed", "requirements"]  -> Just OpRenamed
  _ -> Nothing

-- | Parse a delta spec into its operations.
parseDeltaSpec :: String -> DeltaSpec
parseDeltaSpec content = DeltaSpec
  { dsHasOps  = any (\(_, mh) -> maybe False isOpHeading mh) classified
  , dsOps     = [ (op, r) | r <- reqs, Just op <- [opOfSection (reqSection r)], op /= OpRenamed ]
  , dsRenames = renames
  , dsLoose   = [ r | r <- reqs, isNothing (opOfSection (reqSection r)) ]
  }
  where
    classified = classifyLines (lines content)
    isOpHeading h = headingLevel h == 2 && opOfSection (headingText h) /= Nothing
    reqs = parseRequirements content
    renames = pairUp (renameLines False classified)
    -- FROM:/TO: lines of the RENAMED section, in order
    renameLines _ [] = []
    renameLines inRen ((l, mh) : rest) = case mh of
      Just h | headingLevel h <= 2 -> renameLines (opOfSection (headingText h) == Just OpRenamed) rest
      _ | inRen, Just m <- renameMarker l -> m : renameLines inRen rest
        | otherwise -> renameLines inRen rest
    renameMarker l =
      let s = dropWhile (\c -> isSpace c || c `elem` ("-*" :: String)) l
          low = map toLower s
          value k = requirementName (filter (`notElem` ("`#" :: String)) (drop (length k) s))
      in if "from:" `isPrefixOf` low then fmap Left (value ("from:" :: String))
         else if "to:" `isPrefixOf` low then fmap Right (value ("to:" :: String))
         else Nothing
    pairUp (Left a : Right b : rest) = (a, b) : pairUp rest
    pairUp (_ : rest) = pairUp rest
    pairUp [] = []

data DiffKind = DiffAdded | DiffModified | DiffRemoved
  deriving (Eq, Show, Enum, Bounded)

diffKindName :: DiffKind -> String
diffKindName = \case
  DiffAdded    -> "added"
  DiffModified -> "modified"
  DiffRemoved  -> "removed"

data DiffEntry = DiffEntry
  { deId      :: String    -- ^ requirement id, e.g. @R3@
  , deKind    :: DiffKind
  , deName    :: String
  , deContent :: [String]  -- ^ full text (added), line diff (modified), removed text (removed)
  } deriving (Eq, Show)

data SpecDiffReport = SpecDiffReport
  { sdName     :: String
  , sdDelta    :: FilePath
  , sdMain     :: Maybe FilePath  -- ^ Nothing: no main spec (a new capability)
  , sdEntries  :: [DiffEntry]
  , sdIssues   :: [String]        -- ^ structural mismatches
  } deriving (Eq, Show)

-- | Diff a delta spec against its main spec (Nothing: the capability is new).
diffSpec :: String -> Maybe String -> ([DiffEntry], [String])
diffSpec deltaText mMainText
  | dsHasOps delta = opDiff
  | otherwise = fullDiff
  where
    delta = parseDeltaSpec deltaText
    mainReqs = maybe [] parseRequirements mMainText
    hasMain = mMainText /= Nothing
    mainIndexed = zip [ "R" ++ show i | i <- [1 :: Int ..] ] mainReqs
    newIds = [ "R" ++ show i | i <- [length mainReqs + 1 ..] ]
    key = normalizeName

    -- main requirements after the RENAMED operations, keyed by name
    renameMap = [ (key a, b) | (a, b) <- dsRenames delta ]
    renamedName r = fromMaybe (reqName r) (lookup (key (reqName r)) renameMap)
    mainByName = [ (key (renamedName r), (rid, r)) | (rid, r) <- mainIndexed ]
    findMain n = lookup (key n) mainByName

    deltaNames = map (reqName . snd) (dsOps delta) ++ map reqName (dsLoose delta)
    duplicates = nub (deltaNamesNorm \\ nub deltaNamesNorm)
    deltaNamesNorm = map key deltaNames
    duplicateIssues = [ "requirement '" ++ n ++ "' appears more than once in the delta"
                      | n <- nub deltaNames, key n `elem` duplicates ]
    noScenario r = "requirement '" ++ reqName r ++ "' has no #### Scenario block"
    emptyIssue = [ "the delta spec has no requirement" | null deltaNames && null (dsRenames delta) ]

    opDiff =
      let (entries, issues) = walk newIds (dsOps delta)
          renameEntries = map renameEntry (dsRenames delta)
          looseIssues = [ "requirement '" ++ reqName r ++ "' sits outside an ADDED/MODIFIED/REMOVED section"
                          ++ (if null (reqSection r) then "" else " (under '" ++ reqSection r ++ "')")
                        | r <- dsLoose delta ]
      in ( map fst renameEntries ++ entries
         , emptyIssue ++ concatMap snd renameEntries ++ issues ++ looseIssues ++ duplicateIssues )

    renameEntry (from, to) =
      let content = ["renamed from '" ++ from ++ "'"]
      in case lookup (key from) [ (key (reqName r), rid) | (rid, r) <- mainIndexed ] of
           Just rid -> (DiffEntry rid DiffModified to content, [])
           Nothing -> (DiffEntry "R?" DiffModified to content,
                       ["RENAMED requirement '" ++ from ++ "' has no counterpart in the " ++ mainWord])

    walk _ [] = ([], [])
    walk ids ((op, r) : rest) =
      let (entry, issues, ids') = one ids op r
          (es, iss) = walk ids' rest
      in (maybe es (: es) entry, issues ++ iss)

    one ids op r = case op of
      OpAdded -> case findMain (reqName r) of
        Just (rid, _) ->
          ( Just (DiffEntry rid DiffAdded (reqName r) (reqLines r)), scen ++
            ["ADDED requirement '" ++ reqName r ++ "' already exists in the main spec (" ++ rid ++ "); use MODIFIED"], ids )
        Nothing -> fresh ids DiffAdded r (reqLines r) scen
      OpModified -> case findMain (reqName r) of
        Just (rid, m)
          | normBlock (reqLines m) == normBlock (reqLines r) ->
              (Nothing, scen ++ ["MODIFIED requirement '" ++ reqName r ++ "' is identical to the main spec (" ++ rid ++ ")"], ids)
          | otherwise -> (Just (DiffEntry rid DiffModified (reqName r) (lineDiff (reqLines m) (reqLines r))), scen, ids)
        Nothing -> fresh ids DiffModified r (map ("+ " ++) (reqLines r))
                     (scen ++ ["MODIFIED requirement '" ++ reqName r ++ "' has no counterpart in the "
                               ++ mainWord])
      OpRemoved -> case findMain (reqName r) of
        Just (rid, m) -> (Just (DiffEntry rid DiffRemoved (reqName r) (reqLines m)), [], ids)
        Nothing -> (Just (DiffEntry "R?" DiffRemoved (reqName r) (reqLines r)),
                    ["REMOVED requirement '" ++ reqName r ++ "' has no counterpart in the " ++ mainWord], ids)
      OpRenamed -> (Nothing, [], ids)
      where
        scen = [ noScenario r | reqScenarios r == 0 ]

    mainWord = if hasMain then "main spec" else "main spec (there is no main spec)"

    fresh ids kind r content issues = case ids of
      (i : is) -> (Just (DiffEntry i kind (reqName r) content), issues, is)
      []       -> (Just (DiffEntry "R?" kind (reqName r) content), issues, [])

    fullDiff =
      let deltaReqs = dsLoose delta
          step (ids, acc, iss) r = case findMain (reqName r) of
            Nothing -> case fresh ids DiffAdded r (reqLines r) [] of
              (e, _, ids') -> (ids', acc ++ maybe [] pure e, iss ++ [ noScenario r | reqScenarios r == 0 ])
            Just (rid, m)
              | normBlock (reqLines m) == normBlock (reqLines r) -> (ids, acc, iss)
              | otherwise -> (ids, acc ++ [DiffEntry rid DiffModified (reqName r) (lineDiff (reqLines m) (reqLines r))], iss)
          (_, entries, scenIssues) = foldl step (newIds, [], []) deltaReqs
          inDelta = map (key . reqName) deltaReqs
          dropped = [ (rid, m) | (rid, m) <- mainIndexed, key (reqName m) `notElem` inDelta ]
          removedEntries = [ DiffEntry rid DiffRemoved (reqName m) (reqLines m) | (rid, m) <- dropped ]
          droppedIssues = [ "requirement '" ++ reqName m ++ "' (" ++ rid
                            ++ ") is missing from the delta without a REMOVED entry (silently dropped)"
                          | (rid, m) <- dropped ]
      in ( entries ++ removedEntries
         , emptyIssue
           ++ [ "the delta has no ADDED/MODIFIED/REMOVED/RENAMED section; compared as a full replacement" ]
           ++ scenIssues ++ droppedIssues ++ duplicateIssues )

normBlock :: [String] -> [String]
normBlock = map (unwords . words) . filter (not . isBlank)

-- | Line diff (longest common subsequence): unchanged lines are prefixed with
-- two spaces, removed ones with @- @ and added ones with @+ @. Above
-- 250,000 line pairs it falls back to "all removed, then all added".
lineDiff :: [String] -> [String] -> [String]
lineDiff old new
  | n * m > 250000 = map ("- " ++) old ++ map ("+ " ++) new
  | otherwise = walk 0 0
  where
    n = length old
    m = length new
    xa = listArray (0, n - 1) old :: Array Int String
    ya = listArray (0, m - 1) new :: Array Int String
    table :: Array (Int, Int) Int
    table = array ((0, 0), (n, m)) [ ((i, j), cell i j) | i <- [0 .. n], j <- [0 .. m] ]
    cell i j
      | i == n || j == m = 0
      | same i j = 1 + table ! (i + 1, j + 1)
      | otherwise = max (table ! (i + 1, j)) (table ! (i, j + 1))
    same i j = trimEnd (xa ! i) == trimEnd (ya ! j)
    walk i j
      | i == n = [ "+ " ++ ya ! k | k <- [j .. m - 1] ]
      | j == m = [ "- " ++ xa ! k | k <- [i .. n - 1] ]
      | same i j = ("  " ++ ya ! j) : walk (i + 1) (j + 1)
      | table ! (i + 1, j) >= table ! (i, j + 1) = ("- " ++ xa ! i) : walk (i + 1) j
      | otherwise = ("+ " ++ ya ! j) : walk i (j + 1)

-- | The capability name of a spec path: its directory for @.../<cap>/spec.md@.
specNameOf :: FilePath -> String
specNameOf p
  | takeFileName p == "spec.md", not (null dir) = takeFileName dir
  | otherwise = takeFileName p
  where dir = takeDirectory p

-- | Diff two spec files. Both must exist.
diffSpecFiles :: FilePath -> FilePath -> IO (Either String SpecDiffReport)
diffSpecFiles deltaPath mainPath = do
  mDelta <- readUtf8FileIfExists deltaPath
  mMain <- readUtf8FileIfExists mainPath
  pure $ case (mDelta, mMain) of
    (Nothing, _) -> Left ("spec file not found: " ++ deltaPath)
    (_, Nothing) -> Left ("spec file not found: " ++ mainPath)
    (Just d, Just m) ->
      let (es, is) = diffSpec d (Just m)
      in Right (SpecDiffReport (specNameOf deltaPath) deltaPath (Just mainPath) es is)

-- | Diff every delta spec of a change (@<change>/specs/<cap>/spec.md@)
-- against @<specsRoot>/<cap>/spec.md@; a missing main spec is a new
-- capability. A change without delta specs yields no report.
diffChangeSpecs :: FilePath -> FilePath -> IO (Either String [SpecDiffReport])
diffChangeSpecs specsRoot changeDir = do
  isDir <- doesDirectoryExist changeDir
  if not isDir then pure (Left ("change directory not found: " ++ changeDir)) else do
    let specsDir = changeDir </> "specs"
    hasSpecs <- doesDirectoryExist specsDir
    caps <- if hasSpecs
              then listDirectory specsDir >>= filterM (doesFileExist . (\c -> specsDir </> c </> "spec.md"))
              else pure []
    reports <- forM (sort caps) $ \cap -> do
      let deltaPath = specsDir </> cap </> "spec.md"
          mainPath = specsRoot </> cap </> "spec.md"
      d <- readUtf8File deltaPath
      mMain <- readUtf8FileIfExists mainPath
      let (es, is) = diffSpec d mMain
      pure (SpecDiffReport cap deltaPath (mainPath <$ mMain) es is)
    pure (Right reports)

renderSpecDiffReport :: SpecDiffReport -> String
renderSpecDiffReport r = unlines $
  [ "Spec Diff: " ++ sdName r
  , "Delta: " ++ sdDelta r
  , "Main: " ++ fromMaybe "(none: new capability)" (sdMain r)
  , "Summary: " ++ count DiffAdded ++ " added, " ++ count DiffModified ++ " modified, "
      ++ count DiffRemoved ++ " removed"
  , ""
  ]
  ++ concatMap entry (sdEntries r)
  ++ [ "Validation"
     , "----------"
     ]
  ++ (if null (sdIssues r) then ["OK: no structural mismatch."] else map ("! " ++) (sdIssues r))
  where
    count k = show (length [ () | e <- sdEntries r, deKind e == k ])
    entry e = (deId e ++ " [" ++ diffKindName (deKind e) ++ "] " ++ deName e)
              : map (\l -> trimEnd ("    " ++ l)) (deContent e) ++ [""]

-- | Render several reports separated by blank lines.
renderSpecDiffReports :: [SpecDiffReport] -> String
renderSpecDiffReports [] = "No delta spec in this change.\n"
renderSpecDiffReports rs = concatMap (\r -> renderSpecDiffReport r ++ "\n") rs
