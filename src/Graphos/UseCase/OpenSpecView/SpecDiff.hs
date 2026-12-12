-- | Spec diff for @graphos view diff@ (openspec change @openspec-view@,
-- capability @openspec-spec-diff@).
--
-- A delta spec is read and applied the way OpenSpec 1.13.0 does it
-- (@core/parsers/requirement-blocks.js@, @core/specs-apply.js@):
--
-- * requirement names match on the trimmed name, exactly; a name that
--   differs only in case or interior whitespace is a near-miss and a
--   validation issue, never a match;
-- * operations apply in the order RENAMED, REMOVED, MODIFIED, ADDED;
-- * @## REMOVED Requirements@ takes header blocks and the bullet form
--   (@- \`### Requirement: X\`@, any of @-@, @*@, @+@);
-- * a MODIFIED block that drops a scenario of the current requirement is an
--   issue (OpenSpec's @findMissingCurrentScenarios@, multiplicity-aware);
-- * an ADDED or MODIFIED block identical to the main one, a REMOVED name
--   already gone and a RENAMED already applied are no-ops (OpenSpec's
--   early-sync pattern), reported as warnings.
--
-- A main requirement the delta does not mention is unchanged. A delta
-- without any operation section is compared as a full replacement of the
-- main spec, and every main requirement it lacks is reported as dropped.
--
-- Requirement ids are the position in the main spec (@R1@, @R2@, ...); a
-- requirement new to the main spec gets the id it takes once appended.
module Graphos.UseCase.OpenSpecView.SpecDiff
  ( Requirement(..)
  , DeltaSpec(..)
  , parseRequirements
  , parseDeltaSpec
  , foldName
  , missingScenarios
  , DiffKind(..)
  , diffKindName
  , DiffEntry(..)
  , DiffResult(..)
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
import Data.List (find, intercalate, isPrefixOf, nub, sort, stripPrefix, (\\))
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>), takeDirectory, takeFileName)

import Graphos.UseCase.OpenSpecView.Common

-- | One @### Requirement:@ block: from its header to the next requirement
-- header or level-2 heading.
data Requirement = Requirement
  { reqName      :: String    -- ^ trimmed name, matched exactly
  , reqLines     :: [String]  -- ^ the block, heading included, blank edges trimmed
  , reqScenarios :: [String]  -- ^ level-4 headings, @Scenario:@ prefix stripped
  , reqSection   :: String    -- ^ the enclosing level-2 heading ("" when none)
  } deriving (Eq, Show)

data DeltaSpec = DeltaSpec
  { dsHasOps   :: Bool               -- ^ any operation section present
  , dsAdded    :: [Requirement]
  , dsModified :: [Requirement]
  , dsRemoved  :: [String]           -- ^ header and bullet forms, in order
  , dsRenames  :: [(String, String)] -- ^ (from, to)
  , dsLoose    :: [Requirement]      -- ^ requirements outside any operation section
  } deriving (Eq, Show)

data DeltaOp = OpAdded | OpModified | OpRemoved | OpRenamed
  deriving (Eq, Show)

-- | OpenSpec's @foldRequirementName@: case- and whitespace-insensitive, used
-- only to detect near-misses.
foldName :: String -> String
foldName = normalizeName

-- | Split classified lines at level-2 headings: (title, body). Text before
-- the first one has no title.
splitSections :: [(String, Maybe Heading)] -> [(Maybe String, [(String, Maybe Heading)])]
splitSections ls =
  let (pre, rest) = break isH2 ls
  in (Nothing, pre) : go rest
  where
    isH2 (_, mh) = maybe False ((== 2) . headingLevel) mh
    go [] = []
    go ((_, mh) : more) =
      let (body, rest') = break isH2 more
      in (headingText <$> mh, body) : go rest'

requirementHeader :: (String, Maybe Heading) -> Maybe String
requirementHeader (_, mh) = do
  h <- mh
  if headingLevel h == 3 then requirementName (headingText h) else Nothing

requirementName :: String -> Maybe String
requirementName t =
  let s = dropWhile isSpace t
  in if "requirement:" `isPrefixOf` map toLower s
       then let n = trim (drop (length ("requirement:" :: String)) s)
            in if null n then Nothing else Just n
       else Nothing

-- | Requirement blocks of one section body.
sectionBlocks :: String -> [(String, Maybe Heading)] -> [Requirement]
sectionBlocks sec = go
  where
    go [] = []
    go (l : rest) = case requirementHeader l of
      Just name ->
        let (body, rest') = break (isJust . requirementHeader) rest
            block = trimBlankLines (map fst (l : body))  -- per-line content kept as written
            scenarios = [ scenarioName (headingText h) | (_, Just h) <- body, headingLevel h == 4 ]
        in Requirement name block scenarios sec : go rest'
      Nothing -> go rest
    scenarioName t =
      let s = trim t
      in trim (if "scenario:" `isPrefixOf` map toLower s then drop (length ("scenario:" :: String)) s else s)

opOfSection :: String -> Maybe DeltaOp
opOfSection sec = case words (map toLower sec) of
  ["added", "requirements"]    -> Just OpAdded
  ["modified", "requirements"] -> Just OpModified
  ["removed", "requirements"]  -> Just OpRemoved
  ["renamed", "requirements"]  -> Just OpRenamed
  _ -> Nothing

-- | Every requirement block of a main spec, as OpenSpec's
-- @extractRequirementsSection@ reads it: the blocks of the first
-- @## Requirements@ section; none when the spec has no such section.
parseRequirements :: String -> [Requirement]
parseRequirements content =
  let sections = splitSections (classifyLines (lines (normalizeEol content)))
      reqSections = [ sct | sct@(Just t, _) <- sections, map toLower (trim t) == "requirements" ]
  in case reqSections of
       ((t, body) : _) -> sectionBlocks (fromMaybe "" t) body
       [] -> []

-- | OpenSpec's line-ending normalization: drop a leading BOM, turn CRLF and
-- lone CR into LF.
normalizeEol :: String -> String
normalizeEol = go . dropBom
  where
    dropBom ('\xFEFF' : r) = r
    dropBom r = r
    go ('\r' : '\n' : r) = '\n' : go r
    go ('\r' : r) = '\n' : go r
    go (c : r) = c : go r
    go [] = []

-- | @`?### Requirement: NAME`?@ as written in a REMOVED bullet or a RENAMED line.
headerRef :: String -> Maybe String
headerRef s0 = do
  let s1 = case s0 of
        ('`' : r) -> r
        _ -> s0
  s2 <- stripPrefix "###" s1
  s3 <- stripPrefix "Requirement:" (dropWhile isSpace s2)
  let n = trim (dropTick (trimEnd s3))
  if null n then Nothing else Just n
  where
    dropTick s = reverse (case reverse s of
      ('`' : r) -> r
      r -> r)

dropBullet :: Bool -> String -> Maybe String
dropBullet required l = case dropWhile isSpace l of
  (c : rest) | c `elem` ("-*+" :: String) -> Just (dropWhile isSpace rest)
  s | required -> Nothing
    | otherwise -> Just s

-- | Parse a delta spec into its operations.
parseDeltaSpec :: String -> DeltaSpec
parseDeltaSpec content = DeltaSpec
  { dsHasOps   = any (isJust . fst) opSections
  , dsAdded    = concat [ sectionBlocks t b | (Just OpAdded, (t, b)) <- opSections ]
  , dsModified = concat [ sectionBlocks t b | (Just OpModified, (t, b)) <- opSections ]
  , dsRemoved  = concat [ mapMaybe removedName b | (Just OpRemoved, (_, b)) <- opSections ]
  , dsRenames  = concat [ renamePairs b | (Just OpRenamed, (_, b)) <- opSections ]
  , dsLoose    = concat [ sectionBlocks t b | (Nothing, (t, b)) <- opSections ]
  }
  where
    opSections = [ (mt >>= opOfSection, (fromMaybe "" mt, body))
                 | (mt, body) <- splitSections (classifyLines (lines (normalizeEol content))) ]
    removedName l = case requirementHeader l of
      Just n -> Just n
      Nothing | isNothing (snd l) -> dropBullet True (fst l) >>= headerRef
              | otherwise -> Nothing
    renamePairs b = pairUp Nothing (mapMaybe (renameMarker . fst) [ l | l <- b, isNothing (snd l) ])
    renameMarker l = do
      s <- dropBullet False l
      case (stripPrefix "FROM:" s, stripPrefix "TO:" s) of
        (Just r, _) -> Left <$> headerRef (dropWhile isSpace r)
        (_, Just r) -> Right <$> headerRef (dropWhile isSpace r)
        _ -> Nothing
    pairUp _ [] = []
    pairUp _ (Left a : rest) = pairUp (Just a) rest
    pairUp (Just a) (Right b : rest) = (a, b) : pairUp Nothing rest
    pairUp Nothing (Right _ : rest) = pairUp Nothing rest

-- | Scenario names of the current block that the incoming block lacks,
-- counting multiplicity (OpenSpec's @findMissingCurrentScenarios@).
missingScenarios :: Requirement -> Requirement -> [String]
missingScenarios current incoming = go (reqScenarios incoming) (reqScenarios current)
  where
    go _ [] = []
    go avail (n : ns)
      | n `elem` avail = go (avail \\ [n]) ns
      | otherwise = n : go avail ns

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

data DiffResult = DiffResult
  { drEntries  :: [DiffEntry]
  , drIssues   :: [String]  -- ^ mismatches: @openspec archive@ would refuse the delta
  , drWarnings :: [String]  -- ^ no-ops OpenSpec accepts (already synced, ...)
  } deriving (Eq, Show)

data SpecDiffReport = SpecDiffReport
  { sdName     :: String
  , sdDelta    :: FilePath
  , sdMain     :: Maybe FilePath  -- ^ Nothing: no main spec (a new capability)
  , sdEntries  :: [DiffEntry]
  , sdIssues   :: [String]        -- ^ structural mismatches
  , sdWarnings :: [String]        -- ^ accepted no-ops
  } deriving (Eq, Show)

-- | A requirement slot while the delta is applied to the main spec.
data Slot = Slot
  { slId      :: String
  , slOrig    :: Maybe Requirement  -- ^ the main block (Nothing: added)
  , slCur     :: Requirement
  , slRenamed :: Maybe String       -- ^ the name before a RENAMED
  , slRemoved :: Bool
  }

data St = St
  { stSlots :: [Slot]
  , stNext  :: Int
  , stIss   :: [String]
  , stWarn  :: [String]
  }

-- | Diff a delta spec against its main spec (Nothing: the capability is new).
diffSpec :: String -> Maybe String -> DiffResult
diffSpec deltaText mMainText
  | dsHasOps delta = finish (applyOps initial)
  | otherwise = finish (fullReplacement initial)
  where
    delta = parseDeltaSpec deltaText
    hasMain = isJust mMainText
    mainReqs = maybe [] parseRequirements mMainText
    initial = St [ Slot ("R" ++ show i) (Just r) r Nothing False | (i, r) <- zip [1 :: Int ..] mainReqs ]
                 (length mainReqs + 1) [] []

    q n = "'" ++ n ++ "'"
    live st = [ s | s <- stSlots st, not (slRemoved s) ]
    findLive st n = find ((== n) . reqName . slCur) (live st)
    nearMiss st except n = find (\s -> let k = reqName (slCur s) in k /= n && k /= except && foldName k == foldName n) (live st)
    nearHint st except n = maybe "" (\s -> ", but " ++ q (reqName (slCur s)) ++ " exists; fix the header to match it exactly")
                                 (nearMiss st except n)
    issue m st = st { stIss = stIss st ++ [m] }
    warn m st = st { stWarn = stWarn st ++ [m] }
    update sid f st = st { stSlots = [ if slId s == sid then f s else s | s <- stSlots st ] }
    append r st = st { stSlots = stSlots st ++ [Slot ("R" ++ show (stNext st)) Nothing r Nothing False]
                     , stNext = stNext st + 1 }
    noScenario r = "requirement " ++ q (reqName r) ++ " has no #### Scenario block"
    dupIssues what ns = [ what ++ " lists " ++ q n ++ " more than once" | n <- nub (ns \\ nub ns) ]

    addedN = map reqName (dsAdded delta)
    modifiedN = map reqName (dsModified delta)
    removedN = dsRemoved delta

    preValidation =
      dupIssues "ADDED" addedN ++ dupIssues "MODIFIED" modifiedN ++ dupIssues "REMOVED" removedN
      ++ dupIssues "RENAMED FROM" (map fst (dsRenames delta)) ++ dupIssues "RENAMED TO" (map snd (dsRenames delta))
      ++ [ "requirement " ++ q n ++ " is in both MODIFIED and REMOVED" | n <- nub modifiedN, n `elem` removedN ]
      ++ [ "requirement " ++ q n ++ " is in both MODIFIED and ADDED" | n <- nub modifiedN, n `elem` addedN ]
      ++ [ "requirement " ++ q n ++ " is in both ADDED and REMOVED" | n <- nub addedN, n `elem` removedN ]
      ++ concat
           [ [ "requirement " ++ q from ++ " is both RENAMED and REMOVED" | any ((== foldName from) . foldName) removedN ]
             ++ [ "MODIFIED must use the new name " ++ q to ++ ", not " ++ q from | from `elem` modifiedN ]
             ++ [ "RENAMED target " ++ q to ++ " collides with ADDED" | to `elem` addedN ]
           | (from, to) <- dsRenames delta ]
      ++ [ "the delta has no operation (no requirement under ADDED/MODIFIED/REMOVED/RENAMED)"
         | null addedN && null modifiedN && null removedN && null (dsRenames delta) ]
      ++ [ "there is no main spec: only ADDED is allowed for a new capability (MODIFIED/RENAMED present)"
         | not hasMain && (not (null modifiedN) || not (null (dsRenames delta))) ]
      ++ [ noScenario r | r <- dsAdded delta ++ dsModified delta, null (reqScenarios r) ]
      ++ [ "requirement " ++ q (reqName r) ++ " sits outside an ADDED/MODIFIED/REMOVED section"
           ++ (if null (reqSection r) then "" else " (under " ++ q (reqSection r) ++ ")")
         | r <- dsLoose delta ]

    applyOps st0 =
      let st1 = st0 { stIss = preValidation }
          st2 = foldl renameOp st1 (dsRenames delta)
          st3 = foldl removeOp st2 removedN
          st4 = foldl modifyOp st3 (dsModified delta)
      in foldl addOp st4 (dsAdded delta)

    renameOp st (from, to) = case findLive st from of
      Nothing
        | isJust (findLive st to) -> case nearMiss st to from of
            Just s -> issue ("RENAMED source " ++ q from ++ " not found, but " ++ q (reqName (slCur s))
                             ++ " exists; fix the header to match it exactly") st
            Nothing -> warn ("RENAMED " ++ q from ++ " -> " ++ q to ++ " is already applied to the main spec") st
        | otherwise -> issue ("RENAMED source " ++ q from ++ " not found" ++ nearHint st "" from) st
      Just s
        | isJust (findLive st to) -> issue ("RENAMED target " ++ q to ++ " already exists") st
        | otherwise -> update (slId s) (\x -> x { slCur = renameReq to (slCur x)
                                                , slRenamed = Just (fromMaybe from (slRenamed x)) }) st

    renameReq to r = r { reqName = to, reqLines = ("### Requirement: " ++ to) : drop 1 (reqLines r) }

    removeOp st n = case findLive st n of
      Just s -> update (slId s) (\x -> x { slRemoved = True }) st
      Nothing -> case nearMiss st "" n of
        Just s -> issue ("REMOVED " ++ q n ++ " not found, but " ++ q (reqName (slCur s))
                         ++ " exists; fix the header to match it exactly") st
        Nothing -> warn ("REMOVED " ++ q n ++ " is not in the main spec; treated as already removed") st

    modifyOp st r = case findLive st (reqName r) of
      Nothing
        | hasMain -> issue ("MODIFIED " ++ q (reqName r) ++ " not found in the main spec" ++ nearHint st "" (reqName r)) st
        | otherwise -> st  -- already reported by preValidation
      Just s ->
        let dropped = missingScenarios (slCur s) r
            st' = if null dropped then st
                  else issue ("MODIFIED " ++ q (reqName r) ++ " drops scenario(s) of the main spec: "
                              ++ intercalate ", " (map q dropped)) st
        in if sameBlock (reqLines (slCur s)) (reqLines r)
             then warn ("MODIFIED " ++ q (reqName r) ++ " is identical to the main spec (" ++ slId s ++ "); already synced") st'
             else update (slId s) (\x -> x { slCur = r }) st'

    addOp st r = case findLive st (reqName r) of
      Just s
        | sameBlock (reqLines (slCur s)) (reqLines r) ->
            warn ("ADDED " ++ q (reqName r) ++ " is already in the main spec (" ++ slId s ++ "); already synced") st
        | otherwise -> issue ("ADDED " ++ q (reqName r) ++ " already exists in the main spec (" ++ slId s ++ "); use MODIFIED") st
      Nothing -> append r st

    fullReplacement st0 =
      let loose = dsLoose delta
          names = map reqName loose
          st1 = st0 { stIss =
                        [ "the delta has no ADDED/MODIFIED/REMOVED/RENAMED section; compared as a full replacement" ]
                        ++ dupIssues "the delta" names
                        ++ [ noScenario r | r <- loose, null (reqScenarios r) ] }
          dropOne st s
            | reqName (slCur s) `elem` names = st
            | otherwise =
                let st' = update (slId s) (\x -> x { slRemoved = True }) st
                    near = [ n | n <- names, n /= reqName (slCur s), foldName n == foldName (reqName (slCur s)) ]
                in issue ("requirement " ++ q (reqName (slCur s)) ++ " (" ++ slId s
                          ++ ") is missing from the delta without a REMOVED entry (silently dropped)"
                          ++ concatMap (\n -> "; " ++ q n ++ " differs only in case or spacing") near) st'
          st2 = foldl dropOne st1 (live st1)
          place st r = case findLive st (reqName r) of
            Just s -> update (slId s) (\x -> x { slCur = r }) st
            Nothing -> append r st
      in foldl place st2 loose

    finish st = DiffResult (mapMaybe entryOf (stSlots st)) (stIss st) (stWarn st)
    entryOf s = case (slOrig s, slRemoved s) of
      (Nothing, True) -> Nothing
      (Nothing, False) -> Just (DiffEntry (slId s) DiffAdded (reqName (slCur s)) (reqLines (slCur s)))
      (Just o, True) -> Just (DiffEntry (slId s) DiffRemoved (reqName o) (reqLines o))
      (Just o, False)
        | isJust (slRenamed s) || not (sameBlock (reqLines o) (reqLines (slCur s))) ->
            Just (DiffEntry (slId s) DiffModified (reqName (slCur s))
                    (maybe [] (\f -> ["renamed from " ++ q f]) (slRenamed s)
                     ++ lineDiff (reqLines o) (reqLines (slCur s))))
        | otherwise -> Nothing

-- | OpenSpec's identity test (@normalizeBlockRaw@): the blocks are equal once
-- the whole text is trimmed at both ends; spacing and blank lines inside
-- count.
sameBlock :: [String] -> [String] -> Bool
sameBlock a b = blockText a == blockText b
  where blockText = trim . intercalate "\n"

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
      let res = diffSpec d (Just m)
      in Right (SpecDiffReport (specNameOf deltaPath) deltaPath (Just mainPath)
                  (drEntries res) (drIssues res) (drWarnings res))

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
      let res = diffSpec d mMain
      pure (SpecDiffReport cap deltaPath (mainPath <$ mMain) (drEntries res) (drIssues res) (drWarnings res))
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
  ++ map ("~ " ++) (sdWarnings r)
  where
    count k = show (length [ () | e <- sdEntries r, deKind e == k ])
    entry e = (deId e ++ " [" ++ diffKindName (deKind e) ++ "] " ++ deName e)
              : map (\l -> trimEnd ("    " ++ l)) (deContent e) ++ [""]

-- | Render several reports separated by blank lines.
renderSpecDiffReports :: [SpecDiffReport] -> String
renderSpecDiffReports [] = "No delta spec in this change.\n"
renderSpecDiffReports rs = concatMap (\r -> renderSpecDiffReport r ++ "\n") rs
