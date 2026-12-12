-- | Artifact view for @graphos view artifacts@ (openspec change
-- @openspec-view@, capability @openspec-artifact-view@).
--
-- A change's artifacts are its @proposal.md@, one @specs/<capability>/spec.md@
-- per capability, @design.md@ and @tasks.md@. Each gets a status:
--
-- * @done@ — the file exists and is not blank;
-- * @pending@ — the file is expected but missing or blank;
-- * @not-applicable@ — the file does not apply to this change.
--
-- Expectations: @proposal.md@ and @tasks.md@ are always expected.
-- @design.md@ is optional: absent means not-applicable. A spec is expected
-- for every capability the proposal names in a @Capabilities@ section
-- (a backticked name on a list item or table row); a spec directory the
-- proposal does not name is still shown. A change with neither named
-- capabilities nor spec directories shows @specs/@ as not-applicable.
module Graphos.UseCase.OpenSpecView.Artifacts
  ( ArtifactStatus(..)
  , artifactStatusName
  , ArtifactDepth(..)
  , artifactDepthName
  , parseArtifactDepth
  , ArtifactKind(..)
  , ArtifactEntry(..)
  , artifactLabel
  , ArtifactSources(..)
  , ArtifactView(..)
  , buildArtifactView
  , readArtifactSources
  , readArtifactView
  , pendingArtifacts
  , specEntries
  , proposalCapabilities
  , artifactTitle
  , markdownSections
  , renderArtifactView
  , resolveChangeDir
  ) where

import Control.Monad (filterM, forM)
import Data.Char (isAlphaNum, isDigit, isSpace)
import Data.List (intercalate, isInfixOf, isPrefixOf, nub, sort)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath ((</>), takeFileName, dropTrailingPathSeparator)

import Graphos.UseCase.OpenSpecView.Common

data ArtifactStatus = ArtifactDone | ArtifactPending | ArtifactNotApplicable
  deriving (Eq, Ord, Show, Enum, Bounded)

artifactStatusName :: ArtifactStatus -> String
artifactStatusName = \case
  ArtifactDone          -> "done"
  ArtifactPending       -> "pending"
  ArtifactNotApplicable -> "not-applicable"

-- | How much of each artifact to print.
data ArtifactDepth
  = DepthSummary   -- ^ label, status and title only
  | DepthFull      -- ^ complete content
  | DepthSections  -- ^ content grouped by top-level (@##@) sections
  deriving (Eq, Show, Enum, Bounded)

artifactDepthName :: ArtifactDepth -> String
artifactDepthName = \case
  DepthSummary  -> "summary"
  DepthFull     -> "full"
  DepthSections -> "sections"

parseArtifactDepth :: String -> Either String ArtifactDepth
parseArtifactDepth s =
  case [d | d <- [minBound .. maxBound], artifactDepthName d == s] of
    (d : _) -> Right d
    [] -> Left ("unknown depth '" ++ s ++ "' (expected one of: summary, full, sections)")

data ArtifactKind
  = KindProposal
  | KindSpec String  -- ^ capability name
  | KindNoSpecs      -- ^ placeholder when the change has no capability at all
  | KindDesign
  | KindTasks
  deriving (Eq, Show)

data ArtifactEntry = ArtifactEntry
  { aeKind    :: ArtifactKind
  , aeStatus  :: ArtifactStatus
  , aeContent :: Maybe String  -- ^ file content, when the file exists
  } deriving (Eq, Show)

artifactLabel :: ArtifactEntry -> String
artifactLabel e = case aeKind e of
  KindProposal -> "proposal.md"
  KindSpec c   -> "specs/" ++ c ++ "/spec.md"
  KindNoSpecs  -> "specs/"
  KindDesign   -> "design.md"
  KindTasks    -> "tasks.md"

-- | Raw file contents of a change, as read from disk.
data ArtifactSources = ArtifactSources
  { srcProposal :: Maybe String
  , srcDesign   :: Maybe String
  , srcTasks    :: Maybe String
  , srcSpecs    :: [(String, Maybe String)]  -- ^ spec directory, its @spec.md@
  } deriving (Eq, Show)

data ArtifactView = ArtifactView
  { avChange  :: String
  , avEntries :: [ArtifactEntry]  -- ^ proposal, specs, design, tasks
  } deriving (Eq, Show)

-- | Apply the status rules (see the module header) to a change's files.
buildArtifactView :: String -> ArtifactSources -> ArtifactView
buildArtifactView name src = ArtifactView name
  ([required KindProposal (srcProposal src)] ++ specs ++ [design, required KindTasks (srcTasks src)])
  where
    required k mc = ArtifactEntry k (if present mc then ArtifactDone else ArtifactPending) mc
    design = case srcDesign src of
      Nothing -> ArtifactEntry KindDesign ArtifactNotApplicable Nothing
      mc      -> required KindDesign mc
    named = maybe [] proposalCapabilities (srcProposal src)
    dirs = sort (map fst (srcSpecs src))
    capabilities = nub (named ++ filter (`notElem` named) dirs)
    specs
      | null capabilities = [ArtifactEntry KindNoSpecs ArtifactNotApplicable Nothing]
      | otherwise = [ required (KindSpec c) (lookupSpec c) | c <- capabilities ]
    lookupSpec c = lookup c (srcSpecs src) >>= id
    present = maybe False (not . isBlank)

-- | Read a change directory's artifacts.
readArtifactSources :: FilePath -> IO ArtifactSources
readArtifactSources dir = do
  proposal <- readUtf8FileIfExists (dir </> "proposal.md")
  design   <- readUtf8FileIfExists (dir </> "design.md")
  tasks    <- readUtf8FileIfExists (dir </> "tasks.md")
  let specsDir = dir </> "specs"
  hasSpecs <- doesDirectoryExist specsDir
  names <- if hasSpecs
             then listDirectory specsDir >>= filterM (doesDirectoryExist . (specsDir </>))
             else pure []
  specs <- forM (sort names) $ \n -> (,) n <$> readUtf8FileIfExists (specsDir </> n </> "spec.md")
  pure (ArtifactSources proposal design tasks specs)

readArtifactView :: FilePath -> IO ArtifactView
readArtifactView dir =
  buildArtifactView (takeFileName (dropTrailingPathSeparator dir)) <$> readArtifactSources dir

pendingArtifacts :: ArtifactView -> [ArtifactEntry]
pendingArtifacts = filter ((== ArtifactPending) . aeStatus) . avEntries

-- | The spec entries of a view (excluding the not-applicable placeholder).
specEntries :: ArtifactView -> [ArtifactEntry]
specEntries v = [e | e@(ArtifactEntry (KindSpec _) _ _) <- avEntries v]

-- | Capability names a proposal lists under a heading containing
-- "Capabilities" (sub-headings included): the first backticked name on each
-- list item or table row.
proposalCapabilities :: String -> [String]
proposalCapabilities content = nub (mapMaybe capabilityOf (capabilityLines (classifyLines (lines content))))
  where
    capabilityLines [] = []
    capabilityLines ((_, Just h) : rest)
      | "capabilities" `isInfixOfCI` headingText h =
          let (body, rest') = break (endsSection (headingLevel h)) rest
          in map fst body ++ capabilityLines rest'
    capabilityLines (_ : rest) = capabilityLines rest
    endsSection lvl (_, mh) = maybe False ((<= lvl) . headingLevel) mh
    capabilityOf l =
      let s = dropWhile isSpace l
      in if any (`isPrefixOf` s) ["-", "*", "|"] then firstBackticked s >>= validName else Nothing
    firstBackticked s = case dropWhile (/= '`') s of
      ('`' : rest) -> let (name, after) = break (== '`') rest
                      in if null after then Nothing else Just name
      _ -> Nothing
    validName n
      | not (null n) && all (\c -> isAlphaNum c || c `elem` ("-_." :: String)) n = Just n
      | otherwise = Nothing
    isInfixOfCI needle hay = normalizeName needle `isInfixOf` normalizeName hay

-- | The first heading of a markdown document, if any.
artifactTitle :: String -> Maybe String
artifactTitle content = listToMaybe [headingText h | (_, Just h) <- classifyLines (lines content)]

-- | Split a document into its top-level sections: the level-2 headings. Text
-- before the first section (other than a level-1 title) is the
-- @(preamble)@; a document without level-2 headings is one @(content)@
-- section. Section bodies have leading and trailing blank lines removed.
markdownSections :: String -> [(String, [String])]
markdownSections content =
  case break isSection classified of
    (pre, []) -> nonEmpty "(content)" (dropTitle pre)
    (pre, rest) -> nonEmpty "(preamble)" (dropTitle pre) ++ sections rest
  where
    classified = classifyLines (lines content)
    isSection (_, mh) = maybe False ((== 2) . headingLevel) mh
    dropTitle ls = [l | (l, mh) <- ls, maybe True ((/= 1) . headingLevel) mh]
    nonEmpty name ls = let body = trimBlankLines ls
                       in [(name, body) | not (null body)]
    sections [] = []
    sections ((_, mh) : rest) =
      let (body, rest') = break isSection rest
          name = maybe "" headingText mh
      in (name, trimBlankLines (map fst body)) : sections rest'

-- | Render a view at the requested depth.
renderArtifactView :: ArtifactDepth -> ArtifactView -> String
renderArtifactView depth v =
  unlines (header ++ concatMap entry (avEntries v))
  where
    pending = pendingArtifacts v
    header =
      [ "OpenSpec Artifacts: " ++ avChange v
      , "Depth: " ++ artifactDepthName depth
      , "Artifacts complete: "
          ++ if null pending then "yes"
             else "no (" ++ show (length pending) ++ " pending: "
                  ++ intercalate ", " (map artifactLabel pending) ++ ")"
      , ""
      ]
    labelW = maximum (0 : map (length . artifactLabel) (avEntries v))
    statusW = length (artifactStatusName ArtifactNotApplicable)
    entry e = case depth of
      DepthSummary ->
        [ trimEnd (rpad statusW (artifactStatusName (aeStatus e)) ++ "  "
                   ++ rpad labelW (artifactLabel e) ++ "  "
                   ++ fromMaybe "" (aeContent e >>= artifactTitle)) ]
      DepthFull -> banner e : maybe [absent e] lines (aeContent e) ++ [""]
      DepthSections -> banner e : sectionLines e ++ [""]
    banner e = "== " ++ artifactLabel e ++ " [" ++ artifactStatusName (aeStatus e) ++ "] =="
    absent e = case aeStatus e of
      ArtifactNotApplicable -> "(not applicable)"
      _                     -> "(pending: not yet created)"
    sectionLines e = case aeContent e of
      Nothing -> [absent e]
      Just c -> case markdownSections c of
        [] -> ["(empty)"]
        ss -> intercalate [""] [("-- " ++ name ++ " --") : body | (name, body) <- ss]

-- | Resolve a change argument. An argument containing a @/@ is a path and
-- must be an existing directory. A bare name is looked up only as a change:
-- @root/<name>@, then @root/archive/<name>@ or @root/archive/<date>-<name>@
-- (the latest one); a same-named directory in the current folder is never
-- taken for it (use @./name@ for that).
resolveChangeDir :: FilePath -> String -> IO (Either String FilePath)
resolveChangeDir root arg
  | '/' `elem` arg = do
      isDir <- doesDirectoryExist arg
      pure (if isDir then Right arg else Left ("change directory not found: " ++ arg))
  | null arg || arg `elem` [".", ".."] = pure (Left ("not a change name: " ++ show arg))
  | otherwise = do
        active <- doesDirectoryExist (root </> arg)
        if active then pure (Right (root </> arg)) else do
          let archive = root </> "archive"
          hasArchive <- doesDirectoryExist archive
          entries <- if hasArchive then listDirectory archive else pure []
          let matches = [ e | e <- sort entries, e == arg || (drop 11 e == arg && datePrefix (take 11 e)) ]
          existing <- filterM (doesDirectoryExist . (archive </>)) matches
          pure $ case reverse existing of
            (e : _) -> Right (archive </> e)
            [] -> Left ("change not found: " ++ arg ++ " (looked in " ++ root
                        ++ " and " ++ archive ++ ")")
  where
    -- "YYYY-MM-DD-", the prefix `openspec archive` gives an archived change
    datePrefix p = length p == 11 && and (zipWith matchesShape "dddd-dd-dd-" p)
    matchesShape 'd' c = isDigit c
    matchesShape k c   = k == c
