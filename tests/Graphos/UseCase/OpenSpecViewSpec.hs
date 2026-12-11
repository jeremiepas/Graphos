-- | Tests for the OpenSpec view (openspec change @openspec-view@): change
-- list, artifact view, spec diff, dashboard and the @graphos view@ CLI
-- parser. Each describe block names "OpenSpecView", so
-- @--match OpenSpecView@ selects exactly these tests.
module Graphos.UseCase.OpenSpecViewSpec (spec) where

import Data.Aeson (Value, decode, encode)
import Data.List (isInfixOf, isPrefixOf)
import Data.Maybe (isJust)
import Data.Time (UTCTime(..), addUTCTime, fromGregorian, nominalDay)
import Options.Applicative
import System.Directory (createDirectoryIfMissing, setModificationTime)
import System.FilePath ((</>), takeDirectory)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Graphos.CLI.Parser (Command(..), ViewSubcommand(..), ViewDiffTarget(..), viewOpts)
import Graphos.UseCase.OpenSpecView.Artifacts
import Graphos.UseCase.OpenSpecView.Changes
import Graphos.UseCase.OpenSpecView.Dashboard
import Graphos.UseCase.OpenSpecView.SpecDiff

-- ───────────────────────────── fixtures ─────────────────────────────

t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 12 1) 0

-- | Write a file (creating its directory) and set its mtime.
writeAt :: UTCTime -> FilePath -> String -> IO ()
writeAt t path content = do
  createDirectoryIfMissing True (takeDirectory path)
  writeFile path content
  setModificationTime path t

proposalWith :: [String] -> String
proposalWith caps = unlines $
  [ "# Proposal: demo", "", "## Why", "Because.", "", "## Capabilities", ""
  , "### New Capabilities" ]
  ++ [ "- `" ++ c ++ "`: does things" | c <- caps ]
  ++ [ "", "## Impact", "- `not-a-capability` is mentioned outside the section" ]

-- | A workspace with three active changes and one archived change.
--   alpha: 1/2 tasks, full artifacts, newest
--   beta : 2/2 tasks, no design (not-applicable), a named spec missing
--   gamma: no tasks.md at all, proposal only
--   archive/2026-11-01-delta: archived, 1/1
buildWorkspace :: FilePath -> IO FilePath
buildWorkspace dir = do
  let root = dir </> "changes"
  writeAt (addUTCTime 300 t0) (root </> "alpha" </> "proposal.md") (proposalWith ["cap-a"])
  writeAt t0 (root </> "alpha" </> "design.md") "# Design\n\n## Decisions\nD1.\n"
  writeAt t0 (root </> "alpha" </> "tasks.md") "# Tasks\n\n## 1. Do\n- [x] 1.1 one\n- [ ] 1.2 two\n"
  writeAt t0 (root </> "alpha" </> "specs" </> "cap-a" </> "spec.md")
    "## ADDED Requirements\n\n### Requirement: New thing\nThe system SHALL do it.\n\n#### Scenario: ok\n- **WHEN** x\n- **THEN** y\n"
  writeAt (addUTCTime 200 t0) (root </> "beta" </> "proposal.md") (proposalWith ["cap-b", "cap-c"])
  writeAt t0 (root </> "beta" </> "tasks.md") "- [x] a\n- [X] b\n"
  writeAt t0 (root </> "beta" </> "specs" </> "cap-b" </> "spec.md") "### Requirement: B\nText.\n"
  writeAt (addUTCTime 100 t0) (root </> "gamma" </> "proposal.md") (proposalWith [])
  writeAt t0 (root </> "archive" </> "2026-11-01-delta" </> "tasks.md") "- [x] done\n"
  pure root

statusesOf :: [ChangeRow] -> [(String, ChangeStatus)]
statusesOf = map (\r -> (crName r, crStatus r))

mainSpec :: String
mainSpec = unlines
  [ "# demo Specification", "", "## Purpose", "Demo.", "", "## Requirements", ""
  , "### Requirement: First", "The system SHALL do one.", "", "#### Scenario: one", "- **WHEN** a", "- **THEN** b", ""
  , "### Requirement: Second", "The system SHALL do two.", "", "#### Scenario: two", "- **WHEN** a", "- **THEN** b", ""
  , "### Requirement: Third", "The system SHALL do three.", "", "#### Scenario: three", "- **WHEN** a", "- **THEN** b"
  ]

parseView :: [String] -> Either String Command
parseView args = case execParserPure defaultPrefs (info viewOpts idm) args of
  Success c -> Right c
  Failure f -> Left (fst (renderFailure f "view"))
  CompletionInvoked _ -> Left "completion"

helpOf :: [String] -> String
helpOf args = case execParserPure defaultPrefs (info (viewOpts <**> helper) idm) (args ++ ["--help"]) of
  Failure f -> fst (renderFailure f "graphos view")
  _ -> ""

-- ───────────────────────────── spec ─────────────────────────────

spec :: Spec
spec = do
  describe "OpenSpecView change list" $ do
    it "parses statuses by their openspec names and rejects others" $ do
      map (parseChangeStatus . changeStatusName) allChangeStatuses `shouldBe` map Right allChangeStatuses
      parseChangeStatus "done" `shouldSatisfy` either ("in-progress" `isInfixOf`) (const False)

    it "lists every active change with status, task counts and lastModified, newest first" $
      withSystemTempDirectory "osv" $ \dir -> do
        root <- buildWorkspace dir
        Right rows <- listChanges False root
        statusesOf rows `shouldBe` [("alpha", InProgress), ("beta", Complete), ("gamma", NoTasks)]
        map (\r -> (crCompleted r, crTotal r)) rows `shouldBe` [(1, 2), (2, 2), (0, 0)]
        map crLastModified rows `shouldBe`
          map Just ["2026-12-01T00:05:00.000Z", "2026-12-01T00:03:20.000Z", "2026-12-01T00:01:40.000Z"]

    it "includes archived changes with status archived on request" $
      withSystemTempDirectory "osv" $ \dir -> do
        root <- buildWorkspace dir
        Right rows <- listChanges True root
        lookup "2026-11-01-delta" (statusesOf rows) `shouldBe` Just Archived
        length rows `shouldBe` 4

    it "filters by status, an empty filter keeping everything" $
      withSystemTempDirectory "osv" $ \dir -> do
        root <- buildWorkspace dir
        Right rows <- listChanges True root
        map crName (filterByStatus [Complete] rows) `shouldBe` ["beta"]
        map crName (filterByStatus [NoTasks, Archived] rows) `shouldBe` ["gamma", "2026-11-01-delta"]
        length (filterByStatus [] rows) `shouldBe` 4

    it "breaks lastModified ties by name" $ do
      let row n = ChangeRow n InProgress 0 1 (Just "2026-12-01T00:00:00.000Z") n
      map crName (sortChangeRows [row "b", row "a", row "c"]) `shouldBe` ["a", "b", "c"]

    it "formats lastModified with zero-padded, rounded milliseconds" $ do
      formatLastModified (addUTCTime 0.032 t0) `shouldBe` "2026-12-01T00:00:00.032Z"
      formatLastModified (addUTCTime 0.0315 t0) `shouldBe` "2026-12-01T00:00:00.032Z"
      formatLastModified (addUTCTime 59.9996 t0) `shouldBe` "2026-12-01T00:01:00.000Z"
      parseLastModified "2026-12-01T00:00:00.032Z" `shouldBe` Just (addUTCTime 0.032 t0)

    it "reports a missing changes root as an error" $ do
      r <- listChanges False "/nonexistent/openspec/changes"
      r `shouldSatisfy` either ("not found" `isInfixOf`) (const False)

    it "renders a table with a header and one row per change" $
      withSystemTempDirectory "osv" $ \dir -> do
        root <- buildWorkspace dir
        Right rows <- listChanges False root
        let out = lines (renderChangeRows rows)
        out `shouldSatisfy` any ("NAME" `isPrefixOf`)
        out `shouldSatisfy` any (\l -> "alpha" `isPrefixOf` l && "in-progress" `isInfixOf` l
                                       && "1/2" `isInfixOf` l && "2026-12-01T00:05:00.000Z" `isInfixOf` l)
        renderChangeRows [] `shouldSatisfy` ("No changes match." `isInfixOf`)

    it "emits JSON in the shape of openspec list --json" $ do
      let row = ChangeRow "alpha" InProgress 1 2 (Just "2026-12-01T00:05:00.000Z") "x/alpha"
          expected = "{\"changes\":[{\"completedTasks\":1,\"lastModified\":\"2026-12-01T00:05:00.000Z\",\"name\":\"alpha\",\"status\":\"in-progress\",\"totalTasks\":2}]}"
      decode (encode (changeRowsJSON [row])) `shouldBe` (decode expected :: Maybe Value)

    it "lists the real workspace, including this change (integration)" $ do
      Right rows <- listChanges True "openspec/changes"
      let mine = [ r | r <- rows, crName r == "openspec-view" || "-openspec-view" `isSuffixOf'` crName r ]
      length mine `shouldBe` 1
      map crTotal mine `shouldBe` [13]
      all (isJust . crLastModified) rows `shouldBe` True
      sortChangeRows rows `shouldBe` rows

  describe "OpenSpecView artifact view" $ do
    it "reads capability names from the proposal's Capabilities section only" $ do
      proposalCapabilities (proposalWith ["cap-a", "cap-b"]) `shouldBe` ["cap-a", "cap-b"]
      proposalCapabilities "## Capabilities\n\n| # | Capability |\n|---|---|\n| 1 | `tbl-cap` | x |\n"
        `shouldBe` ["tbl-cap"]
      proposalCapabilities "## Why\n- `nope`\n" `shouldBe` []

    it "marks present artifacts done, a missing design not-applicable and missing specs or tasks pending" $
      withSystemTempDirectory "osv" $ \dir -> do
        root <- buildWorkspace dir
        alpha <- readArtifactView (root </> "alpha")
        map (\e -> (artifactLabel e, aeStatus e)) (avEntries alpha) `shouldBe`
          [ ("proposal.md", ArtifactDone), ("specs/cap-a/spec.md", ArtifactDone)
          , ("design.md", ArtifactDone), ("tasks.md", ArtifactDone) ]
        beta <- readArtifactView (root </> "beta")
        map (\e -> (artifactLabel e, aeStatus e)) (avEntries beta) `shouldBe`
          [ ("proposal.md", ArtifactDone), ("specs/cap-b/spec.md", ArtifactDone)
          , ("specs/cap-c/spec.md", ArtifactPending), ("design.md", ArtifactNotApplicable)
          , ("tasks.md", ArtifactDone) ]
        gamma <- readArtifactView (root </> "gamma")
        map (\e -> (artifactLabel e, aeStatus e)) (avEntries gamma) `shouldBe`
          [ ("proposal.md", ArtifactDone), ("specs/", ArtifactNotApplicable)
          , ("design.md", ArtifactNotApplicable), ("tasks.md", ArtifactPending) ]

    it "treats a blank artifact as pending and lists unnamed spec directories" $ do
      let v = buildArtifactView "x" (ArtifactSources (Just "  \n") (Just "") Nothing [("extra", Just "# Spec")])
      map (\e -> (artifactLabel e, aeStatus e)) (avEntries v) `shouldBe`
        [ ("proposal.md", ArtifactPending), ("specs/extra/spec.md", ArtifactDone)
        , ("design.md", ArtifactPending), ("tasks.md", ArtifactPending) ]

    it "renders summary depth as status, label and title only" $
      withSystemTempDirectory "osv" $ \dir -> do
        root <- buildWorkspace dir
        out <- renderArtifactView DepthSummary <$> readArtifactView (root </> "beta")
        out `shouldSatisfy` ("Depth: summary" `isInfixOf`)
        out `shouldSatisfy` ("Artifacts complete: no (1 pending: specs/cap-c/spec.md)" `isInfixOf`)
        lines out `shouldSatisfy` any (\l -> "done" `isPrefixOf` l && "proposal.md" `isInfixOf` l
                                             && "Proposal: demo" `isInfixOf` l)
        out `shouldNotSatisfy` ("Because." `isInfixOf`)

    it "renders full depth with every artifact's content" $
      withSystemTempDirectory "osv" $ \dir -> do
        root <- buildWorkspace dir
        out <- renderArtifactView DepthFull <$> readArtifactView (root </> "beta")
        out `shouldSatisfy` ("== proposal.md [done] ==" `isInfixOf`)
        out `shouldSatisfy` ("Because." `isInfixOf`)
        out `shouldSatisfy` ("== design.md [not-applicable] ==\n(not applicable)" `isInfixOf`)
        out `shouldSatisfy` ("== specs/cap-c/spec.md [pending] ==\n(pending: not yet created)" `isInfixOf`)

    it "renders sections depth grouped by level-2 headings" $ do
      markdownSections "# T\nintro\n\n## A\na1\n```\n## not a heading\n```\n## B\n\nb1\n" `shouldBe`
        [("(preamble)", ["intro"]), ("A", ["a1", "```", "## not a heading", "```"]), ("B", ["b1"])]
      markdownSections "# Only title\nbody\n" `shouldBe` [("(content)", ["body"])]
      withSystemTempDirectory "osv" $ \dir -> do
        root <- buildWorkspace dir
        out <- renderArtifactView DepthSections <$> readArtifactView (root </> "alpha")
        out `shouldSatisfy` ("-- Why --\nBecause." `isInfixOf`)
        out `shouldSatisfy` ("-- Decisions --\nD1." `isInfixOf`)

    it "resolves a change by directory, by name, and by name in the archive" $
      withSystemTempDirectory "osv" $ \dir -> do
        root <- buildWorkspace dir
        resolveChangeDir root (root </> "beta") `shouldReturn` Right (root </> "beta")
        resolveChangeDir root "alpha" `shouldReturn` Right (root </> "alpha")
        resolveChangeDir root "delta" `shouldReturn` Right (root </> "archive" </> "2026-11-01-delta")
        r <- resolveChangeDir root "nope"
        r `shouldSatisfy` either ("not found" `isInfixOf`) (const False)
        r2 <- resolveChangeDir root "../beta"
        r2 `shouldSatisfy` either (const True) (const False)

    it "shows every artifact of this change as done (integration)" $ do
      Right dir <- resolveChangeDir "openspec/changes" "openspec-view"
      v <- readArtifactView dir
      map artifactLabel (specEntries v) `shouldBe`
        [ "specs/openspec-change-list/spec.md", "specs/openspec-artifact-view/spec.md"
        , "specs/openspec-spec-diff/spec.md", "specs/openspec-state-dashboard/spec.md" ]
      pendingArtifacts v `shouldBe` []

  describe "OpenSpecView spec diff" $ do
    it "parses requirement blocks with their scenarios and section" $ do
      let rs = parseRequirements mainSpec
      map reqName rs `shouldBe` ["First", "Second", "Third"]
      map reqScenarios rs `shouldBe` [1, 1, 1]
      map reqSection rs `shouldBe` replicate 3 "Requirements"

    it "categorizes ADDED, MODIFIED and REMOVED operations with main-spec ids" $ do
      let delta = unlines
            [ "## ADDED Requirements", "", "### Requirement: Fourth", "The system SHALL do four.", ""
            , "#### Scenario: four", "- **WHEN** a", ""
            , "## MODIFIED Requirements", "", "### Requirement: Second", "The system SHALL do two, better.", ""
            , "#### Scenario: two", "- **WHEN** a", "- **THEN** b", ""
            , "## REMOVED Requirements", "", "### Requirement: Third", "**Reason**: gone." ]
          (entries, issues) = diffSpec delta (Just mainSpec)
      map (\e -> (deId e, deKind e, deName e)) entries `shouldBe`
        [ ("R4", DiffAdded, "Fourth"), ("R2", DiffModified, "Second"), ("R3", DiffRemoved, "Third") ]
      issues `shouldBe` []
      let modified = deContent (entries !! 1)
      modified `shouldSatisfy` elem "- The system SHALL do two."
      modified `shouldSatisfy` elem "+ The system SHALL do two, better."
      modified `shouldSatisfy` elem "  #### Scenario: two"
      deContent (entries !! 2) `shouldSatisfy` elem "The system SHALL do three."

    it "leaves main requirements the delta does not mention unchanged" $ do
      let delta = "## ADDED Requirements\n### Requirement: Fourth\nx\n#### Scenario: s\n- y\n"
      fst (diffSpec delta (Just mainSpec)) `shouldSatisfy` all ((== DiffAdded) . deKind)

    it "reports structural mismatches in the validation list" $ do
      let delta = unlines
            [ "## ADDED Requirements", "### Requirement: First", "dup of main", "#### Scenario: s", "- x"
            , "## MODIFIED Requirements", "### Requirement: Ghost", "no counterpart"
            , "### Requirement: Third", "The system SHALL do three.", "", "#### Scenario: three", "- **WHEN** a", "- **THEN** b"
            , "## REMOVED Requirements", "### Requirement: Phantom", "gone"
            , "## Notes", "### Requirement: Stray", "outside" ]
          issues = snd (diffSpec delta (Just mainSpec))
      issues `shouldSatisfy` any ("ADDED requirement 'First' already exists in the main spec (R1)" `isInfixOf`)
      issues `shouldSatisfy` any ("MODIFIED requirement 'Ghost' has no counterpart" `isInfixOf`)
      issues `shouldSatisfy` any ("requirement 'Ghost' has no #### Scenario block" `isInfixOf`)
      issues `shouldSatisfy` any ("MODIFIED requirement 'Third' is identical to the main spec (R3)" `isInfixOf`)
      issues `shouldSatisfy` any ("REMOVED requirement 'Phantom' has no counterpart" `isInfixOf`)
      issues `shouldSatisfy` any ("requirement 'Stray' sits outside an ADDED/MODIFIED/REMOVED section (under 'Notes')" `isInfixOf`)

    it "treats a delta without operation sections as a full replacement and flags dropped requirements" $ do
      let delta = unlines
            [ "## Requirements", "### Requirement: First", "The system SHALL do one.", "", "#### Scenario: one"
            , "- **WHEN** a", "- **THEN** b" ]
          (entries, issues) = diffSpec delta (Just mainSpec)
      map (\e -> (deId e, deKind e)) entries `shouldBe` [("R2", DiffRemoved), ("R3", DiffRemoved)]
      issues `shouldSatisfy` any ("no ADDED/MODIFIED/REMOVED/RENAMED section" `isInfixOf`)
      issues `shouldSatisfy` any ("'Second' (R2) is missing from the delta without a REMOVED entry" `isInfixOf`)

    it "applies RENAMED before MODIFIED" $ do
      let delta = unlines
            [ "## RENAMED Requirements", "- FROM: `### Requirement: First`", "- TO: `### Requirement: Premier`"
            , "## MODIFIED Requirements", "### Requirement: Premier", "The system SHALL do one, renamed."
            , "", "#### Scenario: one", "- **WHEN** a", "- **THEN** b" ]
          (entries, issues) = diffSpec delta (Just mainSpec)
      map (\e -> (deId e, deKind e, deName e)) entries `shouldBe`
        [("R1", DiffModified, "Premier"), ("R1", DiffModified, "Premier")]
      issues `shouldBe` []

    it "treats a capability without main spec as all added, and MODIFIED there as a mismatch" $ do
      let delta = "## ADDED Requirements\n### Requirement: A\nx\n#### Scenario: s\n- y\n## MODIFIED Requirements\n### Requirement: B\nz\n#### Scenario: s\n- y\n"
          (entries, issues) = diffSpec delta Nothing
      map (\e -> (deId e, deKind e)) entries `shouldBe` [("R1", DiffAdded), ("R2", DiffModified)]
      issues `shouldSatisfy` any ("MODIFIED requirement 'B' has no counterpart in the main spec (there is no main spec)" `isInfixOf`)

    it "produces an LCS line diff" $ do
      lineDiff ["a", "b", "c"] ["a", "x", "c"] `shouldBe` ["  a", "- b", "+ x", "  c"]
      lineDiff [] ["n"] `shouldBe` ["+ n"]
      lineDiff ["o"] [] `shouldBe` ["- o"]

    it "diffs every delta spec of a change against the main specs" $
      withSystemTempDirectory "osv" $ \dir -> do
        root <- buildWorkspace dir
        let specsRoot = dir </> "specs"
        writeAt t0 (specsRoot </> "cap-b" </> "spec.md") mainSpec
        Right reports <- diffChangeSpecs specsRoot (root </> "beta")
        map sdName reports `shouldBe` ["cap-b"]
        sdMain (head' reports) `shouldBe` Just (specsRoot </> "cap-b" </> "spec.md")
        -- a delta with no operation header against a three-requirement main
        sdIssues (head' reports) `shouldSatisfy` any ("silently dropped" `isInfixOf`)
        Right alphaReports <- diffChangeSpecs specsRoot (root </> "alpha")
        map sdMain alphaReports `shouldBe` [Nothing]
        map (map deKind . sdEntries) alphaReports `shouldBe` [[DiffAdded]]
        let out = renderSpecDiffReports alphaReports
        out `shouldSatisfy` ("Main: (none: new capability)" `isInfixOf`)
        out `shouldSatisfy` ("Summary: 1 added, 0 modified, 0 removed" `isInfixOf`)
        out `shouldSatisfy` ("R1 [added] New thing" `isInfixOf`)
        out `shouldSatisfy` ("Validation\n----------\nOK: no structural mismatch." `isInfixOf`)

    it "reports a missing spec file as an error" $ do
      r <- diffSpecFiles "/nonexistent/delta.md" "/nonexistent/main.md"
      either id (const "") r `shouldSatisfy` ("spec file not found" `isInfixOf`)

    it "diffs this change's delta specs as new capabilities without mismatch (integration)" $ do
      Right dir <- resolveChangeDir "openspec/changes" "openspec-view"
      Right reports <- diffChangeSpecs "openspec/specs" dir
      length reports `shouldBe` 4
      concatMap sdIssues reports `shouldBe` []
      all (not . null . sdEntries) reports `shouldBe` True

  describe "OpenSpecView dashboard" $ do
    it "aggregates counts by status, specs, tasks and artifact completeness" $
      withSystemTempDirectory "osv" $ \dir -> do
        root <- buildWorkspace dir
        Right d <- readDashboard (addUTCTime nominalDay t0) defaultStaleDays root
        dbStatusCounts d `shouldBe` [(InProgress, 1), (Complete, 1), (Archived, 1), (NoTasks, 1)]
        dbSpecs d `shouldBe` 2
        (dbTasksDone d, dbTasksTotal d) `shouldBe` (3, 4)
        (dbArtifactsComplete d, dbArtifactsPending d) `shouldBe` (1, 2)
        map (crName . drChange) (dbRows d) `shouldBe` ["alpha", "beta", "gamma"]

    it "flags artifacts without tasks, missing artifacts and stale changes" $
      withSystemTempDirectory "osv" $ \dir -> do
        root <- buildWorkspace dir
        Right d <- readDashboard (addUTCTime (40 * nominalDay) t0) 30 root
        let risks = [ (riskChange r, riskKind r) | r <- dbRisks d ]
        risks `shouldSatisfy` elem ("gamma", ArtifactsWithoutTasks)
        risks `shouldSatisfy` elem ("gamma", MissingArtifacts)
        risks `shouldSatisfy` elem ("beta", MissingArtifacts)
        risks `shouldSatisfy` elem ("alpha", StaleChange)
        risks `shouldNotSatisfy` elem ("alpha", MissingArtifacts)
        Right fresh <- readDashboard (addUTCTime nominalDay t0) 30 root
        [ r | r <- dbRisks fresh, riskKind r == StaleChange ] `shouldBe` []

    it "flags tasks without artifacts and in-progress changes far behind" $ do
      let row = ChangeRow "solo" InProgress 0 20 (Just "2026-12-01T00:00:00.000Z") "solo"
          v = buildArtifactView "solo" (ArtifactSources Nothing Nothing (Just "- [ ] a") [])
          kinds = map riskKind (changeRisks t0 30 (DashboardRow row v))
      kinds `shouldSatisfy` elem TasksWithoutArtifacts
      kinds `shouldSatisfy` elem BehindSchedule

    it "renders summary, per-change progress and a risk section" $
      withSystemTempDirectory "osv" $ \dir -> do
        root <- buildWorkspace dir
        Right d <- readDashboard (addUTCTime nominalDay t0) 30 root
        let out = renderDashboard d
        out `shouldSatisfy` ("Changes: 3 active, 1 archived" `isInfixOf`)
        out `shouldSatisfy` ("Tasks: 3 / 4 completed" `isInfixOf`)
        out `shouldSatisfy` ("Artifacts: 1 change(s) complete, 2 with pending artifacts" `isInfixOf`)
        lines out `shouldSatisfy` any (\l -> "alpha" `isPrefixOf` l && "1/2" `isInfixOf` l
                                             && "P S1/1 D T" `isInfixOf` l && "2026-12-01T00:05:00.000Z" `isInfixOf` l)
        lines out `shouldSatisfy` any (\l -> "beta" `isPrefixOf` l && "P S1/2 D- T" `isInfixOf` l)
        out `shouldSatisfy` ("[!] gamma  artifacts-without-tasks" `isInfixOf`)

    it "reads the real workspace (integration)" $ do
      Right rows <- listChanges False "openspec/changes"
      Right d <- readDashboard t0 defaultStaleDays "openspec/changes"
      length (dbRows d) `shouldBe` length rows
      dbTasksTotal d `shouldBe` sum (map crTotal rows)

  describe "OpenSpecView CLI" $ do
    it "parses view changes filters and output switches" $ do
      parseView ["changes"] `shouldBe` Right (ViewCmd (ViewChanges "openspec/changes" [] False False))
      parseView ["changes", "--status", "complete", "--status", "archived", "--json", "--root", "r"]
        `shouldBe` Right (ViewCmd (ViewChanges "r" [Complete, Archived] False True))
      parseView ["changes", "--archived"] `shouldBe` Right (ViewCmd (ViewChanges "openspec/changes" [] True False))
      parseView ["changes", "--status", "done"] `shouldSatisfy` either ("unknown status" `isInfixOf`) (const False)

    it "parses view artifacts with a depth level" $ do
      parseView ["artifacts", "x"] `shouldBe` Right (ViewCmd (ViewArtifacts "openspec/changes" "x" DepthFull))
      parseView ["artifacts", "x", "--depth", "summary"] `shouldBe` Right (ViewCmd (ViewArtifacts "openspec/changes" "x" DepthSummary))
      parseView ["artifacts", "x", "--depth", "sections"] `shouldBe` Right (ViewCmd (ViewArtifacts "openspec/changes" "x" DepthSections))
      parseView ["artifacts", "x", "--depth", "all"] `shouldSatisfy` either ("unknown depth" `isInfixOf`) (const False)

    it "parses view diff on two files or on a change" $ do
      parseView ["diff", "d.md", "m.md"] `shouldBe` Right (ViewCmd (ViewDiff (DiffFiles "d.md" "m.md") False))
      parseView ["diff", "--change", "c", "--strict"] `shouldBe`
        Right (ViewCmd (ViewDiff (DiffChange "openspec/changes" "c" "openspec/specs") True))
      parseView ["diff", "only-one.md"] `shouldSatisfy` either (const True) (const False)

    it "parses view dashboard and rejects a non-positive staleness" $ do
      parseView ["dashboard"] `shouldBe` Right (ViewCmd (ViewDashboard "openspec/changes" defaultStaleDays))
      parseView ["dashboard", "--stale-days", "7"] `shouldBe` Right (ViewCmd (ViewDashboard "openspec/changes" 7))
      parseView ["dashboard", "--stale-days", "0"] `shouldSatisfy` either ("positive integer" `isInfixOf`) (const False)

    it "lists all four subcommands in view --help and gives examples per subcommand" $ do
      let top = helpOf []
      mapM_ (\c -> top `shouldSatisfy` (c `isInfixOf`)) ["changes", "artifacts", "diff", "dashboard"]
      mapM_ (\c -> helpOf [c] `shouldSatisfy` ("Examples: graphos view " `isInfixOf`))
        ["changes", "artifacts", "diff", "dashboard"]

  where
    head' xs = case xs of
      (x : _) -> x
      [] -> error "empty"
    isSuffixOf' suf s = reverse suf `isPrefixOf` reverse s
