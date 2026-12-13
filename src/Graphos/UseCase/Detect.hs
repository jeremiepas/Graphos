-- | File detection - scan directory for supported files
module Graphos.UseCase.Detect
  ( detectFiles
  , detectFilesWithExtensions
  , detectFilesWithExtensionsAndIgnore
  , detectFilesWithExtensionsAndIgnore'
  , categorizeFiles
  , categorizeFilesWith
  , categorizeFilesWithConfig
  , categorizeFilesDetailed
  , scriptExtensionsOf
  , readFirstLine
  , classifyFile
  , fileMetaFromPath
  , allSupportedExtensions
  , extensionsByCategory
  , hardcodedIgnoreDirNames
  , rootAnchoredIgnoreDirs
  , depthIndependentIgnoreDirs
  , isIgnoredEntry
   , isIgnoredEntryRoot
   , pathIgnoredUnder
   , findAllFilesWithExclusions
   , detectMultiSources
   ) where

import Data.List (isPrefixOf, sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes)
import Control.Monad (foldM)
import Data.Ord (comparing)
import Data.Text (Text)
import qualified Data.Text as T
import Control.Exception (try, IOException)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory, canonicalizePath)
import System.IO (withFile, IOMode(..), hGetLine)
import System.FilePath (takeExtension, takeFileName, (</>))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE

import Graphos.Domain.Types
import Graphos.Domain.Types.Pipeline
  ( FileMeta(..) )
import Graphos.Domain.Config.Detection
  ( DetectionConfig(..), DetectionMode(..), defaultDetectionConfig )
import Graphos.Domain.Config.Source (SourceConfig(..))
import Graphos.Domain.Config.Extraction (FileExtensionConfig(..), defaultFileExtensions)
import Graphos.UseCase.Port.FileSystemPort (FileSystemPort(..), AnnotatedPattern(..), IgnorePattern(..))
import Graphos.Infrastructure.FileSystem.Ignore (matches, matchingPattern, parseGitignoreLine)
import Graphos.Domain.Shebang (shebangExtension)
import Graphos.Domain.Cobol (normaliseCobolExtension)

-- | The extensions of a file extension configuration, by category. Every
-- detection path (the pipeline's config-driven map and the directory-only
-- fallback) goes through this one mapping.
extensionsByCategory :: FileExtensionConfig -> Map FileCategory [String]
extensionsByCategory fec = Map.fromList
  [ (CodeFiles,   fecCode fec)
  , (DocFiles,    fecDoc fec)
  , (PaperFiles,  fecPaper fec)
  , (ImageFiles,  fecImage fec)
  , (VideoFiles,  fecVideo fec)
  , (OfficeFiles, fecOffice fec)
  ]

-- | All supported file extensions organized by category: the categories of
-- the default file extension configuration ('defaultFileExtensions'), used
-- as the fallback when no 'GraphosConfig' is at hand. Derived, never a second
-- hand-maintained list (office-and-xml-extraction).
allSupportedExtensions :: Map FileCategory [String]
allSupportedExtensions = extensionsByCategory defaultFileExtensions

-- | Detect files in a directory
detectFiles :: DetectionConfig -> FilePath -> IO Detection
detectFiles cfg root = do
  exists <- doesDirectoryExist root
  if not exists
    then pure Detection
      { detectionTotalFiles  = 0
      , detectionTotalWords  = 0
      , detectionNeedsGraph  = False
      , detectionWarning     = Just $ T.pack $ "Directory not found: " ++ root
      , detectionFiles        = Map.empty
      , detectionClassification = Map.empty
      , detectionExclusions   = emptyExclusionCounts
      , detectionScriptExtensions = Map.empty
      }
    else do
      files <- findAllFiles root
      (categorized, classification, scripts) <- categorizeFilesDetailed files allSupportedExtensions cfg
      let totalFiles = sum (length <$> Map.elems categorized)
      pure Detection
        { detectionTotalFiles       = totalFiles
        , detectionTotalWords       = 0  -- word counting requires file reading
        , detectionNeedsGraph       = totalFiles > 0
        , detectionWarning          = if totalFiles > 200
                                        then Just $ T.pack $ "Large corpus: " ++ show totalFiles ++ " files"
                                        else Nothing
        , detectionFiles            = categorized
        , detectionClassification   = classification
        , detectionExclusions       = emptyExclusionCounts
        , detectionScriptExtensions = scripts
        }

-- | Detect files in a directory using config-driven extension categories.
detectFilesWithExtensions :: FileSystemPort -> DetectionConfig -> FilePath -> Map FileCategory [String] -> IO Detection
detectFilesWithExtensions fsp cfg root extMap = detectFilesWithExtensionsAndIgnore fsp cfg root extMap (const (pure ()))

-- | Detect files in a directory using config-driven extension categories and ignore patterns.
-- This is the primary entry point for the pipeline — it applies .gitignore and .graphosignore
-- patterns in addition to hardcoded directory ignores.
detectFilesWithExtensionsAndIgnore :: FileSystemPort -> DetectionConfig -> FilePath -> Map FileCategory [String] -> (T.Text -> IO ()) -> IO Detection
detectFilesWithExtensionsAndIgnore fsp cfg root extMap logDebug = do
  ignorePatterns <- fspLoadIgnorePatterns fsp root
  detectFilesWithExtensionsAndIgnore' fsp cfg root extMap ignorePatterns logDebug

-- | Detect files in a directory using config-driven extension categories and ignore patterns.
-- Internal version that takes pre-loaded ignore patterns.
detectFilesWithExtensionsAndIgnore' :: FileSystemPort -> DetectionConfig -> FilePath -> Map FileCategory [String] -> [AnnotatedPattern] -> (T.Text -> IO ()) -> IO Detection
detectFilesWithExtensionsAndIgnore' fsp cfg root extMap ignorePatterns logDebug = do
  exists <- doesDirectoryExist root
  if not exists
    then pure Detection
      { detectionTotalFiles  = 0
      , detectionTotalWords  = 0
      , detectionNeedsGraph  = False
      , detectionWarning     = Just $ T.pack $ "Directory not found: " ++ root
      , detectionFiles        = Map.empty
      , detectionClassification = Map.empty
      , detectionExclusions   = emptyExclusionCounts
      , detectionScriptExtensions = Map.empty
      }
    else do
      (files, excs) <- findAllFilesWithExclusions root root (fspShouldIgnore fsp) extMap ignorePatterns logDebug
      (categorized, classification, scripts) <- categorizeFilesDetailed files extMap cfg
      let totalFiles = sum (length <$> Map.elems categorized)
      pure Detection
        { detectionTotalFiles       = totalFiles
        , detectionTotalWords       = 0  -- word counting requires file reading
        , detectionNeedsGraph       = totalFiles > 0
        , detectionWarning          = if totalFiles > 200
                                        then Just $ T.pack $ "Large corpus: " ++ show totalFiles ++ " files"
                                        else Nothing
        , detectionFiles            = categorized
        , detectionClassification   = classification
        , detectionExclusions       = excs
        , detectionScriptExtensions = scripts
        }

-- | Multi-source union-walk. Walks each configured source root, unions the
-- detected files, and attributes every file to exactly one source using
-- longest-root-prefix deduplication (the deepest source root that contains a
-- file wins). Returns the Detection plus, when sources are configured, a
-- provenance map keyed by real path -> (sourceName, qualifiedPath) so that
-- downstream extraction can tag nodes with their source. Provenance is
-- 'Nothing' when no sources are configured, preserving single-source behavior.
detectMultiSources
  :: FileSystemPort
  -> DetectionConfig
  -> Map FileCategory [String]
  -> [SourceConfig]
  -> (T.Text -> IO ())
  -> IO (Detection, Maybe (Map Text (Text, Text)))
detectMultiSources fsp cfg extMap sources logDebug = do
  canon <- mapM canonSource sources
  let sorted = sortBy (comparing (negate . length . sourceRoot)) canon
  (claimed, excs, provenance) <- foldM walk (Map.empty, emptyExclusionCounts, Map.empty) sorted
  let files = Map.keys claimed
  (categorized, classification, scripts) <- categorizeFilesDetailed files extMap cfg
  let totalFiles = sum (length <$> Map.elems categorized)
      detection = Detection
        { detectionTotalFiles       = totalFiles
        , detectionTotalWords       = 0
        , detectionNeedsGraph       = totalFiles > 0
        , detectionWarning          = if totalFiles > 200
                                        then Just $ T.pack $ "Large corpus: " ++ show totalFiles ++ " files"
                                        else Nothing
        , detectionFiles            = categorized
        , detectionClassification   = classification
        , detectionExclusions       = excs
        , detectionScriptExtensions = scripts
        }
  pure (detection, if null sources then Nothing else Just provenance)
  where
    canonSource s = do
      mRoot <- try (canonicalizePath (scPath s)) :: IO (Either IOException FilePath)
      pure (scName s, case mRoot of Right p -> p; Left _ -> scPath s, scIgnore s)
    sourceRoot (_, r, _) = r
    walk (claimed', excs', prov') (name, root, srcIgnore) = do
      exists <- doesDirectoryExist root
      if not exists
        then pure (claimed', excs', prov')
        else do
          diskIgnore <- fspLoadIgnorePatterns fsp root
          let allIgnore = diskIgnore ++ map (\t -> parseGitignoreLine 1 (T.unpack t)) srcIgnore
          (fs, fileExcs) <- findAllFilesWithExclusions root root (fspShouldIgnore fsp) extMap allIgnore logDebug
          let kept = filter (`notElem` Map.keysSet claimed') fs
              newClaimed = foldr (\f m -> Map.insert f () m) claimed' kept
              newProv = foldr (\f m -> case relativize root f of
                                          r | null r || r == "." -> m
                                            | otherwise -> Map.insert (T.pack f) (name, name <> "/" <> T.pack r) m)
                                  prov' kept
          pure (newClaimed, addExclusionCounts excs' fileExcs, newProv)

-- | Find all files recursively (using default extensions)
findAllFiles :: FilePath -> IO [FilePath]
findAllFiles dir = findAllFilesWith dir allSupportedExtensions

-- | Find all files recursively using config-driven extension map
findAllFilesWith :: FilePath -> Map FileCategory [String] -> IO [FilePath]
findAllFilesWith dir extMap = findAllFilesWithAndIgnore dir dir (\_ _ _ -> False) dir extMap [] (const (pure ()))

-- | Find all files recursively using config-driven extension map and ignore patterns.
-- The first argument is the scan root (for root-anchored ignore matching); the second
-- is the current directory being walked.
findAllFilesWithAndIgnore
  :: FilePath            -- ^ scan root, used to anchor build-output directory names
  -> FilePath            -- ^ current directory being walked
  -> (FilePath -> [AnnotatedPattern] -> FilePath -> Bool)
  -> FilePath            -- ^ unused legacy parameter (kept for backward compatibility)
  -> Map FileCategory [String]
  -> [AnnotatedPattern]
  -> (T.Text -> IO ())
  -> IO [FilePath]
findAllFilesWithAndIgnore scanRoot dir shouldIgnoreFn _ extMap ignorePatterns logDebug =
  fst <$> findAllFilesWithExclusions scanRoot dir shouldIgnoreFn extMap ignorePatterns logDebug

-- | Like 'findAllFilesWithAndIgnore' but also returns per-class exclusion counts.
-- A directory is counted once per class that excluded it. The counts let the
-- run report explain missing files without re-running the scan.
findAllFilesWithExclusions
  :: FilePath
  -> FilePath
  -> (FilePath -> [AnnotatedPattern] -> FilePath -> Bool)
  -> Map FileCategory [String]
  -> [AnnotatedPattern]
  -> (T.Text -> IO ())
  -> IO ([FilePath], ExclusionCounts)
findAllFilesWithExclusions scanRoot dir shouldIgnoreFn extMap ignorePatterns logDebug = do
  entries <- listDirectory dir
  results <- mapM (\entry -> do
    let path = dir </> entry
    isDir <- doesDirectoryExist path
    if isDir
      then if isIgnoredEntryRoot scanRoot shouldIgnoreFn entry dir path ignorePatterns
             then pure ([], classifyExclusion scanRoot shouldIgnoreFn entry dir path ignorePatterns)
             else do
               (subFiles, subExc) <- findAllFilesWithExclusions scanRoot path shouldIgnoreFn extMap ignorePatterns logDebug
               pure (subFiles, subExc)
      else if isSupportedWith entry extMap
             then if shouldIgnoreFn scanRoot ignorePatterns path
                    then do
                      logIgnoredFile scanRoot ignorePatterns path logDebug
                      pure ([], emptyExclusionCounts { excIgnoredFiles = 1 })
                    else pure ([path], emptyExclusionCounts)
             -- An extensionless file is a shebang candidate: kept unless
             -- ignored, and categorisation keeps it only when its first
             -- line names a known interpreter (shell-script-extraction D1).
             -- An ignored candidate is not counted: most are not scripts.
             else if isExtensionless entry && not (shouldIgnoreFn scanRoot ignorePatterns path)
               then pure ([path], emptyExclusionCounts)
               else pure ([], emptyExclusionCounts)
    ) entries
  let (files, excs) = unzip results
      totalExc = foldr addExclusionCounts emptyExclusionCounts excs
  pure (concat files, totalExc)

-- | Log a per-file ignore decision at DEBUG: the file path and the pattern
-- that caused it to be ignored.
logIgnoredFile :: FilePath -> [AnnotatedPattern] -> FilePath -> (T.Text -> IO ()) -> IO ()
logIgnoredFile scanRoot ignorePatterns path logDebug =
  let relPath = relativize scanRoot path
      mPat = matchingPattern ignorePatterns relPath
  in case mPat of
    Just ap -> logDebug $ T.pack $ "Ignored " ++ path ++ " (matched pattern: " ++ show (apPattern ap) ++ ")"
    Nothing -> logDebug $ T.pack $ "Ignored " ++ path

-- | Classify a pruned directory into an exclusion class.
-- Determines which rule class caused the directory to be pruned, for
-- per-class accounting in the run report.
classifyExclusion
  :: FilePath
  -> (FilePath -> [AnnotatedPattern] -> FilePath -> Bool)
  -> String
  -> FilePath
  -> FilePath
  -> [AnnotatedPattern]
  -> ExclusionCounts
classifyExclusion scanRoot _shouldIgnoreFn entry parentPath entryPath ignorePatterns
  | entry `elem` depthIndependentIgnoreDirs = emptyExclusionCounts { excDepthIndependent = 1 }
  | entry `elem` rootAnchoredIgnoreDirs && parentPath == scanRoot = emptyExclusionCounts { excRootAnchored = 1 }
  | otherwise =
      let relPath = relativize scanRoot entryPath
          gitMatch = any (\ap -> apPriority ap == 1 && matches relPath (apPattern ap)) ignorePatterns
          graphosMatch = any (\ap -> apPriority ap == 2 && matches relPath (apPattern ap)) ignorePatterns
      in if graphosMatch
            then emptyExclusionCounts { excGraphosignore = 1 }
            else if gitMatch
                   then emptyExclusionCounts { excGitignore = 1 }
                   else emptyExclusionCounts { excUnexplained = 1 }

-- | Add two exclusion counts records element-wise.
addExclusionCounts :: ExclusionCounts -> ExclusionCounts -> ExclusionCounts
addExclusionCounts a b = ExclusionCounts
  { excRootAnchored     = excRootAnchored a + excRootAnchored b
  , excDepthIndependent = excDepthIndependent a + excDepthIndependent b
  , excGitignore        = excGitignore a + excGitignore b
  , excGraphosignore    = excGraphosignore a + excGraphosignore b
  , excUnexplained      = excUnexplained a + excUnexplained b
  , excIgnoredFiles     = excIgnoredFiles a + excIgnoredFiles b
  }

-- | Categorize files by type (using default extensions), excluding
-- generated/vendored/minified so only 'Source' files reach the Extract stage.
categorizeFiles :: [FilePath] -> IO (Map FileCategory [FilePath], Map FileClass [FilePath])
categorizeFiles files =
  categorizeFilesWithConfig files allSupportedExtensions defaultDetectionConfig

-- | Categorize files by type using config-driven extension map (Source-only).
categorizeFilesWith :: [FilePath] -> Map FileCategory [String] -> IO (Map FileCategory [FilePath], Map FileClass [FilePath])
categorizeFilesWith files extMap =
  categorizeFilesWithConfig files extMap defaultDetectionConfig

-- | Categorize files by type and provenance. Returns a pair:
--   * the 'Source'-only category map (what reaches Extract), and
--   * the full classification breakdown over every file.
-- Files classified as generated/vendored/minified are dropped from the
-- category map so they never reach extraction.
categorizeFilesWithConfig
  :: [FilePath]
  -> Map FileCategory [String]
  -> DetectionConfig
  -> IO (Map FileCategory [FilePath], Map FileClass [FilePath])
categorizeFilesWithConfig files extMap cfg = do
  (categorized, byClass, _) <- categorizeFilesDetailed files extMap cfg
  pure (categorized, byClass)

-- | 'categorizeFilesWithConfig' plus the effective extension of every
-- extensionless file kept for its shebang (shell-script-extraction D1). An
-- extensionless file whose first line names no known interpreter is dropped
-- before classification, as if it had never been listed; one that names one
-- is categorised and classified under its effective extension (@.sh@,
-- @.py@, @.js@, @.rb@, @.pl@). A file with an extension is never read for a
-- shebang: its extension decides.
categorizeFilesDetailed
  :: [FilePath]
  -> Map FileCategory [String]
  -> DetectionConfig
  -> IO (Map FileCategory [FilePath], Map FileClass [FilePath], Map FilePath String)
categorizeFilesDetailed files extMap cfg = do
  let bare = filter (isExtensionless . takeFileName) files
  found <- scriptExtensionsOf bare
  -- a script whose effective extension no category lists (a config without
  -- @.py@) stays undetected, like a file with that extension would
  let scripts = Map.filter (`elem` concat (Map.elems extMap)) found
      kept = filter (\f -> not (isExtensionless (takeFileName f)) || Map.member f scripts) files
      effectiveExt f = Map.findWithDefault (normaliseCobolExtension (takeExtension f)) f scripts
  classified <- mapM (\f -> do
        fm <- fileMetaFromPath cfg f
        pure (f, classifyFile cfg fm)
      ) kept
  let eligibleFiles =
        case dcMode cfg of
          Off -> [ f | (f, _) <- classified ]
          _   -> [ f | (f, c) <- classified, isSourceClass c ]
      byClass = Map.fromListWith (++ ) (reverse [ (c, [f]) | (f, c) <- classified ])
      categorized = Map.fromList
        [ (cat, filter (\f -> effectiveExt f `elem` exts) eligibleFiles)
        | (cat, exts) <- Map.toList extMap
        ]
  pure (categorized, byClass, scripts)

-- | Effective extension of each given file whose first line is a shebang
-- naming a known interpreter ('shebangExtension'). Reads at most the first
-- 512 bytes of each file; an unreadable file is skipped.
scriptExtensionsOf :: [FilePath] -> IO (Map FilePath String)
scriptExtensionsOf files = do
  found <- mapM (\f -> do
    l <- readFirstLine f
    pure [ (f, e) | Just line <- [l], Just e <- [shebangExtension line] ]) files
  pure (Map.fromList (concat found))

-- | The first line of a file, read from its first 512 bytes, when they start
-- with @#!@. 'Nothing' for a missing or unreadable file and for any other
-- content, so a binary blob is never decoded.
readFirstLine :: FilePath -> IO (Maybe Text)
readFirstLine path = do
  r <- try (withFile path ReadMode (\h -> BS.hGet h 512)) :: IO (Either IOException BS.ByteString)
  pure $ case r of
    Right bytes
      | "#!" `BS.isPrefixOf` bytes ->
          Just (TE.decodeUtf8With TEE.lenientDecode (BC.takeWhile (\c -> c /= '\n' && c /= '\r') bytes))
    _ -> Nothing

-- | A file name with no extension (@nvm-exec@, @Makefile@). Dot files
-- (@.bashrc@) have an extension for 'takeExtension' and are not candidates.
isExtensionless :: FilePath -> Bool
isExtensionless name = not (null name) && null (takeExtension name)

-- | Classify a single file by provenance using three heuristics. Pure and
-- side-effect free: it consumes only the 'FileMeta' view, so it is trivially
-- testable by constructing that record directly. Precedence is Vendored >
-- Generated > Minified > Source, with path-based vendored detection first
-- because it is structural and unambiguous.
classifyFile :: DetectionConfig -> FileMeta -> FileClass
classifyFile cfg fm =
  case catMaybes [classifyVendored cfg fm, classifyGenerated cfg fm, classifyMinified cfg fm] of
    (c : _) -> c
    []      -> Source

-- | Path-based vendored detection: any path segment matches a configured
-- vendored directory name (node_modules, vendor, third_party, ...).
classifyVendored :: DetectionConfig -> FileMeta -> Maybe FileClass
classifyVendored cfg fm =
  let parts = splitPath (metaPath fm)
  in if any (`elem` dcVendorSegments cfg) parts then Just Vendored else Nothing

-- | Header-sniff generated detection: a generator signature appears within the
-- leading content window, matched case-insensitively.
classifyGenerated :: DetectionConfig -> FileMeta -> Maybe FileClass
classifyGenerated cfg fm =
  let sigs = map T.toLower (dcGeneratorSignatures cfg)
      lines_ = map T.toLower (metaLeadingLines fm)
  in if any (\l -> any (`T.isInfixOf` l) sigs) lines_ then Just Generated else Nothing

-- | Minified detection: the longest line exceeds the configured threshold.
classifyMinified :: DetectionConfig -> FileMeta -> Maybe FileClass
classifyMinified cfg fm =
  if metaMaxLineLen fm > dcMinifiedLineThreshold cfg then Just Minified else Nothing

-- | Split a path into its '/'-separated components. Empty components (from
-- leading/trailing separators) are preserved; they never match a segment name.
splitPath :: FilePath -> [FilePath]
splitPath [] = []
splitPath p =
  let (seg, rest) = break (== '/') p
  in seg : case rest of
             ('/' : t) -> splitPath t
             _         -> []

-- | Build a 'FileMeta' for a path by reading only its leading content window.
-- IO boundary: reads at most 'dcLeadingLines' lines and stops at EOF or on a
-- non-UTF8 line rather than reading a huge generated file to completion.
fileMetaFromPath :: DetectionConfig -> FilePath -> IO FileMeta
fileMetaFromPath cfg path = do
  lines_ <- readLeadingLines path (dcLeadingLines cfg)
  let maxLen = foldr (\l mx -> max mx (T.length l)) 0 lines_
  pure FileMeta
    { metaPath = path
    , metaLeadingLines = lines_
    , metaMaxLineLen = maxLen
    }

-- | Read up to 'maxLines' lines from a file, stopping at EOF or on error.
readLeadingLines :: FilePath -> Int -> IO [T.Text]
readLeadingLines path maxLines = do
  exists <- doesFileExist path
  if not exists
    then pure []
    else withFile path ReadMode $ \h -> loop maxLines [] h
  where
    loop 0 acc _ = pure (reverse acc)
    loop i acc h = do
      ln <- try (T.pack <$> hGetLine h) :: IO (Either IOException T.Text)
      case ln of
        Right l   -> loop (i - 1) (l : acc) h
        Left _    -> pure (reverse acc)

-- | Build-output directory names that are pruned only when they appear as a
-- direct child of the scan root. A directory named @build@ nested inside a
-- source tree (e.g. @src\/domain\/build\/@) is a legitimate source directory
-- and SHALL be extracted. Users who want deep pruning can declare it
-- explicitly in @.graphosignore@.
rootAnchoredIgnoreDirs :: [String]
rootAnchoredIgnoreDirs =
  [ "build", "out", "target", "dist", "dist-newstyle", "DerivedData", ".build" ]

-- | Hardcoded directory names that are ignored at any depth (tooling/VCS state).
-- These never represent legitimate source directories.
depthIndependentIgnoreDirs :: [String]
depthIndependentIgnoreDirs =
  -- Version control
  [ ".git", ".svn", ".hg"
  -- Dependency/package directories
  , "node_modules", "bower_components", "vendor"
  , "__pypackages__", ".pnpm-store", ".yarn"
  -- Build outputs that are NOT root-anchored (caches, not the canonical build dir)
  , ".cache", ".sass-cache"
  -- Python caches
  , "__pycache__", ".pytest_cache", ".mypy_cache", ".tox"
  , ".venv", ".env"
  -- Haskell/Scala/Java
  , ".stack-work", ".gradle"
  -- JS/TS frameworks
  , ".next", ".nuxt"
  -- Rust
  , ".cargo"
  -- IDE/editor
  , ".idea", ".vscode", ".lsp", ".elixir_ls", ".clj-kondo"
  -- Nix
  , ".direnv"
  -- Terraform: downloaded modules and provider plugins
  , ".terraform"
  -- Graphos
  , "graphos-out", ".opencode", ".tmp", ".obsidian"
  -- Other
  , ".github", ".DS_Store", ".pdm-build"
  ]

-- | Hardcoded directory names that should always be ignored.
-- Kept for backward compatibility; prefer 'rootAnchoredIgnoreDirs' and
-- 'depthIndependentIgnoreDirs'. This is the union of the two classes.
hardcodedIgnoreDirNames :: [String]
hardcodedIgnoreDirNames = rootAnchoredIgnoreDirs ++ depthIndependentIgnoreDirs

-- | Check if a directory entry should be ignored (backward-compatible wrapper).
-- Defaults the scan root to "." and derives the parent directory from the
-- entry path. Prefer 'isIgnoredEntryRoot' when the scan root is known.
isIgnoredEntry
  :: (FilePath -> [AnnotatedPattern] -> FilePath -> Bool)  -- ^ file-based ignore matcher
  -> String        -- ^ directory entry (basename)
  -> FilePath       -- ^ full path to the directory entry
  -> [AnnotatedPattern]
  -> Bool
isIgnoredEntry shouldIgnoreFn entry entryPath ignorePatterns =
  let parentPath = reverse (dropWhile (/= '/') (reverse entryPath))
  in isIgnoredEntryRoot parentPath shouldIgnoreFn entry parentPath entryPath ignorePatterns

-- | Check if a directory entry should be ignored, given the scan root.
-- The scan root is used to anchor build-output directory names: @build@,
-- @out@, @target@, @dist@, @dist-newstyle@, @DerivedData@ and @.build@ are
-- pruned only when they are a direct child of the scan root.
--
-- Negation-first evaluation: a negation pattern (e.g. @!dist\/keep\/**@) from
-- @.graphosignore@ or @.gitignore@ is consulted before the hardcoded list,
-- so a user can re-include a directory that the hardcoded list would prune.
-- The hardcoded list is the lowest-priority layer, consistent with the
-- existing priority order (hardcoded 0, gitignore 1, graphosignore 2).
isIgnoredEntryRoot
  :: FilePath       -- ^ scan root
  -> (FilePath -> [AnnotatedPattern] -> FilePath -> Bool)  -- ^ file-based ignore matcher
  -> String        -- ^ directory entry (basename)
  -> FilePath       -- ^ path of the parent directory containing the entry
  -> FilePath       -- ^ full path to the directory entry
  -> [AnnotatedPattern]
  -> Bool
isIgnoredEntryRoot scanRoot shouldIgnoreFn entry parentPath entryPath ignorePatterns =
  let hardcodedMatch =
        entry `elem` depthIndependentIgnoreDirs
        || (entry `elem` rootAnchoredIgnoreDirs && parentPath == scanRoot)
  in if hardcodedMatch
       then not (negationCovers scanRoot ignorePatterns entryPath)
       else shouldIgnoreFn scanRoot ignorePatterns entryPath

-- | Whether the scan of @scanRoot@ skips @path@ (spelled under it, with or
-- without a leading @./@): one of its directories is pruned as the walk
-- prunes it ('isIgnoredEntryRoot'), or the file itself is ignored. Used by
-- import resolution to tell an ignored file from a missing one (GH #393).
pathIgnoredUnder :: (FilePath -> [AnnotatedPattern] -> FilePath -> Bool)
                 -> FilePath -> [AnnotatedPattern] -> FilePath -> Bool
pathIgnoredUnder shouldIgnoreFn scanRoot patterns path =
  let strip p = case p of
        ('.' : '/' : r) -> strip r
        _ -> p
      root = strip scanRoot
      rel0 = strip path
      rel | root `elem` ["", "."] = rel0
          | (root ++ "/") `isPrefixOf` rel0 = drop (length root + 1) rel0
          | otherwise = rel0
      comps = splitOnSlash rel
      dirs = if null comps then [] else init comps
      parents = scanl (</>) scanRoot dirs
      dirIgnored = or [ isIgnoredEntryRoot scanRoot shouldIgnoreFn d parent (parent </> d) patterns
                      | (parent, d) <- zip parents dirs ]
  in dirIgnored || shouldIgnoreFn scanRoot patterns (scanRoot </> rel)
  where
    splitOnSlash s = case break (== '/') s of
      (a, [])      -> [a | not (null a)]
      (a, _ : r)   -> [a | not (null a)] ++ splitOnSlash r

-- | Check if any negation pattern in the list matches the given path, or
-- covers a path inside it (i.e. the directory is an ancestor of the
-- negation target). This is used to re-include a directory that the
-- hardcoded list would prune, so that files inside it can be reached by
-- negation patterns. For example, @!dist\/keep\/**@ means the @dist@
-- directory at the root should not be pruned, because the negation target
-- lives inside it.
negationCovers :: FilePath -> [AnnotatedPattern] -> FilePath -> Bool
negationCovers scanRoot patterns dirPath =
  let relDir = relativize scanRoot dirPath
  in any (\ap -> apNegate ap && coversPath (apPattern ap) relDir) patterns
  where
    -- A negation pattern covers a directory if it matches the directory
    -- path directly, or if the directory is an ancestor of the pattern's
    -- literal prefix (so files inside the directory would match the
    -- negation).
    coversPath (WildcardPattern p) path =
      matches path (WildcardPattern p)
      || dirIsAncestorOf p path
    coversPath other path = matches path other

-- | Make a path relative to the scan root, stripping any leading @./@.
relativize :: FilePath -> FilePath -> FilePath
relativize root path
  | root == "." = stripLeadingDotSlash path
  | root `isPrefixOf` path = drop (length root + 1) path  -- +1 for the /
  | otherwise = path
  where
    stripLeadingDotSlash ('.':'/':rest) = rest
    stripLeadingDotSlash s = s

-- | Check if a directory path is an ancestor of a pattern's literal path.
-- For example, @dist@ is an ancestor of @dist\/keep\/**@, so the @dist@
-- directory should not be pruned when a negation targets @dist\/keep\/**@.
dirIsAncestorOf :: String -> FilePath -> Bool
dirIsAncestorOf patternPath dirPath =
  let normDir = stripDotSlash dirPath
      normPat = stripDotSlash (takeLiteralPrefix patternPath)
  in not (null normPat) && not (null normDir)
     && normPat /= normDir
     && (normDir ++ "/") `isPrefixOf` normPat
  where
    stripDotSlash ('.':'/':rest) = rest
    stripDotSlash s = s
    -- Extract the literal (non-wildcard) prefix of a pattern path
    takeLiteralPrefix = takeWhile (/= '*')

-- | Check if a file has a supported extension (using config-driven
-- extensions). A COBOL extension matches without case (@.CBL@).
isSupportedWith :: String -> Map FileCategory [String] -> Bool
isSupportedWith f extMap = normaliseCobolExtension (takeExtension f) `elem` concat (Map.elems extMap)
