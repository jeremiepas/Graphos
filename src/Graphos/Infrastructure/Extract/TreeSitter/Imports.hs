{-# LANGUAGE OverloadedStrings #-}
-- | @imports@ edges for Go, Rust, Ruby, Java, Kotlin, Python, C and C++
-- (tree-sitter mode).
--
-- TypeScript import edges are derived purely from the specifier text
-- ('Graphos.Infrastructure.Extract.TreeSitter.Resolver'). The languages here
-- need repository context to tell an internal import from an external one —
-- the nearest @go.mod@, the Cargo manifests of the crate and its workspace,
-- the JVM source roots, the files on disk — so resolution here runs in IO,
-- after the pure AST conversion, and appends its edges to the file's
-- 'Extraction'.
--
-- Two steps:
--
--   1. 'collectImportSites' (pure) reads the import sites off the AST: Go
--      @import_spec@s, Rust @use_declaration@s (anywhere, including function
--      bodies and inline modules), Ruby @require@ / @require_relative@ calls
--      with a literal string argument, Java/Kotlin @import_declaration@s
--      (plain, @static@ and wildcard), Python @import@ and @from … import@
--      statements (anywhere, including function bodies and
--      @if TYPE_CHECKING:@ blocks).
--   2. 'resolveImportSites' (IO) maps each site to its imported units and
--      'importEdgesFor' turns them into edges of the TypeScript shape:
--      @<file module node> -imports-> <placeholder>@, where the placeholder's
--      @source_file@ is the imported repo file (internal) or
--      @external:<spec>@ (external).
--
-- Python resolves against source roots discovered once per build
-- ('discoverPythonRoots', python-import-resolution D2) and handed to the
-- per-file step in an 'ImportContext'; see 'resolvePythonSites'.
--
-- C and C++ @#include@ directives resolve against the including directory
-- and the include roots discovered once per build ('includeContext'), held in
-- the same 'ImportContext'; see 'resolveIncludeSite'.
--
-- Go imports a /package/ (a directory). An internal package import becomes
-- one edge per non-test @.go@ file of the package directory, each with
-- weight @1/n@ and @package_files = n@ in the edge metadata, so that every
-- edge target is a file and file-level consumers keep working.
module Graphos.Infrastructure.Extract.TreeSitter.Imports
  ( -- * Import sites (pure)
    ImportLang(..)
  , ImportSite(..)
  , importLangForGrammar
  , collectImportSites
    -- * Resolution (IO)
  , ImportTarget(..)
  , ResolvedImport(..)
  , resolveImportSites
  , resolvePythonSites
  , importsFor
  , pythonImports
  , pythonCallBindings
  , discoverPythonContext
  , pythonContext
  , pythonRootsFor
  , pythonStdlib
  , saveImportContext
  , loadImportContext
  , pythonImportCounts
  , includeContext
  , IncludeResolution(..)
  , resolveIncludeSite
  , elixirModulePath
  , includeCounts
  , cFamilyExtensions
  , shellExtensions
  , resolveShellSource
  , shellSourceCounts
  , shellExternalId
  , TerraformTarget(..)
  , resolveTerraformSource
  , terraformModuleDir
  , terraformExternalId
  , terraformModuleCounts
    -- * Edges (pure)
  , importEdgesFor
  , withImportEdges
    -- * Exposed for tests
  , UsePath(..)
  , parseUseTree
  , parseGoModule
  , CargoManifest(..)
  , parseCargoManifest
  ) where

import Control.Exception (SomeException, try)
import Control.Monad (filterM, guard)
import Data.Aeson (Value(..), decode, encode, object, (.=))
import qualified Data.ByteString.Lazy as BL
import qualified Data.Aeson.KeyMap as KM
import Data.Char (isAlphaNum, isSpace, isAlpha, toLower, toUpper)
import Numeric (showHex)
import Data.List (isPrefixOf, isSuffixOf, nub, partition, sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, listToMaybe, mapMaybe)
import Data.Ord (Down(..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Text.Short (fromText, toText)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath (dropTrailingPathSeparator, splitDirectories, takeBaseName, takeDirectory, takeExtension, takeFileName, (</>), (<.>))

import Graphos.Domain.Types
  ( Node(..), Edge(..), Extraction(..), NodeId, FileType(..), Relation(..)
  , Confidence(..), EdgeId(..), bitNodeKind, bitNodeExtra, setFieldPresent
  , PendingCall(..), PendingScope(..)
  )
import Graphos.Domain.Extraction (ImportContext(..), RootNames(..))
import Graphos.Domain.Config (Granularity(..))
import Graphos.Infrastructure.Extract.TreeSitter.Core (TSNodeInfo(..), childByField)
import Graphos.Infrastructure.Extract.TreeSitter.Convert
  ( makeNodeId, tsNodesToExtraction, normalizeTree, CallBindings(..), ScopedBindings(..), noCallBindings )
import Graphos.Infrastructure.Extract.TreeSitter.Core (mkSourceFile, extractedSourceFile, defaultTruncationBudget, truncateText, cFamilyExtensions, shellExtensions)
import Graphos.Infrastructure.Extract.TreeSitter.Shell
  ( ShellSource(..), shellSources, ShellCommand(..), shellCommands )
import Graphos.Infrastructure.Extract.TreeSitter.Resolver (resolveDots)
import Graphos.Infrastructure.Extract.TreeSitter.Terraform
  ( TerraformModuleSource(..), terraformModuleSources, isLocalModuleSource )
import Graphos.Infrastructure.Extract.ImportResolution (normalisePath)

-- ───────────────────────────────────────────────
-- Import sites
-- ───────────────────────────────────────────────

data ImportLang = LangGo | LangRust | LangRuby | LangJava | LangKotlin | LangPython | LangC
  | LangScala | LangElixir | LangShell | LangTerraform
  deriving (Eq, Show)

-- | Languages handled here, by tree-sitter grammar name. Kotlin is parsed by
-- the Java grammar (see @Wiring.getGrammarPtr@), so its import declarations
-- arrive in the same shape and resolve the same way — against @.kt@ files
-- first, then @.java@ ones, since Kotlin/Java interop is normal.
importLangForGrammar :: String -> Maybe ImportLang
importLangForGrammar "go"     = Just LangGo
importLangForGrammar "rust"   = Just LangRust
importLangForGrammar "ruby"   = Just LangRuby
importLangForGrammar "java"   = Just LangJava
importLangForGrammar "kotlin" = Just LangKotlin
importLangForGrammar "python" = Just LangPython
importLangForGrammar "c"      = Just LangC
importLangForGrammar "cpp"    = Just LangC
importLangForGrammar "objc"   = Just LangC  -- #import / #include, read like C includes
importLangForGrammar "scala"  = Just LangScala
importLangForGrammar "elixir" = Just LangElixir
importLangForGrammar "bash"   = Just LangShell
importLangForGrammar "hcl"    = Just LangTerraform
importLangForGrammar _        = Nothing

-- | True for the JVM languages resolved by 'resolveJvm'.
isJvmLang :: ImportLang -> Bool
isJvmLang l = l == LangJava || l == LangKotlin || l == LangScala

-- | Source-file extensions a JVM import may resolve to, in preference order.
jvmExtensions :: ImportLang -> [String]
jvmExtensions LangKotlin = [".kt", ".java"]
jvmExtensions LangScala  = [".scala", ".java"]
jvmExtensions _          = [".java"]

-- | Conventional source-root suffixes of a JVM project, nearest-first.
jvmRootSuffixes :: ImportLang -> [FilePath]
jvmRootSuffixes l =
  [ "src" </> "main" </> d | d <- dirs ] ++ [ "src" </> "test" </> d | d <- dirs ]
  where dirs = case l of
          LangKotlin -> ["kotlin", "java"]
          LangScala  -> ["scala", "java"]
          _          -> ["java"]

-- | One import statement (Go: one @import_spec@; Python: one module of an
-- @import@ statement, or one @from … import@ statement).
data ImportSite = ImportSite
  { siteLang       :: !ImportLang
  , siteVia        :: !Text          -- ^ @import@, @use@, @require@, @require_relative@, @from@
  , siteSpec       :: !Text          -- ^ Go path / Rust use-tree text / Ruby string, unquoted;
                                     --   Python dotted module (empty for @from . import x@)
  , siteAlias      :: !(Maybe Text)  -- ^ Go import name (@m@, @_@, @.@)
  , siteLine       :: !Int           -- ^ 1-based
  , siteInlineMods :: ![Text]        -- ^ Rust: enclosing inline @mod x { }@, outermost first
  , siteLevel      :: !Int           -- ^ Python: number of leading dots (0 = absolute)
  , siteNames      :: ![Text]        -- ^ Python @from m import a, b as c@: @a@, @b@ (aliases dropped)
  , siteStar       :: !Bool          -- ^ Python @from m import *@
  , siteDeferred   :: !Bool          -- ^ Python: in a function body or under @if TYPE_CHECKING:@
  } deriving (Eq, Show)

-- | A site with no Python-only field set.
plainSite :: ImportLang -> Text -> Text -> Maybe Text -> Int -> [Text] -> ImportSite
plainSite lang via spec alias line mods = ImportSite lang via spec alias line mods 0 [] False False

-- | Read the import sites of one file's AST.
collectImportSites :: ImportLang -> [TSNodeInfo] -> [ImportSite]
collectImportSites LangPython = concatMap (pythonSites False)
collectImportSites LangC = concatMap includeSites
collectImportSites LangElixir = elixirSites
collectImportSites LangShell =
  map (\s -> plainSite LangShell (ssVia s) (ssPath s) Nothing (ssLine s) []) . shellSources
collectImportSites lang = concatMap (go [])
  where
    go mods n = case (lang, tsnType n) of
      (LangGo, "import_spec") -> maybe [] pure (goSite n)
      (LangRust, "use_declaration") -> maybe [] pure (rustSite mods n)
      (LangRust, "mod_item")
        | Just name <- inlineModName n -> concatMap (go (mods ++ [name])) (tsnChildren n)
      (LangRuby, t)
        | t `elem` ["call", "method_call"], Just s <- rubySite n ->
            s : concatMap (go mods) (tsnChildren n)
      (LangScala, "import_declaration") -> scalaSites n
      (lang', "import_declaration") | isJvmLang lang' ->
        case jvmSite n of
          Just s  -> s : concatMap (go mods) (tsnChildren n)
          Nothing -> concatMap (go mods) (tsnChildren n)
      _ -> concatMap (go mods) (tsnChildren n)

    line n = tsnStartRow n + 1

    goSite n =
      let named = filter tsnIsNamed (tsnChildren n)
          pathNode = listToMaybe [c | c <- named, tsnType c `elem` ["interpreted_string_literal", "raw_string_literal"]]
          alias = listToMaybe [tsnText c | c <- named, tsnType c `elem` ["package_identifier", "blank_identifier", "dot"]]
      in case pathNode of
           Just p | let spec = unquote (tsnText p), validSpec spec ->
             Just (plainSite LangGo "import" spec alias (line n) [])
           _ -> Nothing

    rustSite mods n =
      case [c | c <- tsnChildren n, tsnIsNamed c, tsnType c `notElem` ["visibility_modifier", "attribute_item"]] of
        (arg : _) -> Just (plainSite LangRust "use" (normalizeSpace (tsnText arg)) Nothing (line n) mods)
        [] -> Nothing

    inlineModName n
      | any ((== "declaration_list") . tsnType) (tsnChildren n) =
          listToMaybe [stripRaw (tsnText c) | c <- tsnChildren n, tsnType c == "identifier"]
      | otherwise = Nothing

    rubySite n = case tsnChildren n of
      (fn : rest)
        | tsnType fn == "identifier", tsnText fn `elem` ["require", "require_relative"]
        , not (any (\c -> tsnType c `elem` [".", "&.", "::"]) rest) ->
            case [a | al <- rest, tsnType al == "argument_list", a <- filter tsnIsNamed (tsnChildren al)] of
              (s : _) | tsnType s == "string"
                      , not (any ((== "interpolation") . tsnType) (tsnChildren s))
                      , let spec = unquote (tsnText s), validSpec spec ->
                  Just (plainSite LangRuby (tsnText fn) spec Nothing (line n) [])
              _ -> Nothing
      _ -> Nothing

    -- `import a.b.C;`, `import a.b.*;`, `import static a.b.C.m;` — Java and
    -- Kotlin (which omits the `;`). The `static` keyword is recorded in
    -- 'siteVia' because it changes what the specifier names: a member of a
    -- class, not the class itself.
    jvmSite n =
      let raw = T.strip (tsnText n)
          withoutImport = T.strip (fromMaybe raw (T.stripPrefix "import" raw))
          (isStatic, rest) = case T.stripPrefix "static" withoutImport of
            -- a class named `staticFoo` must not lose its first six letters
            Just r | maybe True isSpace (fst <$> T.uncons r) -> (True, T.strip r)
            _ -> (False, withoutImport)
          spec = T.strip (T.dropWhileEnd (\c -> c == ';' || isSpace c) rest)
      in if T.null spec || not (validSpec (T.filter (/= '*') spec))
           then Nothing
           else Just (plainSite lang (if isStatic then "import static" else "import")
                                 spec Nothing (line n) [])

-- | Strip one pair of surrounding quotes / backticks.
unquote :: Text -> Text
unquote t
  | T.length t >= 2, T.head t `elem` q, T.last t == T.head t = T.init (T.tail t)
  | otherwise = t
  where q = "'\"`" :: String

-- | A specifier usable as a target: non-empty, no whitespace, quotes or
-- control characters.
validSpec :: Text -> Bool
validSpec s = not (T.null s) && T.all ok s
  where ok c = not (isSpace c) && c `notElem` ("'\"`{}#$" :: String) && c >= ' '

normalizeSpace :: Text -> Text
normalizeSpace = T.unwords . T.words

stripRaw :: Text -> Text
stripRaw t = fromMaybe t (T.stripPrefix "r#" t)

-- Python sites ────────────────────────────────────

-- | The import sites of a Python AST (python-import-resolution, "Python
-- import sites"): one site per module of an @import a, b.c as d@ statement,
-- one site per @from … import …@ statement, wherever the statement stands.
-- @deferred@ is set inside a function body and under @if TYPE_CHECKING:@.
-- @from __future__ import x@ is its own node type (@future_import_statement@)
-- and is not an import of a module. A docstring is a @string@ node, so text
-- that only mentions an import yields nothing.
pythonSites :: Bool -> TSNodeInfo -> [ImportSite]
pythonSites deferred n = case tsnType n of
  "import_statement" ->
    [ pySite "import" 0 m [] False
    | c <- tsnChildren n, tsnFieldName c == Just "name", Just m <- [importedName c] ]
  "import_from_statement" -> maybe [] pure fromSite
  "function_definition" -> concatMap (pythonSites True) (tsnChildren n)
  "if_statement"
    | Just cond <- childByField "condition" n, isTypeChecking cond ->
        [ s | c <- tsnChildren n
            , s <- pythonSites (deferred || tsnFieldName c == Just "consequence") c ]
  _ -> concatMap (pythonSites deferred) (tsnChildren n)
  where
    pySite via level m names star =
      ImportSite LangPython via m Nothing (tsnStartRow n + 1) [] level names star deferred

    fromSite = do
      modNode <- childByField "module_name" n
      (level, m) <- case tsnType modNode of
        "dotted_name" -> (,) 0 <$> dotted modNode
        "relative_import" ->
          let lvl = sum [ T.count "." (tsnText c) | c <- tsnChildren modNode, tsnType c == "import_prefix" ]
          in case [ c | c <- tsnChildren modNode, tsnType c == "dotted_name" ] of
               (d : _) -> (,) lvl <$> dotted d
               []      -> Just (lvl, "")
        _ -> Nothing
      guard (level > 0 || not (T.null m))
      let names = [ nm | c <- tsnChildren n, tsnFieldName c == Just "name", Just nm <- [importedName c] ]
          star = any ((== "wildcard_import") . tsnType) (tsnChildren n)
      pure (pySite "from" level m names star)

    -- `a.b` or `a.b as c` → `a.b`
    importedName c = case tsnType c of
      "dotted_name"    -> dotted c
      "aliased_import" -> childByField "name" c >>= dotted
      _                -> Nothing

    dotted c =
      let t = T.filter (not . isSpace) (tsnText c)
      in if validDotted t then Just t else Nothing

    isTypeChecking c =
      let t = T.filter (not . isSpace) (tsnText c)
      in t == "TYPE_CHECKING" || ".TYPE_CHECKING" `T.isSuffixOf` t

-- | A dotted Python name: identifiers separated by single dots.
validDotted :: Text -> Bool
validDotted t = not (T.null t) && all isIdent (T.splitOn "." t)
  where
    isIdent w = case T.uncons w of
      Just (c, _) -> (isAlpha c || c == '_') && T.all (\x -> isAlphaNum x || x == '_') w
      Nothing     -> False

-- ───────────────────────────────────────────────
-- Resolution
-- ───────────────────────────────────────────────

-- | What an imported unit points at.
data ImportTarget
  = TargetFiles ![FilePath]  -- ^ repo file(s); several for a Go package
  | TargetExternal !Text     -- ^ package / crate / gem / stdlib
  deriving (Eq, Ord, Show)

data ResolvedImport = ResolvedImport
  { riSite   :: !ImportSite
  , riUnit   :: !Text           -- ^ the imported unit (Go path, Rust path, Ruby spec)
  , riTarget :: !ImportTarget
  } deriving (Eq, Show)

-- | Resolve the sites of @file@. Units that cannot be classified (a Rust
-- path whose first segment is a local item, a relative require to a missing
-- file) are dropped rather than turned into placeholder targets.
resolveImportSites :: FilePath -> [ImportSite] -> IO [ResolvedImport]
resolveImportSites _ [] = pure []
resolveImportSites file sites@(s0 : _) = case siteLang s0 of
  LangGo   -> do
    gm <- findGoModule (takeDirectory file)
    concat <$> mapM (resolveGo gm) sites
  LangRust -> do
    mctx <- loadRustContext file
    case mctx of
      Nothing  -> pure []
      Just ctx -> concat <$> mapM (resolveRust ctx file) sites
  LangRuby -> do
    root <- findRubyRoot (takeDirectory file)
    catMaybes <$> mapM (resolveRuby root file) sites
  l | isJvmLang l -> catMaybes <$> mapM (resolveJvm file) sites
  _ -> pure []

-- | Walk up from @dir@ (inclusive) to the filesystem root.
ancestors :: FilePath -> [FilePath]
ancestors d =
  let p = takeDirectory d
  in if p == d || null d then [d] else d : ancestors p

firstExisting :: [FilePath] -> IO (Maybe FilePath)
firstExisting = fmap listToMaybe . filterM doesFileExist

readTextSafe :: FilePath -> IO (Maybe Text)
readTextSafe p = do
  r <- try (TIO.readFile p) :: IO (Either SomeException Text)
  pure (either (const Nothing) Just r)

-- Go ──────────────────────────────────────────────

-- | The @module@ path declared by a go.mod file.
parseGoModule :: Text -> Maybe Text
parseGoModule src = listToMaybe
  [ unquote rest
  | l <- T.lines src
  , Just r <- [T.stripPrefix "module" (T.strip l)]
  , maybe False (\(c, _) -> isSpace c || c == '"') (T.uncons r)
  , let rest = T.strip (fst (T.breakOn "//" r))
  , not (T.null rest)
  ]

-- | Nearest go.mod at or above @dir@: (module directory, module path).
findGoModule :: FilePath -> IO (Maybe (FilePath, Text))
findGoModule dir = go (ancestors dir)
  where
    go [] = pure Nothing
    go (d : ds) = do
      let gm = d </> "go.mod"
      ex <- doesFileExist gm
      if not ex then go ds else do
        src <- readTextSafe gm
        case src >>= parseGoModule of
          Just m  -> pure (Just (d, m))
          Nothing -> go ds

resolveGo :: Maybe (FilePath, Text) -> ImportSite -> IO [ResolvedImport]
resolveGo gm site =
  let spec = siteSpec site
      ext = pure [ResolvedImport site spec (TargetExternal spec)]
  in case gm of
       Just (modDir, modPath)
         | spec == modPath || (modPath <> "/") `T.isPrefixOf` spec -> do
             let rel = T.unpack (T.drop (T.length modPath + 1) spec)
                 pkgDir = if null rel then modDir else modDir </> rel
             files <- goPackageFiles pkgDir
             pure [ResolvedImport site spec (TargetFiles files) | not (null files)]
       _ -> ext

-- | Non-test .go files of a package directory, sorted.
goPackageFiles :: FilePath -> IO [FilePath]
goPackageFiles dir = do
  isDir <- doesDirectoryExist dir
  if not isDir then pure [] else do
    entries <- listDirectory dir
    let cands = [dir </> e | e <- sort entries, takeExtension e == ".go", not ("_test.go" `isSuffixOf` e)]
    filterM doesFileExist cands

-- JVM (Java, Kotlin) ──────────────────────────────

-- | Resolve one JVM import. Internal types map to their source file (if it
-- exists on disk); types not found in the corpus fall back to an @external:@
-- target keyed under the dotted name. The importing file is never its own
-- target.
--
-- What the specifier names depends on the two keywords:
--
-- @
-- import a.b.C;          -- the file a\/b\/C.java
-- import a.b.*;          -- every source file of the directory a\/b
-- import static a.b.C.m; -- the file a\/b\/C.java (m is a member of C)
-- import static a.b.C.*; -- the file a\/b\/C.java
-- @
--
-- Kotlin uses the same shapes without the trailing @;@ and resolves to a
-- @.kt@ file first ('jvmExtensions').
resolveJvm :: FilePath -> ImportSite -> IO (Maybe ResolvedImport)
resolveJvm file site
  | T.null spec = pure Nothing
  | isWild && not isStatic = do
      found <- wildJvmFiles lang roots (relOf segs)
      pure $ Just $ case filter (/= file) found of
        [] -> external
        fs -> ResolvedImport site spec (TargetFiles fs)
  | otherwise = do
      found <- firstExisting [ p | r <- roots, e <- jvmExtensions lang
                             , let p = r </> relOf typeSegs ++ e, p /= file ]
      pure $ Just $ maybe external (\p -> ResolvedImport site spec (TargetFiles [p])) found
  where
    lang = siteLang site
    spec = siteSpec site
    isStatic = siteVia site == "import static"
    isWild = ".*" `T.isSuffixOf` spec
    segs = T.splitOn "." (if isWild then T.dropEnd 2 spec else spec)
    -- `import static a.b.C.m` names the member m of the type a.b.C; every
    -- other non-wildcard form names the type itself.
    typeSegs | isStatic, not isWild, length segs > 1 = init segs
             | otherwise = segs
    relOf = T.unpack . T.intercalate "/"
    roots = jvmSourceRoots lang file
    external = ResolvedImport site spec (TargetExternal spec)

-- | Candidate source roots of a JVM file, nearest first: every ancestor
-- directory (a package-path ancestor holds @a/b/C.java@ directly), then that
-- ancestor's conventional @src/main/java@ and @src/test/java@ roots (plus the
-- @kotlin@ ones for Kotlin) — so a class under @src/test/java@ resolves an
-- import of a class that lives only under @src/main/java@, which no ancestor
-- of the test file contains.
jvmSourceRoots :: ImportLang -> FilePath -> [FilePath]
jvmSourceRoots lang file =
  nub (concatMap rootsOf (ancestors (takeDirectory file)))
  where
    rootsOf d = d : [ d </> suffix | suffix <- jvmRootSuffixes lang ]

-- | All source files directly under @relDir@ in any candidate source root,
-- for a wildcard package import.
wildJvmFiles :: ImportLang -> [FilePath] -> FilePath -> IO [FilePath]
wildJvmFiles lang roots relDir = do
  results <- fmap concat $ mapM tryRoot roots
  pure (sort (nub results))
  where
    tryRoot d = do
      let dir = d </> relDir
      isDir <- doesDirectoryExist dir
      if not isDir then pure [] else do
        entries <- listDirectory dir
        pure [ dir </> e | e <- entries, takeExtension e `elem` jvmExtensions lang ]

-- Ruby ────────────────────────────────────────────

-- | Project root for @require@: the nearest directory holding a Gemfile, a
-- gemspec or a .git entry.
findRubyRoot :: FilePath -> IO (Maybe FilePath)
findRubyRoot dir = go (ancestors dir)
  where
    go [] = pure Nothing
    go (d : ds) = do
      gemfile <- doesFileExist (d </> "Gemfile")
      git <- (||) <$> doesDirectoryExist (d </> ".git") <*> doesFileExist (d </> ".git")
      spec <- if gemfile || git then pure False else hasGemspec d
      if gemfile || git || spec then pure (Just d) else go ds
    hasGemspec d = do
      r <- try (listDirectory d) :: IO (Either SomeException [FilePath])
      pure (either (const False) (any ((== ".gemspec") . takeExtension)) r)

resolveRuby :: Maybe FilePath -> FilePath -> ImportSite -> IO (Maybe ResolvedImport)
resolveRuby mRoot file site
  | siteVia site == "require_relative" || "./" `T.isPrefixOf` spec || "../" `T.isPrefixOf` spec =
      fmap internal <$> firstExisting [resolveDots (takeDirectory file </> withRb)]
  | "/" `T.isPrefixOf` spec = fmap internal <$> firstExisting [withRb]
  | otherwise = do
      -- Load-path candidates, in order: lib/ directories enclosing the file
      -- (a nested gem requiring its own files), <root>/lib, <root>, then a
      -- gem vendored as <root>/lib/<name>/ (its own load root, or with an
      -- inner lib/), <name> being the first segment of the specifier.
      let gemDir = takeWhile (/= '/') (T.unpack spec)
          libDirs = [d | d <- ancestors (takeDirectory file), takeFileName d == "lib", inRoot d]
                    ++ maybe [] (\r -> [ r </> "lib", r
                                       , r </> "lib" </> gemDir, r </> "lib" </> gemDir </> "lib" ]) mRoot
      found <- firstExisting [d </> withRb | d <- libDirs]
      pure $ Just $ maybe (ResolvedImport site spec (TargetExternal spec)) internal found
  where
    spec = siteSpec site
    withRb = let p = T.unpack spec in if takeExtension p == ".rb" then p else p <.> "rb"
    internal p = ResolvedImport site spec (TargetFiles [p])
    inRoot d = maybe True (\r -> d == r || under r d) mRoot

-- Python ──────────────────────────────────────────

-- | Files that make a directory a Python project root.
pythonProjectFiles :: [FilePath]
pythonProjectFiles = ["pyproject.toml", "setup.py", "setup.cfg"]

isPythonFile :: FilePath -> Bool
isPythonFile f = takeExtension f `elem` [".py", ".pyw"]

hasProjectFile :: FilePath -> IO Bool
hasProjectFile d = or <$> mapM (doesFileExist . (d </>)) pythonProjectFiles

-- | Top-level names of the Python standard library (CPython 3.13
-- @sys.stdlib_module_names@, public names, plus the modules removed since
-- 3.11 that older code still imports). An absolute import of one of them is
-- the standard library, whatever a root of the corpus holds: an installed
-- root comes after the standard library on @sys.path@. Only the directory of
-- a script, which comes first, can shadow it.
pythonStdlib :: Set.Set Text
pythonStdlib = Set.fromList $ T.words
  "abc aifc antigravity argparse array ast asynchat asyncio asyncore atexit audioop \
  \base64 bdb binascii bisect builtins bz2 cProfile calendar cgi cgitb chunk cmath cmd \
  \code codecs codeop collections colorsys compileall concurrent configparser contextlib \
  \contextvars copy copyreg crypt csv ctypes curses dataclasses datetime dbm decimal \
  \difflib dis distutils doctest email encodings ensurepip enum errno faulthandler fcntl \
  \filecmp fileinput fnmatch fractions ftplib functools gc genericpath getopt getpass \
  \gettext glob graphlib grp gzip hashlib heapq hmac html http idlelib imaplib imghdr imp \
  \importlib inspect io ipaddress itertools json keyword lib2to3 linecache locale logging \
  \lzma mailbox mailcap marshal math mimetypes mmap modulefinder msilib msvcrt \
  \multiprocessing netrc nis nntplib nt ntpath nturl2path numbers opcode operator optparse \
  \os ossaudiodev pathlib pdb pickle pickletools pipes pkgutil platform plistlib poplib \
  \posix posixpath pprint profile pstats pty pwd py_compile pyclbr pydoc pydoc_data \
  \pyexpat queue quopri random re readline reprlib resource rlcompleter runpy sched \
  \secrets select selectors shelve shlex shutil signal site smtpd smtplib sndhdr socket \
  \socketserver spwd sqlite3 sre_compile sre_constants sre_parse ssl stat statistics \
  \string stringprep struct subprocess sunau symtable sys sysconfig syslog tabnanny \
  \tarfile telnetlib tempfile termios textwrap this threading time timeit tkinter token \
  \tokenize tomllib trace traceback tracemalloc tty turtle turtledemo types typing \
  \unicodedata unittest urllib uu uuid venv warnings wave weakref webbrowser winreg \
  \winsound wsgiref xdrlib xml xmlrpc zipapp zipfile zipimport zlib zoneinfo"

-- | Discover the Python import context of a corpus, once per build
-- (python-import-resolution D2, "Python source roots"). The roots are:
--
--   1. every directory, within one of the @bounds@ and on the way to a
--      Python file of @files@, that holds a @pyproject.toml@, a @setup.py@ or
--      a @setup.cfg@, and its @src@ child when that exists;
--   2. for every Python file, the parent of the topmost directory of its
--      unbroken chain of directories holding an @__init__.py@ (read from
--      @files@), unless that parent is a namespace package of a root of the
--      first kind: a directory reached from it through identifier-named
--      directories only, such as @libs/langgraph/langgraph@ under
--      @libs/langgraph@. Its modules already resolve from that root under
--      their full dotted name, and as a root of its own it would answer an
--      absolute @import types@ with @langgraph/types.py@.
--
-- @bounds@ and @files@ must have the same path form; the result has it too.
discoverPythonContext :: [FilePath] -> [FilePath] -> IO ImportContext
discoverPythonContext bounds files = do
  let pyFiles = filter isPythonFile files
      initDirs = Set.fromList [ takeDirectory f | f <- pyFiles, takeFileName f == "__init__.py" ]
      dirs = Set.toList (Set.fromList
               [ d | f <- pyFiles, d <- ancestors (takeDirectory f), withinBounds bounds d ])
  roots <- rootsFrom dirs (`Set.member` initDirs) (map takeDirectory pyFiles)
  pure (pythonContext bounds False roots files)

-- | The context for known roots: the top-level names of every root and of
-- every script directory (see 'pythonRootsFor'), read off @files@.
pythonContext :: [FilePath] -> Bool -> [FilePath] -> [FilePath] -> ImportContext
pythonContext bounds configured roots files =
  ImportContext roots configured names (map dropTrailingPathSeparator bounds) [] Map.empty [] Map.empty
  where
    pyFiles = filter isPythonFile files
    initDirs = Set.fromList [ takeDirectory f | f <- pyFiles, takeFileName f == "__init__.py" ]
    scriptDirs = [ d | f <- pyFiles, let d = takeDirectory f
                     , not (Set.member d initDirs), not (any (`reaches` d) roots) ]
    keyDirs = Set.fromList (roots ++ scriptDirs)
    names = Map.fromListWith merge
      [ (d, entry)
      | f <- pyFiles, d <- ancestors (takeDirectory f), Set.member d keyDirs
      , Just entry <- [nameUnder d f] ]
    merge (RootNames a b) (RootNames c e) = RootNames (Set.union a c) (Set.union b e)
    nameUnder d f = case splitDirectories (relativeTo d f) of
      [m] | isPythonFile m, validDotted (T.pack (takeBaseName m)) ->
              Just (RootNames (Set.singleton (T.pack (takeBaseName m))) Set.empty)
      (p : _ : _) | validDotted (T.pack p) -> Just (RootNames Set.empty (Set.singleton (T.pack p)))
      _ -> Nothing

-- | @d@ is one of the @bounds@ or lies below one. No bound: anywhere.
withinBounds :: [FilePath] -> FilePath -> Bool
withinBounds [] _ = True
withinBounds bounds d = any (\b -> d == b || isUnder b d) (map dropTrailingPathSeparator bounds)

-- | The roots of one file when the context names none: its ancestors within
-- the bounds of the context stand for the corpus, and @__init__.py@ files
-- are looked up on disk.
fileLocalPythonRoots :: [FilePath] -> FilePath -> IO [FilePath]
fileLocalPythonRoots bounds file = do
  let dirs = filter (withinBounds bounds) (ancestors (takeDirectory file))
  initDirs <- Set.fromList <$> filterM (\d -> doesFileExist (d </> "__init__.py")) dirs
  rootsFrom dirs (`Set.member` initDirs) [takeDirectory file]

-- | Roots from candidate directories (project files are looked up on disk),
-- the set of package directories and the directories of the Python files.
rootsFrom :: [FilePath] -> (FilePath -> Bool) -> [FilePath] -> IO [FilePath]
rootsFrom dirs isInitDir fileDirs = do
  projectDirs <- filterM hasProjectFile dirs
  srcDirs <- filterM doesDirectoryExist [ d </> "src" | d <- projectDirs ]
  let chainRoots = [ r | d <- Set.toList (Set.fromList fileDirs)
                       , Just r <- [chainRootOf d]
                       , not (any (`namespaceOf` r) projectDirs) ]
  pure (Set.toList (Set.fromList (projectDirs ++ srcDirs ++ chainRoots)))
  where
    chainRootOf d
      | isInitDir d = Just (takeDirectory (climb d))
      | otherwise   = Nothing
    climb d = let p = takeDirectory d
              in if p /= d && isInitDir p then climb p else d
    namespaceOf p r = isUnder p r && reaches p r

-- | One root as an importing file sees it: whether it belongs to the file's
-- own project (an ancestor of the file, a configured root, or the file's
-- script directory), and the names it offers.
data PyRoot = PyRoot
  { prDir   :: !FilePath
  , prOwn   :: !Bool
  , prNames :: !RootNames
  }

-- | The ordered roots one importing file tries: the configured roots in the
-- order written; otherwise the discovered roots nearest first (ancestors of
-- the file, deeper first, then the rest in ascending path order). An empty,
-- unconfigured context falls back to the roots of the file alone.
--
-- A file whose directory is no package (no @__init__.py@, and not reached
-- from a root through identifier-named directories, which would make it a
-- namespace package) is a script: its own directory comes first, for that
-- file only, as it is the first entry of @sys.path@ when the script runs. So
-- @import helper@ next to @helper.py@ resolves in a directory of loose
-- scripts with no project file.
pythonRootsFor :: ImportContext -> FilePath -> IO [FilePath]
pythonRootsFor ctx file = map prDir <$> pyRootsFor ctx file

pyRootsFor :: ImportContext -> FilePath -> IO [PyRoot]
pyRootsFor ctx file
  | icPythonRootsConfigured ctx = mapM (\r -> PyRoot r True <$> namesOf r) (icPythonRoots ctx)
  | otherwise = do
      discovered <- if null (icPythonRoots ctx)
                      then fileLocalPythonRoots (icCorpusBounds ctx) file
                      else pure (icPythonRoots ctx)
      hasInit <- doesFileExist (dir </> "__init__.py")
      let isPackageDir = hasInit || any (`reaches` dir) discovered
          (anc, rest) = partition (`isUnder` file) discovered
          ordered = [ (r, True) | not isPackageDir, let r = dir ]
                 ++ [ (r, True) | r <- sortOn (Down . length) anc ]
                 ++ [ (r, False) | r <- sort rest, r /= dir ]
      mapM (\(r, own) -> PyRoot r own <$> namesOf r) ordered
  where
    dir = takeDirectory file
    namesOf r = maybe (namesOnDisk r) pure (Map.lookup r (icPythonNames ctx))

-- | Top-level names of a directory the context does not know (the fallback
-- with no corpus context): its @.py@ files, and its subdirectories that hold
-- an @__init__.py@ or a @.py@ file.
namesOnDisk :: FilePath -> IO RootNames
namesOnDisk d = do
  entries <- either (const []) id <$> (try (listDirectory d) :: IO (Either SomeException [FilePath]))
  pkgs <- filterM isPkg [ e | e <- entries, takeExtension e == "" ]
  pure (RootNames (Set.fromList [ T.pack (takeBaseName e) | e <- entries, takeExtension e == ".py" ])
                  (Set.fromList (map T.pack pkgs)))
  where
    isPkg e = do
      sub <- either (const []) id <$> (try (listDirectory (d </> e)) :: IO (Either SomeException [FilePath]))
      pure (any (\x -> takeExtension x == ".py") sub)

-- | The directory @d@ is the root @r@, or a package path below it: every
-- directory between them is named like a Python identifier.
reaches :: FilePath -> FilePath -> Bool
reaches r d = d == r || (isUnder r d && all (validDotted . T.pack) (splitDirectories (relativeTo r d)))

-- | @p@ lies strictly below the directory @dir@ (same path form).
isUnder :: FilePath -> FilePath -> Bool
isUnder dir p = withSlash dir `isPrefixOf` p && length p > length (withSlash dir)
  where withSlash d = if "/" `isSuffixOf` d then d else d ++ "/"

-- | @p@ relative to its ancestor @dir@ (see 'isUnder').
relativeTo :: FilePath -> FilePath -> FilePath
relativeTo dir p = drop (length dir + (if "/" `isSuffixOf` dir then 0 else 1)) p

-- | Resolve the import sites of one Python file. Each site comes back with
-- its targets: repository files (never the importing file itself), one
-- external module, or none when it is unresolved (python-import-resolution
-- D6: counted, nothing created).
--
-- * A top-level name of the standard library is @external:<name>@, unless
--   the file's script directory holds it or a root of the file's own project
--   holds a package of that name; another project never shadows it.
-- * Absolute @import a.b.c@ / @from a.b.c import *@: the file of the longest
--   prefix of @a.b.c@ some root holds (@__init__.py@ of a package first, as
--   the import system does), the roots tried in order. A root of the file's
--   own project offers its modules and packages; another root offers its
--   packages only (a namespace package shared between distributions, a
--   package of a sibling distribution), never a lone module such as
--   @b/logging.py@ or @b/utils.py@, which belongs to that other project.
-- * Absolute @from a.b import c@: per name, the submodule @a.b.c@ when one
--   exists (D3), else the file of @a.b@ as above.
-- * Relative (@from ..m import n@): one dot is the directory of the file,
--   each further dot one directory up; that directory must lie below a root,
--   then @m@ and the names resolve below it as for an absolute import.
-- * Nothing found: @external:<first name>@ when no root offers the first
--   name; unresolved otherwise.
--
-- Which names a root offers comes from the context (the corpus' Python
-- files, computed once per build), so a data directory named like a module
-- offers nothing. The target file itself is then checked on disk.
resolvePythonSites :: ImportContext -> FilePath -> [ImportSite] -> IO [(ImportSite, [ImportTarget])]
resolvePythonSites _ _ [] = pure []
resolvePythonSites ctx file sites = do
  roots <- pyRootsFor ctx file
  let offers first r = Set.member first (rnPackages (prNames r))
                       || (prOwn r && Set.member first (rnModules (prNames r)))
      scriptHolds first = case [ r | r <- roots, prDir r == takeDirectory file, prOwn r ] of
        (r : _) -> offers first r
        []      -> False
      -- A standard-library name is the standard library unless the file's
      -- own project shadows it: its script directory, or a package of an
      -- own root (Django's `proj/calendar/` next to `proj/manage.py`).
      ownPackage first r = prOwn r && Set.member first (rnPackages (prNames r))
      rootsHolding first
        | Set.member first pythonStdlib =
            if scriptHolds first then [ prDir r | r <- roots, offers first r ]
            else [ prDir r | r <- roots, ownPackage first r ]
        | otherwise = [ prDir r | r <- roots, offers first r ]
  mapM (\s -> (,) s . nub . filter (/= TargetFiles [file])
                <$> resolvePythonSite rootsHolding (map prDir roots) file s) sites

resolvePythonSite :: (Text -> [FilePath]) -> [FilePath] -> FilePath -> ImportSite -> IO [ImportTarget]
resolvePythonSite rootsHolding roots file site
  | siteLevel site == 0 = absolute
  | otherwise           = relative
  where
    segs = if T.null (siteSpec site) then [] else T.splitOn "." (siteSpec site)
    names = if siteStar site then [] else siteNames site
    files = map (\f -> TargetFiles [f]) . catMaybes

    absolute = case segs of
      [] -> pure []
      (first : _) -> do
        let candidates = rootsHolding first
        found <- if null names
          then pure <$> longestPrefixFile candidates segs
          else do
            modFile <- longestPrefixFile candidates segs
            mapM (\n -> maybe modFile Just <$> moduleFile candidates (segs ++ [n])) names
        pure $ case catMaybes found of
          [] -> [ TargetExternal first | null candidates ]
          _  -> files found

    relative = do
      let baseDir = iterate takeDirectory (takeDirectory file) !! (siteLevel site - 1)
      if not (any (`isUnder` baseDir) roots) then pure [] else do
        modFile <- moduleFileUnder baseDir segs
        if null names then pure (files [modFile]) else
          files <$> mapM (\n -> maybe modFile Just <$> moduleFileUnder baseDir (segs ++ [n])) names

-- | The file of a dotted module below @base@: the package's @__init__.py@,
-- else the module file. With no segment, the package @base@ itself.
moduleFileUnder :: FilePath -> [Text] -> IO (Maybe FilePath)
moduleFileUnder base [] = firstExisting [base </> "__init__.py"]
moduleFileUnder base segs =
  let p = foldl (</>) base (map T.unpack segs)
  in firstExisting [p </> "__init__.py", p <.> "py"]

-- | The file of a dotted module under the first root that holds it.
moduleFile :: [FilePath] -> [Text] -> IO (Maybe FilePath)
moduleFile roots segs = firstJustM [ moduleFileUnder r segs | r <- roots ]

-- | The file of the longest prefix of a dotted module some root holds.
longestPrefixFile :: [FilePath] -> [Text] -> IO (Maybe FilePath)
longestPrefixFile roots segs =
  firstJustM [ moduleFile roots (take k segs) | k <- [length segs, length segs - 1 .. 1] ]

firstJustM :: [IO (Maybe a)] -> IO (Maybe a)
firstJustM [] = pure Nothing
firstJustM (m : ms) = m >>= maybe (firstJustM ms) (pure . Just)

-- | The call bindings of a file for
-- 'Graphos.Infrastructure.Extract.TreeSitter.Convert.tsNodesToExtractionWith',
-- and the step that adds its import edges ('withImportEdges'), from one
-- resolution of its import statements. Python's bindings come from
-- 'pythonImports' (issue #361); every other grammar gets 'noCallBindings',
-- its import names reaching the converter through their quoted specifier or
-- not at all.
importsFor :: ImportContext -> String -> FilePath -> [TSNodeInfo] -> IO (CallBindings, Extraction -> IO Extraction)
importsFor ctx grammar file roots = case (importLangForGrammar grammar, fileModuleNode file roots) of
  (Just LangPython, Just modNode) -> do
    (outcomes, bindings) <- pythonImports ctx file roots
    pure (bindings, pure . withPythonEdges modNode outcomes)
  _ -> pure (noCallBindings, withImportEdges ctx grammar file roots)

-- | One name a Python import statement binds, before resolution.
data PyBinding
  = PyName !Int !Text !Text !Text  -- ^ @from m import orig as local@: level, module, orig, local
  | PyModule !Int !Text !Text      -- ^ @import m as local@: level, module, receiver

-- | Where a Python import binds its names: the whole file (a module-level
-- statement, @if TYPE_CHECKING:@ included) or one function body, given as
-- its (row, column) range.
type PyScope = Maybe ((Int, Int), (Int, Int))

-- | The parts of an import site its resolution reads: two sites with the
-- same key resolve to the same targets.
siteKey :: ImportSite -> (Int, Text, [Text], Bool)
siteKey s = (siteLevel s, siteSpec s, siteNames s, siteStar s)

-- | Resolve the Python import statements of a file once, with
-- 'resolvePythonSites' (the resolver of the @imports@ edges, so a call
-- resolves through the same files the import edges reach), and derive both
-- the outcomes of its import sites (the @imports@ edges) and its call
-- bindings:
--
--   * @from m import f@ / @from m import f as g@ binds @f@ / @g@ to the name
--     @f@ of @m@'s file; when @m.f@ is itself a module (a submodule, D3) the
--     local name is a receiver bound to that module instead (@g.h()@);
--   * @import a.b@ binds the receiver @a.b@, @import a.b as m@ the receiver
--     @m@, to the file of the module @a.b@.
--
-- A module-level statement binds for the whole file, a statement in a
-- function body for that function only (nested functions included); one
-- directly in a class body binds nothing a call can see. A binding is kept
-- only when it names exactly the module it imports (not a longest-prefix
-- fallback such as @a.py@ for @import a.b@), that module is a repository
-- file other than the importing one, and no other import of the same scope
-- binds the same local name differently (a @try@/@except ImportError@ pair,
-- two branches). An external or unresolved import still counts as a binding
-- of its names for that check, so it makes them ambiguous rather than
-- leaving the other import to win. Star imports bind nothing.
pythonImports :: ImportContext -> FilePath -> [TSNodeInfo] -> IO ([(ImportSite, [ImportTarget])], CallBindings)
pythonImports ctx file roots = do
  let edgeSites = collectImportSites LangPython roots
      scoped = concatMap (pyBindings Nothing) roots
      reps = Map.elems (Map.fromList [ (siteKey s, s) | s <- edgeSites ++ concatMap (sitesOf . snd) scoped ])
  resolved <- resolvePythonSites ctx file reps
  let byKey = Map.fromList [ (siteKey s, ts) | (s, ts) <- resolved ]
      targetsOf s = Map.findWithDefault [] (siteKey s) byKey
      fileOf s = case targetsOf s of
        [TargetFiles [f]] -> Just f
        _                 -> Nothing
      byScope = Map.fromListWith (flip (++)) [ (sc, [resolveBinding fileOf b]) | (sc, b) <- scoped ]
      scopeMaps rs =
        let single = Map.mapMaybe (\rs' -> case nub rs' of
                                             [Just r] -> Just r
                                             _        -> Nothing)
                                  (Map.fromListWith (++) [ (local, [r]) | (local, r) <- rs ])
        in ( Map.fromList [ (l, (pythonModuleId f, orig)) | (l, Left (f, orig)) <- Map.toList single ]
           , Map.fromList [ (l, pythonModuleId f) | (l, Right f) <- Map.toList single ] )
      (names, modules) = maybe (Map.empty, Map.empty) scopeMaps (Map.lookup Nothing byScope)
      scopes = [ ScopedBindings from to ns ms
               | (Just (from, to), rs) <- Map.toList byScope
               , let (ns, ms) = scopeMaps rs
               , not (Map.null ns && Map.null ms) ]
  pure ([ (s, targetsOf s) | s <- edgeSites ], CallBindings names modules scopes)
  where
    site level m names = ImportSite LangPython "from" m Nothing 0 [] level names False False
    modSite level m = site level m []

    sitesOf (PyName level m orig _) = [modSite level m, site level m [orig]]
    sitesOf (PyModule level m _)    = [modSite level m]

    -- Left (file, name in it): a bare-call binding; Right file: a receiver.
    resolveBinding fileOf (PyName level m orig local) =
      let modFile = fileOf (modSite level m) >>= exactFor (segsOf m)
          sub = fileOf (site level m [orig]) >>= exactFor (segsOf m ++ [orig])
      in (local, case (sub, modFile) of
                   (Just f, Just mf) | f /= mf -> Just (Right f)
                   (Just f, Nothing)           -> Just (Right f)
                   (_, Just mf)                -> Just (Left (mf, orig))
                   _                           -> Nothing)
    resolveBinding fileOf (PyModule level m local) =
      (local, Right <$> (fileOf (modSite level m) >>= exactFor (segsOf m)))

    segsOf m = if T.null m then [] else T.splitOn "." m

    -- The file is the module named by these segments, not a shorter prefix
    -- of it (absolute resolution falls back to the longest prefix a root
    -- holds). No segment: the package of a relative @from . import x@.
    exactFor segs f
      | null segs = Just f
      | otherwise =
          let ds = splitDirectories f
              path = if takeFileName f == "__init__.py" then init ds else init ds ++ [takeBaseName f]
          in if length path >= length segs && map T.pack (lastN (length segs) path) == segs
               then Just f else Nothing
    lastN k xs = drop (length xs - k) xs

-- | The call bindings of a file's Python imports ('pythonImports').
pythonCallBindings :: ImportContext -> FilePath -> [TSNodeInfo] -> IO CallBindings
pythonCallBindings ctx file roots = snd <$> pythonImports ctx file roots

-- | The bindings of the Python import statements under a node, wherever
-- they stand (as 'pythonSites' reads them), each with the scope it binds
-- in. A function body opens a scope; a statement directly in a class body
-- binds a class attribute, which no bare call sees, so it is skipped.
pyBindings :: PyScope -> TSNodeInfo -> [(PyScope, PyBinding)]
pyBindings = go False
  where
    go inClass scope n = case tsnType n of
      "import_statement" | not inClass ->
        [ (scope, b) | c <- tsnChildren n, tsnFieldName c == Just "name", Just b <- [plain c] ]
      "import_from_statement" | not inClass ->
        map ((,) scope) (fromMaybe [] (fromBindings n))
      "function_definition" ->
        concatMap (go False (Just ((tsnStartRow n, tsnStartCol n), (tsnEndRow n, tsnEndCol n)))) (tsnChildren n)
      "class_definition" -> concatMap (go True scope) (tsnChildren n)
      _ -> concatMap (go inClass scope) (tsnChildren n)

    plain c = case tsnType c of
      "dotted_name" -> do
        m <- dotted c
        pure (PyModule 0 m m)
      "aliased_import" -> do
        m <- childByField "name" c >>= dotted
        a <- childByField "alias" c
        pure (PyModule 0 m (T.strip (tsnText a)))
      _ -> Nothing

    fromBindings n = do
      modNode <- childByField "module_name" n
      (level, m) <- case tsnType modNode of
        "dotted_name" -> (,) 0 <$> dotted modNode
        "relative_import" ->
          let lvl = sum [ T.count "." (tsnText c) | c <- tsnChildren modNode, tsnType c == "import_prefix" ]
          in case [ c | c <- tsnChildren modNode, tsnType c == "dotted_name" ] of
               (d : _) -> (,) lvl <$> dotted d
               []      -> Just (lvl, "")
        _ -> Nothing
      guard (level > 0 || not (T.null m))
      pure [ PyName level m orig local
           | c <- tsnChildren n, tsnFieldName c == Just "name"
           , Just (orig, local) <- [named c]
           , not (T.isInfixOf "." orig) ]

    named c = case tsnType c of
      "dotted_name" -> (\o -> (o, o)) <$> dotted c
      "aliased_import" -> do
        o <- childByField "name" c >>= dotted
        a <- childByField "alias" c
        pure (o, T.strip (tsnText a))
      _ -> Nothing

    dotted c =
      let t = T.filter (not . isSpace) (tsnText c)
      in if validDotted t then Just t else Nothing

-- | Save the import context of a full build next to its extraction cache, so
-- watch mode resolves changed files against the same roots.
saveImportContext :: FilePath -> ImportContext -> IO ()
saveImportContext outDir ctx = do
  r <- try (do createDirectoryIfMissing True (outDir </> "cache")
               BL.writeFile (importContextFile outDir) (encode ctx)) :: IO (Either SomeException ())
  either (const (pure ())) pure r

-- | The import context the last full build saved, if any.
loadImportContext :: FilePath -> IO (Maybe ImportContext)
loadImportContext outDir = do
  r <- try (BL.readFile (importContextFile outDir)) :: IO (Either SomeException BL.ByteString)
  pure (either (const Nothing) decode r)

importContextFile :: FilePath -> FilePath
importContextFile outDir = outDir </> "cache" </> "python-import-context.json"

-- Rust ────────────────────────────────────────────

-- | One path of an expanded use tree.
data UsePath = UsePath
  { upAbsolute :: !Bool    -- ^ leading @::@
  , upSegs     :: ![Text]  -- ^ segments, without a trailing @self@ or @*@
  , upGlob     :: !Bool
  , upAlias    :: !(Maybe Text)
  } deriving (Eq, Show)

-- | Expand a use-tree (@a::{b, c::d as e, f::*}@) into its paths. Returns
-- @[]@ for anything that does not tokenize as a use tree.
parseUseTree :: Text -> [UsePath]
parseUseTree raw = case tokenize (stripComments raw) of
  Nothing -> []
  Just ("::" : ts) -> map (\u -> u { upAbsolute = True }) (fst (pTree [] ts))
  Just ts -> fst (pTree [] ts)
  where
    mk segs glob alias =
      let segs' = if not (null segs) && last segs == "self" && length segs > 1 then init segs else segs
      in UsePath False segs' glob alias
    pTree pre ("{" : ts) = pList pre ts
    pTree pre ("*" : ts) = ([mk pre True Nothing], ts)
    pTree pre (x : ts) | isIdent x = pAfter (pre ++ [stripRaw x]) ts
    pTree _ ts = ([], ts)
    pAfter segs ("::" : ts) = pTree segs ts
    pAfter segs ("as" : a : ts) | isIdent a = ([mk segs False (Just a)], ts)
    pAfter segs ts = ([mk segs False Nothing], ts)
    pList pre = goL []
      where
        goL acc ("}" : rest) = (acc, rest)
        goL acc ts = case pTree pre ts of
          (ps, "," : rest) -> goL (acc ++ ps) rest
          (ps, "}" : rest) -> (acc ++ ps, rest)
          (ps, _)          -> (acc ++ ps, [])
    isIdent x = case T.uncons x of
      Just (c, _) -> isAlpha c || c == '_' || c == 'r'
      Nothing     -> False

-- | Split a use tree into @::@, @{@, @}@, @,@, @*@ and identifiers.
tokenize :: Text -> Maybe [Text]
tokenize t0 = go (T.stripStart t0)
  where
    go t
      | T.null t = Just []
      | "::" `T.isPrefixOf` t = ("::" :) <$> go (T.stripStart (T.drop 2 t))
      | T.head t `elem` ("{},*" :: String) = (T.singleton (T.head t) :) <$> go (T.stripStart (T.tail t))
      | isIdentChar (T.head t) =
          let (w, rest) = T.span (\c -> isIdentChar c || c == '#') t
          in (w :) <$> go (T.stripStart rest)
      | otherwise = Nothing
    isIdentChar c = isAlphaNum c || c == '_'

-- | Remove @//@ and @/* */@ comments.
stripComments :: Text -> Text
stripComments t
  | T.null t = t
  | "//" `T.isPrefixOf` t = stripComments (T.dropWhile (/= '\n') t)
  | "/*" `T.isPrefixOf` t = stripComments (T.drop 2 (snd (T.breakOn "*/" (T.drop 2 t))))
  | otherwise = let (a, b) = T.break (== '/') t
                in if T.null b then a
                   else if "//" `T.isPrefixOf` b || "/*" `T.isPrefixOf` b
                     then a <> " " <> stripComments b
                     else a <> "/" <> stripComments (T.tail b)

-- | The parts of a Cargo.toml this resolver needs.
data CargoManifest = CargoManifest
  { cmPackageName :: !(Maybe Text)
  , cmLibName     :: !(Maybe Text)
  , cmLibPath     :: !(Maybe Text)
  , cmIsWorkspace :: !Bool
  , cmDeps        :: !(Map.Map Text DepSpec)  -- ^ crate deps, keyed by code name (@-@ → @_@)
  , cmWsDeps      :: !(Map.Map Text DepSpec)  -- ^ @[workspace.dependencies]@
  } deriving (Eq, Show)

data DepSpec = DepSpec
  { dsPath      :: !(Maybe Text)
  , dsWorkspace :: !Bool
  } deriving (Eq, Show)

-- | Line-oriented reading of the Cargo.toml keys used for resolution.
parseCargoManifest :: Text -> CargoManifest
parseCargoManifest src = snd (foldl step ("", CargoManifest Nothing Nothing Nothing False Map.empty Map.empty) (T.lines src))
  where
    step (sec, cm) l0 =
      let l = T.strip (stripTomlComment l0)
      in if "[" `T.isPrefixOf` l
           then let s = T.strip (T.dropAround (\c -> c == '[' || c == ']') l)
                    cm' = case depTableName s of
                      Just (ws, name) -> addDep ws name (DepSpec Nothing False) cm
                      Nothing -> cm
                in (s, if s == "workspace" then cm' { cmIsWorkspace = True } else cm')
           else case T.breakOn "=" l of
             (k0, v0) | not (T.null v0) ->
               let k = T.strip (unquote (T.strip k0))
                   v = T.strip (T.drop 1 v0)
               in (sec, assign sec k v cm)
             _ -> (sec, cm)

    assign sec k v cm
      | sec == "package", k == "name" = cm { cmPackageName = Just (unquote v) }
      | sec == "lib", k == "name" = cm { cmLibName = Just (unquote v) }
      | sec == "lib", k == "path" = cm { cmLibPath = Just (unquote v) }
      | isDepSection sec = addDep (sec == "workspace.dependencies") k (inlineDep v) cm
      | Just (ws, name) <- depTableName sec = case k of
          "path"      -> updDep ws name (\d -> d { dsPath = Just (unquote v) }) cm
          "workspace" -> updDep ws name (\d -> d { dsWorkspace = v == "true" }) cm
          _           -> cm
      | otherwise = cm

    isDepSection s = any (`T.isSuffixOf` s) ["dependencies"] && not ("." `T.isSuffixOf` s)
    -- "[dependencies.foo]" / "[target.'x'.dev-dependencies.foo]" / "[workspace.dependencies.foo]"
    depTableName s =
      case T.breakOnEnd "dependencies." s of
        (pre, name) | not (T.null pre), not (T.null name), not (T.any (== '.') name) ->
          Just ("workspace.dependencies." `T.isPrefixOf` s, unquote name)
        _ -> Nothing

    inlineDep v
      | "{" `T.isPrefixOf` v = DepSpec (tomlKey "path" v) (tomlKey "workspace" v == Just "true")
      | otherwise = DepSpec Nothing False

    tomlKey key v =
      let body = T.dropAround (\c -> c == '{' || c == '}') v
          kvs = [ (T.strip a, T.strip (T.drop 1 b))
                | part <- T.splitOn "," body, let (a, b) = T.breakOn "=" part, not (T.null b) ]
      in unquote <$> lookup key kvs

    addDep ws name d cm =
      let k = T.replace "-" "_" name
      in if ws then cm { cmWsDeps = Map.insertWith (\_ old -> old) k d (cmWsDeps cm) }
               else cm { cmDeps = Map.insertWith (\_ old -> old) k d (cmDeps cm) }
    updDep ws name f cm =
      let k = T.replace "-" "_" name
      in if ws then cm { cmWsDeps = Map.adjust f k (cmWsDeps cm) }
               else cm { cmDeps = Map.adjust f k (cmDeps cm) }

    stripTomlComment l = case T.breakOn "#" l of
      (a, b) | T.null b -> a
             | even (T.count "\"" a) -> a
             | otherwise -> l

-- | A module: the file holding it, the directory its @mod x;@ children live
-- in, and its parent (Nothing for a crate root).
data RMod = RMod
  { rmFile     :: !FilePath
  , rmChildDir :: !FilePath
  , rmParent   :: !(Maybe RMod)
  }

data RustContext = RustContext
  { rcRoot       :: !RMod                        -- ^ crate root of the current file
  , rcFileMod    :: !RMod                        -- ^ module of the current file
  , rcCrates     :: !(Map.Map Text FilePath)     -- ^ workspace/path crates → lib root file
  , rcExternals  :: ![Text]                      -- ^ known external crate names
  }

stdCrates :: [Text]
stdCrates = ["std", "core", "alloc", "proc_macro", "test"]

-- | Crate context of a Rust file: its Cargo package, crate root, module,
-- and the path/workspace crates it can name.
loadRustContext :: FilePath -> IO (Maybe RustContext)
loadRustContext file = do
  mCrate <- findFileUp "Cargo.toml" (takeDirectory file)
  case mCrate of
    Nothing -> pure Nothing
    Just crateToml -> do
      cm <- maybe (parseCargoManifest "") parseCargoManifest <$> readTextSafe crateToml
      let crateDir = takeDirectory crateToml
          srcDir = crateDir </> "src"
      wsDeps <- if cmIsWorkspace cm then pure (cmWsDeps cm, crateDir) else do
        mWs <- findWorkspace (takeDirectory crateDir)
        pure (fromMaybe (Map.empty, crateDir) mWs)
      ownLib <- libRootOf crateDir cm
      let ownNames = mapMaybe id [ T.replace "-" "_" <$> cmLibName cm
                                 , T.replace "-" "_" <$> cmPackageName cm ]
      depCrates <- fmap catMaybes $ mapM (depCrate crateDir wsDeps) (Map.toList (cmDeps cm))
      root <- crateRootOf srcDir file ownLib
      fm <- fileModule srcDir root file
      let crates = Map.fromList ([(n, l) | Just l <- [ownLib], n <- ownNames] ++ depCrates)
      pure $ Just RustContext
        { rcRoot = root
        , rcFileMod = fm
        , rcCrates = crates
        , rcExternals = Map.keys (cmDeps cm) ++ Map.keys (fst wsDeps)
        }
  where
    -- nearest Cargo.toml with a [workspace] table above the crate
    findWorkspace d = go (ancestors d)
      where
        go [] = pure Nothing
        go (a : as) = do
          cm <- fmap parseCargoManifest <$> readTextSafe (a </> "Cargo.toml")
          case cm of
            Just m | cmIsWorkspace m -> pure (Just (cmWsDeps m, a))
            _ -> go as
    depCrate crateDir (wsDeps, wsDir) (name, ds) = do
      let mDir = case (dsPath ds, dsWorkspace ds) of
            (Just p, _) -> Just (resolveDots (crateDir </> T.unpack p))
            (Nothing, True) -> case Map.lookup name wsDeps >>= dsPath of
              Just p  -> Just (resolveDots (wsDir </> T.unpack p))
              Nothing -> Nothing
            _ -> Nothing
      case mDir of
        Nothing -> pure Nothing
        Just dir -> do
          cm <- maybe (parseCargoManifest "") parseCargoManifest <$> readTextSafe (dir </> "Cargo.toml")
          fmap (\l -> (name, l)) <$> libRootOf dir cm

findFileUp :: FilePath -> FilePath -> IO (Maybe FilePath)
findFileUp name dir = firstExisting [d </> name | d <- ancestors dir]

libRootOf :: FilePath -> CargoManifest -> IO (Maybe FilePath)
libRootOf dir cm = firstExisting (maybe [] (\p -> [resolveDots (dir </> T.unpack p)]) (cmLibPath cm) ++ [dir </> "src" </> "lib.rs"])

rootMod :: FilePath -> RMod
rootMod f = RMod f (takeDirectory f) Nothing

-- | The crate root a file belongs to: itself when it is a root (lib.rs,
-- main.rs, src/bin/*.rs, a file outside src/ such as tests/x.rs or build.rs),
-- otherwise the library root, else src/main.rs.
crateRootOf :: FilePath -> FilePath -> Maybe FilePath -> IO RMod
crateRootOf srcDir file ownLib
  | isRootFile srcDir file = pure (rootMod file)
  | otherwise = do
      m <- firstExisting (maybe [] pure ownLib ++ [srcDir </> "lib.rs", srcDir </> "main.rs"])
      pure (rootMod (fromMaybe file m))

isRootFile :: FilePath -> FilePath -> Bool
isRootFile srcDir file =
  not (under srcDir file)
    || file `elem` [srcDir </> "lib.rs", srcDir </> "main.rs"]
    || takeDirectory file == srcDir </> "bin"
    || (takeFileName file == "main.rs" && takeDirectory (takeDirectory file) == srcDir </> "bin")

under :: FilePath -> FilePath -> Bool
under dir f = take (length dir + 1) f == dir ++ "/"

-- | Module of a file, with its parent chain derived from the directory layout.
fileModule :: FilePath -> RMod -> FilePath -> IO RMod
fileModule srcDir root file
  | isRootFile srcDir file = pure (rootMod file)
  | takeFileName file == "mod.rs" = do
      let d = takeDirectory file
      parent <- dirModule (takeDirectory d)
      pure (RMod file d (Just parent))
  | otherwise = do
      let d = takeDirectory file
      parent <- dirModule d
      pure (RMod file (d </> takeBaseName file) (Just parent))
  where
    -- the module whose children live in directory @d@
    dirModule d
      | d == srcDir || not (under srcDir d) = pure root
      | otherwise = do
          m <- firstExisting [d <.> "rs", d </> "mod.rs"]
          case m of
            Just f -> fileModule srcDir root f
            Nothing -> do
              parent <- dirModule (takeDirectory d)
              pure (RMod (rmFile parent) d (Just parent))

childModule :: RMod -> Text -> IO (Maybe RMod)
childModule m seg = do
  let base = rmChildDir m </> T.unpack seg
  f <- firstExisting [base <.> "rs", base </> "mod.rs"]
  pure ((\p -> RMod p base (Just m)) <$> f)

-- | Module at a position: the file module plus enclosing inline modules.
moduleAt :: RustContext -> [Text] -> RMod
moduleAt ctx = foldl (\m name -> RMod (rmFile m) (rmChildDir m </> T.unpack name) (Just m)) (rcFileMod ctx)

resolveRust :: RustContext -> FilePath -> ImportSite -> IO [ResolvedImport]
resolveRust ctx file site = catMaybes <$> mapM one (parseUseTree (siteSpec site))
  where
    here = moduleAt ctx (siteInlineMods site)
    unitOf up = (if upAbsolute up then "::" else "") <> T.intercalate "::" (upSegs up) <> (if upGlob up then "::*" else "")
    ext up name = pure (Just (ResolvedImport site (unitOf up) (TargetExternal name)))
    one up = case upSegs up of
      [] -> pure Nothing
      (first : rest)
        | not (all validSpec (upSegs up)) -> pure Nothing
        | upAbsolute up -> case Map.lookup first (rcCrates ctx) of
            Just lib -> walkFrom up (rootMod lib) rest
            Nothing  -> ext up first
        | first == "crate" -> walkFrom up (rcRoot ctx) rest
        | first == "self"  -> walkFrom up here rest
        | first == "super" -> let (n, rest') = countSupers (first : rest)
                              in case nthParent n here of
                                   Just m  -> walkFrom up m rest'
                                   Nothing -> pure Nothing
        | otherwise -> do
            child <- childModule here first
            case child of
              Just _ -> walkFrom up here (first : rest)
              Nothing -> case Map.lookup first (rcCrates ctx) of
                Just lib -> walkFrom up (rootMod lib) rest
                Nothing
                  | first `elem` stdCrates || first `elem` rcExternals ctx -> ext up first
                  | otherwise -> pure Nothing   -- a local item (enum variant, type in scope)
    countSupers segs = let (s, r) = span (== "super") segs in (length s, r)
    nthParent :: Int -> RMod -> Maybe RMod
    nthParent 0 m = Just m
    nthParent n m = rmParent m >>= nthParent (n - 1)
    walkFrom up m segs = do
      target <- walk m segs
      pure $ if rmFile target == file
        then Nothing
        else Just (ResolvedImport site (unitOf up) (TargetFiles [rmFile target]))
    walk m [] = pure m
    walk m ("self" : _) = pure m
    walk m (s : ss) = do
      c <- childModule m s
      maybe (pure m) (`walk` ss) c

-- ───────────────────────────────────────────────
-- Edges
-- ───────────────────────────────────────────────

-- | Edges (and their target placeholders) from the module node @src@.
-- Shape matches the TypeScript import edges: internal targets are keyed by
-- the resolved file and carry it as @source_file@; external targets are
-- keyed under @external@ with @source_file = external:<name>@.
importEdgesFor :: NodeId -> [ResolvedImport] -> ([Edge], [Node])
importEdgesFor src rs = unzip (concatMap edgesOf rs)
  where
    edgesOf ri = case riTarget ri of
      TargetExternal name ->
        [mk ri 1.0 Nothing (makeNodeId (mkSourceFile "external" "") "External" name) name ("external:" <> name)]
      TargetFiles fs ->
        let n = length fs
            w = 1 / fromIntegral n
        in [ mk ri w (if n > 1 then Just n else Nothing)
                (makeNodeId (mkSourceFile f "") "Module" (T.pack (takeBaseName f))) (T.pack (takeBaseName f)) (T.pack f)
           | f <- fs ]
    mk ri w mN tid label sf =
      ( Edge
          { edgeId = EdgeId (src <> "->" <> tid <> ":imports")
          , edgeSource = src
          , edgeTarget = tid
          , edgeRelation = Imports
          , edgeConfidence = Confidence 1.0
          , edgeWeight = w
          , edgeExtra = Just (extraOf ri mN)
          }
      , Node
          { nodeId = tid
          , nodeLabel = fromText label
          , nodeFileType = CodeFile
          , nodeSourceFile = fromText sf
          , nodeSource = Nothing
          , nodeLineStart = Nothing
          , nodeLineEnd = Nothing
          , nodeSignature = Nothing
          , nodeCommunityId = Nothing
          , nodeKind = Just (fromText "External")
          , nodeDegree = Nothing
          , nodeIsBridge = Nothing
          , nodeExtra = Nothing
          , nodePresentBits = bitNodeKind
          }
      )
    extraOf :: ResolvedImport -> Maybe Int -> Value
    extraOf ri mN = object $
      [ "lang" .= langName (siteLang (riSite ri))
      , "via" .= siteVia (riSite ri)
      , "specifier" .= riUnit ri
      ] ++ [ "alias" .= a | Just a <- [siteAlias (riSite ri)] ]
        ++ [ "package_files" .= n | Just n <- [mN] ]
    langName LangGo = "go" :: Text
    langName LangRust = "rust"
    langName LangRuby = "ruby"
    langName LangJava = "java"
    langName LangKotlin = "kotlin"
    langName LangPython = "python"
    langName LangC = "c"
    langName LangScala = "scala"
    langName LangElixir = "elixir"
    langName LangShell = "shell"
    langName LangTerraform = "terraform"

-- | Python edges (python-import-resolution D4): one @imports@ edge per
-- importing file and target, whatever the number of sites that reach it. Its
-- metadata says how many sites (@sites@) and whether every one of them is
-- deferred (@deferred@: in a function body or under @if TYPE_CHECKING:@). A
-- repository target is keyed by the module-node id the extraction of that
-- file emits, so the placeholder merges into the real node; an external one
-- is @external:<first name>@, shared with the other languages' shape.
pythonEdgesFor :: NodeId -> [(ImportSite, [ImportTarget])] -> ([Edge], [Node])
pythonEdgesFor src outcomes = unzip
  [ edgeOf t agg | (t, agg) <- Map.toList byTarget ]
  where
    -- (first site, number of sites, every site deferred)
    byTarget = Map.fromListWith (\(_, n, d) (s0, m, e) -> (s0, n + m, d && e))
      [ (t, (s, 1 :: Int, siteDeferred s)) | (s, ts) <- outcomes, t <- ts ]
    edgeOf t (s0, nSites, allDeferred) =
      let (tid, label, sf, kind) = case t of
            TargetFiles (f : _) -> (pythonModuleId f, T.pack (takeFileName f), T.pack f, "Module")
            TargetFiles []      -> ("", "", "", "Module")
            TargetExternal name ->
              (makeNodeId (mkSourceFile "external" "") "External" name, name, "external:" <> name, "External")
      in ( Edge
             { edgeId = EdgeId (src <> "->" <> tid <> ":imports")
             , edgeSource = src
             , edgeTarget = tid
             , edgeRelation = Imports
             , edgeConfidence = Confidence 1.0
             , edgeWeight = 1.0
             , edgeExtra = Just $ object
                 [ "lang" .= ("python" :: Text)
                 , "via" .= siteVia s0
                 , "specifier" .= (T.replicate (siteLevel s0) "." <> siteSpec s0)
                 , "sites" .= nSites
                 , "deferred" .= allDeferred
                 ]
             }
         , Node
             { nodeId = tid
             , nodeLabel = fromText label
             , nodeFileType = CodeFile
             , nodeSourceFile = fromText sf
             , nodeSource = Nothing
             , nodeLineStart = Nothing
             , nodeLineEnd = Nothing
             , nodeSignature = Nothing
             , nodeCommunityId = Nothing
             , nodeKind = Just (fromText kind)
             , nodeDegree = Nothing
             , nodeIsBridge = Nothing
             , nodeExtra = Nothing
             , nodePresentBits = bitNodeKind
             }
         )

-- | Id of the module node the tree-sitter extraction of @f@ emits (the file
-- name is its identifier, see @Convert.nodeIdentifier@).
pythonModuleId :: FilePath -> NodeId
pythonModuleId f =
  makeNodeId (extractedSourceFile f) "Module" (truncateText defaultTruncationBudget (T.pack (takeFileName f)))

-- | Python import counts of one file: (sites resolved to a repository file,
-- to an external module, unresolved).
pythonSiteCounts :: [(ImportSite, [ImportTarget])] -> (Int, Int, Int)
pythonSiteCounts outcomes =
  ( length [ () | (_, ts) <- outcomes, any isFile ts ]
  , length [ () | (_, ts) <- outcomes, not (null ts), not (any isFile ts) ]
  , length [ () | (_, []) <- outcomes ] )
  where isFile (TargetFiles _) = True
        isFile _ = False

-- | Sum of the per-file Python import counts an extraction carries on its
-- module nodes (@python_imports@ in the node metadata): (repository file,
-- external, unresolved).
pythonImportCounts :: Extraction -> (Int, Int, Int)
pythonImportCounts ex = foldl add (0, 0, 0) (Map.elems (extractionNodes ex))
  where
    add (a, b, c) n = case nodeExtra n of
      Just (Object o) | Just (Object v) <- KM.lookup "python_imports" o ->
        (a + num "repository" v, b + num "external" v, c + num "unresolved" v)
      _ -> (a, b, c)
    num k v = case KM.lookup k v of
      Just (Number x) -> round x
      _ -> 0

-- | Append the import edges of a Go/Rust/Ruby/Java/Kotlin/Python file to its
-- extraction. Other grammars, and files without a module node, are returned
-- unchanged. The context is read by the Python resolver only.
withImportEdges :: ImportContext -> String -> FilePath -> [TSNodeInfo] -> Extraction -> IO Extraction
withImportEdges ctx grammar file roots ex = case (importLangForGrammar grammar, fileModuleNode file roots) of
  (Just LangPython, Just modNode) -> do
    outcomes <- resolvePythonSites ctx file (collectImportSites LangPython roots)
    pure (withPythonEdges modNode outcomes ex)
  (Just LangC, Just modNode) ->
    let sites = collectImportSites LangC roots
        outcomes = [ (site, resolveIncludeSite ctx file site) | site <- sites ]
    in pure (withIncludeEdges grammar modNode outcomes ex)
  (Just LangElixir, Just modNode) -> do
    outcomes <- resolveElixirSites file (collectImportSites LangElixir roots)
    pure (withElixirEdges modNode outcomes ex)
  (Just LangTerraform, Just modNode)
    | map toLower (takeExtension file) == ".tf" -> do
        outcomes <- mapM (\s -> (,) s <$> resolveTerraformSource ctx file (tmsSource s))
                         (terraformModuleSources roots)
        pure (withTerraformEdges modNode outcomes ex)
    | otherwise -> pure ex
  (Just LangShell, Just modNode) -> do
    outcomes <- mapM (\s -> (,) s <$> resolveShellSource ctx file s) (shellSources roots)
    pure (withShellEdges file modNode outcomes (shellCommands roots) ex)
  (Just lang, Just modNode) -> do
    let sites = collectImportSites lang roots
    resolved <- resolveImportSites file sites
    let (es, ns0) = importEdgesFor (nodeId modNode) resolved
    pure (addImportParts modNode es ns0 ex)
  _ -> pure ex

-- | Add edges and their target placeholders; the module node is added back
-- when the root failed to parse, and placeholders never replace a real node
-- that happens to share an id.
addImportParts :: Node -> [Edge] -> [Node] -> Extraction -> Extraction
addImportParts modNode es ns0 ex =
  let ns = [modNode | not (null es)] ++ ns0
      nodes' = foldl (\m n -> Map.insertWith (\_ old -> old) (nodeId n) n m) (extractionNodes ex) ns
      edges' = foldl (\m e -> Map.insert (edgeId e) e m) (extractionEdges ex) es
  in ex { extractionNodes = nodes', extractionEdges = edges' }

-- | The Python edges of one file, its @Import@ nodes kept only for statements
-- that resolved (an unresolved statement leaves no node, D6, so no @Import@
-- node is left without an edge), and the file's counts on its module node.
withPythonEdges :: Node -> [(ImportSite, [ImportTarget])] -> Extraction -> Extraction
withPythonEdges _ [] ex = ex
withPythonEdges modNode outcomes ex =
  let (es, ns0) = pythonEdgesFor (nodeId modNode) outcomes
      resolvedLines = Set.fromList [ siteLine s | (s, _ : _) <- outcomes ]
      deadLines = Set.fromList [ siteLine s | (s, []) <- outcomes ] `Set.difference` resolvedLines
      dead = Set.fromList
        [ nodeId n | n <- Map.elems (extractionNodes ex)
                   , fmap toText (nodeKind n) == Just "Import"
                   , Just l <- [nodeLineStart n], l `Set.member` deadLines ]
      kept = ex { extractionNodes = Map.withoutKeys (extractionNodes ex) dead
                , extractionEdges = Map.filter (\e -> not (Set.member (edgeSource e) dead
                                                         || Set.member (edgeTarget e) dead))
                                               (extractionEdges ex) }
      (nRepo, nExt, nUnres) = pythonSiteCounts outcomes
      counts = object [ "repository" .= nRepo, "external" .= nExt, "unresolved" .= nUnres ]
      withCounts n = n
        { nodeExtra = Just $ case nodeExtra n of
            Just (Object o) -> Object (KM.insert "python_imports" counts o)
            _               -> object [ "python_imports" .= counts ]
        , nodePresentBits = setFieldPresent (nodePresentBits n) bitNodeExtra }
      added = addImportParts modNode es ns0 kept
  in added { extractionNodes = Map.adjust withCounts (nodeId modNode) (extractionNodes added) }


fileModuleNode :: FilePath -> [TSNodeInfo] -> Maybe Node
fileModuleNode file roots =
  case Map.elems (extractionNodes (tsNodesToExtraction (extractedSourceFile file)
                                               GranularityFile
                                               defaultTruncationBudget
                                               roots)) of
    (n : _) -> Just n
    []      -> Nothing


-- ───────────────────────────────────────────────
-- C / C++ includes (tree-sitter-missing-grammars)
-- ───────────────────────────────────────────────

isCFamily :: FilePath -> Bool
isCFamily f = map toLower (takeExtension f) `elem` cFamilyExtensions

-- | The import sites of a C/C++ AST: one per @preproc_include@ whose @path@
-- is a literal. A quoted path (@string_literal@) is a site with 'siteVia'
-- @include@, an angle path (@system_lib_string@) one with @include <>@. A
-- macro path (@#include CONFIG_H@, an @identifier@) yields no site.
includeSites :: TSNodeInfo -> [ImportSite]
includeSites n = case tsnType n of
  "preproc_include" -> maybe [] pure site
  _ -> concatMap includeSites (tsnChildren n)
  where
    site = do
      p <- childByField "path" n
      (via, spec) <- case tsnType p of
        "string_literal"    -> Just ("include", unquote (T.strip (tsnText p)))
        "system_lib_string" -> Just ("include <>", T.strip (stripAngles (T.strip (tsnText p))))
        _                   -> Nothing
      guard (validSpec spec)
      pure (plainSite LangC via spec Nothing (tsnStartRow n + 1) [])
    stripAngles t = fromMaybe t (T.stripPrefix "<" t >>= T.stripSuffix ">")

-- | Include roots and the C/C++ file index of a corpus. @repoRoots@ are the
-- repository roots in the path form of @files@. The roots are, in order,
-- each repository root, its @src@ directory when it holds C/C++ files, then
-- every directory named @include@ above a C/C++ file within a repository
-- root (sorted). The index maps the normalised path of every C/C++ file to
-- the path as given. No build-system file is read.
includeContext :: [FilePath] -> [FilePath] -> ([FilePath], Map.Map FilePath FilePath)
includeContext repoRoots files = (roots, index)
  where
    index = Map.fromListWith (\_ old -> old) [ (normalisePath f, f) | f <- files, isCFamily f ]
    normRoots = nub (map normalisePath repoRoots)
    dirs = Set.fromList [ d | f <- Map.keys index, d <- dirAncestors (takeDirectory f) ]
    within d = any (\r -> null r || d == r || (r ++ "/") `isPrefixOf` d) normRoots
    roots = nub $
      concat [ r : [ joinRel r "src" | Set.member (joinRel r "src") dirs ] | r <- normRoots ]
      ++ sort [ d | d <- Set.toList dirs, takeFileName d == "include", within d ]

-- | @d@ and its ancestors, normalised, without the empty (current) directory.
dirAncestors :: FilePath -> [FilePath]
dirAncestors d0 = go (normalisePath d0)
  where
    go d | null d || d == "." || d == "/" = []
         | otherwise = d : go (normalisePath (takeDirectory d))

-- | @p@ under the normalised directory @r@ (the empty directory is the
-- current one), normalised.
joinRel :: FilePath -> FilePath -> FilePath
joinRel r p = normalisePath (if null r then p else r </> p)

-- | Where one include resolves.
data IncludeResolution
  = IncludeFile !FilePath          -- ^ a repository file, in the path form of the corpus
  | IncludeAmbiguous ![FilePath]   -- ^ several unrelated include roots hold the path
  | IncludeExternal                -- ^ no repository file: @external:<path>@
  deriving (Eq, Show)

-- | Resolve one include site of @file@ (import-resolution, "C and C++
-- include resolution"). In order, the first hit wins:
--
--   1. a quoted path, against the including file's directory;
--   2. the including file's nearest enclosing @include@ directories
--      (@<ancestor>/include@, walking up from its directory), so a library's
--      own headers win over a same-named header of another library;
--   3. the repository root(s) and their @src@ directory;
--   4. the other @include@ directories of the corpus: one hit resolves, two
--      or more are 'IncludeAmbiguous' — counted, never guessed.
--
-- An angle path skips step 1. A path no step finds is 'IncludeExternal'.
resolveIncludeSite :: ImportContext -> FilePath -> ImportSite -> IncludeResolution
resolveIncludeSite ctx file site =
  case concat [ [ f | quoted, Just f <- [hit (joinRel dir path)] ]
              , mapMaybe hit [ joinRel (joinRel a "include") path | a <- dirAncestors dir ++ [""] ]
              , mapMaybe hit [ joinRel r path | r <- roots, not (isIncludeDir r) ] ] of
    (f : _) -> IncludeFile f
    [] -> case nub (mapMaybe hit [ joinRel r path | r <- roots, isIncludeDir r ]) of
      [f] -> IncludeFile f
      []  -> IncludeExternal
      fs  -> IncludeAmbiguous fs
  where
    path = T.unpack (siteSpec site)
    quoted = siteVia site == "include"
    dir = normalisePath (takeDirectory file)
    hit c = Map.lookup c (icIncludeFiles ctx)
    roots = icIncludeRoots ctx
    isIncludeDir r = takeFileName r == "include"

-- | Id of the placeholder of a header outside the corpus. The @c:@ prefix
-- keeps @#include <string>@ apart from a Python or Elixir module of the same
-- name; the label and @source_file@ stay @<path>@ / @external:<path>@.
cExternalId :: Text -> NodeId
cExternalId name = makeNodeId (mkSourceFile "external" "") "External" ("c:" <> name)

-- | A resolved import target: node id, label, @source_file@, kind.
type NamedTarget = (NodeId, Text, Text, Text)

-- | One @imports@ edge per target from @src@, whatever the number of sites
-- reaching it (@sites@ in the metadata), and the target placeholders.
namedEdgesFor :: Text -> NodeId -> [(ImportSite, NamedTarget)] -> ([Edge], [Node])
namedEdgesFor lang src outcomes = unzip [ edgeOf t agg | (t, agg) <- Map.toList byTarget ]
  where
    byTarget = Map.fromListWith (\(_, n) (s0, m) -> (s0, n + m))
      [ (t, (s, 1 :: Int)) | (s, t) <- outcomes ]
    edgeOf (tid, label, sf, kind) (s0, nSites) =
      ( Edge
          { edgeId = EdgeId (src <> "->" <> tid <> ":imports")
          , edgeSource = src
          , edgeTarget = tid
          , edgeRelation = Imports
          , edgeConfidence = Confidence 1.0
          , edgeWeight = 1.0
          , edgeExtra = Just $ object
              [ "lang" .= lang
              , "via" .= siteVia s0
              , "specifier" .= siteSpec s0
              , "sites" .= nSites
              ]
          }
      , Node
          { nodeId = tid
          , nodeLabel = fromText label
          , nodeFileType = CodeFile
          , nodeSourceFile = fromText sf
          , nodeSource = Nothing
          , nodeLineStart = Nothing
          , nodeLineEnd = Nothing
          , nodeSignature = Nothing
          , nodeCommunityId = Nothing
          , nodeKind = Just (fromText kind)
          , nodeDegree = Nothing
          , nodeIsBridge = Nothing
          , nodeExtra = Nothing
          , nodePresentBits = bitNodeKind
          }
      )

-- | Drop the @Import@ nodes (matched by 'isSiteNode') whose line holds no
-- site, with their edges, so no @Import@ node is left without an edge.
dropDeadImports :: (Node -> Bool) -> [ImportSite] -> Extraction -> Extraction
dropDeadImports isSiteNode sites ex =
  ex { extractionNodes = Map.withoutKeys (extractionNodes ex) dead
     , extractionEdges = Map.filter (\e -> not (Set.member (edgeSource e) dead
                                              || Set.member (edgeTarget e) dead))
                                    (extractionEdges ex) }
  where
    siteLines = Set.fromList (map siteLine sites)
    dead = Set.fromList
      [ nodeId n | n <- Map.elems (extractionNodes ex)
                 , fmap toText (nodeKind n) == Just "Import", isSiteNode n
                 , Just l <- [nodeLineStart n], not (l `Set.member` siteLines) ]

-- | The include edges of one file: one @imports@ edge per target. A
-- repository target is keyed by the module-node id the extraction of that
-- file emits; any other is the @external:<path>@ placeholder ('cExternalId').
-- The @Import@ node of a directive with a macro path (no site) is removed.
-- The module node carries the counts (@c_includes@: to a repository file, to
-- an external header, unresolved quoted includes, ambiguous includes).
withIncludeEdges :: String -> Node -> [(ImportSite, IncludeResolution)] -> Extraction -> Extraction
withIncludeEdges grammar modNode outcomes ex
  | null outcomes && kept == ex = ex
  | otherwise =
      added { extractionNodes = Map.adjust withCounts (nodeId modNode) (extractionNodes added) }
  where
    (es, ns0) = namedEdgesFor (T.pack grammar) (nodeId modNode) [ (s, targetOf s r) | (s, r) <- outcomes ]
    targetOf _ (IncludeFile f) = (pythonModuleId f, T.pack (takeFileName f), T.pack f, "Module")
    targetOf s _ = let name = siteSpec s in (cExternalId name, name, "external:" <> name, "External")
    isIncludeNode n =
      any (("#include" `T.isPrefixOf`) . T.stripStart)
          (toText (nodeLabel n) : maybe [] (pure . toText) (nodeSignature n))
    kept = dropDeadImports isIncludeNode (map fst outcomes) ex
    added = addImportParts modNode es ns0 kept
    nRepo = length [ () | (_, IncludeFile _) <- outcomes ]
    nAmb = length [ () | (_, IncludeAmbiguous _) <- outcomes ]
    nUnres = length [ () | (s, IncludeExternal) <- outcomes, siteVia s == "include" ]
    nExt = length outcomes - nRepo - nAmb - nUnres
    counts = object [ "repository" .= nRepo, "external" .= nExt
                    , "unresolved" .= nUnres, "ambiguous" .= nAmb ]
    withCounts n = n
      { nodeExtra = Just $ case nodeExtra n of
          Just (Object o) -> Object (KM.insert "c_includes" counts o)
          _               -> object [ "c_includes" .= counts ]
      , nodePresentBits = setFieldPresent (nodePresentBits n) bitNodeExtra }

-- | Sum of the per-file include counts an extraction carries on its module
-- nodes (@c_includes@): (to a repository file, to an external header,
-- unresolved quoted includes, ambiguous includes).
includeCounts :: Extraction -> (Int, Int, Int, Int)
includeCounts ex = foldl add (0, 0, 0, 0) (Map.elems (extractionNodes ex))
  where
    add (a, b, c, d) n = case nodeExtra n of
      Just (Object o) | Just (Object v) <- KM.lookup "c_includes" o ->
        (a + num "repository" v, b + num "external" v, c + num "unresolved" v, d + num "ambiguous" v)
      _ -> (a, b, c, d)
    num k v = case KM.lookup k v of
      Just (Number x) -> round x
      _ -> 0

-- ───────────────────────────────────────────────
-- Scala imports (tree-sitter-missing-grammars)
-- ───────────────────────────────────────────────

-- | The sites of one Scala @import@: @import a.b.C@, @import a.b._@
-- (wildcard, as @a.b.*@), @import a.b.{C, D => E, _}@ (one site per
-- selector, a rename keeping its imported name) and the comma form
-- @import a.B, c.D@. They resolve like Java imports ('resolveJvm').
scalaSites :: TSNodeInfo -> [ImportSite]
scalaSites n =
  [ plainSite LangScala "import" spec Nothing (tsnStartRow n + 1) []
  | clause <- splitTop (T.strip (fromMaybe raw (T.stripPrefix "import" raw)))
  , spec <- expand (T.filter (not . isSpace) clause)
  , validSpec (T.filter (/= '*') spec) ]
  where
    raw = T.strip (tsnText n)
    -- split on commas outside braces
    splitTop t = map T.pack (go (0 :: Int) "" (T.unpack t))
      where
        go _ acc [] = [reverse acc | not (null acc)]
        go d acc (c : cs)
          | c == '{' = go (d + 1) (c : acc) cs
          | c == '}' = go (d - 1) (c : acc) cs
          | c == ',' && d == 0 = reverse acc : go d "" cs
          | otherwise = go d (c : acc) cs
    expand c = case T.breakOn "{" c of
      (prefix, sels) | not (T.null sels) ->
        [ wild (prefix <> sel)
        | s <- T.splitOn "," (T.dropAround (`elem` ("{}" :: String)) sels)
        , let sel = fst (T.breakOn "=>" s), not (T.null sel) ]
      _ -> [wild c]
    wild s = case T.stripSuffix "._" s of
      Just p  -> p <> ".*"
      Nothing -> s

-- ───────────────────────────────────────────────
-- Elixir aliases (tree-sitter-missing-grammars)
-- ───────────────────────────────────────────────

-- | The sites of an Elixir AST: one per @alias@ / @import@ / @require@ /
-- @use@ call that 'normalizeTree' turns into an @Import@ node, with the
-- module name as specifier (an atom such as @:lists@ keeps its colon).
elixirSites :: [TSNodeInfo] -> [ImportSite]
elixirSites = concatMap (go . normalizeTree)
  where
    go n
      | tsnType n == "elixir_import"
      , (name : _) <- [ c | c <- tsnChildren n, tsnFieldName c == Just "name" ]
      , let via = maybe "alias" tsnText (childByField "target" n)
      , let spec = T.strip (tsnText name), validSpec spec =
          [plainSite LangElixir via spec Nothing (tsnStartRow n + 1) []]
      | otherwise = concatMap go (tsnChildren n)

-- | @Shop.CartItem@ → @shop/cart_item.ex@ (Elixir's @Macro.underscore@).
elixirModulePath :: Text -> Maybe FilePath
elixirModulePath name
  | T.null name || ":" `T.isPrefixOf` name = Nothing
  | otherwise = Just (intercalatePath (map (underscore . T.unpack) (T.splitOn "." name)) ++ ".ex")
  where
    intercalatePath = foldr1 (</>)
    underscore s = map toLower (go s)
      where
        go (a : b : rest)
          | isLowerOrDigit a && isUpperC b = a : '_' : go (b : rest)
        go (a : b : c : rest)
          | isUpperC a && isUpperC b && isLowerC c = a : '_' : go (b : c : rest)
        go (a : rest) = a : go rest
        go [] = []
    isUpperC c = c >= 'A' && c <= 'Z'
    isLowerC c = c >= 'a' && c <= 'z'
    isLowerOrDigit c = isLowerC c || (c >= '0' && c <= '9')

-- | Resolve the Elixir sites of @file@: a module name resolves, by the
-- Mix convention, to @<root>/lib/<underscored path>.ex@ (or @test/support@)
-- under the nearest @mix.exs@ root, and the edge targets the @defmodule@
-- node of that name in the file. Anything else (@GenServer@, @Ecto.Schema@,
-- an Erlang atom) targets @external:<name>@.
resolveElixirSites :: FilePath -> [ImportSite] -> IO [(ImportSite, NamedTarget)]
resolveElixirSites _ [] = pure []
resolveElixirSites file sites = do
  root <- firstExisting [ d </> "mix.exs" | d <- ancestorsIncl (takeDirectory file) ]
  mapM (resolveOne (fmap takeDirectory root)) sites
  where
    ancestorsIncl d = d : ancestors d
    resolveOne mRoot s = do
      let name = siteSpec s
      found <- case (mRoot, elixirModulePath name) of
        (Just r, Just rel) -> firstExisting [ r </> sub </> rel | sub <- ["lib", "test" </> "support"] ]
        _ -> pure Nothing
      pure (s, case found of
        Just f ->
          (makeNodeId (mkSourceFile f "") "Module" (truncateText defaultTruncationBudget name), name, T.pack f, "Module")
        _ -> let ext = T.dropWhile (== ':') name
             in (makeNodeId (mkSourceFile "external" "") "External" ("elixir:" <> ext), ext, "external:" <> ext, "External"))

-- | The Elixir edges of one file and its sites' counts.
withElixirEdges :: Node -> [(ImportSite, NamedTarget)] -> Extraction -> Extraction
withElixirEdges modNode outcomes ex =
  let (es, ns0) = namedEdgesFor "elixir" (nodeId modNode) outcomes
  in if null outcomes then ex else addImportParts modNode es ns0 ex

-- ───────────────────────────────────────────────
-- Shell sources and calls (shell-script-extraction)
-- ───────────────────────────────────────────────

-- | Where a static @source@ path of @file@ resolves (import-resolution,
-- "Shell source resolution"): in order, against the sourcing script's
-- directory and each corpus root ('icCorpusBounds'); a script-directory
-- idiom against the script's directory only; an absolute path as is. The
-- first candidate that is an existing file within the corpus bounds wins,
-- in the path form of @file@ (so its id is the one the extraction of that
-- file emits). 'Nothing': no repository file, an @external:@ target.
resolveShellSource :: ImportContext -> FilePath -> ShellSource -> IO (Maybe FilePath)
resolveShellSource ctx file s = firstExisting' candidates
  where
    p = T.unpack (ssPath s)
    dir = takeDirectory file
    bounds = icCorpusBounds ctx
    candidates
      | "/" `isPrefixOf` p = [collapsePath p]
      | ssScriptDir s     = [collapsePath (dir </> p)]
      | otherwise         = map collapsePath ((dir </> p) : [ b </> p | b <- bounds ])
    firstExisting' [] = pure Nothing
    firstExisting' (c : cs) = do
      ok <- doesFileExist c
      if ok && insideBounds bounds c then pure (Just c) else firstExisting' cs

-- | Collapse @.@ and @x/..@ segments, keeping a leading @/@, a leading @./@
-- (the path form of a build run on @.@) and leading @..@ segments.
collapsePath :: FilePath -> FilePath
collapsePath p = lead ++ intercalateSlash (reverse (foldl step [] segs))
  where
    absolute = "/" `isPrefixOf` p
    segs = filter (\x -> not (null x) && x /= ".") (splitOn '/' p)
    step (a : acc) ".." | a /= ".." = acc
    step acc x = x : acc
    lead | absolute = "/"
         | "./" `isPrefixOf` p = "./"
         | otherwise = ""
    intercalateSlash = foldr1' (\a b -> a ++ "/" ++ b)
    foldr1' _ [] = ""
    foldr1' f xs = foldr1 f xs
    splitOn c str = case break (== c) str of
      (a, _ : rest) -> a : splitOn c rest
      (a, [])       -> [a]

-- | Whether a path lies inside one of the corpus roots (no roots: anywhere).
insideBounds :: [FilePath] -> FilePath -> Bool
insideBounds [] _ = True
insideBounds bounds f = any inside bounds
  where
    nf = collapsePath f
    inside b =
      let nb = collapsePath b
      in if nb `elem` [".", "./", ""]
           then not ("/" `isPrefixOf` nf) && not (".." `isPrefixOf` dropDot nf)
           else (dropTrailingPathSeparator nb ++ "/") `isPrefixOf` nf
    dropDot x = fromMaybe x (T.unpack <$> T.stripPrefix "./" (T.pack x))

-- | Id of the placeholder of a sourced path outside the corpus. The
-- @shell:@ prefix keeps @source lib.sh@ apart from a module of another
-- language with the same name; label and @source_file@ stay @<path>@ /
-- @external:<path>@.
shellExternalId :: Text -> NodeId
shellExternalId path = makeNodeId (mkSourceFile "external" "") "External" ("shell:" <> escapeIdChars path)

-- | Percent-encode the characters 'makeNodeId' drops from an identifier
-- (path separators, quotes, line breaks) and @%@ itself, so @a/b.sh@ and
-- @ab.sh@ keep two ids.
escapeIdChars :: Text -> Text
escapeIdChars = T.concatMap esc
  where
    esc c | c `elem` ("%/\\\"'`\n\r" :: String) = T.pack ('%' : hex2 (fromEnum c))
          | otherwise = T.singleton c
    hex2 n = let h = map toUpper (showHex n "") in replicate (2 - length h) '0' ++ h

-- | The @source@ edges and the @calls@ edges of one script:
--
--   * one @imports@ edge per target from the module node: a repository
--     file's module node, else the @external:<path>@ placeholder (counted as
--     unresolved, @shell_sources@ on the module node);
--   * a command naming a function this file defines becomes a @calls@ edge
--     from its innermost enclosing function node (the module node at top
--     level) to that function (the first definition of the name, shell
--     semantics being dynamic);
--   * a command naming no function of this file, when the file sources
--     repository files, becomes a pending call whose candidates are those
--     files: the corpus pass ('Graphos.UseCase.CallResolution') adds the
--     edge when exactly one of them defines the name, so @curl@ or @grep@
--     yields no edge.
withShellEdges :: FilePath -> Node -> [(ShellSource, Maybe FilePath)] -> [ShellCommand] -> Extraction -> Extraction
withShellEdges file modNode outcomes commands ex
  | null outcomes && null callEdges = ex
  | otherwise =
      let added = addImportParts modNode es ns0 ex
          withCalls = added { extractionEdges = Map.union (extractionEdges added)
                                                         (Map.fromList [ (edgeId e, e) | e <- callEdges ])
                            , extractionPendingCalls = extractionPendingCalls added ++ pending }
      in if null outcomes then withCalls
         else withCalls { extractionNodes = Map.adjust withCounts (nodeId modNode) (extractionNodes withCalls) }
  where
    site s = plainSite LangShell (ssVia s) (ssPath s) Nothing (ssLine s) []
    (es, ns0) = namedEdgesFor "shell" (nodeId modNode) [ (site s, targetOf s r) | (s, r) <- outcomes ]
    targetOf _ (Just f) = (pythonModuleId f, T.pack (takeFileName f), T.pack f, "Module")
    targetOf s Nothing  = let p = ssPath s in (shellExternalId p, p, "external:" <> p, "External")
    nRepo = length [ () | (_, Just _) <- outcomes ]
    nUnres = length outcomes - nRepo
    counts = object [ "repository" .= nRepo, "unresolved" .= nUnres ]
    withCounts n = n
      { nodeExtra = Just $ case nodeExtra n of
          Just (Object o) -> Object (KM.insert "shell_sources" counts o)
          _               -> object [ "shell_sources" .= counts ]
      , nodePresentBits = setFieldPresent (nodePresentBits n) bitNodeExtra }

    -- the functions of this file, by name (first definition) and by (name, line)
    functions = [ n | n <- Map.elems (extractionNodes ex)
                    , fmap toText (nodeKind n) == Just "Function"
                    , toText (nodeSourceFile n) == T.pack file ]
    byName = Map.fromListWith (\a b -> if nodeLineStart a <= nodeLineStart b then a else b)
               [ (toText (nodeLabel n), n) | n <- functions ]
    byNameLine = Map.fromList [ ((toText (nodeLabel n), l), nodeId n) | n <- functions, Just l <- [nodeLineStart n] ]
    callerOf c = case [ i | (nm, row) <- scEnclosing c, Just i <- [Map.lookup (nm, row + 1) byNameLine] ] of
      (i : _) -> Just i
      [] | null (scEnclosing c) || not (Map.null byNameLine) -> Just (nodeId modNode)
         | otherwise -> Nothing
    sourcedModules = nub [ pythonModuleId f | (_, Just f) <- outcomes ]
    resolvedCalls =
      [ (caller, scName c, fmap nodeId (Map.lookup (scName c) byName))
      | c <- commands, scName c `notElem` ["source", "."], Just caller <- [callerOf c] ]
    callEdges = nubOn edgeId
      [ shellCallEdge caller tgt | (caller, _, Just tgt) <- resolvedCalls ]
    pending = case sourcedModules of
      [] -> []
      (m0 : _) -> nub [ PendingCall caller m0 name sourcedModules Nothing ScopeCandidates
                      | (caller, name, Nothing) <- resolvedCalls ]
    nubOn f = Map.elems . Map.fromList . map (\x -> (f x, x))

-- | A @calls@ edge of the shape the converter emits (@mkCallEdge@).
shellCallEdge :: NodeId -> NodeId -> Edge
shellCallEdge src tgt = Edge
  { edgeId = EdgeId (src <> "->call:" <> tgt)
  , edgeSource = src
  , edgeTarget = tgt
  , edgeRelation = Calls
  , edgeConfidence = Confidence 0.9
  , edgeWeight = 0.9
  , edgeExtra = Nothing
  }

-- | Sum of the per-file shell @source@ counts an extraction carries on its
-- module nodes (@shell_sources@): (to a repository file, unresolved).
shellSourceCounts :: Extraction -> (Int, Int)
shellSourceCounts ex = foldl add (0, 0) (Map.elems (extractionNodes ex))
  where
    add (a, b) n = case nodeExtra n of
      Just (Object o) | Just (Object v) <- KM.lookup "shell_sources" o ->
        (a + num "repository" v, b + num "unresolved" v)
      _ -> (a, b)
    num k v = case KM.lookup k v of
      Just (Number x) -> round x
      _ -> 0

-- ───────────────────────────────────────────────
-- Terraform module sources (terraform-hcl-extraction)
-- ───────────────────────────────────────────────

-- | Where one @module@ block's @source@ leads.
data TerraformTarget
  = TerraformFiles ![FilePath]   -- ^ the @.tf@ files of a local module directory, sorted
  | TerraformUnresolved !FilePath -- ^ a local path naming no module directory: the directory it names
  | TerraformExternal            -- ^ a registry, Git, HTTP, S3 … source
  deriving (Eq, Show)

-- | Resolve one @source@ of a @module@ block of @file@ (import-resolution,
-- "Terraform local module sources"). A path starting with @./@ or @../@
-- resolves against the declaring file's directory, in the path form of
-- @file@ (so each target id is the one the extraction of that file emits),
-- and must stay inside the corpus bounds; its @.tf@ files are the targets.
-- Anything else is external, kept verbatim.
resolveTerraformSource :: ImportContext -> FilePath -> Text -> IO TerraformTarget
resolveTerraformSource ctx file src
  | not (isLocalModuleSource src) = pure TerraformExternal
  | not (insideBounds (icCorpusBounds ctx) (if null dir then "x.tf" else dir </> "x.tf")) =
      pure (TerraformUnresolved dir)
  | otherwise = do
      let listed = if null dir then "." else dir
      isDir <- doesDirectoryExist listed
      if not isDir then pure (TerraformUnresolved dir) else do
        entries <- listDirectory listed
        let cands = [ if null dir then e else dir </> e
                    | e <- sort entries, takeExtension e == ".tf" ]
        files <- filterM doesFileExist cands
        pure (if null files then TerraformUnresolved dir else TerraformFiles files)
  where
    dir = terraformModuleDir file src

-- | The directory a local module @source@ of @file@ names, in the path form
-- of @file@: @./@ kept when @file@ has it (a build run on @.@), never added
-- when it has not; the empty path is the current directory.
--
-- > terraformModuleDir "./examples/simple/main.tf" "../../" == "."
-- > terraformModuleDir "main.tf" "./modules/x"               == "modules/x"
terraformModuleDir :: FilePath -> Text -> FilePath
terraformModuleDir file src
  | "./" `isPrefixOf` file = if null base then "." else "./" ++ base
  | otherwise = base
  where
    base = stripDots (dropTrailingPathSeparator (collapsePath (takeDirectory file </> T.unpack src)))
    stripDots p = case p of
      '.' : '/' : rest -> stripDots rest
      "." -> ""
      _ -> p

-- | Id of the placeholder of a module source outside the repository. The
-- @terraform:@ prefix keeps it apart from a module of another language with
-- the same name; separators are percent-encoded ('escapeIdChars'), so
-- @a/b@ and @ab@ keep two ids. Label and @source_file@ stay @<source>@ /
-- @external:<source>@.
terraformExternalId :: Text -> NodeId
terraformExternalId src = makeNodeId (mkSourceFile "external" "") "External" ("terraform:" <> escapeIdChars src)

-- | The module-source edges of one @.tf@ file: one @imports@ edge per target
-- from its module node, whatever the number of @module@ blocks reaching it
-- (@sites@). A local module directory fans out to each of its @n@ @.tf@
-- files with weight @1/n@ and @module_files = n@; any other source targets
-- the @external:<source>@ placeholder. The module node carries the counts
-- (@terraform_modules@: sources resolved to a repository directory, external
-- sources, local sources naming no module directory).
withTerraformEdges :: Node -> [(TerraformModuleSource, TerraformTarget)] -> Extraction -> Extraction
withTerraformEdges _ [] ex = ex
withTerraformEdges modNode outcomes ex =
  let added = addImportParts modNode es ns ex
  in added { extractionNodes = Map.adjust withCounts (nodeId modNode) (extractionNodes added) }
  where
    src = nodeId modNode
    -- (target id) -> (label, source_file, kind, weight, module_files, first source, sites)
    byTarget = Map.fromListWith merge
      [ (tid, (label, sf, kind, w, mN, tmsSource s, 1 :: Int))
      | (s, t) <- outcomes, (tid, label, sf, kind, w, mN) <- targetsOf s t ]
    merge (_, _, _, _, _, _, a) (label, sf, kind, w, mN, s0, b) = (label, sf, kind, w, mN, s0, a + b)
    targetsOf _ (TerraformFiles fs) =
      let n = length fs
      in [ (pythonModuleId f, T.pack (takeFileName f), T.pack f, "Module", 1 / fromIntegral n, Just n) | f <- fs ]
    -- an unresolved local source is keyed on the directory it names, so
    -- `../shared` from two directories gives two placeholders
    targetsOf s (TerraformUnresolved d) =
      let p = tmsSource s
      in [ (terraformExternalId ("local:" <> T.pack (normaliseDir d)), p, "external:" <> p, "External", 1.0, Nothing) ]
    targetsOf s TerraformExternal =
      let p = tmsSource s
      in [ (terraformExternalId p, p, "external:" <> p, "External", 1.0, Nothing) ]
    normaliseDir d = case d of
      '.' : '/' : r -> normaliseDir r
      "" -> "."
      _ -> d
    (es, ns) = unzip [ edgeOf tid v | (tid, v) <- Map.toList byTarget ]
    edgeOf tid (label, sf, kind, w, mN, s0, nSites) =
      ( Edge
          { edgeId = EdgeId (src <> "->" <> tid <> ":imports")
          , edgeSource = src
          , edgeTarget = tid
          , edgeRelation = Imports
          , edgeConfidence = Confidence 1.0
          , edgeWeight = w
          , edgeExtra = Just $ object $
              [ "lang" .= ("terraform" :: Text)
              , "via" .= ("module" :: Text)
              , "specifier" .= s0
              , "sites" .= nSites
              ] ++ [ "module_files" .= n | Just n <- [mN] ]
          }
      , Node
          { nodeId = tid
          , nodeLabel = fromText label
          , nodeFileType = CodeFile
          , nodeSourceFile = fromText sf
          , nodeSource = Nothing
          , nodeLineStart = Nothing
          , nodeLineEnd = Nothing
          , nodeSignature = Nothing
          , nodeCommunityId = Nothing
          , nodeKind = Just (fromText kind)
          , nodeDegree = Nothing
          , nodeIsBridge = Nothing
          , nodeExtra = Nothing
          , nodePresentBits = bitNodeKind
          }
      )
    nRepo = length [ () | (_, TerraformFiles _) <- outcomes ]
    nExt = length [ () | (_, TerraformExternal) <- outcomes ]
    nUnres = length outcomes - nRepo - nExt
    counts = object [ "repository" .= nRepo, "external" .= nExt, "unresolved" .= nUnres ]
    withCounts n = n
      { nodeExtra = Just $ case nodeExtra n of
          Just (Object o) -> Object (KM.insert "terraform_modules" counts o)
          _               -> object [ "terraform_modules" .= counts ]
      , nodePresentBits = setFieldPresent (nodePresentBits n) bitNodeExtra }

-- | Sum of the per-file Terraform module-source counts an extraction carries
-- on its module nodes (@terraform_modules@): (repository directory, external,
-- unresolved).
terraformModuleCounts :: Extraction -> (Int, Int, Int)
terraformModuleCounts ex = foldl add (0, 0, 0) (Map.elems (extractionNodes ex))
  where
    add (a, b, c) n = case nodeExtra n of
      Just (Object o) | Just (Object v) <- KM.lookup "terraform_modules" o ->
        (a + num "repository" v, b + num "external" v, c + num "unresolved" v)
      _ -> (a, b, c)
    num k v = case KM.lookup k v of
      Just (Number x) -> round x
      _ -> 0
