{-# LANGUAGE OverloadedStrings #-}
-- | Cache soundness for custom extractors (custom-extractors 5.5).
--
-- INV-CACHE-SOUND says the extraction cache key must factor through every
-- extraction-affecting configuration value. This suite pins the part of that
-- invariant the custom-extractor work adds:
--
--   * command argv / batch / timeout changes invalidate the fingerprint;
--   * the built-in tree-sitter grammar name participates (a runtime
--     @grammar_path@ bypasses it, so its label is inert);
--   * the runtime grammar library and its @.scm@ queries are fingerprinted by
--     on-disk size+mtime, so replacing either invalidates it;
--   * declarative @resolve:@ entries participate;
--   * identical configs fingerprint identically;
--   * and a config change actually turns a saved extraction into a cache miss
--     (no stale cache is served).
--
-- It also pins the dispatch split used by the same step: command-mode files get
-- their own route and runtime-grammar files stay on the tree-sitter route.
module Graphos.UseCase.Extract.CacheSoundnessSpec (spec) where

import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

import Test.Hspec

import Graphos.UseCase.Extract.Haskell (haskellDeclsVersion)

import Graphos.Domain.Config (ResolveConfig(..), ResolveKind(..))
import Graphos.Domain.Types
  ( ExtractorConfig(..)
  , ExtractorMode(..)
  , GraphosConfig(..)
  , PipelineConfig(..)
  , defaultConfig
  , defaultGraphosConfig
  , extractionFromLists
  )
import Graphos.Domain.Graph (makeStubNode)
import Graphos.Infrastructure.Wiring (productionFileSystemPort)
import Graphos.UseCase.Extract.Core
  ( extractionConfigFingerprint, fileCacheFingerprint, partitionByExtractor, callEdgesVersion
  , scriptAwareFingerprint, shellSourcesVersion, terraformModulesVersion, corpusDigest, watchCacheable
  , declarationShapesVersion, cDeclarationsVersion, kotlinFunctionsVersion )
import Graphos.UseCase.Port.FileSystemPort (FileSystemPort(..))

-- ───────────────────────────────────────────────
-- Fixtures
-- ───────────────────────────────────────────────

commandExtractor :: [String] -> ExtractorConfig
commandExtractor argv = ExtractorConfig
  { ecMode           = ExtractCommand
  , ecGrammar        = Nothing
  , ecLanguageId     = Nothing
  , ecGranularity    = Nothing
  , ecCommand        = Just argv
  , ecBatch          = Just False
  , ecTimeoutSeconds = Just 60
  , ecGrammarPath    = Nothing
  , ecQueries        = Nothing
  , ecSourceFormat = Nothing
  }

runtimeGrammarExtractor :: FilePath -> Maybe FilePath -> ExtractorConfig
runtimeGrammarExtractor grammarPath queries = ExtractorConfig
  { ecMode           = ExtractTreeSitter
  , ecGrammar        = Just "php"
  , ecLanguageId     = Just "php"
  , ecGranularity    = Nothing
  , ecCommand        = Nothing
  , ecBatch          = Nothing
  , ecTimeoutSeconds = Nothing
  , ecGrammarPath    = Just grammarPath
  , ecQueries        = queries
  , ecSourceFormat = Nothing
  }

withExtractor :: String -> ExtractorConfig -> GraphosConfig -> GraphosConfig
withExtractor ext ec g = g { gcExtractors = Map.insert ext ec (gcExtractors g) }

withCommandExtractor :: [String] -> GraphosConfig
withCommandExtractor argv = withExtractor ".pl" (commandExtractor argv) defaultGraphosConfig

pipeline :: GraphosConfig -> PipelineConfig
pipeline g = defaultConfig
  { cfgGraphosConfig = g
  , cfgAllowCommandExtractors = True
  }

fingerprintOf :: PipelineConfig -> IO T.Text
fingerprintOf = extractionConfigFingerprint

shouldDiffer :: T.Text -> T.Text -> Expectation
shouldDiffer a b = a `shouldSatisfy` (/= b)

-- ───────────────────────────────────────────────
-- Spec
-- ───────────────────────────────────────────────

spec :: Spec
spec = describe "extraction cache soundness (custom-extractors 5.5)" $ do

  it "carries the Haskell declaration version, so pre-range Haskell caches miss (function-source-access 2.3)" $ do
    fp <- fingerprintOf (pipeline defaultGraphosConfig)
    -- Fingerprints written before declaration ranges carry no such entry, so
    -- every one of them differs from this fingerprint.
    fp `shouldSatisfy` T.isInfixOf (T.pack ("haskellDecls=" ++ haskellDeclsVersion))
    -- 3: Haskell call edges and pending call records (haskell-call-edges 2.3).
    haskellDeclsVersion `shouldBe` "3"

  it "carries the call-edge version, so caches from before body call edges miss (function-call-graph 2.3)" $ do
    fp <- fingerprintOf (pipeline defaultGraphosConfig)
    -- The fingerprint of 0.3.2 has no `callEdges=` entry at all.
    fp `shouldSatisfy` T.isInfixOf (T.pack ("callEdges=" ++ callEdgesVersion))
    -- 6: C/C++ include-scoped pending call records (c-declaration-prototypes).
    callEdgesVersion `shouldBe` "6"

  -- shell-script-extraction: the bash grammar, the shell id scheme and the
  -- source resolution all change the output of unchanged files.
  it "carries the shell grammar and id scheme, so caches from before shell extraction miss" $ do
    fp <- fingerprintOf (pipeline defaultGraphosConfig)
    fp `shouldSatisfy` T.isInfixOf "shellGrammar=bash-a06c2e4"
    fp `shouldSatisfy` T.isInfixOf "idScheme=7"

  -- terraform-hcl-extraction: the hcl grammar and the .tf/.tfvars/.hcl id
  -- scheme change the output of unchanged files.
  it "carries the hcl grammar and id scheme, so caches from before Terraform extraction miss" $ do
    fp <- fingerprintOf (pipeline defaultGraphosConfig)
    fp `shouldSatisfy` T.isInfixOf "hclGrammar=hcl-64ad627"
    fp `shouldSatisfy` T.isInfixOf "idScheme=7"

  -- remaining-language-grammars: eight vendored grammars and their reshaping
  -- pass turn stubs into symbols, so caches from before them miss.
  it "carries the remaining grammars and the reshape version, so cached stubs of those files miss" $ do
    fp <- fingerprintOf (pipeline defaultGraphosConfig)
    mapM_ (\g -> fp `shouldSatisfy` T.isInfixOf g)
      [ "nix-fa13efe", "lua-10fe005", "zig-a80a6e9", "julia-e0f9dcd", "swift-722a65a"
      , "dart-0038280", "objc-181a81b", "powershell-65ea691", "reshape=2" ]

  -- #362: the directory prefix of every node id widened from a 16-bit
  -- decimal hash to a 64-bit hex one, so every cached id is stale.
  it "carries the widened directory-hash id scheme, so caches with 16-bit ids miss" $ do
    fp <- fingerprintOf (pipeline defaultGraphosConfig)
    fp `shouldSatisfy` T.isInfixOf "idScheme=7"
    fp `shouldNotSatisfy` T.isInfixOf "idScheme=6"

  it "keys a .tf file on the module source resolution and the corpus; .tfvars and .hcl keep the plain key" $ do
    let eff f = if '.' `elem` f then dropWhile (/= '.') f else ""
        key corpus = scriptAwareFingerprint eff "pyctx" corpus (fileCacheFingerprint "cfg")
        c1 = corpusDigest ["main.tf", "modules/x/main.tf"]
        c2 = corpusDigest ["main.tf", "modules/x/main.tf", "modules/x/outputs.tf"]
    key c1 "main.tf" `shouldSatisfy` T.isInfixOf (T.pack ("tfModules=" ++ terraformModulesVersion))
    key c1 "main.tf" `shouldDiffer` key c2 "main.tf"
    key c1 "terraform.tfvars" `shouldBe` fileCacheFingerprint "cfg" "terraform.tfvars"
    key c1 "terragrunt.hcl" `shouldBe` fileCacheFingerprint "cfg" "terragrunt.hcl"

  it "watch mode does not write .tf files through to the cache (their key needs the corpus)" $ do
    let eff f = if '.' `elem` f then dropWhile (/= '.') f else ""
    map (watchCacheable eff) ["main.tf", "terraform.tfvars", "terragrunt.hcl"]
      `shouldBe` [False, True, True]

  it "keys a shell script on the source resolution and the corpus, and a shebang script on its effective extension" $ do
    let eff f = if f == "bin/tool" then ".py" else if f == "nvm-exec" then ".sh" else
                  (if '.' `elem` f then dropWhile (/= '.') f else "")
        key corpus = scriptAwareFingerprint eff "pyctx" corpus (fileCacheFingerprint "cfg")
        c1 = corpusDigest ["a.sh", "b.sh"]
        c2 = corpusDigest ["a.sh", "b.sh", "lib.sh"]
    corpusDigest ["b.sh", "a.sh"] `shouldBe` c1
    key c1 "a.sh" `shouldSatisfy` T.isInfixOf (T.pack ("shellSources=" ++ shellSourcesVersion))
    key c1 "a.sh" `shouldDiffer` key c2 "a.sh"
    key c1 "nvm-exec" `shouldSatisfy` T.isInfixOf ";as=.sh"
    key c1 "bin/tool" `shouldSatisfy` T.isInfixOf "pythonContext=pyctx"
    key c1 "main.py" `shouldBe` key c2 "main.py"
    key c1 "main.py" `shouldBe` fileCacheFingerprint "cfg" "main.py"

  it "watch mode does not write shell scripts through to the cache (their key needs the corpus)" $ do
    let eff f = if f == "nvm-exec" then ".sh" else if '.' `elem` f then dropWhile (/= '.') f else ""
    map (watchCacheable eff) ["a.sh", "b.bash", "c.zsh", "nvm-exec", "main.py", "x.c"]
      `shouldBe` [False, False, False, False, True, True]

  it "carries the declaration-shape version, so caches from before declaration shapes miss (declaration-symbol-shapes 2.3)" $ do
    fp <- fingerprintOf (pipeline defaultGraphosConfig)
    -- Fingerprints written before this change have no `declShapes=` entry,
    -- so a cached `.ts` / `.c` extraction is re-extracted once.
    fp `shouldSatisfy` T.isInfixOf (T.pack ("declShapes=" ++ declarationShapesVersion))
    declarationShapesVersion `shouldBe` "2"

  it "carries the C declaration version, so C/C++ caches from before declaration nodes miss (c-declaration-prototypes 5.1)" $ do
    fp <- fingerprintOf (pipeline defaultGraphosConfig)
    -- A fingerprint written before this change (callEdges=4, no
    -- `cDeclarations=` entry) differs from this one, so a cached `.c` / `.h`
    -- extraction without prototype nodes or include-scoped calls is
    -- re-extracted once.
    fp `shouldSatisfy` T.isInfixOf (T.pack ("cDeclarations=" ++ cDeclarationsVersion))
    fp `shouldSatisfy` T.isInfixOf "callEdges=6"
    fp `shouldNotSatisfy` T.isInfixOf "callEdges=4"
    fp `shouldNotSatisfy` T.isInfixOf "callEdges=5"
    cDeclarationsVersion `shouldBe` "1"
    declarationShapesVersion `shouldBe` "2"
    fp `shouldSatisfy` T.isInfixOf "idScheme=7"

  it "carries the Kotlin function version, so Kotlin caches from before rebuilt functions miss (kotlin-expression-body-functions)" $ do
    fp <- fingerprintOf (pipeline defaultGraphosConfig)
    -- A fingerprint written before this change has no `kotlinFunctions=`
    -- entry, so a cached `.kt` extraction holding `fun f() = 1` as a
    -- Variable is re-extracted once.
    fp `shouldSatisfy` T.isInfixOf (T.pack ("kotlinFunctions=" ++ kotlinFunctionsVersion))
    kotlinFunctionsVersion `shouldBe` "1"

  it "identical configs fingerprint identically" $ do
    let cfg = pipeline (withCommandExtractor ["perl-extract", "{file}"])
    fp1 <- fingerprintOf cfg
    fp2 <- fingerprintOf cfg
    fp1 `shouldBe` fp2

  it "changing a command template invalidates the fingerprint" $ do
    fp1 <- fingerprintOf (pipeline (withCommandExtractor ["perl-extract", "{file}"]))
    fp2 <- fingerprintOf (pipeline (withCommandExtractor ["perl-extract-v2", "{file}"]))
    fp1 `shouldDiffer` fp2

  it "changing batch or timeout invalidates the fingerprint" $ do
    let base  = pipeline (withCommandExtractor ["perl-extract", "{files}"])
        batch = base
          { cfgGraphosConfig = withExtractor ".pl"
              ((commandExtractor ["perl-extract", "{files}"]) { ecBatch = Just True })
              (cfgGraphosConfig base) }
        slow  = base
          { cfgGraphosConfig = withExtractor ".pl"
              ((commandExtractor ["perl-extract", "{files}"]) { ecTimeoutSeconds = Just 5 })
              (cfgGraphosConfig base) }
    fpBase  <- fingerprintOf base
    fpBatch <- fingerprintOf batch
    fpSlow  <- fingerprintOf slow
    fpBase `shouldDiffer` fpBatch
    fpBase `shouldDiffer` fpSlow

  it "changing the command gate invalidates the fingerprint" $ do
    let cfg  = pipeline (withCommandExtractor ["perl-extract", "{file}"])
        off  = cfg { cfgAllowCommandExtractors = False }
    fpOn  <- fingerprintOf cfg
    fpOff <- fingerprintOf off
    fpOn `shouldDiffer` fpOff

  it "replacing a runtime grammar library invalidates the fingerprint" $
    withSystemTempDirectory "graphos-grammar" $ \dir -> do
      let lib = dir </> "tree-sitter-php.so"
          cfg = pipeline (withExtractor ".php"
                  (runtimeGrammarExtractor lib Nothing) defaultGraphosConfig)
      writeFile lib "ABI-9"
      fp1 <- fingerprintOf cfg
      writeFile lib "ABI-9-extended"   -- different size: stamp must change
      fp2 <- fingerprintOf cfg
      fp1 `shouldDiffer` fp2

  it "adding a runtime query file invalidates the fingerprint" $
    withSystemTempDirectory "graphos-queries" $ \dir -> do
      let lib  = dir </> "tree-sitter-php.so"
          qdir = dir </> "queries"
          cfg  = pipeline (withExtractor ".php"
                  (runtimeGrammarExtractor lib (Just qdir)) defaultGraphosConfig)
      writeFile lib "ABI-9"
      createDirectoryIfMissing True qdir
      fpEmpty <- fingerprintOf cfg
      writeFile (qdir </> "definitions.scm") "(function_definition) @definition.function"
      fpWithDefs <- fingerprintOf cfg
      fpEmpty `shouldDiffer` fpWithDefs

  it "changing the built-in tree-sitter grammar name invalidates the fingerprint" $ do
    let entry grammar = ExtractorConfig
          { ecMode           = ExtractTreeSitter
          , ecGrammar        = Just grammar
          , ecLanguageId     = Just (T.pack grammar)
          , ecGranularity    = Nothing
          , ecCommand        = Nothing
          , ecBatch          = Nothing
          , ecTimeoutSeconds = Nothing
          , ecGrammarPath    = Nothing
          , ecQueries        = Nothing
          , ecSourceFormat = Nothing
          }
        ts  = pipeline (withExtractor ".ts" (entry "typescript") defaultGraphosConfig)
        tsx = pipeline (withExtractor ".ts" (entry "tsx") defaultGraphosConfig)
    fpTS  <- fingerprintOf ts
    fpTSX <- fingerprintOf tsx
    fpTS `shouldDiffer` fpTSX

  it "a runtime grammar's name label does not change the fingerprint" $
    withSystemTempDirectory "graphos-grammar-name" $ \dir -> do
      let lib = dir </> "tree-sitter-php.so"
          entry name = (runtimeGrammarExtractor lib Nothing) { ecGrammar = Just name }
          php  = pipeline (withExtractor ".php" (entry "php") defaultGraphosConfig)
          php2 = pipeline (withExtractor ".php" (entry "php-label") defaultGraphosConfig)
      writeFile lib "ABI-9"
      fpPhp  <- fingerprintOf php
      fpPhp2 <- fingerprintOf php2
      -- The runtime library is selected by grammar_path, so the label is inert.
      fpPhp `shouldBe` fpPhp2

  it "changing a resolve entry invalidates the fingerprint" $ do
    let empty = pipeline defaultGraphosConfig
        withJava = pipeline (defaultGraphosConfig
          { gcResolve = Map.fromList
              [ (".java", ResolveConfig ResolvePackage ["src/main/java"] Nothing) ] })
        withKotlin = pipeline (defaultGraphosConfig
          { gcResolve = Map.fromList
              [ (".java", ResolveConfig ResolvePackage ["src/kotlin"] Nothing) ] })
    fpEmpty    <- fingerprintOf empty
    fpJava     <- fingerprintOf withJava
    fpKotlin   <- fingerprintOf withKotlin
    fpEmpty `shouldDiffer` fpJava
    fpJava  `shouldDiffer` fpKotlin

  it "fingerprints a source-of-truth index against the input root" $
    withSystemTempDirectory "graphos-sot" $ \dir -> do
      let sot = dir </> "settings.gradle"
          cfg = (pipeline defaultGraphosConfig)
            { cfgInputPath = dir
            , cfgGraphosConfig = defaultGraphosConfig
                { gcResolve = Map.fromList
                    [ (".kt", ResolveConfig ResolveModulePath ["src"]
                        (Just "settings.gradle")) ] } }
      writeFile sot "include ':app'\n"
      fp1 <- fingerprintOf cfg
      writeFile sot "include ':app', ':core'\n"
      fp2 <- fingerprintOf cfg
      fp1 `shouldDiffer` fp2

  it "does not serve a cache entry saved under a different config" $
    withSystemTempDirectory "graphos-cache" $ \dir -> do
      let src = dir </> "x.pl"
          out = dir </> "out"
      writeFile src "print 1;\n"
      fpA <- fingerprintOf (pipeline (withCommandExtractor ["perl-extract", "{file}"]))
      fpB <- fingerprintOf (pipeline (withCommandExtractor ["perl-extract", "{file}", "--v2"]))
      let ext = extractionFromLists [makeStubNode src] []
      fspSaveCachedExtraction productionFileSystemPort fpA src ext out
      hitSame <- fspLoadCachedExtraction productionFileSystemPort fpA src out
      hitOther <- fspLoadCachedExtraction productionFileSystemPort fpB src out
      hitSame `shouldSatisfy` (/= Nothing)
      hitOther `shouldBe` Nothing

  it "per-file fingerprints distinguish identical content at different paths" $ do
    fp <- fingerprintOf (pipeline (withCommandExtractor ["perl-extract", "{file}"]))
    fileCacheFingerprint fp "a/x.pl"
      `shouldDiffer` fileCacheFingerprint fp "b/x.pl"

  it "does not serve a content-identical file from another path" $
    withSystemTempDirectory "graphos-cache-path" $ \dir -> do
      let srcA = dir </> "a" </> "x.pl"
          srcB = dir </> "b" </> "x.pl"
          out  = dir </> "out"
      createDirectoryIfMissing True (dir </> "a")
      createDirectoryIfMissing True (dir </> "b")
      writeFile srcA "print 1;\n"
      writeFile srcB "print 1;\n"   -- identical bytes, distinct source path
      fp <- fingerprintOf (pipeline (withCommandExtractor ["perl-extract", "{file}"]))
      let ext = extractionFromLists [makeStubNode srcA] []
      fspSaveCachedExtraction productionFileSystemPort
        (fileCacheFingerprint fp srcA) srcA ext out
      hitSame <- fspLoadCachedExtraction productionFileSystemPort
        (fileCacheFingerprint fp srcA) srcA out
      hitOther <- fspLoadCachedExtraction productionFileSystemPort
        (fileCacheFingerprint fp srcB) srcB out
      hitSame `shouldSatisfy` (/= Nothing)
      hitOther `shouldBe` Nothing

  describe "dispatch" $ do
    it "routes command-mode files to their own list" $ do
      let cfg = pipeline (withCommandExtractor ["perl-extract", "{file}"])
          (ts, lsp, cmd, stubbed) =
            partitionByExtractor cfg ["a.pl", "b.py", "c.weird"]
      cmd     `shouldBe` ["a.pl"]
      ts      `shouldBe` ["b.py"]
      lsp     `shouldBe` []
      stubbed `shouldBe` ["c.weird"]

    it "keeps runtime-grammar files on the tree-sitter route" $ do
      let cfg = pipeline (withExtractor ".php"
                  (runtimeGrammarExtractor "/opt/lib/tree-sitter-php.so" Nothing)
                  defaultGraphosConfig)
          (ts, lsp, cmd, stubbed) = partitionByExtractor cfg ["a.php"]
      ts      `shouldBe` ["a.php"]
      lsp     `shouldBe` []
      cmd     `shouldBe` []
      stubbed `shouldBe` []
