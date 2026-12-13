{-# LANGUAGE OverloadedStrings #-}
-- | Corpus-aware import resolution (bunch-real-projects D4): one case per
-- scenario of the @import-resolution@ delta, run on real tree-sitter
-- extractions of small on-disk projects, plus the pure config reader.
module Graphos.Infrastructure.Extract.ImportResolutionSpec (spec) where

import Test.Hspec
import qualified Data.ByteString as BS
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Short (toText)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>), takeDirectory)
import System.IO.Temp (withSystemTempDirectory)

import Graphos.Domain.Config (Granularity(..))
import Graphos.Domain.Types (Node(..), Edge(..), Relation(..), Extraction(..), PendingCall(..))
import Graphos.Infrastructure.Extract.TreeSitter.Core (parseWithGrammar, mkSourceFile, defaultTruncationBudget)
import Graphos.Infrastructure.Extract.TreeSitter.Convert (tsNodesToExtraction)
import Graphos.Infrastructure.Extract.ImportResolution
import Graphos.Domain.Graph (mergeExtractions, gNodes)
import qualified Data.Set as Set
import Graphos.UseCase.Build (buildGraphFromExtractions)
import Graphos.UseCase.Pipeline.Core (resolveCorpus)
import Graphos.UseCase.Pipeline.Incremental (incrementalCorpus, createdFiles)
import Graphos.Domain.Types.Graph (extractionFromLists)
import Graphos.Infrastructure.Wiring (getGrammarPtr)
import Graphos.Infrastructure.Extract.TreeSitter.Resolver (resolveImport)

writeTree :: FilePath -> [(FilePath, Text)] -> IO ()
writeTree root = mapM_ $ \(rel, body) -> do
  let p = root </> rel
  createDirectoryIfMissing True (takeDirectory p)
  BS.writeFile p (TE.encodeUtf8 body)

-- | Extract every TS/JS file of the tree and merge, as the pipeline does
-- ('mergeExtractions': a file's declared module node wins over the
-- placeholder another file's import emits under the same id).
extractTree :: FilePath -> [FilePath] -> IO Extraction
extractTree root rels = do
  exs <- mapM one rels
  pure (foldr mergeExtractions (extractionFromLists [] []) exs)
  where
    one rel = do
      let path = root </> rel
      src <- BS.readFile path
      lang <- maybe (fail "no typescript grammar") pure (getGrammarPtr "typescript")
      parsed <- parseWithGrammar lang src
      ts <- maybe (fail ("parse failed: " ++ path)) pure parsed
      pure (tsNodesToExtraction (mkSourceFile path "") GranularityFunction defaultTruncationBudget ts)

-- | Build the tree, extract it, run the pass (configs loaded from disk).
resolveTree :: [(FilePath, Text)] -> (FilePath -> Extraction -> ResolutionStats -> IO a) -> IO a
resolveTree files k = withSystemTempDirectory "graphos-d4" $ \root -> do
  writeTree root files
  ex <- extractTree root [ f | (f, _) <- files, not (".json" `T.isSuffixOf` T.pack f) ]
  cfgs <- loadPathsConfigs ex
  let (ex', stats) = resolveCorpusImports cfgs ex
  k root ex' stats

-- | Target source file (relative to @root@ when inside it) of every
-- @imports@ edge leaving @from@.
importsFrom :: FilePath -> FilePath -> Extraction -> [Text]
importsFrom root from ex =
  sort [ rel (toText (nodeSourceFile n))
       | e <- Map.elems (extractionEdges ex), edgeRelation e == Imports
       , Just s <- [Map.lookup (edgeSource e) (extractionNodes ex)]
       , toText (nodeSourceFile s) == T.pack (root </> from)
       , Just n <- [Map.lookup (edgeTarget e) (extractionNodes ex)] ]
  where
    rel t = maybe t id (T.stripPrefix (T.pack root <> "/") t)

spec :: Spec
spec = describe "Corpus-aware import resolution (bunch-real-projects D4)" $ do

  it "extension-less relative import targets the module node of the file" $
    resolveTree [ ("src/app/a.ts", "import { b } from './b';\nexport const a = b;\n")
                , ("src/app/b.ts", "export const b = 1;\n") ] $ \root ex stats -> do
      importsFrom root "src/app/a.ts" ex `shouldBe` ["src/app/b.ts"]
      rsExtension stats `shouldBe` 1
      -- the placeholder `src/app/b` module node is gone
      [ () | n <- Map.elems (extractionNodes ex), nodeLineStart n == Nothing
           , fmap toText (nodeKind n) == Just "Module" ] `shouldBe` []

  it "directory import resolves to its index file" $
    resolveTree [ ("src/a.ts", "import { x } from './lib';\nexport const a = x;\n")
                , ("src/lib/index.ts", "export const x = 1;\n") ] $ \root ex _ ->
      importsFrom root "src/a.ts" ex `shouldBe` ["src/lib/index.ts"]

  it "a .js specifier of a plain JavaScript file resolves to that file" $
    resolveTree [ ("src/a.js", "import { x } from './x.js';\nexport const a = x;\n")
                , ("src/x.js", "export const x = 1;\n") ] $ \root ex _ ->
      importsFrom root "src/a.js" ex `shouldBe` ["src/x.js"]

  it "Next.js root alias resolves; a scoped package stays external" $
    resolveTree [ ("app/page.tsx", "import { cn } from '@/lib/utils';\nimport { json } from '@remix-run/react';\nexport const p = cn;\n")
                , ("lib/utils.ts", "export const cn = 1;\n") ] $ \root ex stats -> do
      importsFrom root "app/page.tsx" ex `shouldBe` ["external:@remix-run/react", "lib/utils.ts"]
      rsAlias stats `shouldBe` 1

  it "SvelteKit $lib with an extension" $
    resolveTree [ ("src/routes/+page.js", "import { get } from '$lib/api.js';\nexport const load = get;\n")
                , ("src/lib/api.js", "export const get = 1;\n") ] $ \root ex _ ->
      importsFrom root "src/routes/+page.js" ex `shouldBe` ["src/lib/api.js"]

  it "Angular tsconfig paths (JSON with comments and trailing commas)" $
    resolveTree [ ("tsconfig.json", "{\n  // generated\n  \"compilerOptions\": {\n    \"baseUrl\": \"./\",\n    \"paths\": { \"app/*\": [\"src/main/webapp/app/*\"], },\n  },\n}\n")
                , ("src/main/webapp/app/home/home.ts", "import { E } from 'app/config/error.constants';\nexport const h = E;\n")
                , ("src/main/webapp/app/config/error.constants.ts", "export const E = 1;\n") ] $ \root ex stats -> do
      importsFrom root "src/main/webapp/app/home/home.ts" ex
        `shouldBe` ["src/main/webapp/app/config/error.constants.ts"]
      rsPaths stats `shouldBe` 1

  it "an ambiguous suffix stays external" $
    resolveTree [ ("src/c.ts", "import { u } from '@/utils';\nexport const c = u;\n")
                , ("src/a/utils.ts", "export const u = 1;\n")
                , ("src/b/utils.ts", "export const u = 2;\n") ] $ \root ex stats -> do
      importsFrom root "src/c.ts" ex `shouldBe` ["external:@/utils"]
      rsAlias stats `shouldBe` 0

  it "bare packages and node: builtins stay external" $
    resolveTree [ ("src/a.ts", "import fs from 'node:fs';\nimport React from 'react';\nexport const a = 1;\n")
                , ("src/react.ts", "export const r = 1;\n") ] $ \root ex _ ->
      importsFrom root "src/a.ts" ex `shouldBe` ["external:node:fs", "external:react"]

  it "a resolved edge keeps its EdgeId" $
    withSystemTempDirectory "graphos-d4" $ \root -> do
      let files = [ ("src/a.ts", "import { b } from './b';\nexport const a = b;\n")
                  , ("src/b.ts", "export const b = 1;\n") ]
      writeTree root files
      ex <- extractTree root (map fst files)
      let (ex', _) = resolveCorpusImports [] ex
          importIds x = sort [ k | (k, e) <- Map.toList (extractionEdges x), edgeRelation e == Imports ]
      importIds ex' `shouldBe` importIds ex

  it "an import whose target path differs only by a leading ./ reaches the real module node" $
    withSystemTempDirectory "graphos-d4" $ \root -> do
      -- the pipeline names files `./src/...` when run on `.`; resolveImport
      -- drops the `./`, so the target id (dir hash of `src`) is not the
      -- module node's (dir hash of `./src`)
      let files = [ ("src/a.ts", "import { b } from './b.js';\nexport const a = b;\n")
                  , ("src/b.ts", "export const b = 1;\n") ]
      writeTree root files
      let one rel = do
            src <- BS.readFile (root </> rel)
            lang <- maybe (fail "no grammar") pure (getGrammarPtr "typescript")
            ts <- maybe (fail "parse") pure =<< parseWithGrammar lang src
            pure (tsNodesToExtraction (mkSourceFile ("./" ++ rel) "") GranularityFunction defaultTruncationBudget ts)
      exs <- mapM (one . fst) files
      let ex = Extraction (Map.unions (map extractionNodes exs)) (Map.unions (map extractionEdges exs)) [] []
          (ex', stats) = resolveCorpusImports [] ex
          targets = [ toText (nodeSourceFile n) <> maybe "" (const "+line") (nodeLineStart n)
                    | e <- Map.elems (extractionEdges ex'), edgeRelation e == Imports
                    , Just n <- [Map.lookup (edgeTarget e) (extractionNodes ex')] ]
      targets `shouldBe` ["./src/b.ts+line"]
      rsExtension stats `shouldBe` 1

  it "a relative import naming no corpus file leaves no module node, edge or call for it (GH #385)" $
    resolveTree [ ("src/a.ts", "import m from './missing';\nimport { b } from './b';\nexport const a = () => m(b);\n")
                , ("src/b.ts", "export const b = 1;\n") ] $ \root ex stats -> do
      importsFrom root "src/a.ts" ex `shouldBe` ["src/b.ts"]
      [ toText (nodeSourceFile n) | n <- Map.elems (extractionNodes ex), nodeLineStart n == Nothing
                                  , fmap toText (nodeKind n) == Just "Module" ] `shouldBe` []
      [ () | e <- Map.elems (extractionEdges ex), Map.notMember (edgeTarget e) (extractionNodes ex) ]
        `shouldBe` []
      [ () | pc <- extractionPendingCalls ex, Map.notMember (pcImportTarget pc) (extractionNodes ex) ]
        `shouldBe` []
      rsUnresolved stats `shouldBe` 1
      rsExtension stats `shouldBe` 1

  it "a relative import of a declaration file resolves to it (./types → types.d.ts)" $
    resolveTree [ ("src/a.ts", "import type { T } from './types';\nexport const a = 1;\n")
                , ("src/types.d.ts", "export type T = number;\n") ] $ \root ex stats -> do
      importsFrom root "src/a.ts" ex `shouldBe` ["src/types.d.ts"]
      rsUnresolved stats `shouldBe` 0

  it "a bundler query suffix is ignored (./w?worker → w.ts)" $
    resolveTree [ ("src/a.ts", "import W from './w?worker';\nexport const a = W;\n")
                , ("src/w.ts", "export const w = 1;\n") ] $ \root ex stats -> do
      importsFrom root "src/a.ts" ex `shouldBe` ["src/w.ts"]
      rsUnresolved stats `shouldBe` 0

  it "a relative import of a file without a module node resolves to its file node" $
    withSystemTempDirectory "graphos-d4" $ \root -> do
      writeTree root [ ("src/a.ts", "import d from './data.json';\nexport const a = d;\n")
                     , ("src/data.json", "{\"k\": 1}\n") ]
      ts <- extractTree root ["src/a.ts"]
      jsonSrc <- BS.readFile (root </> "src/data.json")
      lang <- maybe (fail "no json grammar") pure (getGrammarPtr "json")
      parsed <- maybe (fail "parse") pure =<< parseWithGrammar lang jsonSrc
      let json = tsNodesToExtraction (mkSourceFile (root </> "src/data.json") "") GranularityFunction defaultTruncationBudget parsed
          (ex, stats) = resolveCorpusImports [] (mergeExtractions ts json)
      importsFrom root "src/a.ts" ex `shouldBe` ["src/data.json"]
      [ fmap toText (nodeKind n) | e <- Map.elems (extractionEdges ex), edgeRelation e == Imports
                                 , Just n <- [Map.lookup (edgeTarget e) (extractionNodes ex)] ]
        `shouldBe` [Just "Document"]
      rsUnresolved stats `shouldBe` 0

  it "a relative import leaving the scanned tree, or into a directory with no file of the corpus, keeps its placeholder" $
    resolveTree [ ("src/app/a.ts", "import s from '../../../shared/x';\nimport g from './generated/api';\nexport const a = s + g;\n")
                , ("src/app/b.ts", "export const b = 1;\n") ] $ \root ex stats -> do
      length (importsFrom root "src/app/a.ts" ex) `shouldBe` 2
      rsUnresolved stats `shouldBe` 0

  describe "import-resolution edge cases (GH #393)" $ do
    it "require(), import() and export … from are Import / Export nodes with imports edges" $
      resolveTree [ ("src/m.ts", "export { c } from './ea';\nexport * from './sa';\nconst r = require('./ra');\nconst d = import('./da');\nexport const z = 1;\n")
                  , ("src/ea.ts", "export const c = 1;\n"), ("src/sa.ts", "export const c = 1;\n")
                  , ("src/ra.ts", "export const c = 1;\n"), ("src/da.ts", "export const c = 1;\n") ] $ \root ex _ -> do
        let fromFile = sort [ (fmap toText (nodeKind s'), rel (toText (nodeSourceFile t)))
                            | e <- Map.elems (extractionEdges ex), edgeRelation e == Imports
                            , Just s' <- [Map.lookup (edgeSource e) (extractionNodes ex)]
                            , toText (nodeSourceFile s') == T.pack (root </> "src/m.ts")
                            , Just t <- [Map.lookup (edgeTarget e) (extractionNodes ex)] ]
            rel t = maybe t id (T.stripPrefix (T.pack root <> "/") t)
        -- every import form leaves the file's module, as ESM imports do
        fromFile `shouldBe` sort [ (Just "Module", "src/ea.ts"), (Just "Module", "src/sa.ts")
                                 , (Just "Module", "src/ra.ts"), (Just "Module", "src/da.ts") ]
        sort [ (fmap toText (nodeKind n), toText (nodeLabel n)) | n <- Map.elems (extractionNodes ex)
             , fmap toText (nodeKind n) `elem` [Just "Import", Just "Export"] ]
          `shouldBe` sort [ (Just "Export", "./ea"), (Just "Export", "./sa"), (Just "Import", "./ra"), (Just "Import", "./da") ]

    it "require() and import() inside function bodies give the module an imports edge (lazy routes, boot, CommonJS calls)" $
      resolveTree [ ("src/app.tsx", T.unlines
                      [ "const Page = lazy(() => import('./Page'));"
                      , "export const routes = [{ component: () => import('./View') }];"
                      , "async function boot() { await import('./Boot'); }"
                      , "function run() { return require('./b').b(); }"
                      , "export { boot, run };" ])
                  , ("src/Page.tsx", "export default 1;\n"), ("src/View.ts", "export default 1;\n")
                  , ("src/Boot.ts", "export default 1;\n"), ("src/b.ts", "export const b = () => 1;\n") ] $ \root ex stats -> do
        importsFrom root "src/app.tsx" ex `shouldBe` ["src/Boot.ts", "src/Page.tsx", "src/View.ts", "src/b.ts"]
        sort [ fmap toText (nodeKind s') | e <- Map.elems (extractionEdges ex), edgeRelation e == Imports
                                         , Just s' <- [Map.lookup (edgeSource e) (extractionNodes ex)] ]
          `shouldBe` replicate 4 (Just "Module")
        rsUnresolved stats `shouldBe` 0

    it "a specifier imported and required gets one Import node" $
      resolveTree [ ("src/m.ts", "import './a';\nconst x = require('./a');\nconst y = require('./a');\nexport const z = x + y;\n")
                  , ("src/a.ts", "export const a = 1;\n") ] $ \root ex _ -> do
        [ toText (nodeLabel n) | n <- Map.elems (extractionNodes ex), fmap toText (nodeKind n) == Just "Import" ]
          `shouldBe` ["./a"]
        importsFrom root "src/m.ts" ex `shouldBe` ["src/a.ts"]

    it "a require(\"…\") call of another language is no import" $ do
      lang <- maybe (fail "no scala grammar") pure (getGrammarPtr "scala")
      parsed <- maybe (fail "parse") pure =<< parseWithGrammar lang "object A { def f(x: Int) = { require(\"./x\"); x } }\n"
      let ex = tsNodesToExtraction (mkSourceFile "src/A.scala" "") GranularityFunction defaultTruncationBudget parsed
      [ () | n <- Map.elems (extractionNodes ex), fmap toText (nodeKind n) == Just "Import" ] `shouldBe` []

    it "a path above the start of the importing file's path stays above it" $ do
      fmap fst (resolveImport "src/a.ts" "../../shared/x") `shouldBe` Just "../shared/x"
      fmap fst (resolveImport "packages/app/src/a.ts" "../../shared/x") `shouldBe` Just "packages/shared/x"
      fmap fst (resolveImport "packages/app/src/a.ts" "../../../../shared/x") `shouldBe` Just "../shared/x"
      normalisePath "./src/../../x" `shouldBe` "../x"

    let scope root ignored = Just (ImportScope root ignored)
        scoped sc files k = withSystemTempDirectory "graphos-d4" $ \root -> do
          writeTree root files
          ex <- extractTree root [ f | (f, _) <- files ]
          let (ex', stats) = resolveCorpusImportsIn (sc root) [] ex
          k root ex' stats

    it "with the scanned tree known, a missing module of the tree is dropped, wherever it lies" $
      scoped (\root -> scope root (const False))
             [ ("src/a.ts", "import t from './typo';\nimport n from './nowhere/deep';\nexport const a = 1;\n") ] $ \root ex stats -> do
        importsFrom root "src/a.ts" ex `shouldBe` []
        rsUnresolved stats `shouldBe` 2

    it "an ignored file next to scanned code keeps its target node" $
      scoped (\root -> scope root (\p -> "generated" `T.isInfixOf` T.pack p))
             [ ("src/a.ts", "import g from './generated';\nimport b from './b';\nexport const a = g + b;\n")
             , ("src/b.ts", "export const b = 1;\n") ] $ \root ex stats -> do
        importsFrom root "src/a.ts" ex `shouldBe` ["src/b.ts", "src/generated"]
        rsUnresolved stats `shouldBe` 0

    it "a path leaving the scanned tree keeps its target node" $
      scoped (\root -> scope (root </> "app") (const False))
             [ ("app/src/a.ts", "import s from '../../shared/x';\nexport const a = s;\n") ] $ \root ex stats -> do
        importsFrom root "app/src/a.ts" ex `shouldBe` ["shared/x"]
        rsUnresolved stats `shouldBe` 0

    it "a missing asset keeps its target node whether or not its directory holds code" $
      scoped (\root -> scope root (const False))
             [ ("src/a.ts", "import './app.css';\nimport logo from '../assets/logo.svg';\nexport const a = logo;\n") ] $ \root ex stats -> do
        importsFrom root "src/a.ts" ex `shouldBe` ["assets/logo.svg", "src/app.css"]
        rsUnresolved stats `shouldBe` 0

    it "a missing asset keeps its target node without a known scanned tree too" $
      resolveTree [ ("src/a.ts", "import './app.css';\nimport logo from '../assets/logo.svg';\nexport const a = logo;\n") ] $ \root ex stats -> do
        importsFrom root "src/a.ts" ex `shouldBe` ["assets/logo.svg", "src/app.css"]
        rsUnresolved stats `shouldBe` 0

    it "a saved file nothing extracts is never 'created'; a new module is, once" $ do
      new <- withSystemTempDirectory "graphos-d4" $ \root -> do
        writeTree root [("src/n.ts", "export const n = 1;\n")]
        extractTree root ["src/n.ts"]
      nPath <- case [ toText (nodeSourceFile n) | n <- Map.elems (extractionNodes new) ] of
        (p : _) -> pure (T.unpack p)
        []      -> fail "no node"
      let retained = buildGraphFromExtractions True [new]
      createdFiles Nothing new [nPath, "src/app.css"] `shouldBe` [nPath]
      createdFiles (Just retained) new [nPath, "src/app.css"] `shouldBe` []

    it "watch mode heals a require() once its file appears" $
      withSystemTempDirectory "graphos-d4" $ \root -> do
        writeTree root [("src/a.ts", "const m = require('./missing');\nexport const run = () => m.f();\n")]
        initial <- extractTree root ["src/a.ts"]
        let (resolvedInitial, _, _) = resolveCorpus [] initial
            old = buildGraphFromExtractions True [resolvedInitial]
        writeTree root [("src/missing.ts", "export function f() { return 1; }\n")]
        importersOfCreated [root </> "src/missing.ts"]
          [ (T.unpack (toText (nodeSourceFile n)), toText (nodeLabel n))
          | n <- Map.elems (gNodes old), fmap toText (nodeKind n) `elem` [Just "Import", Just "Export"] ]
          `shouldBe` [root </> "src/a.ts"]

  describe "watch mode heals an unresolved import once its file appears (GH #385)" $ do
    it "names the importers of a created file" $ do
      importersOfCreated ["./src/missing.ts"]
        [ ("./src/a.ts", "./missing"), ("./src/b.ts", "./other"), ("./src/c.py", "./missing")
        , ("./src/sub/d.ts", "../missing.js"), ("./src/e.ts", "react") ]
        `shouldBe` ["./src/a.ts", "./src/sub/d.ts"]

    it "re-extracting the importer with the created file gives the full build's edges" $
      withSystemTempDirectory "graphos-d4" $ \root -> do
        let a = ("src/a.ts", "import { m } from './missing';\nexport function run() { return m(); }\n")
            created = ("src/missing.ts", "export function m() { return 1; }\n")
        writeTree root [a]
        initial <- extractTree root ["src/a.ts"]
        let (resolvedBefore, _, _) = resolveCorpus [] initial
            old = buildGraphFromExtractions True [resolvedBefore]
        -- the unresolved import left nothing behind
        importsFrom root "src/a.ts" resolvedBefore `shouldBe` []
        writeTree root [created]
        let importers = importersOfCreated [root </> "src/missing.ts"]
              [ (T.unpack (toText (nodeSourceFile n)), toText (nodeLabel n))
              | n <- Map.elems (gNodes old), fmap toText (nodeKind n) == Just "Import" ]
        importers `shouldBe` [root </> "src/a.ts"]
        new <- extractTree root ["src/a.ts", "src/missing.ts"]
        let removed = Set.fromList [ nodeId n | n <- Map.elems (gNodes old)
                                              , toText (nodeSourceFile n) == T.pack (root </> "src/a.ts") ]
            (incremental, _, _) = resolveCorpus [] (incrementalCorpus removed (Just old) new)
        full <- extractTree root ["src/a.ts", "src/missing.ts"]
        let (fullResolved, _, _) = resolveCorpus [] full
            relEdges x = sort [ (edgeRelation e, toText (nodeLabel s'), toText (nodeLabel t))
                              | e <- Map.elems (extractionEdges x), edgeRelation e `elem` [Imports, Calls]
                              , Just s' <- [Map.lookup (edgeSource e) (extractionNodes x)]
                              , Just t <- [Map.lookup (edgeTarget e) (extractionNodes x)] ]
        importsFrom root "src/a.ts" incremental `shouldBe` ["src/missing.ts"]
        relEdges incremental `shouldBe` relEdges fullResolved
        relEdges incremental `shouldSatisfy` elem (Calls, "run", "m")

  it "is the identity on a corpus without placeholders" $
    resolveTree [ ("src/a.ts", "import { b } from './b.ts';\nexport const a = b;\n")
                , ("src/b.ts", "export const b = 1;\n") ] $ \root ex stats -> do
      importsFrom root "src/a.ts" ex `shouldBe` ["src/b.ts"]
      stats `shouldBe` ResolutionStats 0 0 0 0 0

  describe "parsePathsConfig" $ do
    it "reads baseUrl and paths, ignoring comments and trailing commas" $
      parsePathsConfig "web/tsconfig.json"
        "{ /* c */ \"compilerOptions\": { \"baseUrl\": \"src\", \"paths\": { \"~/*\": [\"./*\",], }, }, }"
        `shouldBe` Just (PathsConfig "web" "src" [("~/*", ["./*"])])
    it "keeps // inside strings" $
      stripJsonComments "{\"a\": \"http://x\"} // tail" `shouldBe` "{\"a\": \"http://x\"} "
    it "has no config without compilerOptions.paths" $
      parsePathsConfig "tsconfig.json" "{ \"compilerOptions\": { \"strict\": true } }" `shouldBe` Nothing
