{-# LANGUAGE OverloadedStrings #-}
-- | Single-file components (tree-sitter-missing-grammars, `extraction` spec
-- "Script blocks of single-file components are extracted"): the pure
-- @<script>@ locator, then the real TypeScript / TSX parse of each block
-- through 'extractComponent', the path the production port takes for
-- @.svelte@ and @.vue@.
module Graphos.Infrastructure.Extract.TreeSitter.ComponentSpec (spec) where

import Test.Hspec
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Short (toText)

import Graphos.Domain.ComponentScript (ScriptBlock(..), ScriptLang(..), scriptBlocks)
import Graphos.Domain.Config (Granularity(..))
import Graphos.Domain.Types (Node(..), Edge(..), Relation(..), Extraction(..))
import Graphos.Domain.Types.Graph (extractionFromLists)
import Graphos.Infrastructure.Extract.ImportResolution (resolveCorpusImports)
import Graphos.Infrastructure.Extract.TreeSitter.Component (extractComponent)
import Graphos.Infrastructure.Extract.TreeSitter.Core (parseWithGrammar, mkSourceFile, defaultTruncationBudget)
import Graphos.Infrastructure.Extract.TreeSitter.Convert (tsNodesToExtraction)
import Graphos.Infrastructure.Wiring (getGrammarPtr)

component :: FilePath -> Text -> IO Extraction
component path body = extractComponent GranularityFunction path (TE.encodeUtf8 body)

nodesOf :: Extraction -> [Node]
nodesOf = Map.elems . extractionNodes

kindOf :: Node -> Maybe Text
kindOf = fmap toText . nodeKind

labelOf :: Node -> Text
labelOf = toText . nodeLabel

-- | The one node with @kind@ and @label@.
findNode :: Extraction -> Text -> Text -> IO Node
findNode ex kind label =
  case [ n | n <- nodesOf ex, kindOf n == Just kind, labelOf n == label ] of
    [n] -> pure n
    ns  -> fail ("expected one " ++ T.unpack kind ++ " " ++ T.unpack label ++ ", got " ++ show (length ns))

-- | The single element of a list.
one :: [a] -> IO a
one [x] = pure x
one xs  = fail ("expected exactly one element, got " ++ show (length xs))

-- | Real module nodes (a line span; import placeholders have none).
moduleNodes :: Extraction -> [Node]
moduleNodes ex = [ n | n <- nodesOf ex, kindOf n == Just "Module", nodeLineStart n /= Nothing ]

containsEdge :: Extraction -> Node -> Node -> Bool
containsEdge ex a b =
  any (\e -> edgeRelation e == Contains && edgeSource e == nodeId a && edgeTarget e == nodeId b)
      (Map.elems (extractionEdges ex))

vueCart :: Text
vueCart = T.unlines $
  [ "<template>" ]
  ++ [ "  <p>line " <> T.pack (show i) <> "</p>" | i <- [2 .. 9 :: Int] ]
  ++ [ "</template>"                           -- line 10
     , "<script lang=\"ts\">"                  -- line 11
     , "import { store } from './store'"       -- line 12
     , ""                                      -- line 13
     , "export function useCart() {}"          -- line 14: third line of the block
     , "</script>"
     ]

spec :: Spec
spec = describe "single-file components (.svelte, .vue)" $ do
  describe "scriptBlocks" $ do
    it "finds no block in a markup-only component" $
      scriptBlocks "<template>\n  <p>hi</p>\n</template>\n<style>p {}</style>\n" `shouldBe` []

    it "reads the lang attribute in its quoted and bare forms" $ do
      map sbLang (scriptBlocks "<script lang=\"ts\">a</script>") `shouldBe` [ScriptTypeScript]
      map sbLang (scriptBlocks "<script lang='typescript'>a</script>") `shouldBe` [ScriptTypeScript]
      map sbLang (scriptBlocks "<script setup lang=ts>a</script>") `shouldBe` [ScriptTypeScript]
      map sbLang (scriptBlocks "<script>a</script>") `shouldBe` [ScriptJavaScript]
      map sbLang (scriptBlocks "<SCRIPT type=\"module\">a</SCRIPT>") `shouldBe` [ScriptJavaScript]

    it "returns every block in order with its line offset and content" $ do
      let src = "<script context=\"module\">\nexport const prerender = true\n</script>\n\n<script>\nfunction submit() {}\n</script>\n<h1>x</h1>\n"
      scriptBlocks src `shouldBe`
        [ ScriptBlock 0 ScriptJavaScript "\nexport const prerender = true\n"
        , ScriptBlock 4 ScriptJavaScript "\nfunction submit() {}\n" ]

    it "counts lines spanned by a multi-line opening tag" $
      map sbLineOffset (scriptBlocks "<p/>\n<script\n  lang=\"ts\"\n>\nlet a = 1\n</script>") `shouldBe` [3]

    it "skips a script inside an HTML comment, a self-closing script and an unclosed one" $ do
      scriptBlocks "<!-- <script>a</script> -->\n<script src=\"x.js\" />\n" `shouldBe` []
      scriptBlocks "<script>let a = 1\n" `shouldBe` []

    it "keeps a > inside a quoted attribute in the opening tag" $
      map sbText (scriptBlocks "<script data-x=\"a>b\">code</script>") `shouldBe` ["code"]

  describe "extractComponent" $ do
    it "Vue lang=ts: module node, symbol on the component's line, import of ./store" $ do
      ex <- component "src/Cart.vue" vueCart
      [ labelOf m | m <- moduleNodes ex ] `shouldBe` ["Cart.vue"]
      fn <- findNode ex "Function" "useCart"
      nodeLineStart fn `shouldBe` Just 14
      nodeSourceFile fn `shouldBe` "src/Cart.vue"
      modNode <- one (moduleNodes ex)
      containsEdge ex modNode fn `shouldBe` True
      -- the import edge leaves the component's module node
      [ toText (nodeSourceFile t)
        | e <- Map.elems (extractionEdges ex), edgeRelation e == Imports, edgeSource e == nodeId modNode
        , Just t <- [Map.lookup (edgeTarget e) (extractionNodes ex)] ]
        `shouldBe` ["src/store"]

    it "Vue: the ./store import resolves to the module node of store.ts in the corpus" $ do
      vue <- component "src/Cart.vue" vueCart
      Just lang <- pure (getGrammarPtr "typescript")
      Just ts <- parseWithGrammar lang "export const store = {}\n"
      let store = tsNodesToExtraction (mkSourceFile "src/store.ts" "") GranularityFunction defaultTruncationBudget ts
          merged = extractionFromLists (nodesOf vue ++ nodesOf store)
                                       (Map.elems (extractionEdges vue) ++ Map.elems (extractionEdges store))
          (resolved, _) = resolveCorpusImports [] merged
      vueMod <- one [ m | m <- moduleNodes resolved, nodeSourceFile m == "src/Cart.vue" ]
      storeMod <- one [ m | m <- moduleNodes resolved, nodeSourceFile m == "src/store.ts" ]
      any (\e -> edgeRelation e == Imports && edgeSource e == nodeId vueMod && edgeTarget e == nodeId storeMod)
          (Map.elems (extractionEdges resolved)) `shouldBe` True

    it "Svelte: an import of a missing ./x leaves no module node for it, as in a .ts file (GH #385)" $ do
      let svelte = T.unlines
            [ "<script lang=\"ts\">"
            , "  import x from \"./x\";"
            , "  import y from \"./y\";"
            , "  let count = x + y;"
            , "</script>"
            , ""
            , "<p>{count}</p>"
            ]
          tsFile path src = do
            Just lang <- pure (getGrammarPtr "typescript")
            Just ts <- parseWithGrammar lang src
            pure (tsNodesToExtraction (mkSourceFile path "") GranularityFunction defaultTruncationBudget ts)
      app <- component "src/App.svelte" svelte
      y <- tsFile "src/y.ts" "export default 1;\n"
      main' <- tsFile "src/main.ts" "import z from \"./z\";\nimport y from \"./y\";\nexport const w = z + y;\n"
      let exs = [app, y, main']
          merged = extractionFromLists (concatMap nodesOf exs) (concatMap (Map.elems . extractionEdges) exs)
          (resolved, _) = resolveCorpusImports [] merged
          importTargets from =
            [ toText (nodeSourceFile t)
            | e <- Map.elems (extractionEdges resolved), edgeRelation e == Imports
            , Just s <- [Map.lookup (edgeSource e) (extractionNodes resolved)]
            , nodeSourceFile s == from
            , Just t <- [Map.lookup (edgeTarget e) (extractionNodes resolved)] ]
      -- the existing ./y resolves from both files; the missing ./x and ./z
      -- leave neither an edge nor a module node
      importTargets "src/App.svelte" `shouldBe` ["src/y.ts"]
      importTargets "src/main.ts" `shouldBe` ["src/y.ts"]
      [ toText (nodeSourceFile n) | n <- nodesOf resolved, kindOf n == Just "Module" ]
        `shouldMatchList` ["src/App.svelte", "src/y.ts", "src/main.ts"]

    it "Svelte: the module and the instance script share the component's module node" $ do
      ex <- component "routes/Form.svelte" $ T.unlines
        [ "<script context=\"module\">"
        , "  export const prerender = true"
        , "</script>"
        , ""
        , "<script>"
        , "  function submit() {}"
        , "</script>"
        , ""
        , "<form on:submit={submit}></form>"
        ]
      [ labelOf m | m <- moduleNodes ex ] `shouldBe` ["Form.svelte"]
      modNode <- one (moduleNodes ex)
      prerender <- findNode ex "Variable" "prerender"
      submit <- findNode ex "Function" "submit"
      nodeLineStart prerender `shouldBe` Just 2
      nodeLineStart submit `shouldBe` Just 6
      containsEdge ex modNode prerender `shouldBe` True
      containsEdge ex modNode submit `shouldBe` True

    it "JavaScript block with JSX parses with the TSX grammar" $ do
      ex <- component "App.vue" "<script>\nexport default function render() { return <div/> }\n</script>\n"
      _ <- findNode ex "Function" "render"
      pure ()

    it "a markup-only component is exactly one module node" $ do
      ex <- component "Static.vue" "<template>\n  <p>hello</p>\n</template>\n"
      map labelOf (nodesOf ex) `shouldBe` ["Static.vue"]
      Map.size (extractionEdges ex) `shouldBe` 0
