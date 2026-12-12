-- | Tree-sitter extraction of single-file components (@.svelte@, @.vue@):
-- each @<script>@ block located by 'scriptBlocks' is parsed with the
-- TypeScript grammar (@lang="ts"@) or the vendored TSX grammar (JavaScript,
-- JSX), its rows are shifted into lines of the component file, and the
-- blocks' top-level nodes are gathered under one synthetic @program@ root
-- spanning the file. The component file is therefore the single module node
-- containing every script symbol, and its import declarations become
-- @imports@ edges under the TypeScript rules (tree-sitter-missing-grammars,
-- design D4). A component with no script block yields its module node only.
module Graphos.Infrastructure.Extract.TreeSitter.Component
  ( extractComponent
  , componentRoot
  ) where

import Data.ByteString (ByteString)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE

import Graphos.Domain.ComponentScript (ScriptBlock(..), ScriptLang(..), scriptBlocks)
import Graphos.Domain.Config (Granularity)
import Graphos.Domain.Types (Extraction)
import Graphos.Infrastructure.Extract.TreeSitter.Convert (tsNodesToExtraction)
import Graphos.Infrastructure.Extract.TreeSitter.Core
  ( TSNodeInfo(..), parseWithGrammar, mkSourceFile, defaultTruncationBudget )
import qualified Graphos.Infrastructure.Extract.TreeSitter.Vendored as TSVendored
import qualified TreeSitter.TypeScript as TSTypeScript

-- | Extract a component file from its bytes. A block whose parse fails
-- contributes nothing; the module node is always emitted.
extractComponent :: Granularity -> FilePath -> ByteString -> IO Extraction
extractComponent gran filePath content = do
  let source = TE.decodeUtf8With TEE.lenientDecode content
      blocks = scriptBlocks source
  parsed <- mapM parseBlock blocks
  let root = componentRoot source (concat parsed)
  pure (tsNodesToExtraction (mkSourceFile filePath "") gran defaultTruncationBudget [root])
  where
    parseBlock b = do
      let lang = case sbLang b of
            ScriptTypeScript -> TSTypeScript.tree_sitter_typescript
            ScriptJavaScript -> TSVendored.tree_sitter_tsx
      result <- parseWithGrammar lang (TE.encodeUtf8 (sbText b))
      pure $ case result of
        Nothing    -> []
        Just roots -> map (shiftRows (sbLineOffset b)) (concatMap topLevel roots)
    -- the statements of a block's `program` root (any other root, such as
    -- an ERROR node, is kept whole so its children are still walked)
    topLevel n
      | tsnType n == "program" = tsnChildren n
      | otherwise              = [n]

-- | The synthetic @program@ root of a component: spans every line of the
-- file and holds the (already shifted) top-level nodes of its blocks.
componentRoot :: T.Text -> [TSNodeInfo] -> TSNodeInfo
componentRoot source children = TSNodeInfo
  { tsnType      = "program"
  , tsnFieldName = Nothing
  , tsnText      = T.intercalate "\n" (map tsnText children)
  , tsnStartRow  = 0
  , tsnStartCol  = 0
  , tsnEndRow    = max 0 (length (T.lines source) - 1)
  , tsnEndCol    = 0
  , tsnIsNamed   = True
  , tsnChildren  = children
  }

-- | Move a subtree down by @offset@ rows.
shiftRows :: Int -> TSNodeInfo -> TSNodeInfo
shiftRows offset n = n
  { tsnStartRow = tsnStartRow n + offset
  , tsnEndRow   = tsnEndRow n + offset
  , tsnChildren = map (shiftRows offset) (tsnChildren n)
  }
