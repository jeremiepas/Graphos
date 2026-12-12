-- | The @<script>@ blocks of a single-file component (@.svelte@, @.vue@).
-- Pure: no IO, no parser. The infrastructure parses each block with the
-- TypeScript or TSX grammar and shifts its line numbers by the block's
-- offset, so every node is placed in lines of the component file
-- (tree-sitter-missing-grammars, design D4).
module Graphos.Domain.ComponentScript
  ( ScriptLang(..)
  , ScriptBlock(..)
  , scriptBlocks
  ) where

import Data.Char (isSpace, toLower)
import Data.Text (Text)
import qualified Data.Text as T

-- | The grammar a block is parsed with.
data ScriptLang
  = ScriptTypeScript  -- ^ @lang="ts"@ / @lang="typescript"@
  | ScriptJavaScript  -- ^ anything else (JavaScript, with or without JSX)
  deriving (Eq, Show)

-- | One @<script>@ element.
data ScriptBlock = ScriptBlock
  { sbLineOffset :: !Int         -- ^ 0-based line of the component file on which the content starts
  , sbLang       :: !ScriptLang
  , sbText       :: !Text        -- ^ the content between the opening and closing tags
  } deriving (Eq, Show)

-- | Every @<script>@ element of a component, in file order. An element
-- inside an HTML comment, a self-closing @<script />@ and an element with no
-- closing tag yield nothing. The tag name is matched case-insensitively.
scriptBlocks :: Text -> [ScriptBlock]
scriptBlocks = go 0
  where
    -- @line@: number of newlines consumed before @t@
    go :: Int -> Text -> [ScriptBlock]
    go line t =
      let (before, rest) = T.breakOn "<" t
          line' = line + T.count "\n" before
      in if T.null rest then []
         else if "<!--" `T.isPrefixOf` rest then
           let (comment, after) = T.breakOn "-->" rest
           in go (line' + T.count "\n" comment) (T.drop 3 after)
         else case openTag rest of
           Nothing -> go line' (T.drop 1 rest)
           Just (attrs, selfClosing, afterOpen) ->
             let line'' = line' + T.count "\n" (T.take (T.length rest - T.length afterOpen) rest)
             in if selfClosing then go line'' afterOpen
                else case breakOnCI "</script" afterOpen of
                  Nothing -> []
                  Just (content, afterClose) ->
                    ScriptBlock line'' (langOf attrs) content
                      : go (line'' + T.count "\n" content) (T.drop 1 (T.dropWhile (/= '>') afterClose))

    -- `<script attrs>` at the start of the text: its attribute text, whether
    -- it ends in `/>`, and what follows the `>`.
    openTag :: Text -> Maybe (Text, Bool, Text)
    openTag t = do
      afterName <- T.stripPrefix "<script" (T.map toLower (T.take 7 t)) >> Just (T.drop 7 t)
      case T.uncons afterName of
        Just (c, _) | isSpace c || c == '>' || c == '/' -> Just ()
        _ -> Nothing
      let (attrs, rest) = breakTagEnd afterName
      case T.uncons rest of
        Just ('>', after) ->
          let trimmed = T.stripEnd attrs
          in Just (attrs, "/" `T.isSuffixOf` trimmed, after)
        _ -> Nothing

    -- Split at the first `>` outside a quoted attribute value.
    breakTagEnd :: Text -> (Text, Text)
    breakTagEnd t0 = let n = scan Nothing 0 (T.unpack t0) in T.splitAt n t0
      where
        scan _ i [] = i
        scan Nothing i (c : cs)
          | c == '>'              = i
          | c == '"' || c == '\'' = scan (Just c) (i + 1) cs
          | otherwise             = scan Nothing (i + 1) cs
        scan (Just q) i (c : cs)
          | c == q    = scan Nothing (i + 1) cs
          | otherwise = scan (Just q) (i + 1) cs

    langOf :: Text -> ScriptLang
    langOf attrs = case attrValue "lang" attrs of
      Just v | T.toLower v `elem` ["ts", "typescript"] -> ScriptTypeScript
      _ -> ScriptJavaScript

-- | Value of attribute @name@ in an attribute text (@lang="ts"@,
-- @lang='ts'@ or @lang=ts@).
attrValue :: Text -> Text -> Maybe Text
attrValue name attrs = go (T.unpack attrs)
  where
    n = T.unpack name
    go [] = Nothing
    go s@(c : cs)
      | isSpace c = go cs
      | otherwise =
          let (key, rest) = break (\x -> isSpace x || x == '=') s
              rest' = dropWhile isSpace rest
          in case rest' of
               ('=' : v0) ->
                 let v1 = dropWhile isSpace v0
                     (val, after) = case v1 of
                       (q : more) | q == '"' || q == '\'' ->
                         let (inside, after') = break (== q) more in (inside, drop 1 after')
                       _ -> break isSpace v1
                 in if map toLower key == n then Just (T.pack val) else go after
               _ -> if map toLower key == n then Just "" else go rest'

-- | 'T.breakOn' with a case-insensitive (ASCII) needle.
breakOnCI :: Text -> Text -> Maybe (Text, Text)
breakOnCI needle hay =
  let (before, _) = T.breakOn needle (T.map toLower hay)
  in if T.length before == T.length hay then Nothing
     else Just (T.splitAt (T.length before) hay)
