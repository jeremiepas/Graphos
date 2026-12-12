{-# LANGUAGE OverloadedStrings #-}
-- | Pure readers of a shell script's tree-sitter AST (vendored
-- @tree-sitter-bash@, shell-script-extraction D4): its @source@ / @.@ sites
-- and the commands it runs, with the functions that enclose them.
--
-- Function nodes need nothing here: a @function_definition@ (both
-- @f() { … }@ and @function f { … }@) carries a @name@ field and is in the
-- generic whitelist of "Graphos.Infrastructure.Extract.TreeSitter.Convert".
-- Resolution of the sites against the files on disk, and the @imports@ /
-- @calls@ edges, live in "Graphos.Infrastructure.Extract.TreeSitter.Imports".
module Graphos.Infrastructure.Extract.TreeSitter.Shell
  ( ShellSource(..)
  , shellSources
  , sourcePath
  , ShellCommand(..)
  , shellCommands
  , commandName
  , shellParseInput
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC

import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T

import Graphos.Infrastructure.Extract.TreeSitter.Core (TSNodeInfo(..), childByField, childrenByField)

-- | The bytes handed to the @bash@ grammar. The grammar (upstream v0.25.1 too)
-- lexes a backslash in the first column, after a command with arguments, as
-- the end of a word that started at the previous line's newline:
--
-- > : nvm.sh
-- > \. ../../../nvm.sh
--
-- parses as one @:@ command whose arguments are @nvm.sh@, a word holding the
-- newline and @\\.@, and the path, so the @source@ is lost (nvm's test
-- scripts are written this way). The leading backslash of such a line, when it
-- starts the alias-bypass idiom (@\\.@, @\\command@: a dot, an ASCII letter
-- or @_@ follows), is replaced by a space, which the grammar reads as
-- indentation. The length and every offset are unchanged, so lines, columns
-- and node texts other than that one byte stay those of the file.
shellParseInput :: BS.ByteString -> BS.ByteString
shellParseInput src
  | not (BC.elem '\\' src) = src
  | otherwise = BC.intercalate "\n" (map unescape (BC.split '\n' src))
  where
    -- only the alias-bypass idiom (a dot, a letter or @_@ follows): a
    -- first-column @\\"@, @\\`@ or @\\$@ inside a multi-line string is an
    -- escape whose removal would open or close a quote
    unescape l = case BC.uncons l of
      Just ('\\', rest) | Just (c, _) <- BC.uncons rest, c == '.' || c == '_' || isAsciiAlpha c -> BC.cons ' ' rest
      _ -> l
    isAsciiAlpha c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')

-- | One @source PATH@ / @. PATH@ command whose path is static.
data ShellSource = ShellSource
  { ssVia       :: !Text  -- ^ @source@ or @.@
  , ssPath      :: !Text  -- ^ the path, quotes removed (idiom prefix removed)
  , ssScriptDir :: !Bool  -- ^ written with a script-directory idiom: resolves against the script's directory only
  , ssLine      :: !Int   -- ^ 1-based
  } deriving (Eq, Show)

-- | The @source@ / @.@ commands of a script (anywhere: top level, function
-- bodies, conditionals) whose first argument is a static path
-- ('sourcePath').
shellSources :: [TSNodeInfo] -> [ShellSource]
shellSources = concatMap go
  where
    go n = here n ++ concatMap go (tsnChildren n)
    here n
      | tsnType n == "command"
      , Just via <- commandName n, via `elem` ["source", "."]
      , Just arg <- listToMaybe (childrenByField "argument" n)
      , Just (p, scriptDir) <- sourcePath (tsnText arg) =
          [ShellSource via p scriptDir (tsnStartRow n + 1)]
      | otherwise = []

-- | The path a @source@ argument names, if static
-- (import-resolution, "Shell source resolution"): a literal word or a quoted
-- string without expansion, or one of the script-directory idioms
-- @"$(dirname "$0")/"@, @"${BASH_SOURCE%/*}/"@ and
-- @"$(dirname "${BASH_SOURCE[0]}")/"@ followed by a literal rest (the
-- 'Bool' is then 'True'). A parameter expansion, command substitution, glob,
-- brace or tilde expansion anywhere else gives 'Nothing'.
sourcePath :: Text -> Maybe (Text, Bool)
sourcePath raw =
  case mapMaybe (`T.stripPrefix` t) idiomPrefixes of
    (rest : _) -> if literal rest then Just (rest, True) else Nothing
    []         -> if literal t then Just (t, False) else Nothing
  where
    -- quotes only group: `"a b"` and 'a b' name the path a b
    t = T.filter (`notElem` ("\"'" :: String)) (T.strip raw)
    idiomPrefixes =
      [ "$(dirname $0)/", "${BASH_SOURCE%/*}/", "$(dirname ${BASH_SOURCE[0]})/" ]
    literal x = not (T.null x) && T.all (`notElem` ("$`*?[]{}~\\" :: String)) x

-- | One command a script runs, with the function definitions enclosing it.
data ShellCommand = ShellCommand
  { scEnclosing :: ![(Text, Int)]  -- ^ enclosing functions (name, 0-based start row), innermost first
  , scName      :: !Text           -- ^ the command name
  , scLine      :: !Int            -- ^ 1-based
  } deriving (Eq, Show)

-- | Every command of a script whose name could name a function
-- ('commandName'), including commands in command substitutions and
-- pipelines, with its enclosing function definitions.
shellCommands :: [TSNodeInfo] -> [ShellCommand]
shellCommands = concatMap (go [])
  where
    go encl n =
      let encl' = case (tsnType n, childByField "name" n) of
            ("function_definition", Just nm) -> (T.strip (tsnText nm), tsnStartRow n) : encl
            _ -> encl
          here = [ ShellCommand encl name (tsnStartRow n + 1)
                 | tsnType n == "command", Just name <- [commandName n] ]
      in here ++ concatMap (go encl') (tsnChildren n)

-- | The name of a @command@ node when it is a plain word: a leading
-- backslash (@\\.@, @\\command@, the alias-bypass idiom) is dropped, and a
-- name holding an expansion, a quote or a path separator is no name.
commandName :: TSNodeInfo -> Maybe Text
commandName n = do
  nm <- childByField "name" n
  let t = T.dropWhile (== '\\') (T.strip (tsnText nm))
  if T.null t || T.any (`elem` ("$`\"'/ \t\n=" :: String)) t then Nothing else Just t
