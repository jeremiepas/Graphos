{-# LANGUAGE OverloadedStrings #-}
-- | Language of an extensionless script, read off its shebang line
-- (shell-script-extraction D1, @multi-format-input@ "Extensionless scripts are
-- detected by shebang"). Pure: detection hands it the first line it already
-- read for the provenance classification.
module Graphos.Domain.Shebang
  ( ScriptLanguage(..)
  , shebangLanguage
  , shebangInterpreter
  , scriptExtension
  , shebangExtension
  ) where

import Data.Char (isDigit)
import Data.Text (Text)
import qualified Data.Text as T

-- | The languages a shebang can select.
data ScriptLanguage
  = ScriptShell       -- ^ @sh@, @bash@, @zsh@, @dash@, @ksh@: the @bash@ grammar
  | ScriptPython
  | ScriptJavaScript
  | ScriptRuby
  | ScriptPerl
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The interpreter table: an interpreter's base name, version digits
-- removed, to its language.
interpreterTable :: [(Text, ScriptLanguage)]
interpreterTable =
  [ ("sh", ScriptShell), ("bash", ScriptShell), ("zsh", ScriptShell)
  , ("dash", ScriptShell), ("ksh", ScriptShell)
  , ("python", ScriptPython)
  , ("node", ScriptJavaScript), ("nodejs", ScriptJavaScript)
  , ("ruby", ScriptRuby)
  , ("perl", ScriptPerl)
  ]

-- | The language a first line names, if it is a shebang naming a known
-- interpreter: directly (@#!/bin/bash@) or through @env@ (@#!/usr/bin/env
-- bash@, @#!/usr/bin/env -S bash -e@). The interpreter's base name, with
-- trailing version digits removed (@python3@, @python3.12@, @ruby2.7@),
-- selects the language.
shebangLanguage :: Text -> Maybe ScriptLanguage
shebangLanguage line = do
  interp <- shebangInterpreter line
  lookup (dropVersion interp) interpreterTable
  where
    dropVersion = T.dropWhileEnd (\c -> isDigit c || c == '.')

-- | The interpreter base name a shebang line names (@env@ followed through
-- its options and @NAME=value@ assignments), unfiltered.
shebangInterpreter :: Text -> Maybe Text
shebangInterpreter line0 = do
  rest <- T.stripPrefix "#!" (T.dropWhile (== '\xFEFF') line0)
  case T.words rest of
    (prog : args)
      | baseName prog == "env" -> baseName <$> afterEnvOptions args
      | otherwise              -> nonEmpty (baseName prog)
    [] -> Nothing
  where
    baseName = T.takeWhileEnd (/= '/')
    nonEmpty t = if T.null t then Nothing else Just t
    -- `env -S bash -e`, `env -i PATH=/bin sh`: skip options and assignments;
    -- `env -u NAME`, `-C DIR`, `-P PATH` (and `--unset NAME`, `--chdir DIR`)
    -- take a value in the next word, skipped too (`--unset=NAME` is one word).
    afterEnvOptions (a : as)
      | a `elem` valuedOptions = afterEnvOptions (drop 1 as)
      | "-" `T.isPrefixOf` a = afterEnvOptions as
      | "=" `T.isInfixOf` a  = afterEnvOptions as
      | otherwise            = nonEmpty a
    afterEnvOptions [] = Nothing
    valuedOptions = ["-u", "-C", "-P", "--unset", "--chdir"]

-- | The primary extension of a script language: the default extractor of
-- that extension serves an extensionless script of the language.
scriptExtension :: ScriptLanguage -> String
scriptExtension ScriptShell      = ".sh"
scriptExtension ScriptPython     = ".py"
scriptExtension ScriptJavaScript = ".js"
scriptExtension ScriptRuby       = ".rb"
scriptExtension ScriptPerl       = ".pl"

-- | The effective extension a first line gives an extensionless file.
shebangExtension :: Text -> Maybe String
shebangExtension = fmap scriptExtension . shebangLanguage
