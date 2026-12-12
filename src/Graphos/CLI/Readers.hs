{-# LANGUAGE StrictData #-}
-- | Option readers shared by the CLI parser (cli-enum-flag-vocabulary).
--
-- An enum-valued option is described once, by an 'EnumFlag' token table;
-- its reader ('enumReader'), its metavar ('enumOption') and the token list
-- printed in @--help@ ('enumHelp') are all derived from that table, so the
-- help text can no longer document a token the parser rejects.
module Graphos.CLI.Readers
  ( -- * Enum-valued options
    EnumFlag(..)
  , enumReader
  , enumHelp
  , enumOption
  , enumFlagOption
  , enumErrorMessage
    -- * Type-erased registry entries
  , EnumFlagEntry(..)
  , enumFlagEntry
    -- * Bounded numeric readers
  , boundedIntReader
  , boundedDoubleReader
  ) where

import Data.Char (isSpace, toLower)
import Data.List (dropWhileEnd, find, intercalate)
import Options.Applicative
import Text.Read (readMaybe)

-- | The single source of truth for one enum-valued option.
data EnumFlag a = EnumFlag
  { efName    :: String          -- ^ @--edge-density@, used in errors and as the long name
  , efMetavar :: String          -- ^ @DENSITY@
  , efTokens  :: [(String, a)]   -- ^ primary tokens, in help order
  , efAliases :: [(String, a)]   -- ^ accepted, never printed
  }

-- | Case-insensitive lookup over the primary tokens, then the aliases.
-- Leading and trailing whitespace is ignored (@--filetype ' code'@); the
-- error message quotes the value as typed.
enumReader :: EnumFlag a -> ReadM a
enumReader f = eitherReader $ \s ->
  case find ((== fold (trim s)) . fold . fst) (efTokens f ++ efAliases f) of
    Just (_, v) -> Right v
    Nothing     -> Left (enumErrorMessage f s)
  where
    fold = map toLower
    trim = dropWhileEnd isSpace . dropWhile isSpace

-- | @--flag: unknown value 'x'. Expected one of: a, b, c@ (design D4).
enumErrorMessage :: EnumFlag a -> String -> String
enumErrorMessage f s =
  efName f ++ ": unknown value '" ++ s ++ "'. Expected one of: "
    ++ intercalate ", " (map fst (efTokens f))

-- | The primary tokens rendered for help text: @a|b|c@. Aliases are omitted.
enumHelp :: EnumFlag a -> String
enumHelp = intercalate "|" . map fst . efTokens

-- | The long name and metavar of the option, both taken from the table.
enumOption :: EnumFlag a -> Mod OptionFields a
enumOption f = long (dropWhile (== '-') (efName f)) <> metavar (efMetavar f)

-- | @option (enumReader f) (enumOption f <> mods)@.
enumFlagOption :: EnumFlag a -> Mod OptionFields a -> Parser a
enumFlagOption f mods = option (enumReader f) (enumOption f <> mods)

-- | An 'EnumFlag' with its value type erased, located in the CLI so a test
-- can drive it through the full command parser.
data EnumFlagEntry = EnumFlagEntry
  { efeCommand :: [String]  -- ^ subcommand path; @[]@ is the default build command
  , efeArgs    :: [String]  -- ^ required positional arguments of that command
  , efeFlag    :: String
  , efeMetavar :: String
  , efeTokens  :: [String]
  , efeAliases :: [String]
  } deriving (Show, Eq)

enumFlagEntry :: [String] -> [String] -> EnumFlag a -> EnumFlagEntry
enumFlagEntry cmd args f = EnumFlagEntry
  { efeCommand = cmd
  , efeArgs    = args
  , efeFlag    = efName f
  , efeMetavar = efMetavar f
  , efeTokens  = map fst (efTokens f)
  , efeAliases = map fst (efAliases f)
  }

-- | Integer reader rejecting values outside @[lo, hi]@.
boundedIntReader :: String -> Int -> Int -> ReadM Int
boundedIntReader flagName lo hi = eitherReader $ \s -> case readMaybe s of
  Just v | v >= lo && v <= hi -> Right v
         | otherwise -> Left (unwords [flagName, "out of range", "[" ++ show lo ++ "," ++ (if hi == maxBound then "∞" else show hi) ++ "]:", s])
  Nothing -> Left (unwords ["not a valid integer:", s])

-- | Finite floating-point reader rejecting values outside the half-open
-- interval @(lo, hi]@; pass @1/0@ as @hi@ for no upper bound.
boundedDoubleReader :: String -> Double -> Double -> ReadM Double
boundedDoubleReader flagName lo hi = eitherReader $ \s -> case readMaybe s of
  Just v | not (isNaN v || isInfinite v) && v > lo && v <= hi -> Right v
         | otherwise -> Left (unwords [flagName, "out of range", "(" ++ show lo ++ "," ++ (if isInfinite hi then "∞)" else show hi ++ "]") ++ ":", s])
  Nothing -> Left (unwords ["not a valid number:", s])
