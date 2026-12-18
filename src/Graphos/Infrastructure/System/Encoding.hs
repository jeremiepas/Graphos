-- | Text encoding at startup (portable-release-binary, design D4).
--
-- GHC takes its default text encoding from the locale. Under an unset, @C@ or
-- @POSIX@ locale that is ASCII, and reading or printing a non-ASCII
-- identifier fails (@invalid argument (cannot decode byte sequence)@). Graphos
-- then switches to UTF-8 for new handles, file paths, the FFI and the standard
-- handles. A locale the user set to anything else is left alone.
module Graphos.Infrastructure.System.Encoding
  ( effectiveCtypeLocale
  , needsUtf8Override
  , useUtf8UnderCLocale
  ) where

import GHC.IO.Encoding
  (mkTextEncoding, setFileSystemEncoding, setForeignEncoding, setLocaleEncoding, utf8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stderr, stdin, stdout)

-- | The locale that governs character encoding, from the environment lookup:
-- the first non-empty of @LC_ALL@, @LC_CTYPE@ and @LANG@ (POSIX precedence).
effectiveCtypeLocale :: (String -> Maybe String) -> Maybe String
effectiveCtypeLocale env =
  case filter (not . null) (concatMap (maybe [] pure . env) ["LC_ALL", "LC_CTYPE", "LANG"]) of
    l : _ -> Just l
    []    -> Nothing

-- | Whether Graphos must force UTF-8: the effective locale is unset, @C@ or
-- @POSIX@.
needsUtf8Override :: (String -> Maybe String) -> Bool
needsUtf8Override env = case effectiveCtypeLocale env of
  Nothing      -> True
  Just "C"     -> True
  Just "POSIX" -> True
  Just _       -> False

-- | Switch the process to UTF-8 when 'needsUtf8Override' holds. Call first
-- in @main@, before reading arguments or opening files. Returns whether it
-- switched.
useUtf8UnderCLocale :: IO Bool
useUtf8UnderCLocale = do
  vars <- mapM (\k -> (,) k <$> lookupEnv k) ["LC_ALL", "LC_CTYPE", "LANG"]
  if needsUtf8Override (\k -> lookup k vars >>= id)
    then do
      setLocaleEncoding utf8
      setForeignEncoding utf8
      -- Round-trip so a non-UTF-8 byte in a path still survives decoding.
      mkTextEncoding "UTF-8//ROUNDTRIP" >>= setFileSystemEncoding
      mapM_ (`hSetEncoding` utf8) [stdin, stdout, stderr]
      pure True
    else pure False
