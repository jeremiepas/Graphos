{-# LANGUAGE ScopedTypeVariables #-}
-- | Where the memory-budget re-exec runs the child process
-- (portable-release-binary, design D3).
--
-- The re-exec normally runs @getExecutablePath@ (@/proc/self/exe@). When the
-- binary was started through a dynamic loader
-- (@/lib64/ld-linux-x86-64.so.2 ./graphos ...@), that path is the loader, and
-- running it with @+RTS ...@ fails. In that case the child is the loader again,
-- with the loader's own options and the absolute path of the Graphos binary
-- taken from the loader's command line (@/proc/self/cmdline@). When that path
-- cannot be found the caller stays in-process, uncapped, with a WARN.
--
-- Everything but 'resolveReexecTarget' is pure, for the unit tests.
module Graphos.Infrastructure.System.Reexec
  ( ReexecTarget(..)
  , isDynamicLoader
  , splitCmdline
  , loaderProgram
  , planReexec
  , reexecCommand
  , resolveReexecTarget
  ) where

import Control.Exception (SomeException, try)
import qualified Data.ByteString as BS
import qualified GHC.Foreign as GHC
import GHC.IO.Encoding (getFileSystemEncoding)
import System.Directory (doesFileExist, getCurrentDirectory)
import System.Environment (getExecutablePath)
import System.FilePath ((</>), isAbsolute, normalise, takeFileName)
import Data.List (isPrefixOf)

-- | How to start the re-exec'd child.
data ReexecTarget
  = ReexecDirect FilePath
    -- ^ Run this executable (the usual case: @/proc/self/exe@ is Graphos).
  | ReexecViaLoader FilePath [String] FilePath
    -- ^ Run the loader, with its options, on the absolute Graphos path.
  | ReexecLoaderUnknownProgram FilePath
    -- ^ Started through this loader, but the Graphos path is unknown.
  deriving (Eq, Show)

-- | A dynamic loader: its file name starts with @ld-linux@ or @ld.so@
-- (@ld-linux-x86-64.so.2@, @ld-linux-aarch64.so.1@, @ld.so.1@ …).
isDynamicLoader :: FilePath -> Bool
isDynamicLoader path =
  let name = takeFileName path
  in "ld-linux" `isPrefixOf` name || "ld.so" `isPrefixOf` name

-- | Split the NUL-separated fields of @/proc/<pid>/cmdline@.
splitCmdline :: String -> [String]
splitCmdline = go
  where
    go "" = []
    go s  = let (field, rest) = break (== '\0') s
            in field : go (drop 1 rest)

-- | Given the loader's command line (@argv[0]@ is the loader as invoked),
-- the loader options that precede the program and the program path as
-- written. 'Nothing' when no program follows the options, or when an option
-- is not one the glibc loader documents (the split would be a guess).
loaderProgram :: [String] -> Maybe ([String], FilePath)
loaderProgram []           = Nothing
loaderProgram (_loader : rest) = go [] rest
  where
    go _ [] = Nothing
    go acc (a : as)
      | a `elem` optionsWithValue = case as of
          v : more -> go (acc ++ [a, v]) more
          []       -> Nothing
      | a `elem` flagOptions = go (acc ++ [a]) as
      | "-" `isPrefixOf` a = Nothing
      | null a = Nothing
      | otherwise = Just (acc, a)
    optionsWithValue =
      [ "--library-path", "--inhibit-rpath", "--audit", "--preload", "--argv0"
      , "--glibc-hwcaps-prepend", "--glibc-hwcaps-mask" ]
    flagOptions = ["--inhibit-cache"]

-- | Decide the re-exec target from the executable path, the working
-- directory and the process command line.
planReexec :: FilePath -> FilePath -> [String] -> ReexecTarget
planReexec exePath cwd cmdline
  | not (isDynamicLoader exePath) = ReexecDirect exePath
  | otherwise = case loaderProgram cmdline of
      Just (opts, prog) -> ReexecViaLoader exePath opts (absolute prog)
      Nothing           -> ReexecLoaderUnknownProgram exePath
  where
    absolute p
      | isAbsolute p = normalise p
      | otherwise    = normalise (cwd </> p)

-- | The executable and arguments of the child, given the arguments for the
-- Graphos program itself (RTS flags and CLI arguments). 'Nothing' when the
-- target is a loader whose program path is unknown.
reexecCommand :: ReexecTarget -> [String] -> Maybe (FilePath, [String])
reexecCommand target args = case target of
  ReexecDirect exe                -> Just (exe, args)
  ReexecViaLoader loader opts prog -> Just (loader, opts ++ [prog] ++ args)
  ReexecLoaderUnknownProgram _    -> Nothing

-- | Read @/proc/self/exe@, the working directory and @/proc/self/cmdline@.
-- A loader whose program cannot be read back, or whose program path is not
-- an existing file, is reported as 'ReexecLoaderUnknownProgram'.
resolveReexecTarget :: IO ReexecTarget
resolveReexecTarget = do
  exePath <- getExecutablePath
  if not (isDynamicLoader exePath)
    then pure (ReexecDirect exePath)
    else do
      cwd <- getCurrentDirectory
      cmdline <- readCmdline
      case planReexec exePath cwd cmdline of
        t@(ReexecViaLoader _ _ prog) -> do
          exists <- doesFileExist prog
          pure (if exists then t else ReexecLoaderUnknownProgram exePath)
        t -> pure t

-- | @/proc/self/cmdline@, decoded with the file-system encoding (the one the
-- process uses for paths). Empty on any read failure.
readCmdline :: IO [String]
readCmdline = do
  r <- try (BS.readFile "/proc/self/cmdline")
  case r of
    Left (_ :: SomeException) -> pure []
    Right bytes -> do
      enc <- getFileSystemEncoding
      mapM (\field -> BS.useAsCStringLen field (GHC.peekCStringLen enc))
           (BS.split 0 (stripTrailingNul bytes))
  where
    stripTrailingNul b
      | not (BS.null b) && BS.last b == 0 = BS.init b
      | otherwise = b
