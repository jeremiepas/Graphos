-- | Shared helpers for the OpenSpec view (openspec change @openspec-view@):
-- strict UTF-8 file reading and fence-aware markdown heading recognition.
--
-- The base reader package @openspec-view@ (graphos-studio repository) reads
-- files lazily as 'String'; the views built here read every artifact
-- strictly so that scanning a whole workspace never keeps file handles open.
module Graphos.UseCase.OpenSpecView.Common
  ( readUtf8File
  , readUtf8FileIfExists
  , Heading(..)
  , classifyLines
  , headingOf
  , trim
  , trimEnd
  , normalizeName
  , isBlank
  , trimBlankLines
  , rpad
  , lpad
  ) where

import qualified Data.ByteString as BS
import Data.Char (isSpace, toLower)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import System.Directory (doesFileExist)

-- | Read a file strictly as UTF-8; invalid bytes are replaced, never fatal.
readUtf8File :: FilePath -> IO String
readUtf8File p = T.unpack . TE.decodeUtf8With lenientDecode <$> BS.readFile p

-- | 'readUtf8File' for a file that may be absent.
readUtf8FileIfExists :: FilePath -> IO (Maybe String)
readUtf8FileIfExists p = do
  exists <- doesFileExist p
  if exists then Just <$> readUtf8File p else pure Nothing

-- | An ATX markdown heading: its level (1-6) and its trimmed text.
data Heading = Heading
  { headingLevel :: Int
  , headingText  :: String
  } deriving (Eq, Show)

-- | The heading a single line opens, ignoring code fences (see 'classifyLines').
headingOf :: String -> Maybe Heading
headingOf l =
  let (hs, rest) = span (== '#') l
      n = length hs
  in if n >= 1 && n <= 6 && startsWithSpaceOrEnd rest
       then Just (Heading n (trim (stripClosingHashes rest)))
       else Nothing
  where
    startsWithSpaceOrEnd s = case s of
      []      -> True
      (c : _) -> isSpace c
    stripClosingHashes = reverse . dropWhile (== '#') . dropWhile isSpace . reverse

-- | Pair every line with the heading it opens. Lines inside a fenced code
-- block (@```@ or @~~~@) never open a heading.
classifyLines :: [String] -> [(String, Maybe Heading)]
classifyLines = go False
  where
    go _ [] = []
    go inFence (l : rest)
      | isFence l = (l, Nothing) : go (not inFence) rest
      | inFence   = (l, Nothing) : go inFence rest
      | otherwise = (l, headingOf l) : go inFence rest
    isFence l = let s = dropWhile isSpace l
                in take 3 s == "```" || take 3 s == "~~~"

trim :: String -> String
trim = dropWhile isSpace . trimEnd

trimEnd :: String -> String
trimEnd = reverse . dropWhile isSpace . reverse

-- | Case- and whitespace-insensitive key used to match requirement names.
normalizeName :: String -> String
normalizeName = unwords . words . map toLower

isBlank :: String -> Bool
isBlank = all isSpace

-- | Drop leading and trailing blank lines.
trimBlankLines :: [String] -> [String]
trimBlankLines = reverse . dropWhile isBlank . reverse . dropWhile isBlank

-- | Pad on the right to a minimum width.
rpad :: Int -> String -> String
rpad n s = s ++ replicate (n - length s) ' '

-- | Pad on the left to a minimum width.
lpad :: Int -> String -> String
lpad n s = replicate (n - length s) ' ' ++ s
