-- | The directory hash that prefixes node ids (@<dirHash>_<stem>_...@).
--
-- Every extractor keys a node on the directory of its file, so that
-- same-named files (@base.py@, @__init__.py@, @pom.xml@) in different
-- directories get different ids. The hash used to be a 16-bit polynomial
-- hash rendered in decimal, which collides across directories by the
-- birthday bound (about 300 directories give an even chance of a collision;
-- issue #362). It is now the 64-bit FNV-1a hash of the UTF-8 bytes of the
-- directory, rendered as 16 lowercase hex digits: deterministic, independent
-- of the platform's 'Int' width, and stable across runs.
module Graphos.Domain.Graph.DirHash
  ( directoryHash
  , directoryHashOfFile
  , directoryOfFile
  , fnv1a64Hex
  ) where

import Data.Bits (xor)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word64)
import Numeric (showHex)

-- | The 64-bit FNV-1a hash of the UTF-8 encoding of a text, as 16 lowercase
-- hex digits (zero-padded, so every hash has the same width).
fnv1a64Hex :: Text -> Text
fnv1a64Hex t =
  let h = BS.foldl' step offsetBasis (TE.encodeUtf8 t)
      hex = showHex h ""
   in T.pack (replicate (16 - length hex) '0' ++ hex)
  where
    offsetBasis = 0xcbf29ce484222325 :: Word64
    prime = 0x100000001b3 :: Word64
    step acc b = (acc `xor` fromIntegral b) * prime

-- | The hash of a directory, given as the directory part of a file path
-- (trailing slash kept, empty for a file at the root). This is the
-- @<dirHash>@ prefix of node ids.
directoryHash :: Text -> Text
directoryHash = fnv1a64Hex

-- | The directory part of a file path: everything up to and including the
-- last @/@, or the empty string when there is none.
directoryOfFile :: FilePath -> FilePath
directoryOfFile = reverse . dropWhile (/= '/') . reverse

-- | The 'directoryHash' of a file's directory.
directoryHashOfFile :: FilePath -> Text
directoryHashOfFile = directoryHash . T.pack . directoryOfFile
