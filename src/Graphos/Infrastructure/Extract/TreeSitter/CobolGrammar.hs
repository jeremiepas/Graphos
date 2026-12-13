{-# LANGUAGE ScopedTypeVariables #-}
-- | The compiled COBOL grammar (cobol-tree-sitter-grammar, design D1).
--
-- Upstream @yutaro-sakamoto/tree-sitter-cobol@ @550020d@ is generated at ABI
-- 14, which the tree-sitter runtime of the Haskell @tree-sitter@ package (ABI
-- 9–11) cannot load, and the table cannot be rewritten to ABI 11 (its 558
-- production ids do not fit the 8-bit production id of an ABI-11 parse
-- action). The grammar is therefore read by a second tree-sitter runtime,
-- v0.24.7, compiled with every symbol prefixed into @cbits/cobol_grammar.c@
-- (route 3). That file parses a whole file and returns the tree as a flat
-- pre-order array, which 'parseCobol' turns into the same 'TSNodeInfo' tree
-- the other grammars give; no tree-sitter value of the second runtime reaches
-- Haskell.
--
-- Two language values share the one parse table: the fixed-format one of
-- upstream and the free-format one of @vendor/tree-sitter-cobol/src/free_format.c@,
-- whose external scanner reads no sequence area, indicator column or right
-- margin (cobol-language-support gate 1.3).
module Graphos.Infrastructure.Extract.TreeSitter.CobolGrammar
  ( CobolParse(..)
  , parseCobol
  ) where

import Control.Exception (SomeException, bracket, catch)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import Data.Word (Word8, Word32, Word64)
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CInt(..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, nullPtr, plusPtr)
import Foreign.Storable (peek, peekByteOff)

import Graphos.Domain.Cobol (CobolFormat(..))
import Graphos.Infrastructure.Extract.TreeSitter.Core (TSNodeInfo(..))

-- | A parsed COBOL file: the root of its tree (@start@, or @ERROR@ when
-- nothing parses) and its number of parse-error regions (outermost @ERROR@
-- nodes and @MISSING@ tokens).
data CobolParse = CobolParse
  { cpRoot   :: TSNodeInfo
  , cpErrors :: !Int
  } deriving (Show)

-- | @GraphosCobolNode@ of @cbits/cobol_grammar.c@: two pointers, seven
-- @uint32_t@ and four bytes, 48 bytes (checked by @_Static_assert@ there).
data RawNode

foreign import ccall safe "graphos_cobol_parse"
  c_graphos_cobol_parse :: CString -> Word32 -> CInt -> Word64 -> Ptr Word32 -> Ptr Word32 -> IO (Ptr RawNode)

foreign import ccall unsafe "graphos_cobol_free"
  c_graphos_cobol_free :: Ptr RawNode -> IO ()

rawNodeSize :: Int
rawNodeSize = 48

-- | The parse limit of the other grammars (@TreeSitter.Core.parseWithGrammar@).
parseTimeoutMicros :: Word64
parseTimeoutMicros = 5000000

-- | Parse a COBOL file in the given source format. 'Nothing' when the parse
-- fails or runs past the time limit.
parseCobol :: CobolFormat -> ByteString -> IO (Maybe CobolParse)
parseCobol fmt content = catch run (\(_ :: SomeException) -> pure Nothing)
  where
    freeFlag = case fmt of CobolFree -> 1; CobolFixed -> 0
    run = unsafeUseAsCStringLen content $ \(src, len) ->
      alloca $ \countPtr -> alloca $ \errorsPtr ->
        bracket
          (c_graphos_cobol_parse src (fromIntegral len) freeFlag parseTimeoutMicros countPtr errorsPtr)
          (\p -> if p == nullPtr then pure () else c_graphos_cobol_free p)
          (\nodes ->
            if nodes == nullPtr
              then pure Nothing
              else do
                count <- fromIntegral <$> peek countPtr
                errors <- fromIntegral <$> peek errorsPtr
                raws <- mapM (readRaw . (nodes `plusPtr`) . (* rawNodeSize)) [0 .. count - 1]
                case buildTree content raws of
                  Just (root, []) -> pure (Just (CobolParse root errors))
                  _ -> pure Nothing)

-- | One node as read from the array, before its children are attached.
data Flat = Flat
  { fType :: String, fField :: Maybe String
  , fStartByte, fEndByte, fStartRow, fStartCol, fEndRow, fEndCol, fChildren :: !Int
  , fNamed :: !Bool }

readRaw :: Ptr RawNode -> IO Flat
readRaw p = do
  tyPtr <- peekByteOff p 0 :: IO CString
  fieldPtr <- peekByteOff p 8 :: IO CString
  ty <- if tyPtr == nullPtr then pure "unknown" else peekCString tyPtr
  field <- if fieldPtr == nullPtr then pure Nothing else Just <$> peekCString fieldPtr
  let word off = fromIntegral <$> (peekByteOff p off :: IO Word32)
  sb <- word 16; eb <- word 20; sr <- word 24; sc <- word 28
  er <- word 32; ec <- word 36; cc <- word 40
  named <- peekByteOff p 44 :: IO Word8
  pure (Flat ty field sb eb sr sc er ec cc (named /= 0))

-- | Rebuild the tree from its pre-order list: each node is followed by its
-- children's subtrees.
buildTree :: ByteString -> [Flat] -> Maybe (TSNodeInfo, [Flat])
buildTree _ [] = Nothing
buildTree content (f : rest) = do
  (children, rest') <- go (fChildren f) rest
  pure (node f children, rest')
  where
    go :: Int -> [Flat] -> Maybe ([TSNodeInfo], [Flat])
    go 0 xs = Just ([], xs)
    go n xs = do
      (c, xs') <- buildTree content xs
      (cs, xs'') <- go (n - 1) xs'
      pure (c : cs, xs'')
    node x children = TSNodeInfo
      { tsnType = fType x
      , tsnFieldName = fField x
      , tsnText = textOf x
      , tsnStartRow = fStartRow x
      , tsnStartCol = fStartCol x
      , tsnEndRow = fEndRow x
      , tsnEndCol = fEndCol x
      , tsnIsNamed = fNamed x
      , tsnChildren = children
      }
    textOf x
      | fStartByte x >= 0 && fEndByte x > fStartByte x && fEndByte x <= BS.length content =
          TE.decodeUtf8With TEE.lenientDecode (BS.take (fEndByte x - fStartByte x) (BS.drop (fStartByte x) content))
      | otherwise = mempty
