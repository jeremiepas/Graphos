{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE InterruptibleFFI #-}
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
-- Memory: the C side returns only the nodes the extractor reads (see
-- 'extractorNodes'), so 'cpRoot' is a pruned tree, not the full parse tree;
-- node type and field names
-- are read once per distinct C string (they point into the grammar's static
-- tables), and 'tsnText' is decoded only for the nodes the extractor reads
-- ('textTypes'); every other node has an empty 'tsnText'.
--
-- Two language values share the one parse table: the fixed-format one of
-- upstream and the free-format one of @vendor/tree-sitter-cobol/src/free_format.c@,
-- whose external scanner reads no sequence area, indicator column or right
-- margin (cobol-language-support gate 1.3).
module Graphos.Infrastructure.Extract.TreeSitter.CobolGrammar
  ( CobolParse(..)
  , parseCobol
  , textTypes
  ) where

import Control.Exception (SomeAsyncException, SomeException, bracket, fromException, throwIO, try)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.IORef (IORef, newIORef, readIORef, modifyIORef')
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import Data.Word (Word8, Word32, Word64)
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CInt(..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, nullPtr, plusPtr, ptrToWordPtr, WordPtr)
import Foreign.Storable (peek, peekByteOff)
import System.Timeout (timeout)

import Graphos.Domain.Cobol (CobolFormat(..))
import Graphos.Infrastructure.Extract.TreeSitter.Core (TSNodeInfo(..))

-- | A parsed COBOL file: the root of its tree (@start@, or @ERROR@ when
-- nothing parses) and its number of parse-error regions (outermost @ERROR@
-- nodes, and @MISSING@ tokens outside them).
data CobolParse = CobolParse
  { cpRoot   :: TSNodeInfo
  , cpErrors :: !Int
  } deriving (Show)

-- | @GraphosCobolNode@ of @cbits/cobol_grammar.c@: two pointers, seven
-- @uint32_t@ and four bytes, 48 bytes (checked by @_Static_assert@ there).
data RawNode

-- | Interruptible, like the parse of the other grammars
-- (@TreeSitter.Core.parseWithGrammar@), with the same 'timeout' backstop.
foreign import ccall interruptible "graphos_cobol_parse"
  c_graphos_cobol_parse :: CString -> Word32 -> CInt -> CInt -> Word64 -> Ptr Word32 -> Ptr Word32 -> IO (Ptr RawNode)

foreign import ccall unsafe "graphos_cobol_free"
  c_graphos_cobol_free :: Ptr RawNode -> IO ()

rawNodeSize :: Int
rawNodeSize = 48

-- | @GRAPHOS_COBOL_EXTRACTOR_NODES@ of @cbits/cobol_grammar.c@: the C side
-- returns only the root, @ERROR@ nodes and the node types
-- @Extract.Cobol.treeDefinitions@ reads (@program_definition@, @identification_division@,
-- @program_name@, @procedure_division@, @section_header@,
-- @paragraph_header@), each a child of its nearest kept ancestor.
extractorNodes :: CInt
extractorNodes = 2

-- | The parse limit of the other grammars (@TreeSitter.Core.parseWithGrammar@).
parseTimeoutMicros :: Word64
parseTimeoutMicros = 5000000

-- | The node types whose 'tsnText' is decoded: the ones
-- @Extract.Cobol.treeDefinitions@ reads text from.
textTypes :: [String]
textTypes = ["program_name", "section_header", "paragraph_header"]

-- | Parse a COBOL file in the given source format. 'Nothing' when the parse
-- fails, runs past the time limit, or the file is 4 GiB or larger (the C
-- side takes a 32-bit length). Asynchronous exceptions are rethrown.
parseCobol :: CobolFormat -> ByteString -> IO (Maybe CobolParse)
parseCobol fmt content
  | BS.length content > fromIntegral (maxBound :: Word32) = pure Nothing
  | otherwise = do
      r <- try (timeout 6000000 run)
      case r of
        Right (Just p) -> pure p
        Right Nothing  -> pure Nothing
        Left (e :: SomeException)
          | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
          | otherwise -> pure Nothing
  where
    freeFlag = case fmt of CobolFree -> 1; CobolFixed -> 0
    run = unsafeUseAsCStringLen content $ \(src, len) ->
      alloca $ \countPtr -> alloca $ \errorsPtr ->
        bracket
          (c_graphos_cobol_parse src (fromIntegral len) freeFlag extractorNodes parseTimeoutMicros countPtr errorsPtr)
          (\p -> if p == nullPtr then pure () else c_graphos_cobol_free p)
          (\nodes ->
            if nodes == nullPtr
              then pure Nothing
              else do
                count <- fromIntegral <$> peek countPtr
                errors <- fromIntegral <$> peek errorsPtr
                names <- newIORef Map.empty
                if count <= 0
                  then pure Nothing
                  else do
                    (root, next) <- readTree names content nodes 0
                    pure (if next == count then Just (CobolParse root errors) else Nothing))

-- | The node at an index of the pre-order array and its subtree, with the
-- index after it. Everything is read before the array is freed: the fields
-- are forced as they are built.
readTree :: IORef (Map.Map WordPtr String) -> ByteString -> Ptr RawNode -> Int -> IO (TSNodeInfo, Int)
readTree names content base i = do
  let p = base `plusPtr` (i * rawNodeSize)
  ty <- interned names =<< (peekByteOff p 0 :: IO CString)
  fieldPtr <- peekByteOff p 8 :: IO CString
  field <- if fieldPtr == nullPtr then pure Nothing else Just <$> interned names fieldPtr
  let word off = fromIntegral <$> (peekByteOff p off :: IO Word32)
  sb <- word 16; eb <- word 20; sr <- word 24; sc <- word 28
  er <- word 32; ec <- word 36; cc <- word 40
  named <- peekByteOff p 44 :: IO Word8
  (children, next) <- readChildren (cc :: Int) (i + 1)
  let text | ty `elem` textTypes = textOf sb eb
           | otherwise = T.empty
      !node = TSNodeInfo
        { tsnType = ty, tsnFieldName = field, tsnText = text
        , tsnStartRow = sr, tsnStartCol = sc, tsnEndRow = er, tsnEndCol = ec
        , tsnIsNamed = named /= 0, tsnChildren = children }
  text `seq` pure (node, next)
  where
    readChildren 0 j = pure ([], j)
    readChildren n j = do
      (c, j') <- readTree names content base j
      (cs, j'') <- readChildren (n - 1 :: Int) j'
      pure (c : cs, j'')
    textOf sb eb
      | eb > sb && eb <= BS.length content =
          TE.decodeUtf8With TEE.lenientDecode (BS.take (eb - sb) (BS.drop sb content))
      | otherwise = T.empty

-- | A C string of the grammar's static tables, read once per pointer.
interned :: IORef (Map.Map WordPtr String) -> CString -> IO String
interned _ ptr | ptr == nullPtr = pure "unknown"
interned ref ptr = do
  let key = ptrToWordPtr ptr
  seen <- readIORef ref
  case Map.lookup key seen of
    Just s -> pure s
    Nothing -> do
      s <- peekCString ptr
      length s `seq` modifyIORef' ref (Map.insert key s)
      pure s
