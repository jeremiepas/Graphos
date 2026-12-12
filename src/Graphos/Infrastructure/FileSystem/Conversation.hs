-- | Infrastructure: conversation memory persistence to filesystem.
-- Saves/loads conversation nodes as markdown files with YAML frontmatter.
--
-- Files are written atomically (temp file, fsync, then rename or exclusive
-- link), so the final path holds either the previous complete file or the
-- new complete file. The writer marks its files with @format: 2@ and writes
-- every front-matter value as a JSON string (a valid YAML double-quoted
-- scalar), parsed back with Aeson, so quotes, backslashes and newlines
-- round-trip (mcp-conversation-persistence D4, D6). The format is decided
-- once per file: an unmarked file was written before that change (values
-- wrapped in quotes, unescaped) and is read with the legacy rules for every
-- field, so its backslashes stay literal.
module Graphos.Infrastructure.FileSystem.Conversation
  ( saveConversationToFile
  , saveNewConversation
  , conversationFilePath
  , loadConversationsFromDir
  , LoadedConversations(..)
  , renderConversationFile
  , parseConversationFile
  ) where

import Control.Exception (IOException, SomeException, catch, throwIO, try)
import Data.Aeson (FromJSON, ToJSON, eitherDecodeStrict, encode)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.List (sort)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (createDirectoryIfMissing, listDirectory, doesDirectoryExist, removeFile)
import System.FilePath ((</>), takeExtension, (<.>), takeDirectory)
import System.IO (hClose, hFlush)
import System.IO.Error (isAlreadyExistsError)
import System.Posix.Files (createLink)

import Graphos.Domain.Context (ConversationNode(..))
import Graphos.Infrastructure.FileSystem.AtomicWrite (writeTextFileAtomic, openAtomicHandle, fsyncDirectory)
import Graphos.Infrastructure.FileSystem.Fd (hToFd, fdSyncAndClose)

-- ───────────────────────────────────────────────
-- Save
-- ───────────────────────────────────────────────

-- | The file a conversation is stored in: @<memDir>/<id>.md@.
conversationFilePath :: FilePath -> Text -> FilePath
conversationFilePath memDir cid = memDir </> T.unpack cid <.> "md"

-- | Save a conversation node to a markdown file with YAML frontmatter,
-- atomically (the memory directory is created when missing).
-- File format:
--
-- > ---
-- > format: 2
-- > id: "conv_20260417T180000Z"
-- > question: "How does \"MCP\" work?"
-- > summary: "The MCP server exposes tools..."
-- > timestamp: "2026-04-17T180000Z"
-- > relevant_nodes: ["node1","node2"]
-- > tokens_used: 1500
-- > ---
-- > # Q: How does "MCP" work?
-- >
-- > The MCP server exposes tools...
saveConversationToFile :: FilePath -> ConversationNode -> IO ()
saveConversationToFile memDir conv =
  writeTextFileAtomic (conversationFilePath memDir (convId conv)) (renderConversationFile conv)

-- | Save a new conversation under the first free id: @base@, then
-- @base_2@, @base_3@, ... An id is skipped when @takenLive@ holds it or its
-- file already exists, and the file is claimed with an exclusive create
-- (the complete temp file is hard-linked onto the target, which fails when
-- the target exists), so two processes sharing a memory directory never
-- overwrite each other's conversation (design D5). Returns the saved record.
saveNewConversation :: FilePath -> (Text -> Bool) -> Text -> (Text -> ConversationNode)
                    -> IO ConversationNode
saveNewConversation memDir takenLive base mk = do
  createDirectoryIfMissing True memDir
  go (1 :: Int)
  where
    go n = do
      let cid = if n == 1 then base else base <> "_" <> T.pack (show n)
          conv = mk cid
      if takenLive cid
        then go (n + 1)
        else do
          claimed <- writeExclusive (conversationFilePath memDir cid) (renderConversationFile conv)
          if claimed then pure conv else go (n + 1)

-- | Write @content@ to a temp file next to @target@, fsync it and hard-link
-- it onto @target@. False when @target@ already exists (nothing is changed);
-- any other failure is thrown. The temp file is always removed.
writeExclusive :: FilePath -> Text -> IO Bool
writeExclusive target content = do
  (tmp, h) <- openAtomicHandle target
  r <- try $ do
    BS.hPut h (TE.encodeUtf8 content)
    hFlush h
    fd <- hToFd h
    fdSyncAndClose fd
    createLink tmp target
  hClose h `catch` ignoreErr
  removeFile tmp `catch` ignoreErr
  case r of
    Right () -> fsyncDirectory (takeDirectory target) >> pure True
    Left e | isAlreadyExistsError e -> pure False
           | otherwise -> throwIO e
  where
    ignoreErr :: SomeException -> IO ()
    ignoreErr _ = pure ()

-- | The file content of a conversation. Front-matter values are JSON
-- strings (one line each, whatever the text); the markdown body is for
-- humans and is not read back.
renderConversationFile :: ConversationNode -> Text
renderConversationFile conv =
  T.unlines
    [ "---"
    , formatMarker
    , "id: " <> jsonText (convId conv)
    , "question: " <> jsonText (convQuestion conv)
    , "summary: " <> jsonText (convSummary conv)
    , "timestamp: " <> jsonText (convTimestamp conv)
    , "relevant_nodes: " <> jsonText (convRelevantNodes conv)
    , "tokens_used: " <> T.pack (show (convTokensUsed conv))
    , "---"
    ]
  <> "\n# Q: " <> convQuestion conv <> "\n\n" <> convSummary conv <> "\n"
  where
    jsonText :: ToJSON a => a -> Text
    jsonText = TE.decodeUtf8 . BSL.toStrict . encode

-- | The first front-matter line of a file in the escaped format.
formatMarker :: Text
formatMarker = "format: 2"

-- ───────────────────────────────────────────────
-- Load
-- ───────────────────────────────────────────────

-- | The conversations of a memory directory, and the files that could not
-- be read as one (with the reason).
data LoadedConversations = LoadedConversations
  { lcConversations :: [ConversationNode]   -- ^ In file-name (chronological) order
  , lcRejected      :: [(FilePath, Text)]   -- ^ Unreadable files and why
  } deriving (Eq, Show)

-- | Load every @.md@ conversation file of a directory, in file-name order
-- (ids start with a timestamp, so this is chronological). A missing
-- directory holds no conversation; a file that cannot be read or parsed is
-- reported in 'lcRejected' and skipped.
loadConversationsFromDir :: FilePath -> IO LoadedConversations
loadConversationsFromDir memDir = do
  exists <- doesDirectoryExist memDir
  if not exists
    then pure (LoadedConversations [] [])
    else do
      files <- listDirectory memDir
      let mdFiles = sort [memDir </> f | f <- files, takeExtension f == ".md"]
      results <- mapM (\f -> (,) f <$> loadSingleConversation f) mdFiles
      pure LoadedConversations
        { lcConversations = [c | (_, Right c) <- results]
        , lcRejected      = [(f, e) | (f, Left e) <- results]
        }

-- | Load a single conversation from a file (UTF-8, whatever the locale).
loadSingleConversation :: FilePath -> IO (Either Text ConversationNode)
loadSingleConversation filepath = do
  r <- try (BS.readFile filepath) :: IO (Either IOException BS.ByteString)
  pure $ case r of
    Left e -> Left (T.pack (show e))
    Right bytes -> case TE.decodeUtf8' bytes of
      Left _        -> Left "not valid UTF-8"
      Right content -> parseConversationFile content

-- ───────────────────────────────────────────────
-- Parsing
-- ───────────────────────────────────────────────

-- | Parse a conversation from its markdown + YAML front-matter format. A
-- leading UTF-8 byte-order mark is ignored. The front matter must open the
-- file and give @id@, @question@, @timestamp@ and @relevant_nodes@; a file
-- without them is rejected rather than restored half-empty.
parseConversationFile :: Text -> Either Text ConversationNode
parseConversationFile content =
  let noBom = fromMaybe content (T.stripPrefix "\xFEFF" content)
  in case dropWhile (T.null . T.strip) (T.lines noBom) of
       (l0:rest) | T.strip l0 == "---" -> case rest of
         (l1:fm) | T.strip l1 == formatMarker -> parseEscaped fm
         _ -> parseLegacy rest
       _ -> Left "no front matter"

-- | The @format: 2@ front matter: one line per field, every value JSON.
parseEscaped :: [Text] -> Either Text ConversationNode
parseEscaped ls = do
  let fm = takeWhile ((/= "---") . T.strip) ls
      field :: FromJSON a => Text -> Either Text (Maybe a)
      field k = case extractField (k <> ":") fm of
        Nothing  -> Right Nothing
        Just raw -> maybe (Left ("invalid value for " <> k)) (Right . Just) (decodeJson raw)
      required :: FromJSON a => Text -> Either Text a
      required k = field k >>= maybe (Left ("missing " <> k)) Right
  cid <- required "id"
  q <- required "question"
  summary <- fromMaybe "" <$> field "summary"
  ts <- required "timestamp"
  nodes <- required "relevant_nodes"
  tokens <- fromMaybe 0 <$> field "tokens_used"
  if T.null cid then Left "empty id" else Right ConversationNode
    { convId = cid, convQuestion = q, convSummary = summary, convTimestamp = ts
    , convRelevantNodes = nodes, convTokensUsed = tokens }

-- | A file of the writer before escaping (no format marker):
--
-- > id: "<id>"
-- > question: "<question, raw, may span lines>"
-- > summary: "<summary, raw, may span lines>"
-- > timestamp: "<timestamp>"
-- > relevant_nodes: ["a", "b"]
-- > tokens_used: <n>
-- > ---
--
-- Question and summary were written unescaped, so either may span several
-- lines, including a @---@ line. The front matter is therefore anchored on
-- its single-line fields: the first @timestamp:@ line directly followed by a
-- @relevant_nodes:@ line ends the summary. The summary starts at the first
-- @summary: "@ line after the question. Values keep their text literally
-- (backslashes included); only the surrounding quotes are removed.
parseLegacy :: [Text] -> Either Text ConversationNode
parseLegacy ls =
  case ls of
    (idLine : qLine : more)
      | Just rawId <- T.stripPrefix "id:" idLine
      , Just qFirst <- T.stripPrefix "question: " qLine ->
          case anchor 0 more of
            Nothing -> Left "front matter without timestamp and relevant_nodes"
            Just (j, tsLine, nodesLine, tokLine) ->
              let block = take j more
                  (qRest, sBlock) = break (T.isPrefixOf "summary: \"") block
                  question = unquote (T.intercalate "\n" (qFirst : qRest))
                  summary = case sBlock of
                    (sLine : sRest) ->
                      unquote (T.intercalate "\n" (T.drop (T.length "summary: ") sLine : sRest))
                    [] -> ""
                  cid = stripQuotes (T.strip rawId)
              in if T.null cid then Left "empty id" else Right ConversationNode
                   { convId = cid
                   , convQuestion = question
                   , convSummary = summary
                   , convTimestamp = stripQuotes (T.strip (T.drop (T.length "timestamp:") tsLine))
                   , convRelevantNodes = legacyNodeList (T.drop (T.length "relevant_nodes:") nodesLine)
                   , convTokensUsed = maybe 0 (readInt . T.strip . T.drop (T.length "tokens_used:")) tokLine
                   }
    _ -> Left "no front matter with an id and a question"
  where
    -- index of the timestamp line, then the timestamp, relevant_nodes and
    -- optional tokens_used lines; the front matter must close right after.
    anchor :: Int -> [Text] -> Maybe (Int, Text, Text, Maybe Text)
    anchor i xs = case xs of
      (t : r : rest)
        | "timestamp:" `T.isPrefixOf` t, "relevant_nodes:" `T.isPrefixOf` r
        , Just tok <- closes rest -> Just (i, t, r, tok)
      (_ : rest) -> anchor (i + 1) rest
      [] -> Nothing
    closes rest = case rest of
      (c : _) | isClose c -> Just Nothing
      (tk : c : _) | "tokens_used:" `T.isPrefixOf` tk, isClose c -> Just (Just tk)
      _ -> Nothing
    isClose = (== "---") . T.strip
    -- remove the one pair of quotes the legacy writer wrapped the value in
    unquote t = let t1 = fromMaybe t (T.stripPrefix "\"" t)
                in fromMaybe t1 (T.stripSuffix "\"" t1)

-- | The raw value of the first front-matter line starting with @prefix@.
extractField :: Text -> [Text] -> Maybe Text
extractField prefix lines' =
  case filter (T.isPrefixOf prefix) lines' of
    (line:_) -> Just (T.strip (T.drop (T.length prefix) line))
    []       -> Nothing

-- | A JSON value when the raw text decodes as one.
decodeJson :: FromJSON a => Text -> Maybe a
decodeJson t = either (const Nothing) Just (eitherDecodeStrict (TE.encodeUtf8 t))

-- | Strip surrounding quotes from a value
stripQuotes :: Text -> Text
stripQuotes t =
  let t1 = if T.isPrefixOf "\"" t then T.drop 1 t else t
      t2 = if T.isSuffixOf "\"" t1 then T.dropEnd 1 t1 else t1
  in t2

-- | Parse a legacy YAML list like ["node1", "node2"] (elements unescaped).
legacyNodeList :: Text -> [Text]
legacyNodeList txt =
  let cleaned = T.strip (T.dropWhile (== '[') (T.strip txt))
      inner = T.dropWhileEnd (== ']') cleaned
      parts = T.splitOn "," inner
  in map (stripQuotes . T.strip) (filter (not . T.null . T.strip) parts)

-- | Safe integer read
readInt :: Text -> Int
readInt t = case reads (T.unpack t) of
  [(n, "")] -> n
  _         -> 0
