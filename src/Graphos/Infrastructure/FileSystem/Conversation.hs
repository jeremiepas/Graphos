-- | Infrastructure: conversation memory persistence to filesystem.
-- Saves/loads conversation nodes as markdown files with YAML frontmatter.
--
-- Files are written atomically (temp file, fsync, rename), so the final path
-- holds either the previous complete file or the new complete file. Every
-- front-matter value is written as a JSON string (a valid YAML double-quoted
-- scalar) and parsed back with Aeson, so quotes, backslashes and newlines
-- round-trip (mcp-conversation-persistence D4, D6). Files written before
-- that change (unescaped quoted values) still load.
module Graphos.Infrastructure.FileSystem.Conversation
  ( saveConversationToFile
  , conversationFilePath
  , loadConversationsFromDir
  , LoadedConversations(..)
  , renderConversationFile
  , parseConversationFile
  ) where

import Control.Exception (IOException, try)
import Data.Aeson (FromJSON, ToJSON, eitherDecodeStrict, encode)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.List (sort)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (listDirectory, doesDirectoryExist)
import System.FilePath ((</>), takeExtension, (<.>))

import Graphos.Domain.Context (ConversationNode(..))
import Graphos.Infrastructure.FileSystem.AtomicWrite (writeTextFileAtomic)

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

-- | The file content of a conversation. Front-matter values are JSON
-- strings (one line each, whatever the text); the markdown body is for
-- humans and is not read back.
renderConversationFile :: ConversationNode -> Text
renderConversationFile conv =
  T.unlines
    [ "---"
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

-- | Parse a conversation from its markdown + YAML front-matter format.
-- Requires a front matter with @id@ and @question@.
parseConversationFile :: Text -> Either Text ConversationNode
parseConversationFile content =
  let (frontmatterLines, _bodyLines) = extractFrontmatter (T.lines content)
      field k = extractField (k <> ":") frontmatterLines
  in case (scalar <$> field "id", scalar <$> field "question") of
       (Just cid, Just q) | not (T.null cid) -> Right ConversationNode
         { convId            = cid
         , convQuestion      = q
         , convSummary       = maybe "" scalar (field "summary")
         , convTimestamp     = maybe "" scalar (field "timestamp")
         , convRelevantNodes = maybe [] nodeList (field "relevant_nodes")
         , convTokensUsed    = maybe 0 readInt (field "tokens_used")
         }
       _ -> Left "no front matter with an id and a question"

-- | Extract YAML frontmatter lines between @---@ delimiters. The file must
-- open with the delimiter.
extractFrontmatter :: [Text] -> ([Text], [Text])
extractFrontmatter lines' =
  case dropWhile (T.null . T.strip) lines' of
    (l:rest) | T.strip l == "---" ->
      let (fm, afterClose) = break ((== "---") . T.strip) rest
      in (fm, drop 1 afterClose)
    _ -> ([], lines')

-- | The raw value of the first front-matter line starting with @prefix@.
extractField :: Text -> [Text] -> Maybe Text
extractField prefix lines' =
  case filter (T.isPrefixOf prefix) lines' of
    (line:_) -> Just (T.strip (T.drop (T.length prefix) line))
    []       -> Nothing

-- | A JSON value when the raw text decodes as one.
decodeJson :: FromJSON a => Text -> Maybe a
decodeJson t = either (const Nothing) Just (eitherDecodeStrict (TE.encodeUtf8 t))

-- | A scalar value: a JSON string, or (files written before escaping) the
-- text with one pair of surrounding quotes stripped.
scalar :: Text -> Text
scalar raw = fromMaybe (stripQuotes raw) (decodeJson raw)

-- | A node list: a JSON array of strings, or the legacy @["a", "b"]@ form
-- whose elements were not escaped.
nodeList :: Text -> [Text]
nodeList raw = fromMaybe (legacyNodeList raw) (decodeJson raw)

-- | Strip surrounding quotes from a value
stripQuotes :: Text -> Text
stripQuotes t =
  let t1 = if T.isPrefixOf "\"" t then T.drop 1 t else t
      t2 = if T.isSuffixOf "\"" t1 then T.dropEnd 1 t1 else t1
  in t2

-- | Parse a legacy YAML list like ["node1", "node2"]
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
