-- | Office file conversion - .docx, .pptx, .xlsx to markdown
-- Uses zip-archive + xml-conduit (no external deps like pandoc)
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Graphos.Infrastructure.FileSystem.OfficeConvert
  ( docxToMarkdown
  , pptxToMarkdown
  , xlsxToMarkdown
  , docToMarkdown
  , pptToMarkdown
  , docxExtractMediaPaths
  , pptxExtractMediaPaths
  , extractMediaFile
  , officeToMarkdownWith
  , maxOfficeEntryBytes
  ) where

import Codec.Archive.Zip
  ( Archive(..), Entry, toArchiveOrFail, eRelativePath, eUncompressedSize, fromEntry )
import Control.Exception (SomeException, catch)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as BL
import Data.Char (isDigit, toLower)
import Data.List (isPrefixOf, sortOn, stripPrefix)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Text.XML as X
import qualified Text.XML.Cursor as C
import System.Directory (doesFileExist)
import System.FilePath (takeExtension)

-- | OOXML namespace URIs
wNs :: Text
wNs = "http://schemas.openxmlformats.org/wordprocessingml/2006/main"

aNs :: Text
aNs = "http://schemas.openxmlformats.org/drawingml/2006/main"

sNs :: Text
sNs = "http://schemas.openxmlformats.org/spreadsheetml/2006/main"

-- | Construct a namespaced XML Name
nsName :: Text -> Text -> X.Name
nsName local ns = X.Name
  { X.nameLocalName = local
  , X.nameNamespace = Just ns
  , X.namePrefix = Nothing
  }

-- | w: namespace element names
wP, wT, wPStyle :: X.Name
wP = nsName "p" wNs
wT = nsName "t" wNs
wPStyle = nsName "pStyle" wNs

-- | a: namespace element names
aT :: X.Name
aT = nsName "t" aNs

-- | s: namespace element names
sRow, sC, sV, sT, sSi, sIs :: X.Name
sRow = nsName "row" sNs
sC = nsName "c" sNs
sV = nsName "v" sNs
sT = nsName "t" sNs
sSi = nsName "si" sNs
sIs = nsName "is" sNs

-- | w:val attribute name
wVal :: X.Name
wVal = nsName "val" wNs

-- ───────────────────────────────────────────────
-- Entry size cap
-- ───────────────────────────────────────────────

-- | Largest uncompressed size (bytes) of one archive entry that is
-- decompressed and parsed: 50 MiB. A larger entry (a zip bomb, or a
-- pathological document) fails the conversion, and the caller falls back to
-- the office stub with a warning instead of exhausting memory.
maxOfficeEntryBytes :: Int
maxOfficeEntryBytes = 50 * 1024 * 1024

-- | Decompressed bytes of an entry, at most @limit@ bytes. Both the size
-- declared in the archive and the bytes actually inflated are checked (the
-- declared size can lie), and decompression stops one byte past the cap.
entryBytes :: Int -> Entry -> Either Text BL.ByteString
entryBytes limit entry
  | eUncompressedSize entry > fromIntegral limit = tooLarge
  | BL.length capped > fromIntegral limit        = tooLarge
  | otherwise                                    = Right capped
  where
    capped = BL.take (fromIntegral limit + 1) (fromEntry entry)
    tooLarge = Left $ "Archive entry " <> T.pack (eRelativePath entry)
      <> " exceeds " <> T.pack (show limit) <> " bytes uncompressed"

-- | Decompress (under the cap) and parse an XML entry.
parseEntryXML :: Int -> Entry -> Either Text C.Cursor
parseEntryXML limit entry = do
  bytes <- entryBytes limit entry
  either (\err -> Left ("Failed to parse " <> T.pack (eRelativePath entry) <> ": " <> T.pack err))
         Right (parseXML bytes)

-- | Convert an office file to markdown by extension, with an entry size cap.
-- @.doc@/@.ppt@ give their placeholder text.
officeToMarkdownWith :: Int -> FilePath -> IO (Either Text Text)
officeToMarkdownWith limit path = case map toLower (takeExtension path) of
  ".docx" -> docxToMarkdownWith limit path
  ".pptx" -> pptxToMarkdownWith limit path
  ".xlsx" -> xlsxToMarkdownWith limit path
  ".doc"  -> docToMarkdown path
  ".ppt"  -> pptToMarkdown path
  ext     -> pure (Left $ "Unsupported office format: " <> T.pack ext)

-- | Archive entries named @<prefix>N.xml@, in numeric order of @N@
-- (@slide2.xml@ before @slide10.xml@). Other names under the prefix (e.g.
-- @_rels@) are skipped.
numberedEntries :: String -> Archive -> [FilePath]
numberedEntries prefix archive =
  map snd $ sortOn fst
    [ (n, p)
    | p <- entryPaths archive
    , Just rest <- [stripPrefix prefix p]
    , let (digits, suffix) = span isDigit rest
    , not (null digits), suffix == ".xml"
    , let n = read digits :: Integer
    ]

-- ───────────────────────────────────────────────
-- DOCX extraction
-- ───────────────────────────────────────────────

-- | Convert .docx file content to markdown.
-- Parses word/document.xml, extracts paragraphs with heading styles.
docxToMarkdown :: FilePath -> IO (Either Text Text)
docxToMarkdown = docxToMarkdownWith maxOfficeEntryBytes

docxToMarkdownWith :: Int -> FilePath -> IO (Either Text Text)
docxToMarkdownWith limit path = do
  result <- parseZipFile path
  pure $ case result of
    Left err -> Left err
    Right archive -> case findEntry "word/document.xml" archive of
      Nothing -> Left $ "Missing word/document.xml in: " <> T.pack path
      Just entry -> extractDocxMarkdown <$> parseEntryXML limit entry

-- | Extract markdown from a parsed DOCX document cursor.
-- Text runs are read from the text children of each @w:t@ element
-- ('C.&/' 'C.content'); 'C.content' on the element itself yields nothing.
extractDocxMarkdown :: C.Cursor -> Text
extractDocxMarkdown cursor = T.unlines $ concatMap extractParagraph paragraphs
  where
    paragraphs = cursor C.$// C.element wP

    extractParagraph para =
      let styleVal = getStyleVal para
          textContent = T.concat (para C.$// C.element wT C.&/ C.content)
          trimmed = T.strip textContent
      in if T.null trimmed
         then []
         else [prefixForStyle styleVal trimmed]

    getStyleVal para =
      let pStyleCursors = para C.$// C.element wPStyle  -- w:p/w:pPr/w:pStyle
          allVals = concatMap (C.attribute wVal) pStyleCursors
      in case allVals of
           (v:_) -> v
           [] -> ""

    prefixForStyle style txt
      | "Title"     `T.isInfixOf` style = "# " <> txt
      | "Heading1"  `T.isInfixOf` style = "## " <> txt
      | "Heading2"  `T.isInfixOf` style = "### " <> txt
      | "Heading3"  `T.isInfixOf` style = "#### " <> txt
      | "Heading4"  `T.isInfixOf` style = "##### " <> txt
      | "Heading5"  `T.isInfixOf` style = "###### " <> txt
      | otherwise                       = txt

-- | Extract media file paths from a DOCX archive.
docxExtractMediaPaths :: FilePath -> IO [FilePath]
docxExtractMediaPaths path = do
  result <- parseZipFile path
  case result of
    Left _ -> pure []
    Right archive -> pure $ filter isMediaPath (entryPaths archive)
  where
    isMediaPath p = "word/media/" `isPrefixOf` p &&
                    length p > length ("word/media/" :: String)

-- ───────────────────────────────────────────────
-- PPTX extraction
-- ───────────────────────────────────────────────

-- | Convert .pptx file content to markdown.
-- Extracts text from each slide (in slide-number order), producing
-- @## Slide N@ headers. A slide that does not parse contributes no text.
pptxToMarkdown :: FilePath -> IO (Either Text Text)
pptxToMarkdown = pptxToMarkdownWith maxOfficeEntryBytes

pptxToMarkdownWith :: Int -> FilePath -> IO (Either Text Text)
pptxToMarkdownWith limit path = do
  result <- parseZipFile path
  pure $ case result of
    Left err -> Left err
    Right archive -> do
      slideTexts <- mapM (extractSlideText limit archive) (numberedEntries "ppt/slides/slide" archive)
      Right $ T.unlines $ concatMap formatSlide (zip [1..] slideTexts)

formatSlide :: (Int, Text) -> [Text]
formatSlide (n, text)
  | T.null (T.strip text) = []
  | otherwise = ["## Slide " <> T.pack (show n), "", T.strip text, ""]

-- | Text of one slide; 'Left' only when the entry exceeds the size cap.
extractSlideText :: Int -> Archive -> FilePath -> Either Text Text
extractSlideText limit archive slidePath = case findEntry slidePath archive of
  Nothing -> Right ""
  Just entry -> do
    bytes <- entryBytes limit entry
    Right $ case parseXML bytes of
      Left _ -> ""
      Right doc -> T.concat (doc C.$// C.element aT C.&/ C.content)

-- | Extract media file paths from a PPTX archive.
pptxExtractMediaPaths :: FilePath -> IO [FilePath]
pptxExtractMediaPaths path = do
  result <- parseZipFile path
  case result of
    Left _ -> pure []
    Right archive -> pure $ filter isMediaPath (entryPaths archive)
  where
    isMediaPath p = "ppt/media/" `isPrefixOf` p &&
                    length p > length ("ppt/media/" :: String)

-- ───────────────────────────────────────────────
-- XLSX extraction
-- ───────────────────────────────────────────────

-- | Convert .xlsx file content to markdown.
-- Extracts cell data from each worksheet (in sheet-number order), producing
-- markdown tables. Text cells are resolved: shared strings (@t="s"@, an index
-- into @xl/sharedStrings.xml@) and inline strings (@t="inlineStr"@).
xlsxToMarkdown :: FilePath -> IO (Either Text Text)
xlsxToMarkdown = xlsxToMarkdownWith maxOfficeEntryBytes

xlsxToMarkdownWith :: Int -> FilePath -> IO (Either Text Text)
xlsxToMarkdownWith limit path = do
  result <- parseZipFile path
  pure $ case result of
    Left err -> Left err
    Right archive -> do
      let sheetPaths = numberedEntries "xl/worksheets/sheet" archive
      shared <- sharedStrings limit archive
      if null sheetPaths
        then Right $ "# Spreadsheet: " <> T.pack path <> "\n\n[No worksheets found]"
        else do
          sheets <- mapM (extractSheetText limit shared archive) sheetPaths
          Right $ T.unlines $ concatMap formatSheet (zip [1..] sheets)

formatSheet :: (Int, [[Text]]) -> [Text]
formatSheet (n, rows)
  | null rows || all (all T.null) rows = ["## Sheet " <> T.pack (show n)]
  | otherwise = ["## Sheet " <> T.pack (show n), "", formatTable rows]

formatTable :: [[Text]] -> Text
formatTable [] = ""
formatTable rows = case paddedRows of
    []     -> ""
    (h:rs) -> T.unlines $ formatRow h : sep : map formatRow rs
  where
    maxCols = maximum (map length rows)
    paddedRows = map (\r -> r ++ replicate (maxCols - length r) "") rows
    sep = "|" <> T.intercalate "|" (replicate maxCols "---") <> "|"

formatRow :: [Text] -> Text
formatRow cells = "|" <> T.intercalate "|" cells <> "|"

-- | The shared string table (@xl/sharedStrings.xml@), one entry per @si@
-- (rich-text runs concatenated). Missing or unparsable: empty.
sharedStrings :: Int -> Archive -> Either Text (Map.Map Int Text)
sharedStrings limit archive = case findEntry "xl/sharedStrings.xml" archive of
  Nothing -> Right Map.empty
  Just entry -> do
    bytes <- entryBytes limit entry
    Right $ case parseXML bytes of
      Left _ -> Map.empty
      Right doc -> Map.fromList $ zip [0..]
        [ T.concat (si C.$// C.element sT C.&/ C.content)
        | si <- doc C.$/ C.element sSi ]

extractSheetText :: Int -> Map.Map Int Text -> Archive -> FilePath -> Either Text [[Text]]
extractSheetText limit shared archive sheetPath = case findEntry sheetPath archive of
  Nothing -> Right []
  Just entry -> do
    bytes <- entryBytes limit entry
    Right $ case parseXML bytes of
      Left _ -> []
      Right doc -> map (extractRow shared) (doc C.$// C.element sRow)

extractRow :: Map.Map Int Text -> C.Cursor -> [Text]
extractRow shared row = map (extractCell shared) (row C.$/ C.element sC)

-- | A cell's display text: the shared string its @v@ indexes (@t="s"@), its
-- inline string (@t="inlineStr"@), or its raw value.
extractCell :: Map.Map Int Text -> C.Cursor -> Text
extractCell shared cell = case C.attribute "t" cell of
  ("s" : _) -> case reads (T.unpack (T.strip value)) of
    [(i, "")] -> Map.findWithDefault value i shared
    _         -> value
  ("inlineStr" : _) -> T.concat (cell C.$/ C.element sIs C.&// C.element sT C.&/ C.content)
  _ -> value
  where
    value = T.concat (cell C.$/ C.element sV C.&/ C.content)

-- ───────────────────────────────────────────────
-- Legacy format stubs
-- ───────────────────────────────────────────────

-- | Stub for legacy .doc format - recommends conversion to .docx.
docToMarkdown :: FilePath -> IO (Either Text Text)
docToMarkdown path = pure (Right $ "# Document: " <> T.pack path <> "\n\n[Legacy .doc format — convert to .docx for full extraction]")

-- | Stub for legacy .ppt format - recommends conversion to .pptx.
pptToMarkdown :: FilePath -> IO (Either Text Text)
pptToMarkdown path = pure (Right $ "# Presentation: " <> T.pack path <> "\n\n[Legacy .ppt format — convert to .pptx for full extraction]")

-- ───────────────────────────────────────────────
-- Media extraction
-- ───────────────────────────────────────────────

-- | Extract a media file from a ZIP archive as ByteString.
extractMediaFile :: FilePath -> FilePath -> IO (Either Text ByteString)
extractMediaFile archivePath mediaPath = do
  result <- parseZipFile archivePath
  case result of
    Left err -> pure (Left err)
    Right archive -> case findEntry mediaPath archive of
      Nothing -> pure (Left $ "Media not found: " <> T.pack mediaPath)
      Just entry -> pure (BL.toStrict <$> entryBytes maxOfficeEntryBytes entry)

-- ───────────────────────────────────────────────
-- Helpers
-- ───────────────────────────────────────────────

-- | Parse a ZIP file from disk.
parseZipFile :: FilePath -> IO (Either Text Archive)
parseZipFile path = do
  exists <- doesFileExist path
  if not exists
    then pure (Left $ "File not found: " <> T.pack path)
    else (do
      bytes <- BL.readFile path
      case toArchiveOrFail bytes of
        Right archive -> pure (Right archive)
        Left err -> pure (Left $ T.pack err)
      ) `catch` \(e :: SomeException) -> pure (Left $ "Error reading ZIP: " <> T.pack (show e))

-- | Parse XML from a lazy ByteString.
parseXML :: BL.ByteString -> Either String C.Cursor
parseXML bs = case X.parseLBS X.def bs of
  Right doc -> Right (C.fromDocument doc)
  Left err -> Left (show err)

-- | Find a specific entry in a ZIP archive by path.
findEntry :: FilePath -> Archive -> Maybe Entry
findEntry path archive = listToMaybe $ filter ((== path) . eRelativePath) (zEntries archive)

-- | Get all entry paths from a ZIP archive.
entryPaths :: Archive -> [FilePath]
entryPaths archive = map eRelativePath (zEntries archive)