-- | Office file extraction - routes .docx/.pptx/.xlsx/.doc/.ppt
-- through OfficeConvert, then extracts the converted markdown in memory with
-- the document parser ('extractDocText'). The office binary is never read as
-- text (GH #163).
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Graphos.Infrastructure.Extract.Office
  ( extractOfficeFile
  , officeExtraction
  ) where

import Control.Exception (SomeException, catch)
import Data.Char (toLower)
import qualified Data.Text as T
import Data.Text.Short (fromText)
import System.FilePath (takeExtension, takeFileName)

import Graphos.Domain.Types
import Graphos.Infrastructure.FileSystem.OfficeConvert
  ( docxToMarkdown, pptxToMarkdown, xlsxToMarkdown
  , docToMarkdown, pptToMarkdown
  )
import Graphos.Infrastructure.Logging (LogEnv, logWarn)
import Graphos.Infrastructure.Extract.Markdown (extractDocText)

-- | Extract an office file by converting it to markdown and extracting that
-- markdown with the document parser. Conversion errors, empty conversions and
-- unexpected exceptions yield the single office stub node and a warning.
extractOfficeFile :: PipelineConfig -> LogEnv -> FilePath -> IO Extraction
extractOfficeFile _config env filePath = catch (do
  let ext = map toLower (takeExtension filePath)
  mdResult <- case ext of
    ".docx" -> docxToMarkdown filePath
    ".pptx" -> pptxToMarkdown filePath
    ".xlsx" -> xlsxToMarkdown filePath
    ".doc"  -> docToMarkdown filePath
    ".ppt"  -> pptToMarkdown filePath
    _       -> pure (Left $ "Unsupported office format: " <> T.pack ext)
  let (mWarning, extraction) = officeExtraction filePath mdResult
  mapM_ (logWarn env) mWarning
  pure extraction
  ) $ \(e :: SomeException) -> do
    logWarn env $ T.pack $ "  [office] Error processing " ++ filePath ++ ": " ++ show e
    pure (extractionFromLists [officeStubNode filePath] [])

-- | Turn a conversion result into an extraction, plus the warning to log.
-- Pure, so the decision is testable: a conversion error or a conversion to
-- blank markdown gives the office stub; otherwise the markdown is extracted
-- with node ids and @source_file@ keyed on the office path, and the file
-- node's @doc_body@ is the converted markdown.
officeExtraction :: FilePath -> Either T.Text T.Text -> (Maybe T.Text, Extraction)
officeExtraction filePath mdResult = case mdResult of
  Left err ->
    ( Just (T.pack ("  [office] Error converting " ++ filePath ++ ": ") <> err)
    , stub )
  Right md
    | T.null (T.strip md) ->
        ( Just (T.pack ("  [office] " ++ filePath ++ " converted to empty markdown -> stub"))
        , stub )
    | otherwise -> (Nothing, extractDocText filePath md)
  where
    stub = extractionFromLists [officeStubNode filePath] []

-- | Create a stub node for an office file that couldn't be extracted.
officeStubNode :: FilePath -> Node
officeStubNode fp = Node
  { nodeId = T.pack fp
  , nodeLabel = fromText (T.pack (takeFileName fp))
  , nodeFileType = OfficeFile
  , nodeSourceFile = fromText (T.pack fp)
  , nodeSource = Nothing
  , nodeLineStart = Nothing
  , nodeLineEnd = Nothing
  , nodeSignature = Nothing
  , nodeCommunityId = Nothing
  , nodeKind = Just (fromText "File")
  , nodeDegree = Nothing
  , nodeIsBridge = Nothing
  , nodeExtra = Nothing
  , nodePresentBits = bitNodeKind
  }
