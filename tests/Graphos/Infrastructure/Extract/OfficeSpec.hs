{-# LANGUAGE OverloadedStrings #-}
-- | office-and-xml-extraction (GH #163): office documents are extracted from
-- their converted markdown, never by reading the ZIP binary as text.
--
-- The fixtures are minimal OOXML archives built in a temp directory, so no
-- binary file is committed.
module Graphos.Infrastructure.Extract.OfficeSpec (spec) where

import Test.Hspec
import Codec.Archive.Zip (Archive, addEntryToArchive, emptyArchive, fromArchive, toEntry)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BLC
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import qualified Data.Text as T
import Data.Text.Short (toText)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

import Graphos.Domain.Logging (LogLevel(..))
import Graphos.Domain.Types (Extraction(..), Node(..), FileType(..))
import Graphos.Domain.Types.Pipeline (defaultConfig)
import Graphos.Infrastructure.Extract.Markdown (extractDocText)
import Graphos.Infrastructure.Extract.Office (extractOfficeFile, officeExtraction)
import Graphos.Infrastructure.Logging (defaultLogEnv)

-- ───────────────────────────────────────────────
-- Fixture builders
-- ───────────────────────────────────────────────

zipOf :: [(FilePath, BL.ByteString)] -> BL.ByteString
zipOf entries = fromArchive (foldr add emptyArchive entries)
  where
    add :: (FilePath, BL.ByteString) -> Archive -> Archive
    add (p, body) = addEntryToArchive (toEntry p 0 body)

wNs, aNs, sNs :: String
wNs = "http://schemas.openxmlformats.org/wordprocessingml/2006/main"
aNs = "http://schemas.openxmlformats.org/drawingml/2006/main"
sNs = "http://schemas.openxmlformats.org/spreadsheetml/2006/main"

-- | A @.docx@ whose paragraphs are @(style, text)@ pairs (@""@ = no style).
docxBytes :: [(String, String)] -> BL.ByteString
docxBytes paras = zipOf
  [ ("word/document.xml", BLC.pack $
      "<?xml version=\"1.0\" encoding=\"UTF-8\"?><w:document xmlns:w=\"" ++ wNs ++ "\"><w:body>"
      ++ concatMap para paras ++ "</w:body></w:document>") ]
  where
    para (style, txt) =
      "<w:p>" ++ (if null style then "" else "<w:pPr><w:pStyle w:val=\"" ++ style ++ "\"/></w:pPr>")
      ++ "<w:r><w:t>" ++ txt ++ "</w:t></w:r></w:p>"

-- | A @.pptx@ with one slide per text.
pptxBytes :: [String] -> BL.ByteString
pptxBytes slides = zipOf
  [ ("ppt/slides/slide" ++ show i ++ ".xml", BLC.pack $
      "<?xml version=\"1.0\" encoding=\"UTF-8\"?><p:sld xmlns:p=\"urn:p\" xmlns:a=\"" ++ aNs
      ++ "\"><a:t>" ++ txt ++ "</a:t></p:sld>")
  | (i, txt) <- zip [1 :: Int ..] slides ]

-- | A @.xlsx@ with one sheet holding one row of values.
xlsxBytes :: [String] -> BL.ByteString
xlsxBytes cells = zipOf
  [ ("xl/worksheets/sheet1.xml", BLC.pack $
      "<?xml version=\"1.0\" encoding=\"UTF-8\"?><worksheet xmlns=\"" ++ sNs ++ "\"><sheetData><row>"
      ++ concatMap (\c -> "<c><v>" ++ c ++ "</v></c>") cells ++ "</row></sheetData></worksheet>") ]

-- ───────────────────────────────────────────────
-- Helpers
-- ───────────────────────────────────────────────

nodesOf :: Extraction -> [Node]
nodesOf = Map.elems . extractionNodes

kindIs :: T.Text -> Node -> Bool
kindIs k n = fmap toText (nodeKind n) == Just k

docBody :: Node -> Maybe T.Text
docBody n = case nodeExtra n of
  Just (Aeson.Object o) -> case KeyMap.lookup "doc_body" o of
    Just (Aeson.String t) -> Just t
    _                     -> Nothing
  _ -> Nothing

extractFixture :: FilePath -> BL.ByteString -> (FilePath -> Extraction -> IO a) -> IO a
extractFixture name bytes k = withSystemTempDirectory "graphos-office" $ \tmp -> do
  let fp = tmp </> name
  BL.writeFile fp bytes
  env <- defaultLogEnv LogError
  ext <- extractOfficeFile defaultConfig env fp
  k fp ext

spec :: Spec
spec = do
  describe "extractOfficeFile (converted markdown, GH #163)" $ do
    it "a minimal docx yields a File node whose doc_body holds its text" $
      extractFixture "spec.docx" (docxBytes [("", "hello")]) $ \fp ext -> do
        let files = filter (kindIs "File") (nodesOf ext)
        length files `shouldBe` 1
        map docBody files `shouldBe` [Just "hello\n"]
        map (toText . nodeSourceFile) files `shouldBe` [T.pack fp]
        -- not the office stub: the content came through the doc parser
        map nodeFileType files `shouldBe` [DocFile]

    it "docx headings become Header nodes carrying the docx path" $
      extractFixture "guide.docx"
          (docxBytes [("Heading1", "Install"), ("", "body text"), ("Heading2", "Linux")]) $ \fp ext -> do
        let headers = filter (kindIs "Header") (nodesOf ext)
        map (toText . nodeLabel) headers `shouldMatchList` ["Install", "Linux"]
        all ((== T.pack fp) . toText . nodeSourceFile) (nodesOf ext) `shouldBe` True
        -- headers are contained in the file node
        length (Map.elems (extractionEdges ext)) `shouldSatisfy` (>= 2)

    it "the slides of a pptx become Slide N header nodes" $
      extractFixture "deck.pptx" (pptxBytes ["Intro", "Outro"]) $ \_ ext ->
        map (toText . nodeLabel) (filter (kindIs "Header") (nodesOf ext))
          `shouldMatchList` ["Slide 1", "Slide 2"]

    it "the sheets of an xlsx become header nodes and the cells reach doc_body" $
      extractFixture "data.xlsx" (xlsxBytes ["alpha", "42"]) $ \_ ext -> do
        map (toText . nodeLabel) (filter (kindIs "Header") (nodesOf ext)) `shouldBe` ["Sheet 1"]
        let bodies = [ b | n <- nodesOf ext, kindIs "File" n, Just b <- [docBody n] ]
        bodies `shouldSatisfy` any (\b -> "alpha" `T.isInfixOf` b && "42" `T.isInfixOf` b)

    it "a docx that is not a ZIP archive still yields exactly one office stub" $
      extractFixture "broken.docx" "this is not a zip archive" $ \fp ext -> do
        let ns = nodesOf ext
        length ns `shouldBe` 1
        map nodeFileType ns `shouldBe` [OfficeFile]
        map (toText . nodeSourceFile) ns `shouldBe` [T.pack fp]

  describe "officeExtraction (pure decision)" $ do
    it "warns and stubs on a conversion error" $ do
      let (warn, ext) = officeExtraction "a/b.docx" (Left "bad zip")
      warn `shouldSatisfy` isJust
      map nodeFileType (nodesOf ext) `shouldBe` [OfficeFile]

    it "warns and stubs on empty converted markdown" $ do
      let (warn, ext) = officeExtraction "a/b.pptx" (Right "  \n")
      warn `shouldSatisfy` isJust
      map nodeFileType (nodesOf ext) `shouldBe` [OfficeFile]

    it "extracts non-empty markdown with the document parser, keyed on the office path" $ do
      let md = "## Install\n\ntext\n"
          (warn, ext) = officeExtraction "a/b.docx" (Right md)
      warn `shouldBe` Nothing
      extractionNodes ext `shouldBe` extractionNodes (extractDocText "a/b.docx" md)
