{-# LANGUAGE OverloadedStrings #-}
-- | The compiled COBOL grammar (cobol-tree-sitter-grammar): extraction spec
-- "Compiled COBOL grammar", "COBOL definitions from the parse tree" and
-- "COBOL parse errors are reported".
module Graphos.Infrastructure.Extract.CobolGrammarSpec (spec) where

import Test.Hspec
import Data.Aeson (Value(..))
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Short (toText)
import Data.Maybe (isJust)
import System.Timeout (timeout)

import Graphos.Domain.Cobol (CobolFormat(..), LabelKind(..), ProcedureLabel(..), ProgramStart(..))
import Graphos.Domain.Extraction (emptyImportContext)
import Graphos.Domain.Graph.Core (mergeExtractions)
import Graphos.Domain.Types
import Graphos.Infrastructure.Extract.Cobol
  ( TreeDefinitions(..), cobolExtraction, cobolExtractionWith, cobolModuleId
  , cobolParseErrorLine, treeDefinitions )
import Graphos.Infrastructure.Extract.TreeSitter.CobolGrammar (CobolParse(..), parseCobol)
import Graphos.Infrastructure.Extract.TreeSitter.Core (TSNodeInfo(..))

fixture :: FilePath -> FilePath
fixture = ("test-corpus/cobol-sample/" ++)

parseFile :: CobolFormat -> FilePath -> IO CobolParse
parseFile fmt f = do
  bytes <- BS.readFile (fixture f)
  parsed <- parseCobol fmt bytes
  maybe (expectationFailure ("no parse of " ++ f) >> fail "unreachable") pure parsed

parseText :: CobolFormat -> Text -> IO CobolParse
parseText fmt src = parseCobol fmt (TE.encodeUtf8 src)
  >>= maybe (expectationFailure "no parse" >> fail "unreachable") pure

nodesOfType :: String -> TSNodeInfo -> [TSNodeInfo]
nodesOfType ty n = [ n | tsnType n == ty ] ++ concatMap (nodesOfType ty) (tsnChildren n)

-- | (kind, label) of the nodes, without the module node.
definitions :: Extraction -> [(Text, Text)]
definitions ex =
  [ (k, toText (nodeLabel n)) | n <- Map.elems (extractionNodes ex)
  , Just k <- [toText <$> nodeKind n], k /= "Module" ]

moduleExtra :: FilePath -> Extraction -> Maybe Value
moduleExtra f ex = do
  n <- Map.lookup (cobolModuleId f) (extractionNodes ex)
  Object o <- nodeExtra n
  KM.lookup "cobol_parse_errors" o

-- | A free-format program with one paragraph.
cleanProgram :: Text -> Text
cleanProgram name = T.unlines
  [ "IDENTIFICATION DIVISION."
  , "PROGRAM-ID. " <> name <> "."
  , "PROCEDURE DIVISION."
  , "MAIN-PARA."
  , "    DISPLAY \"hello\""
  , "    GOBACK."
  , "END PROGRAM " <> name <> "." ]

-- | A free-format program whose procedure division holds a statement the
-- grammar cannot parse before its only paragraph.
brokenProgram :: Text
brokenProgram = T.unlines
  [ "IDENTIFICATION DIVISION."
  , "PROGRAM-ID. Broken."
  , "PROCEDURE DIVISION."
  , "    FROBNICATE THE WIDGET WITH ==PSEUDO== TEXT ((( ."
  , "DONE-PARA."
  , "    GOBACK."
  , "END PROGRAM Broken." ]

spec :: Spec
spec = describe "COBOL grammar (cobol-tree-sitter-grammar)" $ do
  describe "Compiled COBOL grammar" $ do
    it "parses the free-format fixture util.cob with the free variant without an error root" $ do
      p <- parseFile CobolFree "util.cob"
      tsnType (cpRoot p) `shouldNotBe` "ERROR"
      length (nodesOfType "program_definition" (cpRoot p)) `shouldBe` 2

    it "parses the fixed-format fixture legacy.cbl with the fixed variant without an error root" $ do
      p <- parseFile CobolFixed "legacy.cbl"
      tsnType (cpRoot p) `shouldNotBe` "ERROR"
      cpErrors p `shouldBe` 0

    it "ends on short fixed-format lines at the end of a file (scanner EOF loop)" $ do
      -- the sequence-area scan of the upstream scanner never ended when the
      -- file ended before column 7
      let inputs = ["a\n", "ab\ncd\n", "  x\n", "abc\n\n", "abc", "a", "000100", "000100 IDENTIFICATION DIVISION.\n0002"]
      results <- mapM (\src -> timeout 10000000 (parseCobol CobolFixed (TE.encodeUtf8 src))) inputs
      map (fmap isJust) results `shouldBe` map (const (Just True)) inputs

    it "parses random fixed- and free-format input to the end" $ do
      let inputs = [ T.pack (take n (cycle (show (i * 7919) ++ " \n.*>-\"'ABC"))) | (i, n) <- zip [1 .. 60 :: Int] (cycle [1, 3, 5, 6, 7, 40, 73, 200]) ]
      results <- mapM (\(i, src) -> timeout 10000000 (parseCobol (if even i then CobolFixed else CobolFree) (TE.encodeUtf8 src))) (zip [0 :: Int ..] inputs)
      length [ () | Just (Just _) <- results ] `shouldBe` length inputs

    it "needs the right variant: legacy.cbl read as free format has errors" $ do
      p <- parseFile CobolFree "legacy.cbl"
      cpErrors p `shouldSatisfy` (> 0)

  describe "COBOL definitions from the parse tree" $ do
    it "reads programs and labels from the tree of legacy.cbl" $ do
      p <- parseFile CobolFixed "legacy.cbl"
      let td = treeDefinitions (cpRoot p)
      tdPrograms td `shouldBe` [ProgramStart "LEGACY" 2]
      tdLabels td `shouldBe` [ProcedureLabel LabelSection "MAIN-SECTION" 8, ProcedureLabel LabelParagraph "MAIN-PARA" 9]
      tdProcedureSpans td `shouldBe` [(7, 11)]
      tdErrorSpans td `shouldBe` []

    it "takes the name of PROGRAM-ID. X IS RECURSIVE., not RECURSIVE" $ do
      p <- parseFile CobolFree "util.cob"
      map psName (tdPrograms (treeDefinitions (cpRoot p))) `shouldBe` ["Util-Run", "Util-Helper"]

    it "keeps the program of a paragraph inside an error region" $ do
      let src = brokenProgram
      p <- parseText CobolFree src
      cpErrors p `shouldSatisfy` (> 0)
      let ex = cobolExtractionWith (Just p) emptyImportContext GranularityFine CobolFree "broken.cob" src
      definitions ex `shouldContain` [("Program", "Broken")]

    it "keeps a lexical label the tree lost in an error region, next to the tree's labels" $ do
      let src = T.unlines
            [ "IDENTIFICATION DIVISION."
            , "PROGRAM-ID. Mixed."
            , "PROCEDURE DIVISION."
            , "FIRST-PARA."
            , "    DISPLAY \"one\"."
            , "SECOND-PARA."
            , "    COPY ASSERT REPLACING COND BY ==X = 0==."
            , "    FROBNICATE ((( ."
            , "THIRD-PARA."
            , "    GOBACK."
            , "END PROGRAM Mixed." ]
      p <- parseText CobolFree src
      let td = treeDefinitions (cpRoot p)
          ex = cobolExtractionWith (Just p) emptyImportContext GranularityFine CobolFree "mixed.cob" src
          paragraphs = [ l | ("Paragraph", l) <- definitions ex ]
      cpErrors p `shouldSatisfy` (> 0)
      map plName (tdLabels td) `shouldContain` ["FIRST-PARA"]
      paragraphs `shouldMatchList` ["FIRST-PARA", "SECOND-PARA", "THIRD-PARA"]

    it "keeps the lexical labels of a file whose procedure division lies in an error region (design D3)" $ do
      let src = T.unlines
            [ "IDENTIFICATION DIVISION."
            , "PROGRAM-ID. Lost."
            , "DATA DIVISION."
            , "WORKING-STORAGE SECTION."
            , "    01 X FLOAT-SHORT VALUE ((( ."
            , "PROCEDURE DIVISION."
            , "FIRST-PARA."
            , "    GOBACK."
            , "END PROGRAM Lost." ]
          tree = Just (CobolParse (TSNodeInfo "ERROR" Nothing src 0 0 9 0 True []) 1)
          ex = cobolExtractionWith tree emptyImportContext GranularityFine CobolFree "lost.cob" src
      definitions ex `shouldMatchList` [("Program", "Lost"), ("Paragraph", "FIRST-PARA")]

    it "keeps the lexical programs when the tree names them differently" $ do
      let src = cleanProgram "Real"
          fake = TSNodeInfo "start" Nothing "" 0 0 7 0 True
            [ TSNodeInfo "identification_division" Nothing "" 0 0 1 0 True
                [ TSNodeInfo "program_name" Nothing "Wrong" 1 12 1 17 True [] ] ]
          ex = cobolExtractionWith (Just (CobolParse fake 0)) emptyImportContext GranularityFunction CobolFree "real.cob" src
      definitions ex `shouldBe` [("Program", "Real")]

    it "falls back to the lexical reading when there is no tree" $ do
      let src = cleanProgram "NoTree"
          ex = cobolExtractionWith Nothing emptyImportContext GranularityFine CobolFree "notree.cob" src
      definitions ex `shouldMatchList` [("Program", "NoTree"), ("Paragraph", "MAIN-PARA")]
      moduleExtra "notree.cob" ex `shouldBe` Nothing

  describe "COBOL parse errors are reported" $ do
    it "counts the error regions on the module node and reports 1 of 10 files" $ do
      let files = [ ("p" ++ show i ++ ".cob", cleanProgram ("P" <> T.pack (show i))) | i <- [1 .. 9 :: Int] ]
                  ++ [("broken.cob", brokenProgram)]
          exs = [ (f, cobolExtraction emptyImportContext GranularityFunction CobolFree f src) | (f, src) <- files ]
          merged = foldr1 mergeExtractions (map snd exs)
      [ f | (f, ex) <- exs, Just (Number n) <- [moduleExtra f ex], n >= 1 ] `shouldBe` ["broken.cob"]
      -- not a stub: the program has its node
      definitions (snd (last exs)) `shouldBe` [("Program", "Broken")]
      cobolParseErrorLine merged `shouldBe` Just "COBOL parse errors: 1 of 10 COBOL files parsed with errors"

    it "logs nothing when every file parses without an error region" $ do
      let exs = [ cobolExtraction emptyImportContext GranularityFunction CobolFree (show i ++ ".cob") (cleanProgram ("C" <> T.pack (show i)))
                | i <- [1 .. 3 :: Int] ]
      all (\(i, ex) -> moduleExtra (show i ++ ".cob") ex == Just (Number 0)) (zip [1 :: Int ..] exs) `shouldBe` True
      cobolParseErrorLine (foldr1 mergeExtractions exs) `shouldBe` Nothing
