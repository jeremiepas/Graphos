{-# LANGUAGE OverloadedStrings #-}
-- | Source-format choice, lexical sites and program spans of COBOL files
-- (cobol-language-support: extraction "COBOL source format", design D1/D3).
module Graphos.Domain.CobolSpec (spec) where

import Test.Hspec
import Data.Either (isLeft)
import Data.Text (Text)
import qualified Data.Text as T

import Graphos.Domain.Cobol

sites :: CobolFormat -> Text -> [(SiteKind, Text, Int)]
sites f src = [ (csKind s, csName s, csLine s) | s <- cobolSites f src ]

freeSample :: Text
freeSample = T.unlines
  [ "*> --- Server ---"                                               -- 1
  , "IDENTIFICATION DIVISION."                                        -- 2
  , "PROGRAM-ID. Server."                                             -- 3
  , "DATA DIVISION."                                                  -- 4
  , "WORKING-STORAGE SECTION."                                        -- 5
  , "    COPY DD-CLIENTS."                                            -- 6
  , "PROCEDURE DIVISION."                                             -- 7
  , "    CALL \"Region-Init\""                                        -- 8
  , "    *> CALL \"Commented-Out\""                                   -- 9
  , "    DISPLAY \"please CALL \"\" now\""                            -- 10
  , "    CALL CALLBACK-PTR USING X"                                   -- 11
  , "    COPY ASSERT REPLACING COND BY ==ERRNO = 0==, MSG BY ==\"x\"==." -- 12
  , ">>IF GCVERSION >= 32"                                            -- 13
  , "    SET DESTROY-PTR TO ENTRY \"Callback-Destroy\""               -- 14
  , ">>END-IF"                                                        -- 15
  , "    CALL \"Registries-LookupRegistry\" USING \"minecraft:block\" BLOCK-REGISTRY" -- 16
  , "    GOBACK."                                                     -- 17
  , "    IDENTIFICATION DIVISION."                                    -- 18
  , "    PROGRAM-ID. Callback-Destroy."                               -- 19
  , "    PROCEDURE DIVISION."                                         -- 20
  , "        COPY DD-CALLBACK."                                       -- 21
  , "        GOBACK."                                                 -- 22
  , "    END PROGRAM Callback-Destroy."                               -- 23
  , "END PROGRAM Server."                                             -- 24
  ]

spec :: Spec
spec = describe "Graphos.Domain.Cobol" $ do

  describe "source format (extraction: COBOL source format)" $ do
    it "detects free format from columns 1-6" $
      formatEvidence freeSample `shouldBe` Just CobolFree

    it "detects fixed format from sequence numbers in columns 1-6" $
      formatEvidence (T.unlines [ "000100 IDENTIFICATION DIVISION.", "000200 PROGRAM-ID. LEGACY.", "000300*COMMENT" ])
        `shouldBe` Just CobolFixed

    it "detects nothing in a file indented with spaces only" $
      formatEvidence (T.unlines [ "        01 A PIC X.", "        01 B PIC 9." ]) `shouldBe` Nothing

    it "reads a >>SOURCE directive in both spellings" $ do
      formatEvidence (T.unlines [ "       >>SOURCE FORMAT IS FREE", "000100 X." ]) `shouldBe` Just CobolFree
      formatEvidence (T.unlines [ ">>SOURCE FIXED", "IDENTIFICATION DIVISION." ]) `shouldBe` Just CobolFixed

    it "only reads the first 50 non-blank lines" $ do
      let src = T.unlines (replicate 50 "       MOVE A TO B." ++ ["IDENTIFICATION DIVISION."])
      formatEvidence src `shouldBe` Nothing

    it "lets an undecided file take the corpus majority, then fixed" $ do
      let indented = T.unlines [ "        01 A PIC X." ]
      chooseFormat FormatAuto (corpusMajority (replicate 12 (Just CobolFree))) indented `shouldBe` CobolFree
      chooseFormat FormatAuto (corpusMajority []) indented `shouldBe` CobolFixed
      corpusMajority [Just CobolFree, Just CobolFixed, Nothing] `shouldBe` Nothing

    it "lets the setting override detection" $ do
      chooseFormat FormatFixed Nothing freeSample `shouldBe` CobolFixed
      chooseFormat FormatFree Nothing "000100 X." `shouldBe` CobolFree

    it "parses the setting and rejects other values" $ do
      parseFormatSetting "Free" `shouldBe` Right FormatFree
      parseFormatSetting "auto" `shouldBe` Right FormatAuto
      parseFormatSetting "variable" `shouldSatisfy` isLeft

  describe "lexical sites (design D1)" $ do
    it "reads COPY, static CALL, ENTRY and END PROGRAM sites with their lines" $
      sites CobolFree freeSample `shouldBe`
        [ (SiteCopy, "DD-CLIENTS", 6)
        , (SiteCall, "Region-Init", 8)
        , (SiteCopy, "ASSERT", 12)
        , (SiteEntry, "Callback-Destroy", 14)
        , (SiteCall, "Registries-LookupRegistry", 16)
        , (SiteCopy, "DD-CALLBACK", 21)
        , (SiteEndProgram, "Callback-Destroy", 23)
        , (SiteEndProgram, "Server", 24)
        ]

    it "takes a quoted COPY name and is case-insensitive" $
      sites CobolFree "    copy \"dd-x.cpy\".\n    call \"A\"\n"
        `shouldBe` [(SiteCopy, "dd-x.cpy", 1), (SiteCall, "A", 2)]

    it "skips the fixed-format sequence area, indicator comments and column 73+" $ do
      let fixed = T.unlines
            [ "000100 IDENTIFICATION DIVISION."
            , "000200 PROGRAM-ID. LEGACY."
            , "000300*    CALL \"COMMENTED\"."
            , "000400     COPY BOOK1.                                                 CALL\"X\""
            , "000500     CALL \"REAL\"."
            ]
      sites CobolFixed fixed `shouldBe` [(SiteCopy, "BOOK1", 4), (SiteCall, "REAL", 5)]

    it "does not read a long free-format line as cut at column 72" $ do
      let line = T.replicate 70 " " <> "CALL \"Far-Away\""
      sites CobolFree line `shouldBe` [(SiteCall, "Far-Away", 1)]

    it "joins a fixed-format continued literal (- in column 7)" $ do
      let fixed = T.unlines
            [ "000100 IDENTIFICATION DIVISION."
            , "000200 PROGRAM-ID. A."
            , "000300 PROCEDURE DIVISION."
            , "000400     CALL \"LONG-PRO"
            , "000500-    \"GRAM\"."
            , "000600     GOBACK."
            ]
      sites CobolFixed fixed `shouldBe` [(SiteCall, "LONG-PROGRAM", 4)]

    it "joins a continued word, across a comment line" $ do
      let fixed = T.unlines
            [ "000100     COPY DD-LONG-"
            , "000200* a comment between the two halves"
            , "000300-        NAME."
            , "000400     CALL \"B\"."
            ]
      sites CobolFixed fixed `shouldBe` [(SiteCopy, "DD-LONG-NAME", 1), (SiteCall, "B", 4)]

    it "never reads a call site from an unterminated literal" $ do
      sites CobolFree "    CALL \"LONG-PRO\n    GOBACK.\n" `shouldBe` []
      sites CobolFixed (T.unlines [ "000100     CALL \"LONG-PRO", "000200     GOBACK." ]) `shouldBe` []

    it "reads fixed-format debugging lines (D in column 7) as comments" $
      sites CobolFixed (T.unlines [ "000100D    CALL \"DEBUG-ONLY\".", "000200d    COPY DBG.", "000300     CALL \"REAL\"." ])
        `shouldBe` [(SiteCall, "REAL", 3)]

  describe "program spans (design D3)" $ do
    let ss = cobolSites CobolFree freeSample
        spans = programSpans [ProgramStart "Server" 2, ProgramStart "Callback-Destroy" 18] ss 24

    it "nests a program closed by END PROGRAM inside its parent" $
      spans `shouldBe`
        [ ProgramSpan "Server" 2 24 Nothing
        , ProgramSpan "Callback-Destroy" 18 23 (Just 0)
        ]

    it "attributes a line to the innermost program" $ do
      innermostSpan spans 8 `shouldBe` Just 0
      innermostSpan spans 21 `shouldBe` Just 1
      innermostSpan spans 1 `shouldBe` Nothing

    it "ends a program without a marker before the next one" $
      programSpans [ProgramStart "A" 1, ProgramStart "B" 10] [] 20 `shouldBe`
        [ ProgramSpan "A" 1 9 Nothing, ProgramSpan "B" 10 20 Nothing ]

    it "matches END PROGRAM names without case" $
      programSpans [ProgramStart "Outer" 1, ProgramStart "Inner" 5]
        [CobolSite SiteEndProgram "INNER" 8, CobolSite SiteEndProgram "outer" 9] 12 `shouldBe`
        [ ProgramSpan "Outer" 1 9 Nothing, ProgramSpan "Inner" 5 8 (Just 0) ]

  describe "definitions" $ do
    let defsOf f = cobolDefinitions f . T.unlines
        labels f src = [ (plKind l, plName l, plLine l) | l <- cdLabels (defsOf f src) ]
    it "reads PROGRAM-ID and FUNCTION-ID with their lines, quoted or not" $ do
      let d = defsOf CobolFree
            [ "IDENTIFICATION DIVISION.", "PROGRAM-ID. Server.", "PROCEDURE DIVISION."
            , "    GOBACK.", "FUNCTION-ID. \"Pad\".", "END FUNCTION Pad." ]
      map (\p -> (psName p, psLine p)) (cdPrograms d) `shouldBe` [("Server", 2)]
      map (\p -> (psName p, psLine p)) (cdFunctions d) `shouldBe` [("Pad", 5)]
    it "reads PROGRAM-ID.NAME. written without a space" $
      map psName (cdPrograms (defsOf CobolFree [ "IDENTIFICATION DIVISION.", "PROGRAM-ID.HELLO." ]))
        `shouldBe` ["HELLO"]
    it "skips a template placeholder and a PROGRAM-ID in a comment" $
      cdPrograms (defsOf CobolFree [ "PROGRAM-ID. $progid$.", "*> PROGRAM-ID. Old." ]) `shouldBe` []
    it "reads sections and paragraphs that start a sentence in a procedure division" $
      labels CobolFree
        [ "WORKING-STORAGE SECTION."        -- 1: not in a procedure division
        , "PROCEDURE DIVISION USING A"      -- 2
        , "    B."                          -- 3: ends the header sentence
        , "MAIN SECTION."                   -- 4
        , "LOOP-1."                         -- 5
        , "    DISPLAY A"                   -- 6
        , "        B."                      -- 7: continues a sentence
        , "    IF A"                        -- 8
        , "        CONTINUE"                -- 9
        , "    END-IF."                     -- 10: a statement
        , "    GOBACK."                     -- 11: a statement
        , "DONE SECTION 10."                -- 12
        ] `shouldBe`
        [ (LabelSection, "MAIN", 4), (LabelParagraph, "LOOP-1", 5), (LabelSection, "DONE", 12) ]
    it "wants area A for a fixed-format label" $
      labels CobolFixed
        [ "000100 PROCEDURE DIVISION."
        , "000200 PARA-A."
        , "000300     NOT-A-LABEL."
        ] `shouldBe` [ (LabelParagraph, "PARA-A", 2) ]
    it "stops at the next program" $
      labels CobolFree
        [ "PROCEDURE DIVISION.", "P1.", "    GOBACK.", "END PROGRAM A."
        , "IDENTIFICATION DIVISION.", "PROGRAM-ID. B.", "DATA DIVISION.", "FILE-X." ]
        `shouldBe` [ (LabelParagraph, "P1", 2) ]

  describe "COBOL extensions" $
    it "match without case, and leave other extensions as they are" $ do
      map normaliseCobolExtension [".CBL", ".Cob", ".cpy", ".C", ".PY"] `shouldBe` [".cbl", ".cob", ".cpy", ".C", ".PY"]
      isCobolPath "src/PAYROLL.CBL" `shouldBe` True

  describe "COPY resolution (import-resolution)" $ do
    let idx = copyIndex
          [ "src/server.cob", "src/_copybooks/state/DD-CLIENTS.cpy"
          , "src/_copybooks/assert/ASSERT.cpy", "tests/_copybooks/TEST-UNIT.cpy"
          , "vendor/other/TEST-UNIT.cpy", "a/COMMON.cpy", "b/COMMON.cpy", "README.md" ]

    it "finds a copybook in a library directory" $
      resolveCopy idx "src/server.cob" "DD-CLIENTS" `shouldBe` CopyFile "src/_copybooks/state/DD-CLIENTS.cpy"

    it "matches the name without case" $
      resolveCopy idx "src/server.cob" "dd-clients" `shouldBe` CopyFile "src/_copybooks/state/DD-CLIENTS.cpy"

    it "matches a quoted name with an extension on the full file name" $ do
      resolveCopy idx "src/server.cob" "ASSERT.cpy" `shouldBe` CopyFile "src/_copybooks/assert/ASSERT.cpy"
      resolveCopy idx "src/server.cob" "ASSERT.cbl" `shouldBe` CopyUnresolved

    it "takes the candidate nearest the including file" $
      resolveCopy idx "tests/region.test.cob" "TEST-UNIT" `shouldBe` CopyFile "tests/_copybooks/TEST-UNIT.cpy"

    it "does not guess between tied candidates" $
      resolveCopy idx "main.cob" "COMMON" `shouldBe` CopyAmbiguous ["a/COMMON.cpy", "b/COMMON.cpy"]

    it "leaves a name outside the corpus unresolved" $
      resolveCopy idx "src/server.cob" "SQLCA" `shouldBe` CopyUnresolved

    it "never resolves a file to itself" $
      resolveCopy (copyIndex ["x/SELF.cpy"]) "x/SELF.cpy" "SELF" `shouldBe` CopyUnresolved
