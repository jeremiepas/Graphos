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

    it "detects nothing in a fixed-format file without a directive" $
      formatEvidence (T.unlines [ "000100 IDENTIFICATION DIVISION.", "000200 PROGRAM-ID. LEGACY.", "000300*COMMENT" ])
        `shouldBe` Nothing

    it "reads a >>SOURCE directive in both spellings" $ do
      formatEvidence (T.unlines [ "       >>SOURCE FORMAT IS FREE", "000100 X." ]) `shouldBe` Just CobolFree
      formatEvidence (T.unlines [ ">>SOURCE FIXED", "IDENTIFICATION DIVISION." ]) `shouldBe` Just CobolFixed

    it "only reads the first 50 non-blank lines" $ do
      let src = T.unlines (replicate 50 "000100 MOVE A TO B." ++ ["IDENTIFICATION DIVISION."])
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
