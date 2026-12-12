{-# LANGUAGE OverloadedStrings #-}
-- | COBOL extraction on the offline fixture @test-corpus/cobol-sample/@
-- (cobol-language-support: extraction "COBOL programs and copybooks enter the
-- graph", import-resolution "COBOL COPY statements resolve to copybooks of the
-- corpus"). The expected items are listed in the fixture's README.
module Graphos.Infrastructure.Extract.CobolSpec (spec) where

import Test.Hspec
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text.IO as TIO
import Data.Text.Short (toText)

import Graphos.Domain.Cobol (CobolFormat(..))
import Graphos.Domain.Extraction (ImportContext(..), emptyImportContext)
import Graphos.Domain.Types
import Graphos.Infrastructure.Extract.Cobol (cobolExtraction, cobolModuleId)

dir :: FilePath
dir = "test-corpus/cobol-sample/"

corpus :: [FilePath]
corpus = map (dir ++) ["copybooks/ASSERT.cpy", "copybooks/DD-SAMPLE.cpy", "legacy.cbl", "main.cob", "util.cob"]

extract :: Granularity -> CobolFormat -> FilePath -> IO Extraction
extract gran fmt f = do
  src <- TIO.readFile (dir ++ f)
  pure (cobolExtraction emptyImportContext { icCobolFiles = corpus } gran fmt (dir ++ f) src)

-- | (kind, label) of the nodes, without the module node.
definitions :: Extraction -> [(Text, Text)]
definitions ex =
  [ (k, toText (nodeLabel n)) | n <- Map.elems (extractionNodes ex)
  , Just k <- [toText <$> nodeKind n], k /= "Module" ]

labelOf :: Extraction -> NodeId -> Text
labelOf ex nid = maybe "?" (toText . nodeLabel) (Map.lookup nid (extractionNodes ex))

edgesOf :: Relation -> Extraction -> [(NodeId, NodeId)]
edgesOf rel ex = [ (edgeSource e, edgeTarget e) | e <- Map.elems (extractionEdges ex), edgeRelation e == rel ]

-- | (caller label, callee, relation) of the pending call records.
calls :: Extraction -> [(Text, Text, Relation)]
calls ex = mapMaybe (\p -> (,,) (labelOf ex (pcCaller p)) (pcCallee p) <$> pcRelation p) (extractionPendingCalls ex)

spec :: Spec
spec = describe "COBOL extraction (cobol-sample fixture)" $ do
  it "finds the programs of main.cob and nests the callback in Main" $ do
    ex <- extract GranularityFunction CobolFree "main.cob"
    definitions ex `shouldMatchList` [("Program", "Main"), ("Program", "Main-Callback")]
    [ (labelOf ex s, labelOf ex t) | (s, t) <- edgesOf Contains ex ]
      `shouldMatchList` [("main.cob", "Main"), ("Main", "Main-Callback")]

  it "links main.cob to both copybooks" $ do
    ex <- extract GranularityFunction CobolFree "main.cob"
    edgesOf Imports ex `shouldMatchList`
      [ (cobolModuleId (dir ++ "main.cob"), cobolModuleId (dir ++ "copybooks/DD-SAMPLE.cpy"))
      , (cobolModuleId (dir ++ "main.cob"), cobolModuleId (dir ++ "copybooks/ASSERT.cpy")) ]

  it "records the literal CALL and ENTRY sites of main.cob, not the dynamic, commented or quoted ones" $ do
    ex <- extract GranularityFunction CobolFree "main.cob"
    calls ex `shouldBe`
      [ ("Main", "Util-Run", Calls), ("Main", "Main-Callback", References), ("Main", "Util-Helper", Calls) ]

  it "reads a program name followed by IS RECURSIVE, and external calls as sites" $ do
    ex <- extract GranularityFunction CobolFree "util.cob"
    definitions ex `shouldMatchList` [("Program", "Util-Run"), ("Program", "Util-Helper")]
    calls ex `shouldBe` [("Util-Run", "Util-Helper", Calls), ("Util-Run", "CBL_OPEN_FILE", Calls)]

  it "reads the fixed-format file with its copybook and call" $ do
    ex <- extract GranularityFunction CobolFixed "legacy.cbl"
    definitions ex `shouldBe` [("Program", "LEGACY")]
    map snd (edgesOf Imports ex) `shouldBe` [cobolModuleId (dir ++ "copybooks/DD-SAMPLE.cpy")]
    calls ex `shouldBe` [("LEGACY", "Util-Run", Calls)]

  it "adds sections and paragraphs at fine granularity only" $ do
    fineMain <- extract GranularityFine CobolFree "main.cob"
    fineLegacy <- extract GranularityFine CobolFixed "legacy.cbl"
    coarse <- extract GranularityFunction CobolFixed "legacy.cbl"
    filter ((/= "Program") . fst) (definitions fineMain) `shouldBe` [("Paragraph", "MAIN-LOOP")]
    filter ((/= "Program") . fst) (definitions fineLegacy)
      `shouldMatchList` [("Section", "MAIN-SECTION"), ("Paragraph", "MAIN-PARA")]
    [ labelOf fineLegacy s | (s, t) <- edgesOf Contains fineLegacy, labelOf fineLegacy t == "MAIN-PARA" ]
      `shouldBe` ["LEGACY"]
    filter ((/= "Program") . fst) (definitions coarse) `shouldBe` []

  it "keys a program and a copybook of the same stem apart" $
    cobolModuleId (dir ++ "copybooks/x.cpy") `shouldNotBe` cobolModuleId (dir ++ "copybooks/x.cob")
