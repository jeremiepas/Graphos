{-# LANGUAGE OverloadedStrings #-}
-- | office-and-xml-extraction (GH #163): one source of truth for detected
-- extensions, and @.xml@ as a declared file-level format.
module Graphos.UseCase.OfficeXmlExtractionSpec (spec) where

import Test.Hspec
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Text.Short (toText)
import System.Directory (createDirectoryIfMissing, makeAbsolute)
import System.FilePath ((</>), takeFileName)
import System.IO.Temp (withSystemTempDirectory)

import Graphos.Domain.Config (defaultOtelConfig)
import Graphos.Domain.Config.Extraction
  ( FileExtensionConfig(..), defaultFileExtensions, defaultExtractors
  , fileLevelExtensions, isFileLevelFile, exceedsDataFileCap, maxDataFileBytes )
import Graphos.Domain.Graph (gNodes, makeFileLevelNode)
import Graphos.Domain.Logging (LogLevel(..))
import Graphos.Domain.Types (FileCategory(..), Node(..))
import Graphos.Domain.Types.Pipeline (PipelineConfig(..), defaultConfig)
import Graphos.Infrastructure.Logging (defaultLogEnv)
import Graphos.Infrastructure.Observability.SDK (initObservability)
import Graphos.Infrastructure.Wiring (productionAppEnv)
import Graphos.UseCase.Detect (allSupportedExtensions, extensionsByCategory)
import Graphos.UseCase.Extract.Core (StubCoverage(..), stubCoverage, stubCoverageWarning)
import Graphos.UseCase.Load (LoadResult(..), loadGraphFromFile)
import Graphos.UseCase.Pipeline (runPipeline)

-- | Run the production pipeline on a tree of @(relative path, content)@ and
-- hand back the loaded graph and the report text.
withPipelineOn :: [(FilePath, String)] -> (LoadResult -> T.Text -> IO a) -> IO a
withPipelineOn files k = withSystemTempDirectory "graphos-xml" $ \tmp0 -> do
  tmp <- makeAbsolute tmp0
  let input = tmp </> "repo"
      out = tmp </> "out"
  mapM_ (\(rel, body) -> do
           createDirectoryIfMissing True (input </> takeDirectoryOf rel)
           writeFile (input </> rel) body) files
  logEnv <- defaultLogEnv LogError
  obsEnv <- initObservability LogError defaultOtelConfig Nothing (tmp </> "debug")
  let cfg = defaultConfig
        { cfgInputPath = input, cfgOutputDir = out, cfgNoViz = True
        , cfgNoCluster = True, cfgFresh = True, cfgMetricsPort = Nothing
        , cfgNoObservability = True }
  r <- runPipeline (productionAppEnv logEnv obsEnv) cfg
  case r of
    Left err -> expectationFailure ("pipeline failed: " ++ T.unpack err) >> error "unreachable"
    Right _ -> do
      lr <- loadGraphFromFile (out </> "graph.json")
      report <- TIO.readFile (out </> "GRAPH_REPORT.md")
      either (\e -> expectationFailure (T.unpack e) >> error "unreachable") (`k` report) lr
  where
    takeDirectoryOf rel = case reverse (dropWhile (/= '/') (reverse rel)) of
      "" -> "."
      d  -> d

spec :: Spec
spec = do
  describe "office-and-xml-extraction: single source of truth for detected extensions" $ do
    it "the detection fallback map equals the default configuration's categories" $ do
      let fec = defaultFileExtensions
      allSupportedExtensions `shouldBe` Map.fromList
        [ (CodeFiles, fecCode fec), (DocFiles, fecDoc fec), (PaperFiles, fecPaper fec)
        , (ImageFiles, fecImage fec), (VideoFiles, fecVideo fec), (OfficeFiles, fecOffice fec) ]

    it "every default-extractor extension is listed in a category of the default configuration" $ do
      let listed = concat (Map.elems allSupportedExtensions)
      [ ext | ext <- Map.keys defaultExtractors, ext `notElem` listed ] `shouldBe` []
      mapM_ (\ext -> ext `shouldSatisfy` (`elem` listed)) [".json", ".yaml", ".yml", ".sql"]

    it "an extension added to the default code extensions is classified as code" $ do
      let fec = defaultFileExtensions { fecCode = ".foo" : fecCode defaultFileExtensions }
      fmap (elem ".foo") (Map.lookup CodeFiles (extensionsByCategory fec)) `shouldBe` Just True

    it ".xml is a default code extension and a declared file-level format" $ do
      fecCode defaultFileExtensions `shouldSatisfy` elem ".xml"
      fileLevelExtensions `shouldSatisfy` elem ".xml"
      isFileLevelFile "app/src/main/res/layout/main.XML" `shouldBe` True
      isFileLevelFile "src/App.java" `shouldBe` False

  describe "office-and-xml-extraction: XML file-level nodes" $ do
    it "an XML file yields one File node labelled with its file name" $ do
      let n = makeFileLevelNode "repo/pom.xml"
      fmap toText (nodeKind n) `shouldBe` Just "File"
      toText (nodeLabel n) `shouldBe` "pom.xml"
      toText (nodeSourceFile n) `shouldBe` "repo/pom.xml"

    it "XML files count as detected but not as stubbed" $ do
      let sc = stubCoverage (replicate 2 "a.kt") (["pom.xml", "b.scala"])
      scDetected sc `shouldBe` 4
      scStructural sc `shouldBe` 2
      scFileLevel sc `shouldBe` 1
      scStubbedByExt sc `shouldBe` [(".scala", 1)]

    it "XML files do not dilute the stub-dominance share (50 xml, 40 stubbed, 10 structural)" $ do
      let sc = stubCoverage (replicate 10 "a.java") (replicate 50 "pom.xml" ++ replicate 40 "a.scala")
      stubCoverageWarning sc `shouldSatisfy`
        maybe False ("under-represents this corpus; dominant stubbed type: .scala" `isInfixOf`)

    it "JSON files above the data-file cap are flagged, others are not" $ do
      exceedsDataFileCap "big/dump.json" (maxDataFileBytes + 1) `shouldBe` True
      exceedsDataFileCap "small.json" maxDataFileBytes `shouldBe` False
      exceedsDataFileCap "big.yaml" (maxDataFileBytes * 2) `shouldBe` False

    it "300 layout XML files next to 100 structural files raise no stub warning" $
      stubCoverageWarning (stubCoverage (replicate 100 "a.kt") (replicate 300 "res/layout/a.xml"))
        `shouldBe` Nothing

    it "the pom.xml repro of #163: a File node for pom.xml and 2 files detected" $
      withPipelineOn
          [ ("pom.xml", "<project><modelVersion>4.0.0</modelVersion></project>\n")
          , ("src/App.java", "public class App { public static void main(String[] a) {} }\n") ]
          $ \lr report -> do
        let poms = [ n | n <- Map.elems (gNodes (lrGraph lr))
                       , takeFileName (T.unpack (toText (nodeSourceFile n))) == "pom.xml" ]
        map (fmap toText . nodeKind) poms `shouldBe` [Just "File"]
        T.lines report `shouldSatisfy` elem "Files detected: 2"
        T.lines report `shouldSatisfy` elem "Stubbed: 0"
