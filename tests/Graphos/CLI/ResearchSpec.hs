module Graphos.CLI.ResearchSpec where

import Test.Hspec
import Data.Aeson (Value(..), encode, eitherDecode, toJSON)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BSL
import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Text.Short (fromText)
import qualified Data.Vector as V
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

import Graphos.CLI.Parser (ResearchArgs(..))
import Graphos.CLI.Research
import Graphos.Domain.Types
import Graphos.Domain.Query.Research (ResearchView(..), ResearchNode(..))
import Graphos.UseCase.Load (loadGraphFromFile, LoadResult)
import Graphos.UseCase.Query.Refine (EdgeMode(..))
import Graphos.UseCase.Query.Render (CommonQueryOpts(..), defaultCommonQueryOpts)
import Graphos.UseCase.Query.Research (ResearchOptions(..))

mkNode :: T.Text -> Node
mkNode nid = Node
  { nodeId = nid, nodeLabel = fromText nid, nodeFileType = CodeFile
  , nodeSourceFile = fromText "src/a.hs", nodeSource = Nothing
  , nodeLineStart = Just 1, nodeLineEnd = Just 2, nodeSignature = Nothing
  , nodeCommunityId = Nothing, nodeKind = Nothing, nodeDegree = Nothing
  , nodeIsBridge = Nothing, nodeExtra = Nothing, nodePresentBits = 0 }

mkEdge :: T.Text -> T.Text -> Edge
mkEdge s t = Edge
  { edgeId = EdgeId (s <> "->" <> t), edgeSource = s, edgeTarget = t
  , edgeRelation = Calls, edgeWeight = 1.0, edgeConfidence = Confidence 1.0
  , edgeExtra = Nothing }

-- | A legacy graph.json: schema 1, nodes and edges only (no compositions,
-- no communities).
legacyGraphJson :: BSL.ByteString
legacyGraphJson = encode $ Object $ KM.fromList
  [ ("schema_version", String "1")
  , ("nodes", Array (V.fromList (map (toJSON . mkNode) ["PhaseRunner", "PhaseWorkPlanner", "WorkQueue", "Database"])))
  , ("edges", Array (V.fromList (map toJSON
      [ mkEdge "PhaseRunner" "PhaseWorkPlanner", mkEdge "PhaseWorkPlanner" "WorkQueue"
      , mkEdge "WorkQueue" "Database" ])))
  ]

withLegacyGraph :: (FilePath -> LoadResult -> IO a) -> IO a
withLegacyGraph act = withSystemTempDirectory "graphos-research" $ \dir -> do
  let path = dir </> "graph.json"
  BSL.writeFile path legacyGraphJson
  r <- loadGraphFromFile path
  case r of
    Left e -> fail (T.unpack e)
    Right lr -> act dir lr

args :: [T.Text] -> ResearchArgs
args ts = ResearchArgs
  { raTerms = ts, raSeeds = [], raHtml = False, raTermsFile = Nothing
  , raLabel = Nothing, raOutput = Nothing }

jsonOpts :: CommonQueryOpts
jsonOpts = defaultCommonQueryOpts { cqoJson = True }

spec :: Spec
spec = do
  describe "researchHtmlPath / researchSlug (research-view 5.2)" $ do
    it "defaults to <outDir>/research-<label>.html" $
      researchHtmlPath "graphos-out" Nothing (Just "test") "20261211T101010"
        `shouldBe` "graphos-out" </> "research-test.html"
    it "falls back to the timestamp when no label is given" $
      researchHtmlPath "graphos-out" Nothing Nothing "20261211T101010"
        `shouldBe` "graphos-out" </> "research-20261211T101010.html"
    it "--output overrides the whole path" $
      researchHtmlPath "graphos-out" (Just "/tmp/x/view.html") (Just "test") "ts"
        `shouldBe` "/tmp/x/view.html"
    it "slugs labels so they cannot escape the output directory" $ do
      researchSlug "../../etc/passwd" `shouldBe` "-.-..-etc-passwd"
      researchSlug "Solario phases" `shouldBe` "Solario-phases"
      researchSlug "solario-phases_v1.2" `shouldBe` "solario-phases_v1.2"
      researchHtmlPath "out" Nothing (Just "a/b") "ts" `shouldBe` "out" </> "research-a-b.html"

  describe "researchOptionsFromCli" $ do
    it "maps --budget/--edges/--label-width/--max-nodes/--path" $ do
      let o = researchOptionsFromCli defaultCommonQueryOpts
                { cqoBudget = 500, cqoEdges = All, cqoLabelWidth = 40
                , cqoMaxNodes = Just 3, cqoPath = Just "src/**" }
      (roBudget o, roEdgeMode o, roLabelWidth o, roMaxNodes o, roScope o)
        `shouldBe` (500, All, 40, Just 3, Just "src/**")
    it "--max-label-chars overrides --label-width" $
      roLabelWidth (researchOptionsFromCli defaultCommonQueryOpts { cqoMaxLabelChars = Just 10 })
        `shouldBe` 10

  describe "wantsHtml" $ do
    it "writes HTML by default, not for --json alone, and for --json --html" $ do
      wantsHtml (args ["a"]) defaultCommonQueryOpts `shouldBe` True
      wantsHtml (args ["a"]) jsonOpts `shouldBe` False
      wantsHtml (args ["a"]) { raHtml = True } jsonOpts `shouldBe` True

  describe "resolveResearchTerms (research-view 4.1)" $ do
    it "appends terms-file terms after positional ones, dedup, order kept" $
      withSystemTempDirectory "graphos-terms" $ \dir -> do
        let f = dir </> "terms.txt"
        TIO.writeFile f "work\nblock\nphase\n\n"
        resolveResearchTerms ["phase"] (Just f) `shouldReturn` Right ["phase", "work", "block"]
    it "errors clearly on a missing terms file" $ do
      r <- resolveResearchTerms ["phase"] (Just "/nonexistent/terms.txt")
      case r of
        Left e -> T.unpack e `shouldSatisfy` isInfixOf "terms file not found"
        Right _ -> expectationFailure "expected an error"
    it "errors when every term is blank" $ do
      r <- resolveResearchTerms ["  ", ""] Nothing
      either (const True) (const False) r `shouldBe` True
    it "a 10-line terms file yields all 10 terms" $
      withSystemTempDirectory "graphos-terms" $ \dir -> do
        let f = dir </> "terms.txt"
            ts = [ T.pack ("term" ++ show i) | i <- [1 .. 10 :: Int] ]
        TIO.writeFile f (T.unlines ts)
        resolveResearchTerms [] (Just f) `shouldReturn` Right ts

  describe "runResearch against a legacy graph.json (research-view 5.1 / 7.1)" $ do
    it "--json returns one ResearchView document and writes no HTML file" $
      withLegacyGraph $ \dir lr -> do
        let outDir = dir </> "out"
        r <- runResearch outDir (args ["phase", "work"]) jsonOpts lr
        case r of
          Left e -> expectationFailure (T.unpack e)
          Right run -> do
            rrHtmlPath run `shouldBe` Nothing
            case rrJson run of
              Nothing -> expectationFailure "expected JSON"
              Just js -> do
                let decoded = eitherDecode js :: Either String Value
                case decoded of
                  Right (Object o) -> do
                    KM.lookup "terms" o `shouldBe` Just (toJSON (["phase", "work"] :: [T.Text]))
                    KM.member "metadata" o `shouldBe` True
                  other -> expectationFailure ("not a JSON object: " ++ show other)
            map (nodeId . rnNode) (rvNodes (rrView run))
              `shouldSatisfy` (\ids -> all (`elem` ids) ["PhaseRunner", "PhaseWorkPlanner", "WorkQueue"])
            doesDirectoryExist outDir `shouldReturn` False

    it "default run writes research-<label>.html and prints no JSON" $
      withLegacyGraph $ \dir lr -> do
        let outDir = dir </> "out"
        r <- runResearch outDir (args ["phase", "work"]) { raLabel = Just "test" } defaultCommonQueryOpts lr
        case r of
          Left e -> expectationFailure (T.unpack e)
          Right run -> do
            rrJson run `shouldBe` Nothing
            rrHtmlPath run `shouldBe` Just (outDir </> "research-test.html")
            html <- TIO.readFile (outDir </> "research-test.html")
            T.isInfixOf "id='research-detail'" html `shouldBe` True
            T.isInfixOf "<title>Research View — test</title>" html `shouldBe` True

    it "default filename uses a timestamp when no label is given" $
      withLegacyGraph $ \dir lr -> do
        let outDir = dir </> "out"
        _ <- runResearch outDir (args ["phase"]) defaultCommonQueryOpts lr
        files <- listDirectory outDir
        files `shouldSatisfy` (\fs -> case fs of
          [f] -> "research-" `isPrefixOf` f && ".html" `isSuffixOf` f
          _   -> False)

    it "--json --html writes both; --output overrides the HTML path" $
      withLegacyGraph $ \dir lr -> do
        let target = dir </> "custom" </> "view.html"
        r <- runResearch (dir </> "out") (args ["phase"]) { raHtml = True, raOutput = Just target } jsonOpts lr
        case r of
          Left e -> expectationFailure (T.unpack e)
          Right run -> do
            rrHtmlPath run `shouldBe` Just target
            fmap (const ()) (rrJson run) `shouldBe` Just ()
            doesFileExist target `shouldReturn` True

    it "reports a missing terms file as an error without writing anything" $
      withLegacyGraph $ \dir lr -> do
        let outDir = dir </> "out"
        r <- runResearch outDir (args ["phase"]) { raTermsFile = Just (dir </> "nope.txt") } defaultCommonQueryOpts lr
        either (const True) (const False) r `shouldBe` True
        doesDirectoryExist outDir `shouldReturn` False
