{-# LANGUAGE OverloadedStrings #-}
-- | build-drop-diagnostics: the record, breakdown, log lines and JSONL file of
-- the edges Stage 3 Build drops for an unknown endpoint.
module Graphos.UseCase.BuildDropsSpec (spec) where

import Data.Aeson (Value(..), decode)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy.Char8 as BSL8
import Data.IORef (IORef, newIORef, modifyIORef', readIORef)
import Data.Maybe (mapMaybe)
import qualified Data.Text as T
import Data.Text.Short (fromText)
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import Test.QuickCheck hiding (Confidence)

import Graphos.Domain.Types
import Graphos.Graph (buildGraphWithStats)
import Graphos.UseCase.Build
import Graphos.UseCase.Pipeline.BuildDrops
import Graphos.UseCase.Port.LoggingPort (LoggingPort(..))

mkNode :: T.Text -> T.Text -> Node
mkNode nid file = Node
  { nodeId           = nid
  , nodeLabel        = fromText nid
  , nodeFileType     = CodeFile
  , nodeSourceFile   = fromText file
  , nodeSource       = Nothing
  , nodeLineStart    = Nothing
  , nodeLineEnd      = Nothing
  , nodeCommunityId  = Nothing
  , nodeDegree       = Nothing
  , nodeIsBridge     = Nothing
  , nodeExtra        = Nothing
  , nodeKind         = Nothing
  , nodeSignature    = Nothing
  , nodePresentBits  = 0
  }

mkEdge :: T.Text -> T.Text -> Relation -> Edge
mkEdge src tgt rel = Edge
  { edgeId         = EdgeId (src <> "->" <> tgt <> ":" <> relationToText rel)
  , edgeSource     = src
  , edgeTarget     = tgt
  , edgeRelation   = rel
  , edgeWeight     = 1.0
  , edgeConfidence = Confidence 1.0
  , edgeExtra      = Nothing
  }

tshow :: Int -> T.Text
tshow = T.pack . show

-- | 92 @contains@ edges whose source is not a node, 70 @references@ edges whose
-- target is not a node, and @valid@ edges between known nodes.
fixture :: Int -> Int -> Int -> Extraction
fixture nContains nRefs valid = extractionFromLists nodes edges
  where
    nodes = mkNode "file_a" "src/a.ts"
          : [ mkNode ("sym" <> tshow i) "src/a.ts" | i <- [0 .. max 1 valid] ]
    edges = [ mkEdge ("ghost" <> tshow i) "file_a" Contains | i <- [1 .. nContains] ]
         ++ [ mkEdge "file_a" ("external" <> tshow i) References | i <- [1 .. nRefs] ]
         ++ [ mkEdge "file_a" ("sym" <> tshow i) Calls | i <- [1 .. valid] ]

capturing :: IORef [(T.Text, T.Text)] -> LoggingPort
capturing ref = LoggingPort
  { lpLogTrace = add "TRACE", lpLogDebug = add "DEBUG", lpLogInfo = add "INFO"
  , lpLogWarn  = add "WARN",  lpLogError = add "ERROR" }
  where add lvl t = modifyIORef' ref ((lvl, t) :)

runReport :: FilePath -> Extraction -> IO [(T.Text, T.Text)]
runReport out ex = do
  ref <- newIORef []
  let (_, (_, dups), handed, drops) = buildGraphFromExtractionsWithDrops True [ex]
  reportBuildDrops (capturing ref) out handed dups drops
  reverse <$> readIORef ref

-- | A generated extraction: nodes drawn from ids 0..9, edges between ids 0..14,
-- so some edges name a missing source, target or both.
newtype GenExtraction = GenExtraction Extraction deriving Show

instance Arbitrary GenExtraction where
  arbitrary = do
    nodeIds <- sublistOf [0 .. 9 :: Int]
    pairs <- listOf ((,) <$> choose (0, 14 :: Int) <*> choose (0, 14 :: Int))
    rels <- vectorOf (length pairs) (elements [minBound .. maxBound])
    let nid i = "n" <> tshow i
        nodes = [ mkNode (nid i) "src/x.hs" | i <- nodeIds ]
        edges = [ mkEdge (nid s) (nid t) r | ((s, t), r) <- zip pairs rels ]
    pure (GenExtraction (extractionFromLists nodes edges))

spec :: Spec
spec = describe "build-drop-diagnostics" $ do
  describe "droppedEdges" $ do
    it "has the length of the library's unknown-endpoint count" $
      property $ \(GenExtraction ex) ->
        length (droppedEdges ex) === fst (snd (buildGraphWithStats True ex))

    it "records relation, ends, missing end and the existing endpoint's file" $ do
      let ds = droppedEdges (fixture 1 1 0)
      map (\d -> (deRelation d, deSource d, deTarget d, deMissing d, deSourceFile d)) ds
        `shouldMatchList`
          [ (Contains, "ghost1", "file_a", MissingSource, "src/a.ts")
          , (References, "file_a", "external1", MissingTarget, "src/a.ts") ]

    it "takes the file part of the edge id when both ends are missing, else unknown" $ do
      let withPath = (mkEdge "x" "y" Contains) { edgeId = EdgeId "src/b.ts->x" }
          opaque   = mkEdge "p" "q" Calls
          ds = droppedEdges (extractionFromLists [] [withPath, opaque])
      map (\d -> (deMissing d, deSourceFile d)) ds
        `shouldMatchList` [(MissingBoth, "src/b.ts"), (MissingBoth, "unknown")]

  describe "dropBreakdown" $ do
    it "Breakdown names relation and missing end (largest first, with an example)" $ do
      let rows = dropBreakdown (droppedEdges (fixture 92 70 0))
      [ (r, m, n) | (r, m, n, _) <- rows ]
        `shouldBe` [(Contains, MissingSource, 92), (References, MissingTarget, 70)]
      [ e | (_, _, _, EdgeId e) <- rows ]
        `shouldSatisfy` \es -> and (zipWith T.isSuffixOf [":contains", ":references"] es)

    it "keeps at most 10 groups" $ do
      let ds = [ DroppedEdge (EdgeId (tshow i)) r "s" "t" m "f"
               | (i, (r, m)) <- zip [0 :: Int ..]
                                  [ (r, m) | r <- [minBound .. maxBound], m <- [minBound .. maxBound] ] ]
      length (dropBreakdown ds) `shouldBe` 10

  describe "reportBuildDrops" $ do
    it "logs the breakdown after the summary, at INFO below one half" $
      withSystemTempDirectory "build-drops" $ \out -> do
        logs <- runReport out (fixture 92 70 400)
        let notDebug = filter ((/= "DEBUG") . fst) logs
        map fst notDebug `shouldSatisfy` all (== "INFO")
        map snd notDebug `shouldSatisfy` \ls -> case ls of
          (s : r1 : r2 : _) ->
            "Build drops: 162 edges with unknown endpoints" `T.isInfixOf` s
              && "contains / source missing: 92" `T.isInfixOf` r1
              && "references / target missing: 70" `T.isInfixOf` r2
          _ -> False

    it "Majority drop warns (154 handed, 142 dropped)" $
      withSystemTempDirectory "build-drops" $ \out -> do
        logs <- runReport out (fixture 92 50 12)
        let summary = [ lvl | (lvl, t) <- logs, "Build drops:" `T.isInfixOf` t ]
        summary `shouldBe` ["WARN"]
        any (\(_, t) -> "of 154 handed to Build" `T.isInfixOf` t) logs `shouldBe` True

    it "Verbose lists every dropped edge at DEBUG" $
      withSystemTempDirectory "build-drops" $ \out -> do
        logs <- runReport out (fixture 92 70 0)
        let dbg = [ t | ("DEBUG", t) <- logs ]
        length dbg `shouldBe` 162
        dbg `shouldSatisfy` any (\t -> all (`T.isInfixOf` t)
          ["ghost1->file_a:contains", "contains", "ghost1", "file_a", "src/a.ts"])

    it "JSONL file follows the last build (drops, then none)" $
      withSystemTempDirectory "build-drops" $ \out -> do
        _ <- runReport out (fixture 92 70 0)
        let path = out </> "cache" </> "build-drops.jsonl"
        doesFileExist path `shouldReturn` True
        ls <- BSL8.lines <$> BSL8.readFile path
        length ls `shouldBe` 162
        let objs = mapMaybe (decode :: BSL8.ByteString -> Maybe Value) ls
        length objs `shouldBe` 162
        objs `shouldSatisfy` all (\case
          Object o -> all (`KM.member` o) ["id", "relation", "source", "target", "missing", "source_file"]
          _ -> False)
        _ <- runReport out (fixture 0 0 3)
        doesFileExist path `shouldReturn` False
