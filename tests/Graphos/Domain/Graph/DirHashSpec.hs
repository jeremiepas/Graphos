{-# LANGUAGE OverloadedStrings #-}
-- | #362: the directory hash that prefixes node ids. It was a 16-bit
-- polynomial hash, and two langgraph directories shared a bucket (63407), so
-- their @base.py@ (and @__init__.py@) collapsed onto one module node.
module Graphos.Domain.Graph.DirHashSpec (spec) where

import Test.Hspec
import Data.Char (isHexDigit, isLower, isDigit)
import Data.List (nub)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

import Graphos.Domain.Graph.Core (makeStubNode, makeFileLevelNode, mergeExtractions)
import Graphos.Domain.Graph.DirHash (directoryHash, directoryHashOfFile, directoryOfFile, fnv1a64Hex)
import Graphos.Domain.Types (Node(..), Extraction(..), emptyExtraction)
import Graphos.Domain.Config (Granularity(..))
import Graphos.Infrastructure.Extract.TreeSitter.Convert (tsNodesToExtraction)
import Graphos.Infrastructure.Extract.TreeSitter.Core
  (parseWithGrammar, mkSourceFile, makeNodeId, defaultTruncationBudget)
import Graphos.Infrastructure.Wiring (getGrammarPtr)

-- | The pre-#362 hash, kept here only to prove the regression pair collided.
oldDirHash16 :: Text -> Int
oldDirHash16 dirPart = abs (T.foldl' (\acc c -> acc * 31 + fromEnum c) (0 :: Int) dirPart `mod` 65536)

transportDir, managedDir :: FilePath
transportDir = "libs/sdk-py/langgraph_sdk/stream/transport/"
managedDir   = "libs/langgraph/langgraph/managed/"

-- | Extract a python file with the tree-sitter pipeline.
extractPython :: FilePath -> Text -> IO Extraction
extractPython path src = do
  lang <- maybe (fail "no python grammar") pure (getGrammarPtr "python")
  ts <- maybe (fail ("parse failed: " ++ path)) pure =<< parseWithGrammar lang (TE.encodeUtf8 src)
  pure (tsNodesToExtraction (mkSourceFile path "") GranularityFunction defaultTruncationBudget ts)

-- | The first pair of directories whose old 16-bit hashes are equal.
firstOldCollision :: [Text] -> Maybe (Text, Text)
firstOldCollision = go Map.empty
  where
    go _ [] = Nothing
    go seen (d : ds) =
      let h = oldDirHash16 d
       in case Map.lookup h seen of
            Just prev -> Just (prev, d)
            Nothing   -> go (Map.insert h d seen) ds

spec :: Spec
spec = describe "directory hash in node ids (#362)" $ do
  it "is 64-bit FNV-1a over UTF-8, as 16 lowercase hex digits" $ do
    fnv1a64Hex "" `shouldBe` "cbf29ce484222325"
    fnv1a64Hex "a" `shouldBe` "af63dc4c8601ec8c"
    fnv1a64Hex "foobar" `shouldBe` "85944171f73967e8"
    directoryHash "src/" `shouldBe` "79588d18feba99d2"
    -- zero-padded: a fixed width whatever the leading nibbles
    directoryHash "test-corpus/ts-calls/" `shouldBe` "01cd4fe8d2aea91d"
    let h = directoryHash "é/ü/"
    T.length h `shouldBe` 16
    T.all (\c -> isDigit c || (isHexDigit c && isLower c)) h `shouldBe` True

  it "hashes the directory part of a file path, trailing slash kept" $ do
    directoryOfFile "a/b/c.py" `shouldBe` "a/b/"
    directoryOfFile "c.py" `shouldBe` ""
    directoryHashOfFile "a/b/c.py" `shouldBe` directoryHash "a/b/"
    directoryHashOfFile "a/b/d.hs" `shouldBe` directoryHashOfFile "a/b/c.py"

  it "separates the langgraph directories that shared a 16-bit bucket" $ do
    -- the regression pair really collided under the old hash
    oldDirHash16 (T.pack transportDir) `shouldBe` 63407
    oldDirHash16 (T.pack managedDir) `shouldBe` 63407
    directoryHash (T.pack transportDir) `shouldNotBe` directoryHash (T.pack managedDir)

  it "separates a brute-forced pair of old 16-bit collisions" $ do
    -- the first two directories of a generated set that share an old bucket
    let dirs = map (\i -> T.pack ("pkg" ++ show i ++ "/")) [0 :: Int .. 4999]
    case firstOldCollision dirs of
      Nothing -> expectationFailure "no 16-bit collision among 5000 directories"
      Just (d1, d2) -> do
        d1 `shouldNotBe` d2
        oldDirHash16 d1 `shouldBe` oldDirHash16 d2
        directoryHash d1 `shouldNotBe` directoryHash d2
    -- and no 64-bit collision among the whole set
    let hs = map directoryHash dirs
    Set.size (Set.fromList hs) `shouldBe` length hs

  it "gives same-named files in the two directories distinct stub and file-level ids" $ do
    let a = transportDir ++ "base.py"
        b = managedDir ++ "base.py"
    nodeId (makeStubNode a) `shouldNotBe` nodeId (makeStubNode b)
    nodeId (makeFileLevelNode a) `shouldNotBe` nodeId (makeFileLevelNode b)
    let ids = [ makeNodeId (mkSourceFile p "") "Module" "base.py" | p <- [a, b] ]
    length (nub ids) `shouldBe` 2

  it "keeps both base.py module nodes when the two files are extracted together" $ do
    let src = "def run():\n    return 1\n"
    exA <- extractPython (transportDir ++ "base.py") src
    exB <- extractPython (managedDir ++ "base.py") src
    let idsA = Map.keysSet (extractionNodes exA)
        idsB = Map.keysSet (extractionNodes exB)
        merged = foldl mergeExtractions emptyExtraction [exA, exB]
    Set.null idsA `shouldBe` False
    Set.intersection idsA idsB `shouldBe` Set.empty
    Map.size (extractionNodes merged) `shouldBe` Set.size idsA + Set.size idsB
