{-# LANGUAGE OverloadedStrings #-}
-- | Pinned golden fixtures for the critique scoring parity (AVI-1677, 6.1).
--
-- Shared by the default suite (Haskell reference and the ABI model) and by
-- @graphos-lean-parity@ (the linked Lean library). The golden files under
-- @tests/fixtures/golden/lean-critique/@ are produced by the Haskell
-- reference; every backend must reproduce them byte for byte.
--
-- * @surprise-score-abi-v0.tsv@: the score of every normalised ABI v0 input
--   (88 rows).
-- * @<fixture>.txt@: per-edge ABI inputs and scores, then the ranked
--   surprising connections, for each graph in 'critiqueFixtures'.
module Graphos.CritiqueFixtures
  ( CritiqueFixture(..)
  , critiqueFixtures
  , renderScoreTable
  , referenceScoreOfInputs
  , abiModelScorer
  , renderFixture
  , edgeScores
  , boundaryConfidences
  , ScoringCase(..)
  , genScoringCase
  , referenceCaseScore
  , caseInputs
  , goldenDir
  , goldenAcceptable
  , goldenCheckOnly
  ) where

import Control.Monad (when)
import Data.Bits (shiftR)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Text.Short (fromText, toText)
import Data.Word (Word64)
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (lookupEnv)
import Test.Hspec
import Test.QuickCheck (Gen, choose, elements, frequency, oneof, arbitrary)

import Graphos.Domain.Analysis (surpriseInputs, surpriseScore, surprisingConnectionsWith)
import Graphos.Domain.Critique
import Graphos.Domain.Graph (Graph, buildGraph, gEdges, gNodes)
import Graphos.Domain.Types

data CritiqueFixture = CritiqueFixture
  { cfName        :: String
  , cfGraph       :: Graph
  , cfCommunities :: CommunityMap
  }

-- | Confidence values that sit on, just below and just above every bucket
-- boundary of the reference (0.3 and 0.8), plus out-of-range and
-- non-finite values.
boundaryConfidences :: [Double]
boundaryConfidences =
  [ -1, -0.0, 0, 0.1, 0.2, 0.25 ]
  ++ neighbourhood 0.3 ++ [0.5, 0.6, 0.7] ++ neighbourhood 0.8
  ++ [0.9, 1.0, 1.5, 1 / 0, -1 / 0, 0 / 0]
  where
    neighbourhood x = [prevD x, x, nextD x]
    nextD = castWord64ToDouble . (+ 1) . castDoubleToWord64
    prevD = castWord64ToDouble . subtract 1 . castDoubleToWord64

node :: Text -> Text -> Node
node nid file = Node
  { nodeId = nid
  , nodeLabel = fromText nid
  , nodeFileType = CodeFile
  , nodeSourceFile = fromText file
  , nodeSource = Nothing
  , nodeLineStart = Just 1
  , nodeLineEnd = Nothing
  , nodeSignature = Nothing
  , nodeCommunityId = Nothing
  , nodeKind = Just (fromText "Function")
  , nodeDegree = Nothing
  , nodeIsBridge = Nothing
  , nodeExtra = Nothing
  , nodePresentBits = 0
  }

edge :: Text -> Text -> Relation -> Double -> Edge
edge s t r c = Edge (EdgeId (s <> "->" <> t)) s t r 1.0 (Confidence c) Nothing

showT :: Show a => a -> Text
showT = T.pack . show

-- | The pinned fixture graphs.
critiqueFixtures :: [CritiqueFixture]
critiqueFixtures = [boundaryFixture, singleSourceFixture, generatedFixture]

-- | Every boundary confidence, for each (relation, file-type pair,
-- community pair) combination; each edge gets its own endpoints because the
-- graph keys edges by endpoint pair.
boundaryFixture :: CritiqueFixture
boundaryFixture =
  let combos = [ (c, r, ft, cm)
               | c <- boundaryConfidences
               , r <- [Calls, Inferred]
               , ft <- [("a.py", "b.hs"), ("a.py", "b.pdf"), ("notes.md", "b.pdf")]
               , cm <- [SameComm, DiffComm, NoComm]
               ]
      mk (i, (c, r, (fu, fv), cm)) =
        let u = "u" <> showT (i :: Int)
            v = "v" <> showT i
        in ( [node u fu, node v fv]
           , edge u v r c
           , case cm of
               SameComm -> [(0, u), (0, v)]
               DiffComm -> [(1, u), (2, v)]
               NoComm   -> [(1, u)] )
      parts = map mk (zip [0 ..] combos)
  in CritiqueFixture
       { cfName = "boundary"
       , cfGraph = buildGraph False (extractionFromLists (concatMap fst3 parts) (map snd3 parts))
       , cfCommunities = Map.fromListWith (flip (++)) [ (k, [n]) | p <- parts, (k, n) <- thd3 p ]
       }

data CommPair = SameComm | DiffComm | NoComm

fst3 :: (a, b, c) -> a
fst3 (a, _, _) = a
snd3 :: (a, b, c) -> b
snd3 (_, b, _) = b
thd3 :: (a, b, c) -> c
thd3 (_, _, c) = c

-- | One source file: the cross-community path, which ranks by confidence
-- and must not depend on the scoring backend.
singleSourceFixture :: CritiqueFixture
singleSourceFixture =
  let ns = [node n "same.hs" | n <- ["a1", "a2", "b1", "c1", "c2"]]
      es = [ edge "a1" "b1" Calls 0.4, edge "a2" "b1" Inferred 0.9
           , edge "a1" "c1" References 0.6, edge "c1" "c2" Calls 0.2
           , edge "b1" "c2" Inferred 0.1 ]
  in CritiqueFixture
       { cfName = "single-source"
       , cfGraph = buildGraph False (extractionFromLists ns es)
       , cfCommunities = Map.fromList [(0, ["a1", "a2"]), (1, ["b1"]), (2, ["c1", "c2"])]
       }

-- | A deterministic pseudo-random graph (fixed-seed 64-bit LCG): 120 nodes
-- over 12 files of every file category, 600 edge draws over all relations,
-- confidences mixing boundary values and a 0.001 grid, communities assigned
-- modulo 7 with every 11th node left without one.
generatedFixture :: CritiqueFixture
generatedFixture =
  let files = [ "src/m" <> showT i <> ext
              | (i, ext) <- zip [0 :: Int ..] [".py", ".hs", ".ts", ".md", ".pdf", ".rs", ".txt", ".go", ".PDF", ".yaml", ".java", ".rst"] ]
      nodeCount = 120 :: Int
      nid i = "n" <> showT i
      ns = [ node (nid i) (files !! (i `mod` length files)) | i <- [0 .. nodeCount - 1] ]
      rels = [Calls, References, Inferred, Imports, Contains, DependsOn, Extends, Implements]
      draws = take 600 (chunks4 (lcgStream 0x1677))
      mkEdge (a, b, r, c) =
        let s = fromIntegral (a `mod` fromIntegral nodeCount) :: Int
            t = fromIntegral (b `mod` fromIntegral nodeCount) :: Int
            rel = rels !! fromIntegral (r `mod` fromIntegral (length rels))
            conf = if c `mod` 4 == 0
                     then boundaryConfidences !! fromIntegral ((c `div` 4) `mod` fromIntegral (length boundaryConfidences))
                     else fromIntegral ((c `div` 4) `mod` 1001) / 1000
        in edge (nid s) (nid t) rel conf
      es = [ mkEdge d | d@(a, b, _, _) <- draws, a `mod` 120 /= b `mod` 120 ]
      comms = Map.fromListWith (flip (++))
                [ (i `mod` 7, [nid i]) | i <- [0 .. nodeCount - 1], i `mod` 11 /= 0 ]
  in CritiqueFixture
       { cfName = "generated"
       , cfGraph = buildGraph False (extractionFromLists ns es)
       , cfCommunities = comms
       }
  where
    lcgStream :: Word64 -> [Word64]
    lcgStream = map (`shiftR` 33) . drop 1 . iterate (\x -> x * 6364136223846793005 + 1442695040888963407)
    chunks4 (a : b : c : d : rest) = (a, b, c, d) : chunks4 rest
    chunks4 _ = []

-- | Score of every edge of a fixture under a scoring backend, with the ABI
-- inputs it encodes to.
edgeScores :: SurpriseScoring -> CritiqueFixture -> [(Edge, SurpriseInputs, Int)]
edgeScores scoring fx =
  [ (e, inputs, score)
  | ((u, v), e) <- Map.toList (gEdges g)
  , let src n = maybe "" (toText . nodeSourceFile) (Map.lookup n (gNodes g))
        inputs = surpriseInputs e nodeComm (src u) (src v) u v
        score = case scoring of
          ReferenceScoring -> fst (surpriseScore g e nodeComm (src u) (src v) u v)
          AbiScoring s -> fromIntegral (scoreSurpriseInputs s inputs)
  ]
  where
    g = cfGraph fx
    nodeComm = Map.fromList [ (n, cid) | (cid, ns) <- Map.toList (cfCommunities fx), n <- ns ]

-- | The golden rendering of a fixture under a scoring backend.
renderFixture :: SurpriseScoring -> CritiqueFixture -> Text
renderFixture scoring fx =
  let rows = edgeScores scoring fx
      surprises = surprisingConnectionsWith scoring (cfGraph fx) (cfCommunities fx) 25
      confT (Confidence c) = showT c
      row (e, SurpriseInputs c f m i, s) = T.intercalate "\t"
        [ edgeSource e, edgeTarget e, relationToText (edgeRelation e), confT (edgeConfidence e)
        , showT c, showT f, showT m, showT i, showT s ]
      sc x = T.intercalate " | "
        [ scSource x <> " -> " <> scTarget x, scRelation x, confT (scConfidence x), scWhy x ]
  in T.unlines $
       [ "# critique parity fixture " <> T.pack (cfName fx) <> " (AVI-1677)"
       , "# edges: " <> showT (length rows)
       , "## edge scores: source, target, relation, confidence, confX10, crossFiletype, crossComm, inferred, score"
       ] ++ map row rows ++
       [ "## surprising connections (top 25)" ] ++ map sc surprises

-- | The score of every normalised ABI v0 input.
renderScoreTable :: (SurpriseInputs -> Word64) -> Text
renderScoreTable f = T.unlines $
  "confX10\tcrossFiletype\tcrossComm\tinferred\tscore" :
  [ T.intercalate "\t" [showT c, showT ft, showT m, showT i, showT (f x)]
  | x@(SurpriseInputs c ft m i) <- abiV0Domain ]

-- | The Haskell reference 'surpriseScore' evaluated on a concrete edge that
-- encodes to the given normalised inputs, together with what that edge
-- actually encodes to (the round trip is asserted by the specs).
referenceScoreOfInputs :: SurpriseInputs -> (Word64, SurpriseInputs)
referenceScoreOfInputs (SurpriseInputs c ft m i) =
  let conf = fromIntegral c / 10 :: Double
      e = edge "u" "v" (if i == 1 then Inferred else Calls) conf
      (uSrc, vSrc) = if ft == 1 then ("a.py", "b.pdf") else ("a.py", "c.py")
      comm = Map.fromList [("u", 1), ("v", if m == 1 then 2 else 1)]
      g = buildGraph False (extractionFromLists [node "u" uSrc, node "v" vSrc] [e])
  in ( fromIntegral (fst (surpriseScore g e comm uSrc vSrc "u" "v"))
     , surpriseInputs e comm uSrc vSrc "u" "v" )

-- | The Haskell model of the ABI ('abiV0ReferenceScore') as a scorer.
abiModelScorer :: SurpriseScorer
abiModelScorer = SurpriseScorer (\c f m i -> abiV0ReferenceScore (SurpriseInputs c f m i))

-- | One call of the reference 'surpriseScore': an edge, its endpoint
-- source files and the community lookup.
data ScoringCase = ScoringCase
  { scEdge  :: Edge
  , scUSrc  :: Text
  , scVSrc  :: Text
  , scComms :: Map.Map NodeId CommunityId
  } deriving Show

-- | Edges over every relation, confidences from 'boundaryConfidences', the
-- unit interval, a 0.001 grid and arbitrary doubles; file paths of every
-- category (case-insensitive suffixes included); endpoints with the same,
-- different or missing communities.
genScoringCase :: Gen ScoringCase
genScoringCase = do
  rel <- elements [minBound .. maxBound]
  conf <- frequency
    [ (3, elements boundaryConfidences)
    , (3, choose (0, 1))
    , (2, (/ 1000) . fromIntegral <$> choose (0 :: Int, 1000))
    , (2, arbitrary) ]
  uSrc <- elements paths
  vSrc <- elements paths
  cu <- oneof [pure Nothing, Just <$> choose (0, 3)]
  cv <- oneof [pure Nothing, Just <$> choose (0, 3)]
  let comms = Map.fromList ([("u", c) | Just c <- [cu]] ++ [("v", c) | Just c <- [cv]])
  pure (ScoringCase (edge "u" "v" rel conf) uSrc vSrc comms)
  where
    paths = ["a.py", "b.hs", "c.TS", "d.md", "e.pdf", "f.PDF", "g.txt", "", "h.yaml", "i.rs"]

-- | The reference score of a case.
referenceCaseScore :: ScoringCase -> Int
referenceCaseScore (ScoringCase e u v comms) =
  fst (surpriseScore (buildGraph False (extractionFromLists [] [])) e comms u v "u" "v")

-- | The ABI v0 encoding of a case.
caseInputs :: ScoringCase -> SurpriseInputs
caseInputs (ScoringCase e u v comms) = surpriseInputs e comms u v "u" "v"

goldenDir :: FilePath
goldenDir = "tests/fixtures/golden/lean-critique/"

-- | Compare with a golden file; @GRAPHOS_ACCEPT_GOLDEN=1@ rewrites it. Only
-- the Haskell reference may write golden files.
goldenAcceptable :: FilePath -> Text -> Expectation
goldenAcceptable name actual = do
  accept <- lookupEnv "GRAPHOS_ACCEPT_GOLDEN"
  when (accept == Just "1") $ do
    createDirectoryIfMissing True goldenDir
    TIO.writeFile (goldenDir ++ name) actual
  goldenCheckOnly name actual

-- | Compare with a golden file, never writing it.
goldenCheckOnly :: FilePath -> Text -> Expectation
goldenCheckOnly name actual = do
  let path = goldenDir ++ name
  present <- doesFileExist path
  if not present
    then expectationFailure ("missing golden file " ++ path ++ " (run the default suite with GRAPHOS_ACCEPT_GOLDEN=1)")
    else do
      expected <- TIO.readFile path
      when (expected /= actual) $ do
        let diffs = take 10 [ (n, a, b) | (n, a, b) <- zip3 [1 :: Int ..] (T.lines expected) (T.lines actual), a /= b ]
        expectationFailure (unlines (
          ("golden mismatch: " ++ path ++ " (" ++ show (length (T.lines expected)) ++ " expected lines, "
             ++ show (length (T.lines actual)) ++ " actual)") :
          [ "line " ++ show n ++ ":\n  expected " ++ T.unpack a ++ "\n  actual   " ++ T.unpack b | (n, a, b) <- diffs ]))
