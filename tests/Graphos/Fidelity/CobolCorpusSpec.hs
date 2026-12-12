{-# LANGUAGE OverloadedStrings #-}
-- | COBOL corpus oracle (cobol-language-support, @cobol-corpus-validation@).
--
-- Counts the ground truth of a COBOL corpus with a line scan that uses neither
-- the tree-sitter grammar nor "Graphos.Domain.Cobol", and compares it with a
-- @graph.json@ built from the same corpus: COBOL files, programs, @COPY@ pairs
-- and @CALL@ pairs, each with a recall and a precision threshold. Two more
-- checks read the Bunch and the LSP builds of the corpus.
--
-- Environment (each check is pending when its variables are unset, so
-- @cabal test@ stays offline):
--
--   * @GRAPHOS_FIDELITY_ROOT@, @GRAPHOS_FIDELITY_GRAPH@: the corpus and its
--     tree-sitter @graph.json@ (pending too when the root holds no COBOL file);
--   * @GRAPHOS_COBOL_BUNCH_OUTS@: two output directories of the same Bunch
--     build, separated by @:@ (each with @graph.json@ and @GRAPH_REPORT.md@);
--   * @GRAPHOS_COBOL_LSP_OUT@, @GRAPHOS_COBOL_LSP_LOG@: the output directory
--     and the log of the LSP build.
module Graphos.Fidelity.CobolCorpusSpec
  ( spec
    -- * Pure parts (tested offline)
  , GroundTruth(..)
  , groundTruth
  , GraphFacts(..)
  , graphFacts
  , Measure(..)
  , measures
  , measurePasses
  ) where

import Control.Monad (forM, unless, when)
import Data.Char (isAlphaNum, isSpace, toLower, toUpper)
import Data.List (isPrefixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Text.Short (toText)
import System.Directory (doesDirectoryExist, listDirectory)
import System.Environment (lookupEnv)
import System.FilePath ((</>), makeRelative, normalise, takeBaseName, takeExtension)
import Test.Hspec
import Text.Printf (printf)

import Graphos.Domain.Graph (Graph, gEdges, gNodes)
import Graphos.Domain.Types (Edge(..), Node(..), Relation(..))
import Graphos.UseCase.Load (LoadResult(..), loadGraphFromFile)

-- ───────────────────────────────────────────────
-- Ground truth (line scan)
-- ───────────────────────────────────────────────

-- | What the files on disk declare.
data GroundTruth = GroundTruth
  { gtFiles        :: !(Set FilePath)              -- ^ every COBOL file
  , gtProgramFiles :: !(Set FilePath)              -- ^ files declaring at least one program
  , gtPrograms     :: !(Set (FilePath, Text))      -- ^ (file, program name)
  , gtCopyPairs    :: !(Set (FilePath, FilePath))  -- ^ (file, copybook file), names naming one file
  , gtCallPairs    :: !(Set (FilePath, FilePath))  -- ^ (file, file of the program), names declared once
  } deriving (Eq, Show)

isCobol :: FilePath -> Bool
isCobol f = map toLower (takeExtension f) `elem` [".cob", ".cbl", ".cpy"]

-- | The ground truth of a corpus given as (relative path, text).
groundTruth :: [(FilePath, Text)] -> GroundTruth
groundTruth files = GroundTruth
  { gtFiles = Set.fromList (map fst cobol)
  , gtProgramFiles = Set.fromList [ f | (f, _) <- programs ]
  , gtPrograms = Set.fromList programs
  , gtCopyPairs = Set.fromList
      [ (f, c) | (f, t) <- cobol, name <- copies t
               , [c] <- [Map.findWithDefault [] (upper name) byBase], c /= f ]
  , gtCallPairs = Set.fromList
      [ (f, d) | (f, t) <- cobol, name <- calls t
               , [d] <- [Map.findWithDefault [] name declaredIn], d /= f ]
  }
  where
    cobol = [ (f, stripComments t) | (f, t) <- files, isCobol f ]
    programs = [ (f, n) | (f, t) <- cobol, n <- programIds t ]
    byBase = Map.fromListWith (++) [ (upper (T.pack (takeBaseName f)), [f]) | (f, _) <- cobol ]
    declaredIn = Map.fromListWith (++) [ (n, [f]) | (f, n) <- programs ]
    upper = T.map toUpper

-- | Drop @*>@ comments (the corpus is free format; a fixed-format corpus
-- would need its own scan).
stripComments :: Text -> Text
stripComments = T.unlines . map (fst . T.breakOn "*>") . T.lines

-- | Names after @PROGRAM-ID.@ that are COBOL words (a @$progid$@ template
-- placeholder is not a program).
programIds :: Text -> [Text]
programIds t =
  [ name | line <- T.lines t
         , Just rest <- [stripKeyword "PROGRAM-ID." (T.stripStart line)]
         , let name = T.takeWhile isWordChar (T.stripStart rest)
         , not (T.null name)
         , T.all isWordChar name ]

-- | Names after @COPY@ at the start of a line.
copies :: Text -> [Text]
copies t =
  [ name | line <- T.lines t
         , Just rest <- [stripKeyword "COPY " (T.stripStart line)]
         , let name = T.takeWhile isWordChar (T.dropWhile (== '"') (T.stripStart rest))
         , not (T.null name) ]

-- | Literals after @CALL@ anywhere on a line.
calls :: Text -> [Text]
calls t = concatMap fromLine (T.lines t)
  where
    fromLine line = case T.breakOn "CALL \"" (T.toUpper line) of
      (pre, post) | T.null post -> []
                  | otherwise ->
        let start = T.length pre + T.length "CALL \""
            rest = T.drop start line
            (lit, more) = T.breakOn "\"" rest
            prev = T.takeEnd 1 pre
        in [ lit | T.null prev || not (isWordChar (T.head prev)) ] ++ fromLine (T.drop 1 more)

stripKeyword :: Text -> Text -> Maybe Text
stripKeyword kw line
  | T.toUpper (T.take (T.length kw) line) == kw = Just (T.drop (T.length kw) line)
  | otherwise = Nothing

isWordChar :: Char -> Bool
isWordChar c = isAlphaNum c || c == '-' || c == '_'

-- ───────────────────────────────────────────────
-- Graph facts
-- ───────────────────────────────────────────────

-- | What a graph holds about the same corpus.
data GraphFacts = GraphFacts
  { gfFiles        :: !(Set FilePath)
  , gfProgramFiles :: !(Set FilePath)
  , gfPrograms     :: !(Set (FilePath, Text))
  , gfCopyPairs    :: !(Set (FilePath, FilePath))
  , gfCallPairs    :: !(Set (FilePath, FilePath))
  } deriving (Eq, Show)

-- | Facts of a graph; node paths are made relative to @root@.
graphFacts :: FilePath -> Graph -> GraphFacts
graphFacts root g = GraphFacts
  { gfFiles = Set.fromList [ fileOf n | n <- cobolNodes ]
  , gfProgramFiles = Set.fromList [ fileOf n | n <- programNodes ]
  , gfPrograms = Set.fromList [ (fileOf n, toText (nodeLabel n)) | n <- programNodes ]
  , gfCopyPairs = Set.fromList (pairs Imports (const True))
  , gfCallPairs = Set.fromList (pairs Calls isProgram)
  }
  where
    nodes = gNodes g
    fileOf n = relPath root (T.unpack (toText (nodeSourceFile n)))
    cobolNodes = filter (isCobol . fileOf) (Map.elems nodes)
    isProgram n = nodeKind n == Just "Program"
    programNodes = filter isProgram cobolNodes
    pairs rel endpointOk =
      [ (fileOf s, fileOf t)
      | e <- Map.elems (gEdges g), edgeRelation e == rel
      , Just s <- [Map.lookup (edgeSource e) nodes], Just t <- [Map.lookup (edgeTarget e) nodes]
      , endpointOk s, endpointOk t
      , isCobol (fileOf s), isCobol (fileOf t), fileOf s /= fileOf t ]

relPath :: FilePath -> FilePath -> FilePath
relPath root p =
  let p' = if "./" `isPrefixOf` p then drop 2 p else p
  in normalise (if root `isPrefixOf` p' then makeRelative root p' else p')

-- ───────────────────────────────────────────────
-- Measures
-- ───────────────────────────────────────────────

-- | One measure of the oracle.
data Measure = Measure
  { mName      :: !Text
  , mTruth     :: !Int
  , mGraph     :: !Int
  , mRecall    :: !Double
  , mPrecision :: !Double
  , mMinRecall :: !Double
  , mMinPrecision :: !Double
  , mMissing   :: ![String]
  , mExtra     :: ![String]
  } deriving (Eq, Show)

-- | The four measures of the spec table.
measures :: GroundTruth -> GraphFacts -> [Measure]
measures gt gf =
  [ fileMeasure
  , measure "programs" (gtPrograms gt) (gfPrograms gf) 0.99 0.99
  , measure "COPY pairs" (gtCopyPairs gt) (gfCopyPairs gf) 0.99 0.99
  , measure "call pairs" (gtCallPairs gt) (gfCallPairs gf) 0.95 0.99
  ]
  where
    measure :: (Ord a, Show a) => Text -> Set a -> Set a -> Double -> Double -> Measure
    measure name truth graph minR minP =
      let tp = Set.size (Set.intersection truth graph)
      in Measure name (Set.size truth) (Set.size graph)
                 (ratio tp (Set.size truth)) (ratio tp (Set.size graph)) minR minP
                 (map show (Set.toList (Set.difference truth graph)))
                 (map show (Set.toList (Set.difference graph truth)))
    -- Every file present; every file declaring a program has a program node.
    fileMeasure =
      let absent = Set.difference (gtFiles gt) (gfFiles gf)
          stubbed = Set.difference (gtProgramFiles gt) (gfProgramFiles gf)
          bad = Set.union absent stubbed
          n = Set.size (gtFiles gt)
      in Measure "COBOL files" n (Set.size (gfFiles gf)) (ratio (n - Set.size bad) n) 1 1 1
                 (map show (Set.toList bad)) []
    ratio _ 0 = 1
    ratio a b = fromIntegral a / fromIntegral b

-- | The measure of that name (test helper).
pick :: Text -> [Measure] -> Measure
pick name ms = case filter ((== name) . mName) ms of
  (m : _) -> m
  []      -> error ("no measure " ++ T.unpack name)

measurePasses :: Measure -> Bool
measurePasses m = mRecall m >= mMinRecall m && mPrecision m >= mMinPrecision m

render :: Measure -> String
render m = printf "%-12s truth=%5d graph=%5d recall=%.4f (>= %.2f) precision=%.4f (>= %.2f)%s"
  (T.unpack (mName m)) (mTruth m) (mGraph m) (mRecall m) (mMinRecall m)
  (mPrecision m) (mMinPrecision m)
  (if measurePasses m then "" else "  FAILED" ++ listing "missing" (mMissing m) ++ listing "extra" (mExtra m))
  where
    listing _ [] = ""
    listing label xs = "\n    " ++ label ++ " (" ++ show (length xs) ++ "): " ++ unwords (take 40 xs)

-- ───────────────────────────────────────────────
-- IO
-- ───────────────────────────────────────────────

listCobol :: FilePath -> IO [FilePath]
listCobol root = go ""
  where
    go rel = do
      entries <- listDirectory (root </> rel)
      fmap concat $ forM entries $ \e ->
        if take 1 e == "." then pure [] else do
          let r = if null rel then e else rel </> e
          isDir <- doesDirectoryExist (root </> r)
          if isDir then go r else pure [ r | isCobol r ]

loadGraph :: FilePath -> IO Graph
loadGraph p = loadGraphFromFile p >>= either (fail . ("cannot load " ++) . (p ++) . (": " ++) . T.unpack) (pure . lrGraph)

spec :: Spec
spec = describe "COBOL corpus oracle (cobol-corpus-validation)" $ do

  describe "measures on a hand-made corpus" $ do
    let files =
          [ ("a.cob", "IDENTIFICATION DIVISION.\nPROGRAM-ID. A.\n    COPY BOOK.\n    CALL \"B\"\n    CALL \"CBL_X\"\n")
          , ("b.cob", "PROGRAM-ID. B IS RECURSIVE.\n*> CALL \"A\"\n")
          , ("t.cob", "PROGRAM-ID. $progid$.\n")
          , ("BOOK.cpy", "01 X PIC 9.\n") ]
        gt = groundTruth files
    it "reads programs, COPY and CALL pairs from text" $ do
      gtPrograms gt `shouldBe` Set.fromList [("a.cob", "A"), ("b.cob", "B")]
      gtCopyPairs gt `shouldBe` Set.fromList [("a.cob", "BOOK.cpy")]
      gtCallPairs gt `shouldBe` Set.fromList [("a.cob", "b.cob")]
      gtFiles gt `shouldBe` Set.fromList ["a.cob", "b.cob", "t.cob", "BOOK.cpy"]

    it "passes when the graph matches" $ do
      let gf = GraphFacts (gtFiles gt) (gtProgramFiles gt) (gtPrograms gt) (gtCopyPairs gt) (gtCallPairs gt)
      map measurePasses (measures gt gf) `shouldBe` [True, True, True, True]

    it "fails and lists a lost program" $ do
      let gf = GraphFacts (gtFiles gt) (gtProgramFiles gt) (Set.delete ("b.cob", "B") (gtPrograms gt))
                          (gtCopyPairs gt) (gtCallPairs gt)
          progs = pick "programs" (measures gt gf)
      measurePasses progs `shouldBe` False
      mMissing progs `shouldBe` [show ("b.cob" :: FilePath, "B" :: Text)]

    it "fails on an edge to the wrong copybook" $ do
      let gf = GraphFacts (gtFiles gt) (gtProgramFiles gt) (gtPrograms gt)
                          (Set.insert ("b.cob", "BOOK.cpy") (gtCopyPairs gt)) (gtCallPairs gt)
          copyM = pick "COPY pairs" (measures gt gf)
      measurePasses copyM `shouldBe` False
      mExtra copyM `shouldBe` [show ("b.cob" :: FilePath, "BOOK.cpy" :: FilePath)]

    it "fails on a stubbed file that declares a program" $ do
      let gf = GraphFacts (gtFiles gt) (Set.delete "b.cob" (gtProgramFiles gt)) (gtPrograms gt)
                          (gtCopyPairs gt) (gtCallPairs gt)
          filesM = pick "COBOL files" (measures gt gf)
      measurePasses filesM `shouldBe` False
      mMissing filesM `shouldBe` [show ("b.cob" :: FilePath)]

  it "tree-sitter graph of the reference corpus (GRAPHOS_FIDELITY_ROOT / GRAPHOS_FIDELITY_GRAPH)" $ do
    mRoot <- lookupEnv "GRAPHOS_FIDELITY_ROOT"
    mGraphPath <- lookupEnv "GRAPHOS_FIDELITY_GRAPH"
    case (mRoot, mGraphPath) of
      (Just root, Just graphPath) -> do
        paths <- listCobol root
        if null paths then pendingWith ("no COBOL file under " ++ root) else do
          files <- forM paths $ \p -> (,) p <$> TIO.readFile (root </> p)
          g <- loadGraph graphPath
          let ms = measures (groundTruth files) (graphFacts (normalise root) g)
          printf "COBOL corpus oracle: %d COBOL files, %d programs on disk\n"
            (Set.size (gtFiles (groundTruth files))) (Set.size (gtPrograms (groundTruth files)))
          mapM_ (putStrLn . render) ms
          filter (not . measurePasses) ms `shouldBe` []
      _ -> pendingWith "set GRAPHOS_FIDELITY_ROOT and GRAPHOS_FIDELITY_GRAPH to run the COBOL corpus oracle"

  it "Bunch builds of the reference corpus (GRAPHOS_COBOL_BUNCH_OUTS)" $ do
    mOuts <- lookupEnv "GRAPHOS_COBOL_BUNCH_OUTS"
    mRoot <- lookupEnv "GRAPHOS_FIDELITY_ROOT"
    case (fmap (T.splitOn ":" . T.pack) mOuts, mRoot) of
      (Just [o1, o2], Just root) -> do
        let d1 = T.unpack o1; d2 = T.unpack o2
        report <- TIO.readFile (d1 </> "GRAPH_REPORT.md")
        let quality = [ l | l <- T.lines report, "Partition quality (" `T.isInfixOf` l ]
        when (null quality) $ expectationFailure "GRAPH_REPORT.md has no partition-quality line"
        unless (any ("Partition quality (bunch" `T.isInfixOf`) quality) $
          expectationFailure ("Bunch did not run: " ++ T.unpack (T.unlines quality))
        let mq = [ v | l <- quality, (_, r) <- [T.breakOnEnd "MQ = " l], not (T.null r)
                     , [(v, _)] <- [reads (T.unpack (T.takeWhile (\c -> not (isSpace c) && c /= ',') r)) :: [(Double, String)]] ]
        putStrLn ("Bunch: " ++ T.unpack (T.unlines quality))
        mq `shouldSatisfy` any (> 0)
        g1 <- loadGraph (d1 </> "graph.json")
        g2 <- loadGraph (d2 </> "graph.json")
        let rootN = normalise root
            -- The community of every source file (COBOL or not: a COBOL
            -- file that calls the C++ functions of cpp/ may share a module
            -- with them alone); external placeholders are not files.
            commOfAll g = Map.fromListWith min
              [ (relPath rootN (T.unpack sf), c)
              | n <- Map.elems (gNodes g), let sf = toText (nodeSourceFile n)
              , not (T.null sf), not ("external:" `T.isPrefixOf` sf)
              , Just c <- [nodeCommunityId n] ]
            commOf = Map.filterWithKey (\f _ -> isCobol f) . commOfAll
            c1 = commOf g1
            filesOf = Map.fromListWith (++) [ (c, [f]) | (f, c) <- Map.toList (commOfAll g1) ]
            facts = graphFacts rootN g1
            connected = Set.fromList (concat [ [a, b] | (a, b) <- Set.toList (Set.unions
                          [gfCopyPairs facts, gfCallPairs facts]) ])
            alone = [ f | f <- Set.toList connected
                        , Just c <- [Map.lookup f c1]
                        , length (Map.findWithDefault [] c filesOf) < 2 ]
        alone `shouldBe` []
        c1 `shouldBe` commOf g2
      (Nothing, _) -> pendingWith "set GRAPHOS_COBOL_BUNCH_OUTS (two output dirs, ':'-separated) and GRAPHOS_FIDELITY_ROOT"
      _ -> expectationFailure "GRAPHOS_COBOL_BUNCH_OUTS needs two directories and GRAPHOS_FIDELITY_ROOT the corpus"

  it "LSP build of the reference corpus (GRAPHOS_COBOL_LSP_OUT / GRAPHOS_COBOL_LSP_LOG)" $ do
    mOut <- lookupEnv "GRAPHOS_COBOL_LSP_OUT"
    mLog <- lookupEnv "GRAPHOS_COBOL_LSP_LOG"
    mRoot <- lookupEnv "GRAPHOS_FIDELITY_ROOT"
    case (mOut, mLog, mRoot) of
      (Just out, Just logPath, Just root) -> do
        buildLog <- TIO.readFile logPath
        let capLines = filter ("[lsp] Server capabilities:" `T.isInfixOf`) (T.lines buildLog)
        when (null capLines) $ expectationFailure "no connect-time capability line in the LSP build log"
        capLines `shouldSatisfy` any ("documentSymbol=True" `T.isInfixOf`)
        report <- TIO.readFile (out </> "GRAPH_REPORT.md")
        let lspErrors = [ l | l <- T.lines report, "Files with extraction errors:" `T.isInfixOf` l
                            , " lsp " `T.isInfixOf` (l <> " ") || "lsp)" `T.isInfixOf` l ]
        lspErrors `shouldBe` []
        paths <- listCobol root
        files <- forM paths $ \p -> (,) p <$> TIO.readFile (root </> p)
        g <- loadGraph (out </> "graph.json")
        let gt = groundTruth files
            programCob = Set.filter ((== ".cob") . map toLower . takeExtension) (gtProgramFiles gt)
            rootN = normalise root
            withSymbol = Set.fromList
              [ relPath rootN (T.unpack (toText (nodeSourceFile n)))
              | n <- Map.elems (gNodes g), nodeLineStart n /= Nothing || nodeKind n /= Nothing ]
            covered = Set.size (Set.intersection programCob withSymbol)
            share = fromIntegral covered / fromIntegral (max 1 (Set.size programCob)) :: Double
        printf "LSP: %d of %d .cob files that declare a program have a symbol node (%.4f)\n"
          covered (Set.size programCob) share
        share `shouldSatisfy` (>= 0.95)
      (Nothing, _, _) -> pendingWith "set GRAPHOS_COBOL_LSP_OUT, GRAPHOS_COBOL_LSP_LOG and GRAPHOS_FIDELITY_ROOT"
      _ -> expectationFailure "GRAPHOS_COBOL_LSP_OUT needs GRAPHOS_COBOL_LSP_LOG and GRAPHOS_FIDELITY_ROOT"
