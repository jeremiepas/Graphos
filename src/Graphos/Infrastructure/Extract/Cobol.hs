{-# LANGUAGE OverloadedStrings #-}
-- | COBOL extraction (cobol-language-support, design D1 "Lexical extraction",
-- D3, D4, D5; cobol-tree-sitter-grammar, design D2, D3).
--
-- Definitions come from the parse tree of the compiled @cobol@ grammar
-- ("Graphos.Infrastructure.Extract.TreeSitter.CobolGrammar"): the program
-- names (@program_name@ of each @identification_division@) and, at @fine@
-- granularity, the @section_header@ / @paragraph_header@ nodes outside error
-- regions. Everything else is read by the lexical scanner of
-- "Graphos.Domain.Cobol": the @COPY@, @CALL "…"@ and @SET … TO ENTRY "…"@
-- sites (pseudo-text and GnuCOBOL usages leave error regions that swallow
-- them, gate 1.3 of cobol-language-support), the @END PROGRAM@ markers from
-- which the program spans and their nesting are rebuilt, and the
-- @FUNCTION-ID@ definitions (the grammar's start rule has no
-- @function_definition@).
--
-- Lexical fallback (design D3): a lexical label is kept on every line the
-- tree did not parse as part of a procedure division (inside an error region,
-- or with no procedure division outside error regions at all), and a file's
-- lexical programs when the tree's program names differ from the lexical
-- reader's; with no tree at all (a parse past the time limit), the
-- whole file is read lexically. So @fine@ never gets worse than the lexical
-- extractor.
--
-- The result holds the module node, one @Program@ / @Function@ node per
-- definition (contained in its file or its enclosing program), @Section@ and
-- @Paragraph@ nodes at @fine@, one @imports@ edge per copybook resolved in the
-- corpus, and one pending call per call site for the build stage
-- ('Graphos.UseCase.CallResolution'). The module node carries the @COPY@
-- counts (@cobol_copies@), the source format (@cobol_format@) and the number
-- of parse-error regions of the tree (@cobol_parse_errors@).
module Graphos.Infrastructure.Extract.Cobol
  ( cobolExtraction
  , cobolExtractionWith
  , cobolModuleId
  , cobolCopyCounts
  , cobolParseErrorCounts
  , cobolParseErrorLine
  , TreeDefinitions(..)
  , treeDefinitions
  , treeParsedLine
  ) where

import Data.Aeson (Value(..), object, (.=))
import qualified Data.Aeson.KeyMap as KM
import Data.Bits ((.|.))
import Data.List (nub, sortOn)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Short (fromText)
import System.FilePath (takeFileName)
import System.IO.Unsafe (unsafePerformIO)

import Graphos.Domain.Cobol
import Graphos.Domain.Extraction (ImportContext(..))
import Graphos.Domain.Types
import Graphos.Infrastructure.Extract.TreeSitter.CobolGrammar (CobolParse(..), parseCobol)
import Graphos.Infrastructure.Extract.TreeSitter.Core
  ( TSNodeInfo(..), extractedSourceFile, makeNodeId, truncateText, defaultTruncationBudget )

-- | The module node id of a COBOL file: the id every other file's @imports@
-- edge to it uses.
cobolModuleId :: FilePath -> NodeId
cobolModuleId f =
  makeNodeId (extractedSourceFile f) "Module" (truncateText defaultTruncationBudget (T.pack (takeFileName f)))

-- | The extraction of one COBOL file, parsed here with the compiled grammar.
-- The parse is a function of the text alone (each call builds and frees its
-- own parser), which is what makes this wrapper pure; the extract stage
-- parses the file bytes itself and calls 'cobolExtractionWith'.
cobolExtraction :: ImportContext -> Granularity -> CobolFormat -> FilePath -> Text -> Extraction
cobolExtraction ctx gran fmt file content =
  cobolExtractionWith (unsafePerformIO (parseCobol fmt (TE.encodeUtf8 content))) ctx gran fmt file content
{-# NOINLINE cobolExtraction #-}

-- | The extraction of one COBOL file from its parse (if any) and its text.
cobolExtractionWith :: Maybe CobolParse -> ImportContext -> Granularity -> CobolFormat -> FilePath -> Text -> Extraction
cobolExtractionWith mParse ctx gran fmt file content =
  Extraction (Map.fromList [ (nodeId n, n) | n <- nodes ])
             (Map.fromList [ (edgeId e, e) | e <- edges ])
             []
             pending
  where
    sf = extractedSourceFile file
    srcFile = fromText (T.pack file)
    lastLine = max 1 (length (T.lines content))
    sites = cobolSites fmt content
    modId = cobolModuleId file

    defs = cobolDefinitions fmt content
    tree = treeDefinitions . cpRoot <$> mParse
    -- Design D3, the lexical fallback: the tree's programs when they carry
    -- the same names, in the same order, as the lexical reader's (so node
    -- ids are the lexical extractor's), else this file's lexical programs;
    -- the tree's labels, plus each lexical label on a line the tree did not
    -- parse (outside every procedure division read outside error regions,
    -- or inside an error region), so a file with no such procedure division
    -- keeps all its lexical labels and @fine@ never gets worse.
    starts = case tree of
      Just td | map psName (tdPrograms td) == map psName (cdPrograms defs) -> tdPrograms td
      _ -> cdPrograms defs
    labels = case tree of
      Just td ->
        let treeLines = map plLine (tdLabels td)
            kept = [ l | l <- cdLabels defs, not (treeParsedLine td (plLine l)), plLine l `notElem` treeLines ]
        in sortOn plLine (tdLabels td ++ kept)
      Nothing -> cdLabels defs
    functions = cdFunctions defs
    spans = programSpans (starts ++ functions) sites lastLine
    kindOf = Map.fromList ([ ((psName s, psLine s), "Program" :: Text) | s <- starts ]
                           ++ [ ((psName s, psLine s), "Function") | s <- functions ])
    -- The node id of the span at an index of 'spans' (its parent, or the
    -- innermost span of a line), or the module node.
    idAt = Map.fromList (zip [0 :: Int ..] spanIds)
    ownerOf = maybe modId (\i -> Map.findWithDefault modId i idAt)

    -- Ids: name-keyed, a later homonym in the same file keyed with its line.
    spanIds :: [NodeId]
    spanIds = reverse (snd (foldl' assign (Map.empty, []) spans))
      where
        assign (seen, acc) sp =
          let kind = Map.findWithDefault "Program" (spName sp, spStart sp) kindOf
              base = makeNodeId sf kind (spName sp)
              nid = if Map.member base seen then base <> "@" <> T.pack (show (spStart sp)) else base
          in (Map.insert base () seen, nid : acc)

    programNodes =
      [ definitionNode nid (Map.findWithDefault "Program" (spName sp, spStart sp) kindOf) (spName sp) (spStart sp) (spEnd sp)
      | (nid, sp) <- zip spanIds spans ]
    programContains =
      [ containEdge (ownerOf (spParent sp)) nid | (nid, sp) <- zip spanIds spans ]

    -- Sections and paragraphs at fine granularity, in their innermost program.
    fineParts
      | gran /= GranularityFine = []
      | otherwise =
          [ (definitionNode pid kind name line line, containEdge owner pid)
          | ProcedureLabel lk name line <- labels
          , let kind = case lk of LabelSection -> "Section"; LabelParagraph -> "Paragraph"
                owner = ownerOf (innermostSpan spans line)
                pid = makeNodeId sf kind (name <> "@" <> T.pack (show line)) ]

    -- COPY: one imports edge per resolved copybook.
    copyIdx = copyIndex (icCobolFiles ctx)
    copyOutcomes = [ resolveCopy copyIdx file (csName s) | s <- sites, csKind s == SiteCopy ]
    copyTargets = nub [ f | CopyFile f <- copyOutcomes ]
    copyEdges = [ importEdge modId (cobolModuleId f) | f <- copyTargets ]
    nResolved = length [ () | CopyFile _ <- copyOutcomes ]
    nAmbiguous = length [ () | CopyAmbiguous _ <- copyOutcomes ]
    nUnresolved = length [ () | CopyUnresolved <- copyOutcomes ]

    -- CALL / ENTRY: one pending record per site, from its innermost program.
    pending =
      [ PendingCall caller modId (csName s) [] (Just rel) ScopeImport
      | s <- sites
      , Just rel <- [relationOf (csKind s)]
      , let caller = ownerOf (innermostSpan spans (csLine s)) ]
    relationOf SiteCall  = Just Calls
    relationOf SiteEntry = Just References
    relationOf _         = Nothing

    moduleNode = (definitionNode modId "Module" (T.pack (takeFileName file)) 1 lastLine)
      { nodeSignature = Nothing
      , nodeExtra = Just $ object $
          [ "cobol_copies" .= object [ "resolved" .= nResolved, "ambiguous" .= nAmbiguous
                                     , "unresolved" .= nUnresolved ]
          , "cobol_format" .= (case fmt of CobolFree -> "free" :: Text; CobolFixed -> "fixed") ]
          ++ [ "cobol_parse_errors" .= cpErrors p | Just p <- [mParse] ]
      , nodePresentBits = bitNodeLineStart .|. bitNodeLineEnd .|. bitNodeKind .|. bitNodeExtra }

    nodes = moduleNode : programNodes ++ map fst fineParts
    edges = programContains ++ map snd fineParts ++ copyEdges

    definitionNode nid kind name from to = Node
      { nodeId = nid
      , nodeLabel = fromText name
      , nodeFileType = CodeFile
      , nodeSourceFile = srcFile
      , nodeSource = Nothing
      , nodeLineStart = Just from
      , nodeLineEnd = Just to
      , nodeSignature = Nothing
      , nodeCommunityId = Nothing
      , nodeDegree = Nothing
      , nodeIsBridge = Nothing
      , nodeExtra = Nothing
      , nodeKind = Just (fromText kind)
      , nodePresentBits = bitNodeLineStart .|. bitNodeLineEnd .|. bitNodeKind }

containEdge :: NodeId -> NodeId -> Edge
containEdge src tgt = Edge
  { edgeId = EdgeId (src <> "->" <> tgt <> ":contains")
  , edgeSource = src, edgeTarget = tgt, edgeRelation = Contains
  , edgeConfidence = Confidence 1.0, edgeWeight = 1.0, edgeExtra = Nothing }

importEdge :: NodeId -> NodeId -> Edge
importEdge src tgt = Edge
  { edgeId = EdgeId (src <> "->" <> tgt <> ":imports")
  , edgeSource = src, edgeTarget = tgt, edgeRelation = Imports
  , edgeConfidence = Confidence 1.0, edgeWeight = 1.0, edgeExtra = Nothing }

-- | Sum of the @COPY@ counts the module nodes of an extraction carry:
-- (resolved, ambiguous, unresolved).
cobolCopyCounts :: Extraction -> (Int, Int, Int)
cobolCopyCounts ex = foldl' add (0, 0, 0) (Map.elems (extractionNodes ex))
  where
    add (a, b, c) n = case nodeExtra n of
      Just (Object o) | Just (Object v) <- KM.lookup "cobol_copies" o ->
        (a + num "resolved" v, b + num "ambiguous" v, c + num "unresolved" v)
      _ -> (a, b, c)
    num k v = case KM.lookup k v of
      Just (Number x) -> round x
      _ -> 0

-- | (COBOL files whose tree has a parse error, COBOL files parsed with the
-- grammar) over the module nodes of an extraction, for the extract stage's
-- log line.
cobolParseErrorCounts :: Extraction -> (Int, Int)
cobolParseErrorCounts ex = foldl' add (0, 0) (Map.elems (extractionNodes ex))
  where
    add (withErrors, parsed) n = case nodeExtra n of
      Just (Object o) | Just (Number x) <- KM.lookup "cobol_parse_errors" o ->
        (if x > 0 then withErrors + 1 else withErrors, parsed + 1)
      _ -> (withErrors, parsed)

-- | The extract stage's log line: @COBOL parse errors: N of M COBOL files
-- parsed with errors@, or nothing when no tree has an error.
cobolParseErrorLine :: Extraction -> Maybe Text
cobolParseErrorLine ex
  | withErrors > 0 = Just ("COBOL parse errors: " <> T.pack (show withErrors) <> " of "
                           <> T.pack (show parsed) <> " COBOL files parsed with errors")
  | otherwise = Nothing
  where (withErrors, parsed) = cobolParseErrorCounts ex

-- | What a COBOL parse tree defines.
data TreeDefinitions = TreeDefinitions
  { tdPrograms     :: ![ProgramStart]
    -- ^ the first @program_name@ of each @identification_division@, error
    -- regions included (in @PROGRAM-ID. X IS RECURSIVE.@ the grammar wraps
    -- the real name in an @ERROR@ node and reads @RECURSIVE@ as a second
    -- @program_name@)
  , tdLabels       :: ![ProcedureLabel]
    -- ^ the @section_header@ / @paragraph_header@ nodes outside error regions
  , tdProcedureSpans :: ![(Int, Int)]
    -- ^ the lines of each @procedure_division@ outside error regions
  , tdErrorSpans   :: ![(Int, Int)]
    -- ^ the lines of each outermost @ERROR@ node
  } deriving (Eq, Show)

-- | Whether the tree read a line as part of a procedure division: inside a
-- 'tdProcedureSpans' span and no 'tdErrorSpans' span.
treeParsedLine :: TreeDefinitions -> Int -> Bool
treeParsedLine td l = any (holds l) (tdProcedureSpans td) && not (any (holds l) (tdErrorSpans td))
  where holds x (a, b) = a <= x && x <= b

-- | Read the definitions of a parse tree, in source order. Lines are 1-based.
treeDefinitions :: TSNodeInfo -> TreeDefinitions
treeDefinitions root =
  TreeDefinitions (programsOf root) (labelsOf root) (procSpans root) (errorSpans root)
  where
    line n = tsnStartRow n + 1
    lineSpan n = (line n, tsnEndRow n + 1)
    isError n = tsnType n == "ERROR"

    programsOf n
      | tsnType n == "identification_division" =
          [ ProgramStart name (line p) | p : _ <- [filter ((== "program_name") . tsnType) (preorder n)]
                                       , let name = programName (tsnText p), not (T.null name) ]
      | otherwise = concatMap programsOf (tsnChildren n)
    programName t = let s = T.strip t in
      if T.length s >= 2 && T.head s `elem` ['"', '\''] && T.last s == T.head s
        then T.strip (T.init (T.tail s)) else s

    labelsOf n
      | isError n = []
      | tsnType n == "section_header" = [ ProcedureLabel LabelSection nm (line n) | Just nm <- [labelName n] ]
      | tsnType n == "paragraph_header" = [ ProcedureLabel LabelParagraph nm (line n) | Just nm <- [labelName n] ]
      | otherwise = concatMap labelsOf (tsnChildren n)
    labelName n = case T.words (T.map (\c -> if c == '.' then ' ' else c) (tsnText n)) of
      (w : _) -> Just w
      [] -> Nothing

    procSpans n
      | isError n = []
      | tsnType n == "procedure_division" = [lineSpan n]
      | otherwise = concatMap procSpans (tsnChildren n)

    errorSpans n
      | isError n = [lineSpan n]
      | otherwise = concatMap errorSpans (tsnChildren n)

    preorder n = n : concatMap preorder (tsnChildren n)
