{-# LANGUAGE OverloadedStrings #-}
-- | COBOL extraction (cobol-language-support, design D1 "Hybrid extraction",
-- D3, D4, D5).
--
-- The parse tree gives the programs (the @program_name@ of each
-- @identification_division@) and, at @fine@ granularity, the sections and
-- paragraphs. The lexical scanner of "Graphos.Domain.Cobol" gives the
-- @END PROGRAM@ markers, from which the program spans and their nesting are
-- rebuilt, and the @COPY@, @CALL "…"@ and @SET … TO ENTRY "…"@ sites, which
-- the grammar's error regions would otherwise swallow. @FUNCTION-ID@ comes
-- from the lexical scanner too: the grammar's start rule has no function
-- definition.
--
-- The result holds the module node, one @Program@ / @Function@ node per
-- definition (contained in its file or its enclosing program), @Section@ and
-- @Paragraph@ nodes at @fine@, one @imports@ edge per copybook resolved in the
-- corpus, and one pending call per call site for the build stage
-- ('Graphos.UseCase.CallResolution'). The module node carries the @COPY@
-- counts (@cobol_copies@) and the number of parse-error regions
-- (@cobol_parse_errors@).
module Graphos.Infrastructure.Extract.TreeSitter.Cobol
  ( cobolExtraction
  , cobolModuleId
  , cobolCopyCounts
  , cobolParseErrorFiles
  ) where

import Data.Aeson (Value(..), object, (.=))
import qualified Data.Aeson.KeyMap as KM
import Data.Bits ((.|.))
import Data.Char (isAlphaNum)
import Data.List (nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Short (fromText)
import System.FilePath (takeFileName)

import Graphos.Domain.Cobol
import Graphos.Domain.Extraction (ImportContext(..))
import Graphos.Domain.Types
import Graphos.Infrastructure.Extract.TreeSitter.Core
  ( TSNodeInfo(..), extractedSourceFile, makeNodeId, truncateText, defaultTruncationBudget )

-- | The module node id of a COBOL file: the id every other file's @imports@
-- edge to it uses.
cobolModuleId :: FilePath -> NodeId
cobolModuleId f =
  makeNodeId (extractedSourceFile f) "Module" (truncateText defaultTruncationBudget (T.pack (takeFileName f)))

-- | The extraction of one COBOL file.
cobolExtraction :: ImportContext -> Granularity -> CobolFormat -> FilePath -> Text -> [TSNodeInfo] -> Extraction
cobolExtraction ctx gran fmt file content roots =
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

    -- Programs from the tree, functions from the scanner.
    starts = treeProgramStarts roots
    functions = functionIds fmt content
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
          | (kind, name, line) <- procedureLabels roots
          , let owner = ownerOf (innermostSpan spans line)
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
      [ PendingCall caller modId (csName s) [] (Just rel)
      | s <- sites
      , Just rel <- [relationOf (csKind s)]
      , let caller = ownerOf (innermostSpan spans (csLine s)) ]
    relationOf SiteCall  = Just Calls
    relationOf SiteEntry = Just References
    relationOf _         = Nothing

    errorRegions = length (concatMap (collect (\n -> tsnType n == "ERROR")) roots)

    moduleNode = (definitionNode modId "Module" (T.pack (takeFileName file)) 1 lastLine)
      { nodeSignature = Nothing
      , nodeExtra = Just $ object
          [ "cobol_copies" .= object [ "resolved" .= nResolved, "ambiguous" .= nAmbiguous
                                     , "unresolved" .= nUnresolved ]
          , "cobol_parse_errors" .= errorRegions
          , "cobol_format" .= (case fmt of CobolFree -> "free" :: Text; CobolFixed -> "fixed") ]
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

-- | Program starts in the tree: the @program_name@ of every
-- @identification_division@, at the division's line. Error regions are
-- searched too.
treeProgramStarts :: [TSNodeInfo] -> [ProgramStart]
treeProgramStarts = concatMap go
  where
    go n
      | tsnType n == "identification_division" =
          [ ProgramStart (cleanName (tsnText c)) (tsnStartRow n + 1)
          | c <- tsnChildren n, tsnType c == "program_name" ]
      | otherwise = concatMap go (tsnChildren n)

-- | @FUNCTION-ID. name@ lines, read lexically (the grammar has no function
-- definition at its start rule).
functionIds :: CobolFormat -> Text -> [ProgramStart]
functionIds fmt content =
  [ ProgramStart name n
  | (n, line) <- zip [1 ..] (T.lines content)
  , let code = T.stripStart (codeArea line)
  , T.toUpper (T.take 12 code) == "FUNCTION-ID."
  , let name = cleanName (T.takeWhile isNameChar (T.stripStart (T.drop 12 code)))
  , not (T.null name) ]
  where
    isNameChar c = isAlphaNum c || c == '-' || c == '_' || c == '"'
    codeArea line = case fmt of
      CobolFree -> line
      CobolFixed
        | T.length line >= 7 && T.index line 6 `elem` ("*/" :: String) -> ""
        | otherwise -> T.drop 7 line

-- | Section and paragraph headers of the procedure division:
-- (kind, name, line).
procedureLabels :: [TSNodeInfo] -> [(Text, Text, Int)]
procedureLabels = concatMap go
  where
    go n = case tsnType n of
      "section_header"   -> [ ("Section", headerName n, tsnStartRow n + 1) ]
      "paragraph_header" -> [ ("Paragraph", headerName n, tsnStartRow n + 1) ]
      _                  -> concatMap go (tsnChildren n)
    headerName n = cleanName (T.takeWhile (\c -> isAlphaNum c || c == '-' || c == '_') (T.stripStart (tsnText n)))

-- | A program name without quotes or surrounding space.
cleanName :: Text -> Text
cleanName = T.strip . T.filter (/= '"') . T.filter (/= '\'')

collect :: (TSNodeInfo -> Bool) -> TSNodeInfo -> [TSNodeInfo]
collect p n = [ n | p n ] ++ concatMap (collect p) (tsnChildren n)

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

-- | (COBOL files parsed, of which with at least one parse-error region).
cobolParseErrorFiles :: Extraction -> (Int, Int)
cobolParseErrorFiles ex =
  let counts = mapMaybe errorsOf (Map.elems (extractionNodes ex))
  in (length counts, length (filter (> 0) counts))
  where
    errorsOf n = case nodeExtra n of
      Just (Object o) | Just (Number x) <- KM.lookup "cobol_parse_errors" o -> Just (round x :: Int)
      _ -> Nothing
