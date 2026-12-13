{-# LANGUAGE OverloadedStrings #-}
-- | COBOL extraction (cobol-language-support, design D1 "Lexical extraction",
-- D3, D4, D5).
--
-- Everything is read by the lexical scanner of "Graphos.Domain.Cobol": the
-- @PROGRAM-ID@ / @FUNCTION-ID@ definitions, the @END PROGRAM@ markers from
-- which the program spans and their nesting are rebuilt, the section and
-- paragraph headers (at @fine@ granularity), and the @COPY@, @CALL "…"@ and
-- @SET … TO ENTRY "…"@ sites. No tree-sitter grammar is involved: the
-- vendored runtime reads ABI 11 only and the COBOL grammar does not
-- regenerate at that ABI (gate 1.2).
--
-- The result holds the module node, one @Program@ / @Function@ node per
-- definition (contained in its file or its enclosing program), @Section@ and
-- @Paragraph@ nodes at @fine@, one @imports@ edge per copybook resolved in the
-- corpus, and one pending call per call site for the build stage
-- ('Graphos.UseCase.CallResolution'). The module node carries the @COPY@
-- counts (@cobol_copies@) and the source format (@cobol_format@).
module Graphos.Infrastructure.Extract.Cobol
  ( cobolExtraction
  , cobolModuleId
  , cobolCopyCounts
  ) where

import Data.Aeson (Value(..), object, (.=))
import qualified Data.Aeson.KeyMap as KM
import Data.Bits ((.|.))
import Data.List (nub)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Short (fromText)
import System.FilePath (takeFileName)

import Graphos.Domain.Cobol
import Graphos.Domain.Extraction (ImportContext(..))
import Graphos.Domain.Types
import Graphos.Infrastructure.Extract.TreeSitter.Core
  ( extractedSourceFile, makeNodeId, truncateText, defaultTruncationBudget )

-- | The module node id of a COBOL file: the id every other file's @imports@
-- edge to it uses.
cobolModuleId :: FilePath -> NodeId
cobolModuleId f =
  makeNodeId (extractedSourceFile f) "Module" (truncateText defaultTruncationBudget (T.pack (takeFileName f)))

-- | The extraction of one COBOL file.
cobolExtraction :: ImportContext -> Granularity -> CobolFormat -> FilePath -> Text -> Extraction
cobolExtraction ctx gran fmt file content =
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
    starts = cdPrograms defs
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
          | ProcedureLabel lk name line <- cdLabels defs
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
      , nodeExtra = Just $ object
          [ "cobol_copies" .= object [ "resolved" .= nResolved, "ambiguous" .= nAmbiguous
                                     , "unresolved" .= nUnresolved ]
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
