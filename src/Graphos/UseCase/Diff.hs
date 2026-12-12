{-# LANGUAGE OverloadedStrings #-}
-- | @graphos diff OLD NEW@ (consumable-graph-outputs, graph-diff-cli):
-- per-file rollups of added / removed / changed symbols over the Domain
-- 'graphDiffWithChanges', @--scope@ glob filtering, and the two text
-- renderings of one rollup structure (markdown report, single JSON
-- document). The canvas rendering lives in "Graphos.Infrastructure.Export.Canvas"
-- and consumes 'fileStatuses'.
module Graphos.UseCase.Diff
  ( -- * Rollup
    SymbolRef(..)
  , ChangedSymbol(..)
  , FileDiff(..)
  , EdgeRef(..)
  , DiffSummary(..)
  , DiffReport(..)
  , computeDiff
  , diffIsEmpty
  , noSourceFile
    -- * File status (diff canvas)
  , FileStatus(..)
  , fileStatusName
  , fileStatuses
    -- * Rendering
  , defaultMaxRowsPerFile
  , renderDiffMarkdown
  , diffReportJSON
  , renderDiffJSON
  ) where

import Data.Aeson (Value, object, (.=), encode)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import Data.Text.Short (toText)

import Graphos.Domain.Graph.Core (Graph(..))
import Graphos.Domain.Graph.Diff (FullDiff(..), NodeChange(..), changedFieldName, graphDiffWithChanges)
import Graphos.Domain.Types
import Graphos.UseCase.Subgraph (matchSeedPattern)

-- | A symbol as the report names it.
data SymbolRef = SymbolRef
  { symId   :: !NodeId
  , symName :: !Text
  , symKind :: !(Maybe Text)
  , symFile :: !Text
  } deriving (Eq, Show)

-- | A changed symbol (rendered from its NEW version) and which fields moved.
data ChangedSymbol = ChangedSymbol
  { csSymbol :: !SymbolRef
  , csFields :: ![Text]
  } deriving (Eq, Show)

-- | All differences attributed to one source file.
data FileDiff = FileDiff
  { fdFile    :: !Text
  , fdAdded   :: ![SymbolRef]
  , fdRemoved :: ![SymbolRef]
  , fdChanged :: ![ChangedSymbol]
  } deriving (Eq, Show)

data EdgeRef = EdgeRef
  { erSource   :: !NodeId
  , erTarget   :: !NodeId
  , erRelation :: !Text
  } deriving (Eq, Ord, Show)

data DiffSummary = DiffSummary
  { dsAdded        :: !Int
  , dsRemoved      :: !Int
  , dsChanged      :: !Int
  , dsFiles        :: !Int
  , dsEdgesAdded   :: !Int
  , dsEdgesRemoved :: !Int
  } deriving (Eq, Show)

data DiffReport = DiffReport
  { drOld          :: !Text      -- ^ display name of OLD (set by the caller)
  , drNew          :: !Text      -- ^ display name of NEW
  , drScope        :: ![Text]
  , drSummary      :: !DiffSummary
  , drFiles        :: ![FileDiff]   -- ^ sorted by path
  , drEdgesAdded   :: ![EdgeRef]    -- ^ sorted
  , drEdgesRemoved :: ![EdgeRef]
  } deriving (Eq, Show)

-- | File key for nodes without a @source_file@ (external packages, concepts).
noSourceFile :: Text
noSourceFile = "(no source file)"

fileOf :: Node -> Text
fileOf n = let f = toText (nodeSourceFile n) in if T.null f then noSourceFile else f

symbolOf :: Node -> SymbolRef
symbolOf n = SymbolRef
  { symId   = nodeId n
  , symName = toText (nodeLabel n)
  , symKind = toText <$> nodeKind n
  , symFile = fileOf n
  }

-- | Compare two graphs. @scope@ is a list of glob patterns over
-- @source_file@ (same semantics as @subgraph --path@); empty = everything.
-- An edge is in scope when either endpoint's file is. Cost: the Domain diff
-- (O(n + m) map algebra) plus one pass over the differences.
computeDiff :: [Text] -> Graph -> Graph -> DiffReport
computeDiff scope old new = DiffReport
  { drOld          = ""
  , drNew          = ""
  , drScope        = scope
  , drSummary      = DiffSummary
      { dsAdded        = sum (map (length . fdAdded) files)
      , dsRemoved      = sum (map (length . fdRemoved) files)
      , dsChanged      = sum (map (length . fdChanged) files)
      , dsFiles        = length files
      , dsEdgesAdded   = length edgesAdded
      , dsEdgesRemoved = length edgesRemoved
      }
  , drFiles        = files
  , drEdgesAdded   = edgesAdded
  , drEdgesRemoved = edgesRemoved
  }
  where
    FullDiff base changed = graphDiffWithChanges old new

    inScope f
      | null scope = True
      | f == noSourceFile = False
      | otherwise = any (`matchSeedPattern` f) scope

    added   = [ s | n <- Map.elems (diffAddedNodes base), let s = symbolOf n, inScope (symFile s) ]
    removed = [ s | n <- Map.elems (diffRemovedNodes base), let s = symbolOf n, inScope (symFile s) ]
    changes = [ ChangedSymbol s (map changedFieldName (ncFields c))
              | c <- Map.elems changed, let s = symbolOf (ncNew c), inScope (symFile s) ]

    perFile :: Map Text FileDiff
    perFile = Map.fromListWith mergeFd $
         [ (symFile s, FileDiff (symFile s) [s] [] []) | s <- added ]
      ++ [ (symFile s, FileDiff (symFile s) [] [s] []) | s <- removed ]
      ++ [ (symFile (csSymbol c), FileDiff (symFile (csSymbol c)) [] [] [c]) | c <- changes ]
    mergeFd a b = a { fdAdded   = fdAdded a ++ fdAdded b
                    , fdRemoved = fdRemoved a ++ fdRemoved b
                    , fdChanged = fdChanged a ++ fdChanged b }
    sortSyms = sortOn (\s -> (symName s, symId s))
    files = [ fd { fdAdded   = sortSyms (fdAdded fd)
                 , fdRemoved = sortSyms (fdRemoved fd)
                 , fdChanged = sortOn (\c -> (symName (csSymbol c), symId (csSymbol c))) (fdChanged fd) }
            | fd <- Map.elems perFile ]

    endpointFile nid = case Map.lookup nid (gNodes new) of
      Just n  -> fileOf n
      Nothing -> maybe noSourceFile fileOf (Map.lookup nid (gNodes old))
    edgeInScope e = null scope || inScope (endpointFile (edgeSource e)) || inScope (endpointFile (edgeTarget e))
    edgeRef e = EdgeRef (edgeSource e) (edgeTarget e) (relationToText (edgeRelation e))
    edgesAdded   = Set.toList (Set.fromList [ edgeRef e | e <- Map.elems (diffAddedEdges base), edgeInScope e ])
    edgesRemoved = Set.toList (Set.fromList [ edgeRef e | e <- Map.elems (diffRemovedEdges base), edgeInScope e ])

-- | True when the (scoped) report has no difference at all.
diffIsEmpty :: DiffReport -> Bool
diffIsEmpty r = null (drFiles r) && null (drEdgesAdded r) && null (drEdgesRemoved r)

-- ───────────────────────────────────────────────
-- File status
-- ───────────────────────────────────────────────

-- | Change status of a file for the diff canvas: a file absent from OLD is
-- added, absent from NEW removed, otherwise changed.
data FileStatus = FileAdded | FileRemoved | FileChanged
  deriving (Eq, Ord, Show, Enum, Bounded)

fileStatusName :: FileStatus -> Text
fileStatusName FileAdded   = "added"
fileStatusName FileRemoved = "removed"
fileStatusName FileChanged = "changed"

-- | Status of every file carrying a difference in the report, in path order.
fileStatuses :: Graph -> Graph -> DiffReport -> [(Text, FileStatus)]
fileStatuses old new r =
  [ (f, status f) | f <- map fdFile (drFiles r), f /= noSourceFile ]
  where
    filesOf g = Set.fromList (map fileOf (Map.elems (gNodes g)))
    oldFiles = filesOf old
    newFiles = filesOf new
    status f
      | not (f `Set.member` oldFiles) = FileAdded
      | not (f `Set.member` newFiles) = FileRemoved
      | otherwise                     = FileChanged

-- ───────────────────────────────────────────────
-- Markdown
-- ───────────────────────────────────────────────

-- | Default per-file row cap of the markdown report (spec Act: cap with an
-- explicit "and N more" line, never silently).
defaultMaxRowsPerFile :: Int
defaultMaxRowsPerFile = 50

-- | Markdown report: header, summary table, then one section per file
-- listing its added / removed / changed symbols. @maxRows <= 0@ = no cap.
renderDiffMarkdown :: Int -> DiffReport -> Text
renderDiffMarkdown maxRows r = T.unlines $
     [ "# Graph diff"
     , ""
     , "- Old: " <> code (drOld r)
     , "- New: " <> code (drNew r)
     ]
  ++ [ "- Scope: " <> T.intercalate ", " (map code (drScope r)) | not (null (drScope r)) ]
  ++ [ ""
     , "## Summary"
     , ""
     , "| Added | Removed | Changed | Files | Edges added | Edges removed |"
     , "|---:|---:|---:|---:|---:|---:|"
     , "| " <> T.intercalate " | " (map tshow
          [dsAdded s, dsRemoved s, dsChanged s, dsFiles s, dsEdgesAdded s, dsEdgesRemoved s]) <> " |"
     , ""
     ]
  ++ (if diffIsEmpty r then ["No differences."] else fileSections)
  where
    s = drSummary r
    fileSections = case drFiles r of
      [] -> ["No symbol differences (edge changes only)."]
      fs -> ["## Files", ""] ++ concatMap fileSection fs
    fileSection fd =
      let rows = [ row "added" sym "" | sym <- fdAdded fd ]
              ++ [ row "removed" sym "" | sym <- fdRemoved fd ]
              ++ [ row "changed" (csSymbol c) (T.intercalate ", " (csFields c)) | c <- fdChanged fd ]
          total = length rows
          shown = if maxRows > 0 then take maxRows rows else rows
          more  = total - length shown
      in [ "### " <> code (fdFile fd) <> " (+" <> tshow (length (fdAdded fd))
             <> " -" <> tshow (length (fdRemoved fd)) <> " ~" <> tshow (length (fdChanged fd)) <> ")"
         , ""
         , "| Change | Symbol | Kind | Fields |"
         , "|---|---|---|---|"
         ] ++ shown
           ++ [ "| ... | and " <> tshow more <> " more | | |" | more > 0 ]
           ++ [""]
    row change sym fields =
      "| " <> change <> " | " <> code (symName sym) <> " | " <> maybe "" cell (symKind sym)
        <> " | " <> fields <> " |"

-- | Inline code span safe inside a table cell: newlines collapsed, pipes
-- escaped, backticks replaced.
code :: Text -> Text
code t = "`" <> T.replace "`" "'" (cell t) <> "`"

cell :: Text -> Text
cell = T.replace "|" "\\|" . T.unwords . T.words

tshow :: Show a => a -> Text
tshow = T.pack . show

-- ───────────────────────────────────────────────
-- JSON
-- ───────────────────────────────────────────────

-- | The structured report: summary counts, per-file symbol lists and the
-- added/removed edge sets. Never capped.
diffReportJSON :: DiffReport -> Value
diffReportJSON r = object
  [ "old"     .= drOld r
  , "new"     .= drNew r
  , "scope"   .= drScope r
  , "summary" .= object
      [ "added"         .= dsAdded s
      , "removed"       .= dsRemoved s
      , "changed"       .= dsChanged s
      , "files"         .= dsFiles s
      , "edges_added"   .= dsEdgesAdded s
      , "edges_removed" .= dsEdgesRemoved s
      ]
  , "files"   .=
      [ object
          [ "file"    .= fdFile fd
          , "added"   .= map symJSON (fdAdded fd)
          , "removed" .= map symJSON (fdRemoved fd)
          , "changed" .= [ object (symFields (csSymbol c) ++ ["fields" .= csFields c]) | c <- fdChanged fd ]
          ]
      | fd <- drFiles r ]
  , "edges"   .= object
      [ "added"   .= map edgeJSON (drEdgesAdded r)
      , "removed" .= map edgeJSON (drEdgesRemoved r)
      ]
  ]
  where
    s = drSummary r
    symJSON = object . symFields
    symFields sym = [ "id" .= symId sym, "name" .= symName sym, "kind" .= symKind sym ]
    edgeJSON e = object [ "source" .= erSource e, "target" .= erTarget e, "relation" .= erRelation e ]

-- | 'diffReportJSON' as one compact line.
renderDiffJSON :: DiffReport -> Text
renderDiffJSON = TL.toStrict . TLE.decodeUtf8 . encode . diffReportJSON
