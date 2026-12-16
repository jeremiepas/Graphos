{-# LANGUAGE OverloadedStrings #-}
-- | Build a graph from extraction results
module Graphos.UseCase.Build
  ( buildGraphFromExtractions
  , buildGraphFromExtractionsWithStats
  , buildGraphFromExtractionsWithDrops
  , buildGraphFromExtractionsStats
  , buildGraphFromExtractionsCounts
  , buildGraphFromExtractionsWithCounts
  , buildGraphFromExtractionsDrops
    -- * Dropped-edge diagnostics (build-drop-diagnostics)
  , MissingEnd(..)
  , DroppedEdge(..)
  , droppedEdges
  , dropBreakdown
  , missingEndText
  ) where

import Data.Aeson (ToJSON(..), object, (.=))
import Data.List (sortBy)
import qualified Data.Map.Strict as Map
import Data.Ord (Down(..), comparing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Short (toText)
import System.FilePath (hasExtension)

import Graphos.Domain.Types
import Graphos.Graph (Graph, buildGraph, buildGraphWithStats, mergeExtractions)

-- | Build a graph from one or more extractions
buildGraphFromExtractions :: Bool -> [Extraction] -> Graph
buildGraphFromExtractions directed extractions =
  let merged = foldr mergeExtractions emptyExtraction extractions
  in buildGraph directed merged

-- | Build a graph from one or more extractions, also reporting the number of
-- edges dropped for unknown endpoints and collapsed for duplicate (source,target)
-- keys (both as a pair @(unknownEndpointDrops, duplicateKeyDrops)@).
buildGraphFromExtractionsWithStats :: Bool -> [Extraction] -> (Graph, (Int, Int))
buildGraphFromExtractionsWithStats directed extractions =
  let merged = foldr mergeExtractions emptyExtraction extractions
  in buildGraphWithStats directed merged

-- | 'buildGraphFromExtractionsWithStats' plus the record of every edge dropped
-- for an unknown endpoint ('droppedEdges' over the same merged extraction), and
-- the number of edges handed to Build. The record's length equals the first
-- count of the pair.
buildGraphFromExtractionsWithDrops
  :: Bool -> [Extraction] -> (Graph, (Int, Int), Int, [DroppedEdge])
buildGraphFromExtractionsWithDrops directed extractions =
  let merged = foldr mergeExtractions emptyExtraction extractions
      (g, counts) = buildGraphWithStats directed merged
  in (g, counts, Map.size (extractionEdges merged), droppedEdges merged)

buildGraphFromExtractionsStats :: Bool -> [Extraction] -> (Int, Int)
buildGraphFromExtractionsStats directed =
  snd . buildGraphFromExtractionsWithStats directed

buildGraphFromExtractionsCounts :: Bool -> [Extraction] -> (Int, Int)
buildGraphFromExtractionsCounts = buildGraphFromExtractionsStats

buildGraphFromExtractionsWithCounts :: Bool -> [Extraction] -> (Graph, (Int, Int))
buildGraphFromExtractionsWithCounts = buildGraphFromExtractionsWithStats

buildGraphFromExtractionsDrops :: Bool -> [Extraction] -> (Int, Int)
buildGraphFromExtractionsDrops = buildGraphFromExtractionsStats

-- | Which end of a dropped edge names no node of the merged extraction.
data MissingEnd = MissingSource | MissingTarget | MissingBoth
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | @source@, @target@ or @both@: the spelling of the JSONL @missing@ field.
missingEndText :: MissingEnd -> Text
missingEndText = \case
  MissingSource -> "source"
  MissingTarget -> "target"
  MissingBoth   -> "both"

-- | One edge Build dropped because its source or target is not a node
-- (build-drop-diagnostics D1).
data DroppedEdge = DroppedEdge
  { deId         :: !EdgeId
  , deRelation   :: !Relation
  , deSource     :: !NodeId
  , deTarget     :: !NodeId
  , deMissing    :: !MissingEnd
  , deSourceFile :: !Text
    -- ^ The @source_file@ of the endpoint that exists; when both are missing,
    -- the file part of the edge id when it has one, else @unknown@ (D2).
  } deriving (Eq, Show)

instance ToJSON DroppedEdge where
  toJSON d = object
    [ "id"          .= deId d
    , "relation"    .= relationToText (deRelation d)
    , "source"      .= deSource d
    , "target"      .= deTarget d
    , "missing"     .= missingEndText (deMissing d)
    , "source_file" .= deSourceFile d
    ]

-- | Every edge of the (merged) extraction whose source or target is not one of
-- its nodes, in edge-id order. It applies the same membership test as
-- 'Graphos.Graph.buildGraphWithStats', so its length equals that function's
-- unknown-endpoint count; the library is not changed (D1).
droppedEdges :: Extraction -> [DroppedEdge]
droppedEdges ex =
  [ DroppedEdge
      { deId         = edgeId e
      , deRelation   = edgeRelation e
      , deSource     = edgeSource e
      , deTarget     = edgeTarget e
      , deMissing    = missing
      , deSourceFile = fileOf missing e
      }
  | e <- Map.elems (extractionEdges ex)
  , let srcKnown = Map.member (edgeSource e) nodes
        tgtKnown = Map.member (edgeTarget e) nodes
  , not (srcKnown && tgtKnown)
  , let missing
          | not srcKnown && not tgtKnown = MissingBoth
          | not srcKnown                 = MissingSource
          | otherwise                    = MissingTarget
  ]
  where
    nodes = extractionNodes ex
    nodeFile nid = case Map.lookup nid nodes of
      Just n | not (T.null (toText (nodeSourceFile n))) -> Just (toText (nodeSourceFile n))
      _ -> Nothing
    fileOf m e = case m of
      MissingSource -> orUnknown (nodeFile (edgeTarget e))
      MissingTarget -> orUnknown (nodeFile (edgeSource e))
      MissingBoth   -> orUnknown (edgeIdFile (edgeId e))
    orUnknown = maybe "unknown" id

-- | The file part of an edge id: the text before its first @->@ when that text
-- looks like a path (has a @/@ or a file extension and no @:@), as in the ids
-- the LSP extractor builds from a file path.
edgeIdFile :: EdgeId -> Maybe Text
edgeIdFile (EdgeId t) =
  let (prefix, rest) = T.breakOn "->" t
  in if T.null rest || T.null prefix || T.any (== ':') prefix
       then Nothing
       else if T.any (== '/') prefix || hasExtension (T.unpack prefix)
         then Just prefix
         else Nothing

-- | The dropped edges grouped by relation and missing end, largest group first
-- (ties by relation then missing end), at most 10 groups, each with its count
-- and one example edge id (the smallest of the group).
dropBreakdown :: [DroppedEdge] -> [(Relation, MissingEnd, Int, EdgeId)]
dropBreakdown ds =
  take 10
    [ (rel, m, n, ex)
    | ((rel, m), (n, ex)) <- sortBy (comparing (\((r, me), (c, _)) -> (Down c, relationToText r, me)))
                               (Map.toList groups)
    ]
  where
    groups = Map.fromListWith (\(c1, e1) (c2, e2) -> (c1 + c2, min e1 e2))
               [ ((deRelation d, deMissing d), (1 :: Int, deId d)) | d <- ds ]
