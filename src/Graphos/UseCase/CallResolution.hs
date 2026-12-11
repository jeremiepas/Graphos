{-# LANGUAGE OverloadedStrings #-}
-- | Cross-file callee resolution (function-call-graph D2).
--
-- A per-file extractor cannot see the definitions of another file, so a call
-- to an imported name ends on the import's target, the imported module node.
-- The extractor also records a 'PendingCall' for that call: the caller, the
-- target it gave the edge and the callee's name in the imported file. This
-- pass runs once over the merged corpus, after import targets are resolved,
-- and retargets each such edge to the definition of that name:
--
--   * the edge @caller->call:target@ is looked up by its id; its current
--     target (import resolution may have rewritten it, keeping the id) is the
--     imported module node, whose source file is the imported file;
--   * the file must declare exactly one definition node with the callee's
--     label; otherwise (file outside the corpus, no such name, two or more)
--     the edge keeps its target;
--   * every resolved call gets its edge to the definition; the edge to the
--     module is removed only when every pending call recorded on it
--     resolves, so a call that cannot be resolved still reaches the module.
--
-- A record that names candidate modules ('pcCandidates', haskell-call-edges
-- D3/D4) has no edge yet: the edge to the definition is added only when
-- exactly one candidate module's file declares the name, once; otherwise
-- the record is dropped and no edge is emitted.
--
-- Resolution is by name only, never by type. The records are consumed: the
-- result carries no pending call, so nothing of them reaches @graph.json@.
module Graphos.UseCase.CallResolution
  ( CallResolutionStats(..)
  , resolvePendingCalls
  , definitionKinds
  , inferredCallConfidence
  ) where

import Data.List (partition)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Short (toText)

import Graphos.Domain.Types
  ( Node(..), Edge(..), EdgeId(..), Extraction(..), PendingCall(..)
  , NodeId, Relation(..), Confidence(..) )

-- | What the pass did, for the build log.
data CallResolutionStats = CallResolutionStats
  { crsResolved :: !Int  -- ^ pending calls retargeted to a definition
  , crsKept     :: !Int  -- ^ pending calls left on the extractor's target
  , crsInferred :: !Int  -- ^ distinct edges given by candidate-module records
  , crsDropped  :: !Int  -- ^ candidate-module records with no single definition
  } deriving (Eq, Show)

-- | Node kinds a call can end on. A name also declared as, say, a parameter
-- or an import binding is not a second definition.
definitionKinds :: [Text]
definitionKinds =
  [ "Function", "Method", "Constructor", "Class", "Struct"
  , "Variable", "Constant", "Object", "Delegate", "Definition" ]

-- | Retarget the @calls@ edges of the pending calls (see module header).
resolvePendingCalls :: Extraction -> (Extraction, CallResolutionStats)
resolvePendingCalls ext
  | null (extractionPendingCalls ext) = (ext, CallResolutionStats 0 0 0 0)
  | otherwise =
      let nodes = extractionNodes ext
          edges = extractionEdges ext
          fileOf n = normaliseFile (toText (nodeSourceFile n))
          defIndex = Map.fromListWith (++)
            [ ((fileOf n, toText (nodeLabel n)), [nodeId n])
            | n <- Map.elems nodes
            , Just k <- [nodeKind n], toText k `elem` definitionKinds
            , nodeLineStart n /= Nothing ]
          (inferred, pending) = partition (not . null . pcCandidates)
            (Set.toList (Set.fromList (extractionPendingCalls ext)))
          resolveOne pc = do
            e <- Map.lookup (callEdgeId (pcCaller pc) (pcImportTarget pc)) edges
            m <- Map.lookup (edgeTarget e) nodes
            case Map.findWithDefault [] (fileOf m, pcCallee pc) defIndex of
              [d] | d /= pcCaller pc -> Just d
              _                      -> Nothing
          outcomes = [ (callEdgeId (pcCaller pc) (pcImportTarget pc), (pc, resolveOne pc)) | pc <- pending ]
          byEdge = Map.fromListWith (++) [ (eid, [o]) | (eid, o) <- outcomes ]
          -- Every resolved call gets its edge to the definition. The edge to
          -- the module is removed only when all of its pending calls resolve:
          -- an unresolved one (a re-exported name, an ambiguous one) keeps it.
          newEdges = Map.fromList
            [ (edgeId e, e)
            | (eid, os) <- Map.toList byEdge
            , Just old <- [Map.lookup eid edges]
            , (pc, Just d) <- os
            , let e = callEdge (pcCaller pc) d (edgeConfidence old) (edgeWeight old) ]
          replaced = Map.filter (all (\(_, r) -> r /= Nothing)) byEdge
          edges' = Map.union newEdges (Map.withoutKeys edges (Map.keysSet replaced))
          resolvedN = length [ () | (_, Just _) <- concat (Map.elems byEdge) ]
          -- Candidate-module records: the declaring candidates must be
          -- exactly one, declaring the name once.
          inferOne pc =
            case [ ds | m <- pcCandidates pc
                      , Just mn <- [Map.lookup m nodes]
                      , let ds = Map.findWithDefault [] (fileOf mn, pcCallee pc) defIndex
                      , not (null ds) ] of
              [[d]] | d /= pcCaller pc -> Just d
              _                        -> Nothing
          inferredHits = [ (pcCaller pc, d) | pc <- inferred, Just d <- [inferOne pc] ]
          inferredEdges = Map.fromList
            [ (edgeId e, e)
            | (caller, d) <- inferredHits
            , let e = callEdge caller d (Confidence inferredCallConfidence) inferredCallConfidence ]
          inferredN = Map.size inferredEdges
      in ( ext { extractionEdges = Map.union edges' inferredEdges, extractionPendingCalls = [] }
         , CallResolutionStats resolvedN (length pending - resolvedN)
                               inferredN (length inferred - length inferredHits) )

-- | Confidence of an edge resolved from a candidate-module record: the
-- name-matched Haskell calls (haskell-call-edges D5).
inferredCallConfidence :: Double
inferredCallConfidence = 0.8

-- | The id the converter gives a @calls@ edge (@mkCallEdge@).
callEdgeId :: NodeId -> NodeId -> EdgeId
callEdgeId src tgt = EdgeId (src <> "->call:" <> tgt)

callEdge :: NodeId -> NodeId -> Confidence -> Double -> Edge
callEdge src tgt conf w = Edge
  { edgeId         = callEdgeId src tgt
  , edgeSource     = src
  , edgeTarget     = tgt
  , edgeRelation   = Calls
  , edgeConfidence = conf
  , edgeWeight     = w
  , edgeExtra      = Nothing
  }

-- | A source-file path without a leading @./@, so @./src/a.ts@ (the form the
-- pipeline uses when run on @.@) and @src/a.ts@ name the same file.
normaliseFile :: Text -> Text
normaliseFile t = maybe t normaliseFile (T.stripPrefix "./" t)
