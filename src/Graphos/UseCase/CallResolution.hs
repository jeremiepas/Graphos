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
-- A COBOL record ('pcRelation' set, cobol-language-support D5) has no edge
-- either: its literal is looked up among the @Program@ nodes of COBOL files
-- of the corpus, nearest scope first ('resolveScopedCalls'), and one edge of
-- the record's relation is added from the caller to the program found. A
-- function, method or class of another language is never a candidate.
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

import Graphos.Domain.Cobol (isCobolPath)
import Graphos.Domain.Types
  ( Node(..), Edge(..), EdgeId(..), Extraction(..), PendingCall(..)
  , NodeId, Relation(..), Confidence(..) )

-- | What the pass did, for the build log.
data CallResolutionStats = CallResolutionStats
  { crsResolved :: !Int  -- ^ pending calls retargeted to a definition
  , crsKept     :: !Int  -- ^ pending calls left on the extractor's target
  , crsInferred :: !Int  -- ^ distinct edges given by candidate-module records
  , crsDropped  :: !Int  -- ^ candidate-module records with no single definition
  , crsScopedResolved  :: !Int  -- ^ COBOL call sites resolved to a program (a recursive call of the calling program included)
  , crsScopedAmbiguous :: !Int  -- ^ COBOL call sites whose nearest scope names several programs
  , crsScopedExternal  :: !Int  -- ^ COBOL call sites naming no program of the corpus
  } deriving (Eq, Show)

-- | Node kinds a call can end on. A name also declared as, say, a parameter
-- or an import binding is not a second definition.
definitionKinds :: [Text]
definitionKinds =
  [ "Function", "Method", "Constructor", "Class", "Struct"
  , "Variable", "Constant", "Object", "Delegate", "Definition" ]

-- | Retarget the @calls@ edges of the pending calls (see module header).
resolvePendingCalls :: Extraction -> (Extraction, CallResolutionStats)
resolvePendingCalls ext0
  | null (extractionPendingCalls ext0) = (ext0, CallResolutionStats 0 0 0 0 0 0 0)
  | otherwise =
      let (scopedRecs, rest) = partition (\pc -> pcRelation pc /= Nothing) (extractionPendingCalls ext0)
          (scopedExt, (sr, sa, sx)) = resolveScopedCalls scopedRecs ext0
          (ext, stats) = resolveImportBound (scopedExt { extractionPendingCalls = rest })
      in (ext, stats { crsScopedResolved = sr, crsScopedAmbiguous = sa, crsScopedExternal = sx })

-- | The import-bound and candidate-module records (see module header).
resolveImportBound :: Extraction -> (Extraction, CallResolutionStats)
resolveImportBound ext
  | null (extractionPendingCalls ext) = (ext, CallResolutionStats 0 0 0 0 0 0 0)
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
                               inferredN (length inferred - length inferredHits) 0 0 0 )

-- ───────────────────────────────────────────────
-- COBOL calls by scope (cobol-language-support D5)
-- ───────────────────────────────────────────────

-- | Where one COBOL call site goes.
data ScopedOutcome = ScopedTo !NodeId | ScopedSelf | ScopedAmbiguous | ScopedExternal
  deriving (Eq, Show)

-- | Add one edge per COBOL record that resolves; count (resolved, ambiguous,
-- external). Repeated sites from one caller to one target are one edge. A
-- program that calls its own name (a recursive program) resolves to itself:
-- the site counts as resolved and adds no edge, and a homonym elsewhere is
-- never its target.
resolveScopedCalls :: [PendingCall] -> Extraction -> (Extraction, (Int, Int, Int))
resolveScopedCalls [] ext = (ext, (0, 0, 0))
resolveScopedCalls recs ext =
  let nodes = extractionNodes ext
      programs = [ n | n <- Map.elems nodes, nodeKind n == Just "Program"
                     , isCobolPath (T.unpack (toText (nodeSourceFile n))) ]
      programIds = Set.fromList (map nodeId programs)
      parentOf = Map.fromList
        [ (edgeTarget e, edgeSource e)
        | e <- Map.elems (extractionEdges ext), edgeRelation e == Contains
        , edgeSource e `Set.member` programIds, edgeTarget e `Set.member` programIds ]
      childrenOf = Map.fromListWith (++) [ (p, [c]) | (c, p) <- Map.toList parentOf ]
      fileOf nid = maybe "" (normaliseFile . toText . nodeSourceFile) (Map.lookup nid nodes)
      byName = Map.fromListWith (++) [ (toText (nodeLabel n), [n]) | n <- programs ]
      byUpper = Map.fromListWith (++) [ (T.toUpper (toText (nodeLabel n)), [n]) | n <- programs ]
      callerName = maybe "" (T.toUpper . toText . nodeLabel) . flip Map.lookup nodes
      outcome pc
        | isProgramId (pcCaller pc) && callerName (pcCaller pc) == T.toUpper (pcCallee pc) = ScopedSelf
        | otherwise =
        let caller = pcCaller pc
            isProgram = caller `Set.member` programIds
            parent = if isProgram then Map.lookup caller parentOf else Nothing
            nearScope = Set.fromList $ concat
              [ if isProgram then Map.findWithDefault [] caller childrenOf else []
              , maybe [] pure parent
              , maybe [] (\p -> Map.findWithDefault [] p childrenOf) parent ]
            scopes =
              [ \n -> nodeId n `Set.member` nearScope
              , \n -> normaliseFile (toText (nodeSourceFile n)) == fileOf caller
              , const True ]
            notSelf = filter ((/= caller) . nodeId)
            exact = notSelf (Map.findWithDefault [] (pcCallee pc) byName)
            loose = notSelf (Map.findWithDefault [] (T.toUpper (pcCallee pc)) byUpper)
            step []           = ScopedExternal
            step (inScope : more) =
              case (filter inScope exact, filter inScope loose) of
                ([n], _)  -> ScopedTo (nodeId n)
                (_ : _ : _, _) -> ScopedAmbiguous
                ([], [n]) -> ScopedTo (nodeId n)
                ([], _ : _ : _) -> ScopedAmbiguous
                ([], [])  -> step more
        in if null loose then ScopedExternal else step scopes
      isProgramId = (`Set.member` programIds)
      results = [ (pc, outcome pc) | pc <- recs ]
      newEdges = Map.fromList
        [ (edgeId e, e)
        | (pc, ScopedTo t) <- results
        , Just rel <- [pcRelation pc]
        , let e = scopedEdge rel (pcCaller pc) t ]
      count o = length [ () | (_, r) <- results, r == o ]
  in ( ext { extractionEdges = Map.union (extractionEdges ext) newEdges }
     , ( length [ () | (_, ScopedTo _) <- results ] + count ScopedSelf
       , count ScopedAmbiguous, count ScopedExternal ) )

-- | The edge of a resolved COBOL site: @calls@ (id @->call:@) or
-- @references@ (id @->ref:@), the ids the tree-sitter converter uses.
scopedEdge :: Relation -> NodeId -> NodeId -> Edge
scopedEdge rel src tgt = case rel of
  Calls -> callEdge src tgt (Confidence 0.9) 1.0
  _     -> Edge
    { edgeId         = EdgeId (src <> "->ref:" <> tgt)
    , edgeSource     = src
    , edgeTarget     = tgt
    , edgeRelation   = rel
    , edgeConfidence = Confidence 0.9
    , edgeWeight     = 1.0
    , edgeExtra      = Nothing
    }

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
