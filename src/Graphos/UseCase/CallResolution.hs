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
-- A record of scope 'ScopeIncludes' (c-declaration-prototypes D5) is a C/C++
-- call to a name its file neither defines nor binds. The name is looked up
-- among the definition nodes of the files the caller's file reaches through
-- in-corpus @#include@ (@imports@) edges, transitively; a declaration linked
-- to its definition ('linkDeclarations') counts as that definition. Exactly
-- one survivor gets the edge, at 'inferredCallConfidence'; none or several
-- give no edge. Last, a @calls@ edge ending on a linked declaration (a
-- prototype in the caller's own file) is moved to the definition.
--
-- Resolution is by name only, never by type. The records are consumed: the
-- result carries no pending call, so nothing of them reaches @graph.json@.
module Graphos.UseCase.CallResolution
  ( CallResolutionStats(..)
  , resolvePendingCalls
  , DeclarationLinkStats(..)
  , linkDeclarations
  , definitionKinds
  , inferredCallConfidence
  ) where

import Data.List (partition, nub)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Aeson (Value(..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.Char (toLower)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Short (toText)
import System.FilePath (takeExtension)

import Graphos.Domain.Types
  ( Node(..), Edge(..), EdgeId(..), Extraction(..), PendingCall(..), PendingScope(..)
  , NodeId, Relation(..), Confidence(..) )

-- | What the pass did, for the build log.
data CallResolutionStats = CallResolutionStats
  { crsResolved :: !Int  -- ^ pending calls retargeted to a definition
  , crsKept     :: !Int  -- ^ pending calls left on the extractor's target
  , crsInferred :: !Int  -- ^ distinct edges given by candidate-module records
  , crsDropped  :: !Int  -- ^ candidate-module records with no single definition
  , crsIncludeResolved   :: !Int  -- ^ include-scoped records given an edge (c-declaration-prototypes D5)
  , crsIncludeUnresolved :: !Int  -- ^ include-scoped records with no candidate in the include closure
  , crsIncludeAmbiguous  :: !Int  -- ^ include-scoped records with several candidates
  , crsRetargeted        :: !Int  -- ^ @calls@ edges moved from a linked declaration to its definition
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
  | null (extractionPendingCalls ext) && Map.null declDef =
      (ext, CallResolutionStats 0 0 0 0 0 0 0 0)
  | otherwise =
      let nodes = extractionNodes ext
          edges = extractionEdges ext
          fileOf n = normaliseFile (toText (nodeSourceFile n))
          defIndex = Map.fromListWith (++)
            [ ((fileOf n, toText (nodeLabel n)), [nodeId n])
            | n <- Map.elems nodes
            , Just k <- [nodeKind n], toText k `elem` definitionKinds
            , nodeLineStart n /= Nothing ]
          records = Set.toList (Set.fromList (extractionPendingCalls ext))
          (inferred, pending) = partition ((== ScopeCandidates) . pcScope)
            [ pc | pc <- records, pcScope pc /= ScopeIncludes ]
          includeRecs = [ pc | pc <- records, pcScope pc == ScopeIncludes ]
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
          -- Include-scoped records (c-declaration-prototypes D5): the
          -- closure of each caller module is computed once.
          closures = Map.fromList
            [ (m, includeClosure includeGraph m) | m <- nub (map pcImportTarget includeRecs) ]
          includeOne pc =
            let files = [ fileOf mn | m <- Set.toList (Map.findWithDefault Set.empty (pcImportTarget pc) closures)
                                    , Just mn <- [Map.lookup m nodes] ]
                found = nub [ Map.findWithDefault c c declDef
                            | f <- files, c <- Map.findWithDefault [] (f, pcCallee pc) defIndex ]
            in filter (/= pcCaller pc) found
          includeOutcomes = [ (pc, includeOne pc) | pc <- includeRecs ]
          includeHits = [ (pcCaller pc, d) | (pc, [d]) <- includeOutcomes ]
          includeAmbiguousN = length [ () | (_, _ : _ : _) <- includeOutcomes ]
          inferredEdges = Map.fromList
            [ (edgeId e, e)
            | (caller, d) <- inferredHits ++ includeHits
            , let e = callEdge caller d (Confidence inferredCallConfidence) inferredCallConfidence ]
          inferredN = Map.size (Map.fromList [ (callEdgeId c d, ()) | (c, d) <- inferredHits ])
          -- A call ending on a linked declaration ends on its definition,
          -- keeping its confidence and weight.
          (finalEdges, retargetedN) = retargetDeclarationCalls (Map.union edges' inferredEdges)
      in ( ext { extractionEdges = finalEdges, extractionPendingCalls = [] }
         , CallResolutionStats resolvedN (length pending - resolvedN)
                               inferredN (length inferred - length inferredHits)
                               (length includeHits)
                               (length includeOutcomes - length includeHits - includeAmbiguousN)
                               includeAmbiguousN retargetedN )
  where
    declDef = linkedDefinitions ext
    includeGraph = cIncludeGraph ext
    retargetDeclarationCalls es =
      let moved = [ (edgeId e, callEdge (edgeSource e) d (edgeConfidence e) (edgeWeight e))
                  | e <- Map.elems es, edgeRelation e == Calls
                  , Just d <- [Map.lookup (edgeTarget e) declDef]
                  , d /= edgeSource e ]
          without = Map.withoutKeys es (Set.fromList (map fst moved))
      in ( Map.union without (Map.fromList [ (edgeId e, e) | (_, e) <- moved ])
         , length moved )

-- | The definition each linked C/C++ declaration is linked to: the source of
-- the @implements@ edge ending on a node marked @extra.declaration = true@.
linkedDefinitions :: Extraction -> Map.Map NodeId NodeId
linkedDefinitions ext = Map.fromList
  [ (edgeTarget e, edgeSource e)
  | e <- Map.elems (extractionEdges ext), edgeRelation e == Implements
  , Just d <- [Map.lookup (edgeTarget e) (extractionNodes ext)], isDeclarationNode d
  , Map.member (edgeSource e) (extractionNodes ext) ]

-- | The in-corpus include graph of the C/C++ files: each module node to the
-- module nodes of the C/C++ files its @imports@ edges reach. Placeholders of
-- headers outside the corpus (@external:<path>@) are no module node of a
-- C/C++ file and are left out.
cIncludeGraph :: Extraction -> Map.Map NodeId [NodeId]
cIncludeGraph ext = Map.fromListWith (++)
  [ (edgeSource e, [edgeTarget e])
  | e <- Map.elems (extractionEdges ext), edgeRelation e == Imports
  , Just t <- [Map.lookup (edgeTarget e) nodes], isCModule t
  , Just s <- [Map.lookup (edgeSource e) nodes], isCModule s ]
  where
    nodes = extractionNodes ext
    isCModule n = fmap toText (nodeKind n) == Just "Module" && isCFamilyNode n

-- | The module nodes reachable from @m@ in the include graph, @m@ excluded
-- unless a cycle returns to it (it holds no node of the name anyway). The
-- visited set cuts cycles; there is no depth limit.
includeClosure :: Map.Map NodeId [NodeId] -> NodeId -> Set.Set NodeId
includeClosure g m = Set.delete m (go Set.empty (Map.findWithDefault [] m g))
  where
    go seen [] = seen
    go seen (x : xs)
      | Set.member x seen = go seen xs
      | otherwise = go (Set.insert x seen) (Map.findWithDefault [] x g ++ xs)

-- | What the declaration-linking pass did, for the build log.
data DeclarationLinkStats = DeclarationLinkStats
  { dlsLinked    :: !Int  -- ^ declarations given an @implements@ edge
  , dlsUnlinked  :: !Int  -- ^ declarations with no definition in the corpus
  , dlsAmbiguous :: !Int  -- ^ declarations with several candidate definitions
  } deriving (Eq, Show)

-- | Link every C/C++ declaration node (@extra.declaration = true@) to its
-- definition (c-declaration-prototypes D4): the candidates are the nodes of
-- C/C++ files with the same label, in the same kind family (@Function@;
-- @Variable@ / @Constant@), neither declarations nor of internal linkage
-- (@extra.linkage = "internal"@). A single candidate gets the edge
-- @definition -implements-> declaration@; none or several give no edge.
-- Corpus-wide and by name only. Links already in the input (a retained
-- graph of an incremental build) are dropped and recomputed, so the result
-- depends on the corpus only.
linkDeclarations :: Extraction -> (Extraction, DeclarationLinkStats)
linkDeclarations ext
  | null decls = (ext, DeclarationLinkStats 0 0 0)
  | otherwise =
      ( ext { extractionEdges = Map.union links (Map.filter (not . isOldLink) (extractionEdges ext)) }
      , DeclarationLinkStats (Map.size links)
                             (length [ () | (_, []) <- outcomes ])
                             (length [ () | (_, _ : _ : _) <- outcomes ]) )
  where
    nodes = extractionNodes ext
    cNodes = filter isCFamilyNode (Map.elems nodes)
    decls = filter isDeclarationNode cNodes
    index = Map.fromListWith (++)
      [ ((toText (nodeLabel n), fam), [nodeId n])
      | n <- cNodes, not (isDeclarationNode n), not (isInternalNode n)
      , Just fam <- [kindFamily n] ]
    outcomes = [ (d, Map.findWithDefault [] (toText (nodeLabel d), fam) index)
               | d <- decls, Just fam <- [kindFamily d] ]
    links = Map.fromList [ (edgeId e, e) | (d, [def]) <- outcomes, let e = implementsEdge def (nodeId d) ]
    isOldLink e = edgeRelation e == Implements
                  && maybe False isDeclarationNode (Map.lookup (edgeTarget e) nodes)

-- | The kind family a declaration links within.
kindFamily :: Node -> Maybe Int
kindFamily n = case fmap toText (nodeKind n) of
  Just "Function" -> Just 0
  Just k | k `elem` ["Variable", "Constant"] -> Just 1
  _ -> Nothing

-- | A node of a C or C++ file, told by its source file's extension.
isCFamilyNode :: Node -> Bool
isCFamilyNode n =
  map toLower (takeExtension (T.unpack (toText (nodeSourceFile n))))
    `elem` [".c", ".h", ".cpp", ".hpp", ".cc", ".cxx", ".hh", ".hxx"]

-- | A node marked @extra.declaration = true@.
isDeclarationNode :: Node -> Bool
isDeclarationNode n = extraKey "declaration" n == Just (Bool True)

-- | A node marked @extra.linkage = "internal"@.
isInternalNode :: Node -> Bool
isInternalNode n = extraKey "linkage" n == Just (String "internal")

extraKey :: Text -> Node -> Maybe Value
extraKey k n = case nodeExtra n of
  Just (Object o) -> KM.lookup (Key.fromText k) o
  _               -> Nothing

-- | The @implements@ edge from a definition to the declaration it defines.
implementsEdge :: NodeId -> NodeId -> Edge
implementsEdge def decl = Edge
  { edgeId         = EdgeId (def <> "->" <> decl <> ":implements")
  , edgeSource     = def
  , edgeTarget     = decl
  , edgeRelation   = Implements
  , edgeConfidence = Confidence 1.0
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
