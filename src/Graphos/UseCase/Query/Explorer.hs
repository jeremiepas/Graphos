{-# LANGUAGE StrictData #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Explorer queries (explorer-queries): @around@ and @cluster@ orchestration,
-- the explorer post-filter for @symbols@ / @neighbors@, and the renderings
-- shared by the CLI and the HTTP port.
--
-- Cost model (the same code serves 186k–500k-node graphs):
--
--   * @around@ walks the adjacency maps from the subject only, lazily, and
--     stops after 'eoMaxItems' matching edges (or 'aroundScanLimit' examined
--     edges) per direction; its bridges are
--     the articulation points of the subject's community (an induced subgraph,
--     at most 'bridgeCommunityCap' members). Nothing is O(graph).
--   * @cluster@ is O(community members + their degrees).
module Graphos.UseCase.Query.Explorer
  ( -- * Context and options
    ExplorerContext(..)
  , explorerContext
  , ExplorerOpts(..)
  , defaultExplorerOpts
  , defaultExplorerMaxItems
  , maxAroundDepth
  , bridgeCommunityCap
  , bridgeEdgeCap
  , aroundScanLimit
  , ExplorerLimits(..)
  , defaultExplorerLimits
  , explorerOptsFromCli
  , ExplorerError(..)
  , explorerErrorText
    -- * Orchestration
  , aroundNode
  , clusterDetail
  , communityBridges
    -- * Filters on the other query-family results
  , filterSymbolResult
  , filterNeighborsResult
    -- * Rendering
  , renderAroundJSON
  , renderAroundText
  , renderClusterJSON
  , renderClusterText
  , renderExplorerErrorJSON
  ) where

import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Short (fromText, toText)
import Data.Aeson (toJSON, object, (.=))

import Graphos.Domain.Types
  ( NodeId, Node(..), Edge(..), Relation(..), CommunityId, CommunityMap
  , FileType(..), Confidence(..), relationToText )
import Graphos.Domain.Graph.Core (Graph(..), isGeneratedOrVendoredNode)
import Graphos.Domain.Graph.Analysis (toCachedFGL, articulationPointsWithCached)
import Graphos.Domain.Graph.Index (GraphIndex, communityOfNode)
import Graphos.Domain.Graph.Score (ScoredNode(..))
import Graphos.Domain.Community.Composition
  ( CommunityComposition(..), CompositionMap, isDocLikeFileType )
import Graphos.Domain.Query.Explorer
import Graphos.UseCase.Load (LoadResult(..))
import Graphos.UseCase.Query
  ( NodeResolution(..), resolveNodeArg, SymbolResult(..), NeighborsResult(..) )
import Graphos.UseCase.Query.Refine
  ( EdgeMode(..), ExplorerFilter(..), emptyExplorerFilter, isExplorerFilterActive
  , explorerNodeKeep, filterScoredSubgraph, isNoiseContainsTarget, elideLabel )
import Graphos.UseCase.Query.Render (CommonQueryOpts(..), encodeText, truncateOutput, renderAmbiguousJSON)

-- ───────────────────────────────────────────────
-- Context and options
-- ───────────────────────────────────────────────

-- | Everything the explorer queries read: the graph, its index and the
-- community data loaded next to it.
data ExplorerContext = ExplorerContext
  { ecGraph        :: Graph
  , ecIndex        :: GraphIndex
  , ecCommunities  :: CommunityMap
  , ecLabels       :: Map Int Text
  , ecCompositions :: CompositionMap   -- ^ empty on a graph without compositions
  }

-- | The context of a loaded graph.
explorerContext :: LoadResult -> ExplorerContext
explorerContext lr = ExplorerContext
  { ecGraph        = lrGraph lr
  , ecIndex        = lrIndex lr
  , ecCommunities  = lrCommunities lr
  , ecLabels       = lrCommunityLabels lr
  , ecCompositions = fromMaybe Map.empty (lrCompositions lr)
  }

-- | Options shared by @around@ and @cluster@.
data ExplorerOpts = ExplorerOpts
  { eoDepth      :: Int            -- ^ @around@ BFS depth (1..'maxAroundDepth')
  , eoFilter     :: ExplorerFilter
  , eoEdgeMode   :: EdgeMode       -- ^ 'Semantic' drops noise @contains@ edges ('isNoiseContainsTarget')
  , eoMaxItems   :: Int            -- ^ cap per listed collection
  , eoLabelWidth :: Int            -- ^ label elision width (0 = none)
  , eoLimits     :: ExplorerLimits -- ^ work bounds (not user-settable)
  } deriving (Eq, Show)

-- | Work bounds of one explorer call, independent of the output cap.
data ExplorerLimits = ExplorerLimits
  { elScan          :: Int  -- ^ adjacency entries examined per scan ('aroundScanLimit'); also members scanned by @cluster@
  , elBridgeMembers :: Int  -- ^ 'bridgeCommunityCap'
  , elBridgeEdges   :: Int  -- ^ 'bridgeEdgeCap'
  } deriving (Eq, Show)

defaultExplorerLimits :: ExplorerLimits
defaultExplorerLimits = ExplorerLimits
  { elScan = aroundScanLimit, elBridgeMembers = bridgeCommunityCap, elBridgeEdges = bridgeEdgeCap }

-- | The options the CLI derives from its flags (@--depth@, @--edges@,
-- @--max-nodes@, @--label-width@ / @--max-label-chars@). Shared by
-- @app/Main.hs@ and the parity tests, so CLI and HTTP defaults cannot drift.
explorerOptsFromCli :: CommonQueryOpts -> ExplorerFilter -> Int -> ExplorerOpts
explorerOptsFromCli opts ef depth = defaultExplorerOpts
  { eoDepth      = depth
  , eoFilter     = ef
  , eoEdgeMode   = cqoEdges opts
  , eoMaxItems   = case cqoMaxNodes opts of
      Just n | n > 0 -> n
      _              -> eoMaxItems defaultExplorerOpts
  , eoLabelWidth = case cqoMaxLabelChars opts of
      Just n | n > 0 -> n
      _              -> cqoLabelWidth opts
  }

-- | Defaults of the CLI and the HTTP port (they must agree for parity).
defaultExplorerOpts :: ExplorerOpts
defaultExplorerOpts = ExplorerOpts
  { eoDepth      = 1
  , eoFilter     = emptyExplorerFilter
  , eoEdgeMode   = Semantic
  , eoMaxItems   = defaultExplorerMaxItems
  , eoLabelWidth = 120
  , eoLimits     = defaultExplorerLimits
  }

-- | Default cap on each listed collection (in-edges, out-edges, members,
-- bridges, cross-type edges).
defaultExplorerMaxItems :: Int
defaultExplorerMaxItems = 500

-- | Largest accepted @--depth@ for @around@.
maxAroundDepth :: Int
maxAroundDepth = 10

-- | Adjacency entries @around@ examines per direction (accepted or not)
-- before it stops and reports the list as truncated; also the member and edge
-- scan bound of @cluster@.
aroundScanLimit :: Int
aroundScanLimit = 200000

-- | Communities larger than this get no bridge computation
-- (@bridges_skipped: true@): the articulation-point pass is linear in the
-- community, and this keeps one call bounded on any graph.
bridgeCommunityCap :: Int
bridgeCommunityCap = 20000

-- | Induced edges above which the bridge computation is skipped, whatever the
-- member count (a dense community of few members can still be large).
bridgeEdgeCap :: Int
bridgeEdgeCap = 100000

-- | Why an explorer query has no answer.
data ExplorerError
  = NodeNotFound Text
  | NodeAmbiguous [ScoredNode]
  | CommunityNotFound CommunityId
  deriving (Eq, Show)

-- | One-line message for stderr.
explorerErrorText :: ExplorerError -> Text
explorerErrorText (NodeNotFound arg)      = "Node not found: " <> arg
explorerErrorText (NodeAmbiguous cands)   =
  "Ambiguous node: " <> T.pack (show (length cands)) <> " candidates ("
  <> T.intercalate ", " (map snNodeId (take 5 cands)) <> "); pass a node id"
explorerErrorText (CommunityNotFound cid) = "Community not found: " <> T.pack (show cid)

-- | JSON body of an error (HTTP port).
renderExplorerErrorJSON :: ExplorerError -> Text
renderExplorerErrorJSON (NodeAmbiguous cands) = renderAmbiguousJSON cands
renderExplorerErrorJSON err = encodeText (object ["error" .= explorerErrorText err])

-- ───────────────────────────────────────────────
-- around
-- ───────────────────────────────────────────────

-- | @graphos around NODE@: the subject, its in- and out-edges (BFS to
-- 'eoDepth' in each direction) with the neighbour at the far end, its
-- community and that community's bridges, in one document.
--
-- The argument resolves like every node-argument command ('resolveNodeArg':
-- id, then exact label, then case-insensitive label). The filter keeps the
-- edges whose neighbour passes it; traversal still crosses filtered nodes.
aroundNode :: ExplorerContext -> ExplorerOpts -> Text -> Either ExplorerError AroundResponse
aroundNode ctx opts arg =
  case resolveNodeArg arg g (ecIndex ctx) of
    NotFound        -> Left (NodeNotFound arg)
    Ambiguous cands -> Left (NodeAmbiguous cands)
    ResolvedSingle nid -> case Map.lookup nid nodes of
      Nothing   -> Left (NodeNotFound arg)
      Just node ->
        let depth = max 1 (min maxAroundDepth (eoDepth opts))
            cap = max 1 (eoMaxItems opts)
            ef = eoFilter opts
            keepNeighbour n = not (isExplorerFilterActive ef)
                              || explorerNodeKeep ef (ecIndex ctx) (ecCompositions ctx) n
            -- Semantic mode drops noise @contains@ edges (trivia targets) and
            -- does not traverse them; the subject itself is never noise.
            keepEdge e = eoEdgeMode opts == All
                         || edgeRelation e /= Contains
                         || edgeTarget e == nid
                         || maybe True (not . isNoiseContainsTarget) (Map.lookup (edgeTarget e) nodes)
            -- Every adjacency entry looked at is yielded, accepted ('Just')
            -- or not, so the scan limit counts all examined edges.
            accept e = if keepEdge e then Just e else Nothing
            inStep v  = [ (Map.lookup (u, v) (gEdges g) >>= accept, u)
                        | u <- Set.toList (Map.findWithDefault Set.empty v (gAdjBack g)) ]
            outStep v = [ (Map.lookup (v, w) (gEdges g) >>= accept, w)
                        | w <- Set.toList (Map.findWithDefault Set.empty v (gAdjFwd g)) ]
            scanLimit = max 1 (elScan (eoLimits opts))
            -- At most 'elScan' adjacency entries are examined per direction,
            -- so a filter matching little at a large depth cannot walk the graph.
            collect step =
              let walked = bfsEdges step depth nid
                  stream = [ AroundEdge e (shape n') d
                           | (Just e, nb, d) <- take scanLimit walked
                           , Just n' <- [Map.lookup nb nodes]
                           , keepNeighbour n' ]
                  firstN = take (cap + 1) stream
                  overCap = length firstN > cap
              in (take cap firstN, overCap || not (null (drop scanLimit walked)))
            (ins, inTrunc)   = collect inStep
            (outs, outTrunc) = collect outStep
            mcid = case communityOfNode nid (ecIndex ctx) of
              Just c  -> Just c
              Nothing -> nodeCommunityId node
            members = maybe [] (\c -> Map.findWithDefault [] c (ecCommunities ctx)) mcid
            community = fmap (\c -> AroundCommunity
                                { acId = c
                                , acLabel = Map.lookup c (ecLabels ctx)
                                , acComposition = Map.lookup c (ecCompositions ctx)
                                , acSize = length members
                                }) mcid
            mBridges = communityBridges (eoLimits opts) g members
            bridgesAll = fromMaybe [] mBridges
        in Right AroundResponse
             { arNode           = shape node
             , arInEdges        = ins
             , arOutEdges       = outs
             , arInTruncated    = inTrunc
             , arOutTruncated   = outTrunc
             , arCommunity      = community
             , arBridges        = take cap bridgesAll
             , arBridgesTruncated = length bridgesAll > cap
             , arBridgesSkipped = isNothing mBridges
             , arDepth          = depth
             }
  where
    g = ecGraph ctx
    nodes = gNodes g
    shape n
      | eoLabelWidth opts > 0 = n { nodeLabel = fromText (elideLabel (eoLabelWidth opts) (toText (nodeLabel n))) }
      | otherwise = n

-- | Lazy breadth-first stream of every adjacency entry examined from
-- @start@ up to @depth@ hops: @Just edge@ when the entry is an accepted edge
-- (and traversed), 'Nothing' when it was looked at and rejected. Each node is
-- expanded at most once; entries back to @start@ are examined but never
-- accepted. Consumers 'take' what they need, so the walk stops there.
bfsEdges :: (NodeId -> [(Maybe Edge, NodeId)]) -> Int -> NodeId -> [(Maybe Edge, NodeId, Int)]
bfsEdges step depth start = level 1 (Set.singleton start) [start]
  where
    level d visited frontier
      | d > depth || null frontier = []
      | otherwise = expand d visited frontier []
    expand d visited [] next = level (d + 1) visited (reverse next)
    expand d visited (f:fs) next =
      let hops = [ (if nb == start then Nothing else me, nb) | (me, nb) <- step f ]
          emitted = [ (me, nb, d) | (me, nb) <- hops ]
          (visited', next') = foldl add (visited, next) hops
          add (vs, nx) (Nothing, _) = (vs, nx)
          add (vs, nx) (Just _, nb)
            | nb `Set.member` vs = (vs, nx)
            | otherwise          = (Set.insert nb vs, nb : nx)
      in emitted ++ expand d visited' fs next'

-- | Articulation points of the subgraph induced by a community's members
-- (edges taken undirected), generated/vendored nodes excluded, ascending.
-- 'Nothing' (skipped) when there are more than 'elBridgeMembers' members or
-- their forward adjacency holds more than 'elBridgeEdges' entries; the edge
-- count is checked lazily, so a skipped community costs at most that many
-- lookups.
communityBridges :: ExplorerLimits -> Graph -> [NodeId] -> Maybe [NodeId]
communityBridges lim g members
  | not (null (drop (elBridgeMembers lim) members)) = Nothing
  | not (null (drop (elBridgeEdges lim) adjacency)) = Nothing
  | otherwise =
      let subNodes = Map.restrictKeys (gNodes g) memberSet
          subEdges = Map.fromList
            [ ((s, t), e)
            | (s, t) <- adjacency
            , s /= t
            , t `Set.member` memberSet
            , Just e <- [Map.lookup (s, t) (gEdges g)] ]
          sub = g { gNodes = subNodes, gEdges = subEdges
                  , gAdjFwd = Map.empty, gAdjBack = Map.empty
                  , gDirected = False, gCompositions = Nothing
                  , gEmbeddings = Nothing, gEmbeddingsPath = Nothing }
          generated n = maybe False isGeneratedOrVendoredNode (Map.lookup n subNodes)
      in if Set.size memberSet < 3
           then Just []
           else Just (filter (not . generated) (articulationPointsWithCached (toCachedFGL sub)))
  where
    memberSet = Set.fromList [ m | m <- members, Map.member m (gNodes g) ]
    adjacency = [ (s, t) | s <- Set.toList memberSet
                         , t <- Set.toList (Map.findWithDefault Set.empty s (gAdjFwd g)) ]

-- ───────────────────────────────────────────────
-- cluster
-- ───────────────────────────────────────────────

-- | @graphos cluster ID@: one community — label, composition, members grouped
-- by kind, bridges, and the @references@ edges between a code member and a
-- doc-like member. The filter narrows the members only; @--mixed-only@ is a
-- no-op (the cluster is already chosen).
clusterDetail :: ExplorerContext -> ExplorerOpts -> CommunityId -> Either ExplorerError ClusterResponse
clusterDetail ctx opts cid =
  case Map.lookup cid (ecCommunities ctx) of
    Nothing -> Left (CommunityNotFound cid)
    Just rawMembers ->
      let g = ecGraph ctx
          nodes = gNodes g
          cap = max 1 (eoMaxItems opts)
          ef = (eoFilter opts) { efMixedOnly = False }
          scanLimit = max 1 (elScan (eoLimits opts))
          -- At most 'elScan' members are looked at; the rest are counted.
          (scannedIds, unscannedIds) = splitAt scanLimit rawMembers
          memberNodes = [ n | m <- scannedIds, Just n <- [Map.lookup m nodes] ]
          kept = [ n | n <- memberNodes
                     , not (isExplorerFilterActive ef)
                       || explorerNodeKeep ef (ecIndex ctx) (ecCompositions ctx) n ]
          kindOf n = maybe "unknown" toText (nodeKind n)
          ordered = sortOn (\n -> (kindOf n, nodeId n)) kept
          shown = take cap ordered
          grouped = Map.fromListWith (flip (++)) [ (kindOf n, [nodeId n]) | n <- shown ]
          -- Cross-type edges and bridges are over the kept members: a filter
          -- drops the edges to the members it drops. At most 'elScan'
          -- adjacency entries are examined.
          keptSet = Set.fromList (map nodeId kept)
          examined =
            [ (n, t)
            | n <- kept
            , t <- Set.toList (Map.findWithDefault Set.empty (nodeId n) (gAdjFwd g)) ]
          edgeScanTruncated = not (null (drop scanLimit examined))
          crossEdges =
            [ e
            | (n, t) <- take scanLimit examined
            , t `Set.member` keptSet
            , Just e <- [Map.lookup (nodeId n, t) (gEdges g)]
            , edgeRelation e == References
            , Just tn <- [Map.lookup t nodes]
            , crossType (nodeFileType n) (nodeFileType tn) ]
          mBridges = if null unscannedIds
                       then communityBridges (eoLimits opts) g (map nodeId kept)
                       else Nothing
          bridgesAll = fromMaybe [] mBridges
      in Right ClusterResponse
           { crId              = cid
           , crLabel           = fmap (elideIf (eoLabelWidth opts)) (Map.lookup cid (ecLabels ctx))
           , crComposition     = Map.lookup cid (ecCompositions ctx)
           , crMemberCount     = length kept
           , crMembersByKind   = grouped
           , crOmittedMembers  = length kept - length shown
           , crBridges         = take cap bridgesAll
           , crOmittedBridges  = max 0 (length bridgesAll - cap)
           , crBridgesSkipped  = isNothing mBridges
           , crCrossTypeEdges  = take cap crossEdges
           , crOmittedCrossTypeEdges = max 0 (length crossEdges - cap)
           , crUnscannedMembers = length unscannedIds
           , crEdgeScanTruncated = edgeScanTruncated
           }
  where
    crossType a b = (a == CodeFile && isDocLikeFileType b) || (isDocLikeFileType a && b == CodeFile)
    elideIf w t = if w > 0 then elideLabel w t else t

-- ───────────────────────────────────────────────
-- Filters on symbols / neighbors
-- ───────────────────────────────────────────────

-- | Narrow a @symbols@ result to the matches passing the filter. The empty
-- filter is the identity.
filterSymbolResult :: ExplorerContext -> ExplorerFilter -> SymbolResult -> SymbolResult
filterSymbolResult ctx ef sr
  | not (isExplorerFilterActive ef) = sr
  | otherwise = sr { srFound = filter (scoredKeep ctx ef) (srFound sr) }

-- | Narrow a @neighbors@ result: nodes failing the filter are dropped with the
-- edges touching them. The centre node is always kept. The empty filter is
-- the identity.
filterNeighborsResult :: ExplorerContext -> ExplorerFilter -> NeighborsResult -> NeighborsResult
filterNeighborsResult ctx ef nr
  | not (isExplorerFilterActive ef) = nr
  | otherwise =
      let keep sn = Just (snNodeId sn) == nrCenterNode nr || scoredKeep ctx ef sn
          (ns, es) = filterScoredSubgraph (gNodes (ecGraph ctx)) keep (nrNodes nr) (nrEdges nr)
      in nr { nrNodes = ns, nrEdges = es }

scoredKeep :: ExplorerContext -> ExplorerFilter -> ScoredNode -> Bool
scoredKeep ctx ef sn = case Map.lookup (snNodeId sn) (gNodes (ecGraph ctx)) of
  Nothing -> False
  Just n  -> explorerNodeKeep ef (ecIndex ctx) (ecCompositions ctx) n

-- ───────────────────────────────────────────────
-- Rendering
-- ───────────────────────────────────────────────

-- | The single JSON document of @around --json@ and @GET /api/around@.
renderAroundJSON :: AroundResponse -> Text
renderAroundJSON = encodeText . toJSON

-- | The single JSON document of @cluster --json@ and @GET /api/cluster@.
renderClusterJSON :: ClusterResponse -> Text
renderClusterJSON = encodeText . toJSON

-- | Human-readable @around@: the counts come first, so a budget truncation
-- never hides them.
renderAroundText :: Int -> AroundResponse -> Text
renderAroundText budget r =
  let n = arNode r
      header =
        [ "Around " <> toText (nodeLabel n) <> " [" <> nodeId n <> "] ("
            <> fileTypeText (nodeFileType n) <> maybe "" ((", " <>) . toText) (nodeKind n)
            <> ") depth " <> tshow (arDepth r)
        , "In-edges: " <> tshow (length (arInEdges r)) <> truncMark (arInTruncated r)
          <> "   Out-edges: " <> tshow (length (arOutEdges r)) <> truncMark (arOutTruncated r)
        , "Community: " <> maybe "none" communityLine (arCommunity r)
        , "Bridges: " <> tshow (length (arBridges r)) <> truncMark (arBridgesTruncated r)
          <> (if arBridgesSkipped r then " (skipped: community too large)" else "")
          <> bridgeList
        ]
      edgeLine arrow ae =
        "  " <> arrow <> relationToText (edgeRelation (aeEdge ae)) <> "  "
        <> toText (nodeLabel (aeNode ae)) <> " [" <> nodeId (aeNode ae) <> "]"
        <> (if aeDistance ae > 1 then " (d=" <> tshow (aeDistance ae) <> ")" else "")
        <> " [" <> confText (edgeConfidence (aeEdge ae)) <> "]"
      body =
        (if null (arInEdges r) then [] else "" : "In:" : map (edgeLine "<-") (arInEdges r))
        ++ (if null (arOutEdges r) then [] else "" : "Out:" : map (edgeLine "->") (arOutEdges r))
  in truncateOutput budget (T.unlines (header ++ body))
  where
    bridgeList
      | null (arBridges r) = ""
      | otherwise = ": " <> T.intercalate ", " (take 10 (arBridges r))
                    <> (if length (arBridges r) > 10 then ", …" else "")
    communityLine c =
      tshow (acId c) <> maybe "" (\l -> " \"" <> l <> "\"") (acLabel c)
      <> " (" <> tshow (acSize c) <> " members"
      <> maybe ", no composition" compositionText (acComposition c) <> ")"

-- | Human-readable @cluster@.
renderClusterText :: Int -> ClusterResponse -> Text
renderClusterText budget r =
  let header =
        [ "Cluster " <> tshow (crId r) <> maybe "" (\l -> " \"" <> l <> "\"") (crLabel r)
        , "Composition: " <> maybe "none" (T.drop 2 . compositionText) (crComposition r)
        , "Members: " <> tshow (crMemberCount r)
          <> omittedMark (crOmittedMembers r)
        , "Bridges: " <> tshow (length (crBridges r) + crOmittedBridges r)
          <> (if crBridgesSkipped r then " (skipped: community too large)" else "")
        , "Cross-type edges: " <> tshow (length (crCrossTypeEdges r) + crOmittedCrossTypeEdges r)
        ]
      kinds = concat
        [ ("" : (k <> " (" <> tshow (length ms) <> "):") : map ("  " <>) ms)
        | (k, ms) <- Map.toList (crMembersByKind r) ]
      bridges = if null (crBridges r) then [] else "" : "Bridges:" : map ("  " <>) (crBridges r)
      crosses = if null (crCrossTypeEdges r) then [] else
        "" : "Cross-type edges:" :
        [ "  " <> edgeSource e <> " -" <> relationToText (edgeRelation e) <> "-> " <> edgeTarget e
          <> " [" <> confText (edgeConfidence e) <> "]"
        | e <- crCrossTypeEdges r ]
  in truncateOutput budget (T.unlines (header ++ kinds ++ bridges ++ crosses))
  where
    omittedMark 0 = ""
    omittedMark k = " (" <> tshow k <> " not listed)"

compositionText :: CommunityComposition -> Text
compositionText c =
  ", code " <> tshow (ccCodeCount c) <> ", doc " <> tshow (ccDocCount c)
  <> ", mixed_ratio " <> T.pack (show (fromIntegral (round (ccMixedRatio c * 100) :: Int) / (100 :: Double)))

truncMark :: Bool -> Text
truncMark True  = "+ (truncated)"
truncMark False = ""

fileTypeText :: FileType -> Text
fileTypeText ft = case toJSON ft of
  v -> T.filter (/= '"') (encodeText v)

confText :: Confidence -> Text
confText (Confidence c) = T.pack (show c)

tshow :: Show a => a -> Text
tshow = T.pack . show
