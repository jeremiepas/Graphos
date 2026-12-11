{-# LANGUAGE OverloadedStrings #-}
-- | Bounded slices of the loaded graph (progressive-graph-interface §1,
-- capability @graph-slice-api@).
--
-- Three slice kinds serve a client that must never hold the whole graph:
--
--   * 'overviewSlice' — community aggregates plus graph totals and hash; no
--     node or edge object at all.
--   * 'communitySlice' — one community's members, degree-descending (hubs
--     first), cursor-paged, with the internal edges among returned members
--     and bridge counts towards other communities (community id only).
--   * 'neighborhoodSlice' — a capped BFS around one node, with per-direction
--     truncation flags.
--
-- Every response is clamped by 'SliceLimits', states the totals of its scope
-- and marks each truncation explicitly. Work per request is proportional to
-- the slice scope (one community, one neighbourhood), never to the graph:
-- members come from the community map, adjacency from the graph's
-- precomputed forward/backward maps, edges from keyed lookups.
module Graphos.UseCase.Query.Slice
  ( -- * Limits and paging
    SliceLimits(..)
  , defaultSliceLimits
  , PageSize(..)
  , clampPage
  , SliceError(..)
  , encodeCursor
  , decodeCursor
  , encodeCursorAt
  , decodeCursorAt
    -- * Slice records
  , SliceNode(..)
  , SliceEdge(..)
  , Bridge(..)
  , OverviewSlice(..)
  , CommunityPage(..)
  , NeighborhoodSlice(..)
    -- * Slices
  , overviewSlice
  , communitySlice
  , neighborhoodSlice
    -- * Helpers shared with query groups
  , sliceGraphHash
  , communityOf
  , nodeDegreeIn
  ) where

import Data.Aeson (ToJSON(..), object, (.=))
import Data.Aeson.Types (Pair)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Ord (Down(..))
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Short (toText)
import Text.Read (readMaybe)

import Graphos.Domain.Types
import Graphos.Domain.Graph (Graph(..))
import Graphos.Domain.Graph.Index (GraphIndex(..))
import Graphos.UseCase.Cluster (colorForCommunity)
import Graphos.UseCase.Load (LoadResult(..))

-- ───────────────────────────────────────────────
-- Limits, paging, cursors
-- ───────────────────────────────────────────────

-- | Server-side hard caps. A request can lower but never raise them.
data SliceLimits = SliceLimits
  { slDefaultPageNodes         :: !Int  -- ^ community page size when none is requested
  , slMaxPageNodes             :: !Int  -- ^ hard cap on nodes per community page
  , slMaxEdges                 :: !Int  -- ^ hard cap on edge (and bridge) entries per response
  , slDefaultDepth             :: !Int  -- ^ neighbourhood depth when none is requested
  , slMaxDepth                 :: !Int  -- ^ hard cap on neighbourhood depth
  , slDefaultNeighborhoodNodes :: !Int  -- ^ neighbourhood node cap when none is requested
  , slMaxNeighborhoodNodes     :: !Int  -- ^ hard cap on neighbourhood nodes
  , slDefaultGroupPage         :: !Int  -- ^ group membership page size when none is requested
  , slMaxGroupPage             :: !Int  -- ^ hard cap on group members per page / ids per resolve
  , slMaxGroups                :: !Int  -- ^ hard cap on groups per set
  , slMaxResolveGroups         :: !Int  -- ^ hard cap on groups per resolve request
  , slResolveMatchBudget       :: !Int  -- ^ total matches a resolve may evaluate before stopping
  , slMaxRequestBytes          :: !Int  -- ^ hard cap on a request body (resolve, group-set save)
  } deriving (Eq, Show)

-- | The caps @graphos serve@ uses.
defaultSliceLimits :: SliceLimits
defaultSliceLimits = SliceLimits
  { slDefaultPageNodes         = 500
  , slMaxPageNodes             = 2000
  , slMaxEdges                 = 20000
  , slDefaultDepth             = 1
  , slMaxDepth                 = 3
  , slDefaultNeighborhoodNodes = 200
  , slMaxNeighborhoodNodes     = 2000
  , slDefaultGroupPage         = 1000
  , slMaxGroupPage             = 5000
  , slMaxGroups                = 64
  , slMaxResolveGroups         = 16
  , slResolveMatchBudget       = 500000
  , slMaxRequestBytes          = 1024 * 1024
  }

-- | A requested size resolved against its default and hard cap.
data PageSize = PageSize
  { psRequested :: !(Maybe Int)
  , psEffective :: !Int
  , psCapped    :: !Bool   -- ^ the request exceeded the hard cap
  } deriving (Eq, Show)

-- | Resolve a requested size: absent → default; clamped to [1, cap].
clampPage :: Int -> Int -> Maybe Int -> PageSize
clampPage def cap mReq =
  let r = fromMaybe def mReq
  in PageSize mReq (max 1 (min cap r)) (r > cap)

instance ToJSON PageSize where
  toJSON p = object
    [ "requested" .= psRequested p
    , "effective" .= psEffective p
    , "capped"    .= psCapped p
    ]

-- | Why a slice could not be served.
data SliceError
  = SliceNotFound Text [Text]  -- ^ what kind, and the unknown ids
  | SliceBadRequest Text
  | SliceStaleCursor Text      -- ^ the cursor belongs to a replaced graph
  deriving (Eq, Show)

-- | Cursors are opaque to clients: a graph-hash prefix and an offset. A
-- cursor minted before the graph was replaced is rejected rather than
-- silently paging a different ordering.
encodeCursor :: Text -> Int -> Text
encodeCursor hash off = hashPrefix hash <> ":" <> T.pack (show off)

-- | Decode a cursor against the current graph hash.
decodeCursor :: Text -> Text -> Either SliceError Int
decodeCursor hash c = case T.splitOn ":" c of
  [h, o] | Just off <- readMaybe (T.unpack o), off >= 0 ->
    if h == hashPrefix hash
      then Right off
      else Left (SliceStaleCursor "cursor was issued for a previous graph; restart paging")
  _ -> Left (SliceBadRequest ("malformed cursor: " <> c))

-- | Community-page cursor: a node offset plus, when the edge cap fell inside
-- one member's edges, how many of that member's edges were already served.
encodeCursorAt :: Text -> Int -> Int -> Text
encodeCursorAt hash off 0    = encodeCursor hash off
encodeCursorAt hash off skip = encodeCursor hash off <> ":" <> T.pack (show skip)

-- | Decode a community-page cursor (two or three fields).
decodeCursorAt :: Text -> Text -> Either SliceError (Int, Int)
decodeCursorAt hash c = case T.splitOn ":" c of
  [h, o, k] | Just skip <- readMaybe (T.unpack k), skip >= 0 ->
    (\off -> (off, skip)) <$> decodeCursor hash (h <> ":" <> o)
  _ -> (\off -> (off, 0)) <$> decodeCursor hash c

hashPrefix :: Text -> Text
hashPrefix h = let p = T.take 16 h in if T.null p then "0" else p

-- ───────────────────────────────────────────────
-- Records
-- ───────────────────────────────────────────────

-- | One node as served by a slice.
data SliceNode = SliceNode
  { slnId         :: !NodeId
  , slnLabel      :: !Text
  , slnCommunity  :: !(Maybe CommunityId)
  , slnDegree     :: !Int
  , slnKind       :: !(Maybe Text)
  , slnFileType   :: !FileType
  , slnSourceFile :: !Text
  , slnLine       :: !(Maybe Int)
  , slnIsBridge   :: !Bool
  } deriving (Eq, Show)

instance ToJSON SliceNode where
  toJSON = object . sliceNodePairs

sliceNodePairs :: SliceNode -> [Pair]
sliceNodePairs n =
    [ "id"          .= slnId n
    , "label"       .= slnLabel n
    , "community"   .= slnCommunity n
    , "degree"      .= slnDegree n
    , "kind"        .= slnKind n
    , "file_type"   .= slnFileType n
    , "source_file" .= slnSourceFile n
    , "line"        .= slnLine n
    , "is_bridge"   .= slnIsBridge n
    ]

-- | One edge as served by a slice.
data SliceEdge = SliceEdge
  { sleSource   :: !NodeId
  , sleTarget   :: !NodeId
  , sleRelation :: !Text
  , sleWeight   :: !Double
  } deriving (Eq, Show)

instance ToJSON SliceEdge where
  toJSON e = object
    [ "source"   .= sleSource e
    , "target"   .= sleTarget e
    , "relation" .= sleRelation e
    , "weight"   .= sleWeight e
    ]

-- | Links from a returned member to another community: the foreign nodes are
-- not served, only their community and how many neighbours lie there.
data Bridge = Bridge
  { brSource    :: !NodeId
  , brCommunity :: !(Maybe CommunityId)
  , brCount     :: !Int
  } deriving (Eq, Show)

instance ToJSON Bridge where
  toJSON b = object
    [ "source"    .= brSource b
    , "community" .= brCommunity b
    , "count"     .= brCount b
    ]

-- | The overview: aggregates and totals, never a node or an edge.
data OverviewSlice = OverviewSlice
  { ovHash        :: !Text
  , ovNodes       :: !Int
  , ovEdges       :: !Int
  , ovCommunities :: !Int
  , ovAggregates  :: ![CommunityAggregate]
  , ovDerived     :: !Bool  -- ^ aggregates derived at serve time (graph.json had none)
  } deriving (Eq, Show)

instance ToJSON OverviewSlice where
  toJSON o = object
    [ "graph_hash" .= ovHash o
    , "totals" .= object
        [ "nodes"       .= ovNodes o
        , "edges"       .= ovEdges o
        , "communities" .= ovCommunities o
        ]
    , "aggregates"        .= ovAggregates o
    , "aggregates_source" .= (if ovDerived o then "derived" else "graph.json" :: Text)
    ]

-- | One page of a community.
data CommunityPage = CommunityPage
  { cpHash             :: !Text
  , cpCommunity        :: !CommunityId
  , cpTotalMembers     :: !Int
  , cpTotalInternal    :: !Int
  , cpOffset           :: !Int
  , cpPageSize         :: !PageSize
  , cpNodes            :: ![SliceNode]
  , cpEdges            :: ![SliceEdge]
  , cpBridges          :: ![Bridge]
  , cpNextCursor       :: !(Maybe Text)
  , cpEdgesTruncated   :: !Bool  -- ^ the page ended early at the edge cap; next_cursor resumes there, nothing is lost
  , cpLoadedThrough    :: !Int   -- ^ members delivered (fully or in part) through this page
  , cpBridgesTruncated :: !Bool
  } deriving (Eq, Show)

instance ToJSON CommunityPage where
  toJSON p = object $
    [ "graph_hash" .= cpHash p
    , "community"  .= cpCommunity p
    , "totals" .= object
        [ "members"        .= cpTotalMembers p
        , "internal_edges" .= cpTotalInternal p
        ]
    , "page" .= object
        [ "offset"   .= cpOffset p
        , "size"     .= cpPageSize p
        , "returned" .= length (cpNodes p)
        , "loaded_through" .= cpLoadedThrough p
        ]
    , "nodes"   .= cpNodes p
    , "edges"   .= cpEdges p
    , "bridges" .= cpBridges p
    , "truncated" .= object
        [ "page_size"  .= psCapped (cpPageSize p)
        , "more_pages" .= maybe False (const True) (cpNextCursor p)
        , "edges"      .= cpEdgesTruncated p
        , "bridges"    .= cpBridgesTruncated p
        ]
    ] ++ maybe [] (\c -> ["next_cursor" .= c]) (cpNextCursor p)

-- | A capped neighbourhood.
data NeighborhoodSlice = NeighborhoodSlice
  { nsHash           :: !Text
  , nsFocus          :: !NodeId
  , nsDepth          :: !PageSize   -- ^ requested/effective depth
  , nsNodeCap        :: !PageSize   -- ^ requested/effective node cap
  , nsNodes          :: ![(SliceNode, Int)]  -- ^ node and its BFS depth
  , nsEdges          :: ![SliceEdge]
  , nsTruncOut       :: !Bool  -- ^ outgoing neighbours were dropped by the node cap
  , nsTruncIn        :: !Bool  -- ^ incoming neighbours were dropped by the node cap
  , nsBeyondDepth    :: !Bool  -- ^ neighbours exist past the effective depth
  , nsEdgesTruncated :: !Bool
  , nsFocusDegree    :: !Int
  } deriving (Eq, Show)

instance ToJSON NeighborhoodSlice where
  toJSON s = object
    [ "graph_hash" .= nsHash s
    , "node"       .= nsFocus s
    , "depth"      .= nsDepth s
    , "node_cap"   .= nsNodeCap s
    , "totals" .= object
        [ "nodes"        .= length (nsNodes s)
        , "edges"        .= length (nsEdges s)
        , "focus_degree" .= nsFocusDegree s
        ]
    , "nodes" .= [ object (sliceNodePairs n ++ ["depth" .= d]) | (n, d) <- nsNodes s ]
    , "edges" .= nsEdges s
    , "truncated" .= object
        [ "out"          .= nsTruncOut s
        , "in"           .= nsTruncIn s
        , "beyond_depth" .= nsBeyondDepth s
        , "depth"        .= psCapped (nsDepth s)
        , "node_cap"     .= psCapped (nsNodeCap s)
        , "edges"        .= nsEdgesTruncated s
        ]
    ]

-- ───────────────────────────────────────────────
-- Shared helpers
-- ───────────────────────────────────────────────

-- | The hash of the graph currently served (recomputed by mutations).
sliceGraphHash :: LoadResult -> Text
sliceGraphHash = gHash . lrGraph

-- | Community of a node: the load-time reverse index, falling back to the
-- node's own field (nodes created by a mutation are absent from the index).
communityOf :: LoadResult -> NodeId -> Maybe CommunityId
communityOf lr nid = case Map.lookup nid (giCommunityIdx (lrIndex lr)) of
  Just c  -> Just c
  Nothing -> Map.lookup nid (gNodes (lrGraph lr)) >>= nodeCommunityId

-- | All neighbours of a node, either direction.
neighbours :: Graph -> NodeId -> Set NodeId
neighbours g u = Set.union (adjOut g u) (Map.findWithDefault Set.empty u (gAdjBack g))

adjOut :: Graph -> NodeId -> Set NodeId
adjOut g u = Map.findWithDefault Set.empty u (gAdjFwd g)

-- | Degree as served: forward plus backward adjacency sizes (O(log N)).
nodeDegreeIn :: Graph -> NodeId -> Int
nodeDegreeIn g u =
  Set.size (adjOut g u) + Set.size (Map.findWithDefault Set.empty u (gAdjBack g))

-- | The edges stored between two nodes, either orientation.
pairEdges :: Graph -> NodeId -> NodeId -> [Edge]
pairEdges g u v
  | u == v    = mapMaybe look [(u, u)]
  | otherwise = mapMaybe look [(u, v), (v, u)]
  where look k = Map.lookup k (gEdges g)

toSliceNode :: LoadResult -> NodeId -> Maybe SliceNode
toSliceNode lr nid = do
  n <- Map.lookup nid (gNodes (lrGraph lr))
  pure SliceNode
    { slnId         = nid
    , slnLabel      = toText (nodeLabel n)
    , slnCommunity  = communityOf lr nid
    , slnDegree     = nodeDegreeIn (lrGraph lr) nid
    , slnKind       = fmap toText (nodeKind n)
    , slnFileType   = nodeFileType n
    , slnSourceFile = toText (nodeSourceFile n)
    , slnLine       = nodeLineStart n
    , slnIsBridge   = fromMaybe False (nodeIsBridge n)
    }

toSliceEdge :: Edge -> SliceEdge
toSliceEdge e = SliceEdge
  { sleSource   = edgeSource e
  , sleTarget   = edgeTarget e
  , sleRelation = relationToText (edgeRelation e)
  , sleWeight   = edgeWeight e
  }

-- | Take at most @n@ elements, reporting whether more existed. Lazy in the
-- tail, so a capped take never forces the rest of the list.
takeCapped :: Int -> [a] -> ([a], Bool)
takeCapped n xs = let (h, t) = splitAt n xs in (h, not (null t))

-- ───────────────────────────────────────────────
-- Overview
-- ───────────────────────────────────────────────

-- | Aggregates + totals + hash. Serves the @community_aggregates@ recorded
-- in graph.json; a legacy graph without them gets aggregates derived from
-- the community map (member counts, cohesion, labels — no articulation
-- analysis, so bridge counts are 0).
overviewSlice :: LoadResult -> OverviewSlice
overviewSlice lr =
  let g = lrGraph lr
      recorded = lrCommunityAggregates lr
      derived = null recorded
      aggs = if derived then deriveAggregates lr else recorded
  in OverviewSlice
       { ovHash        = gHash g
       , ovNodes       = Map.size (gNodes g)
       , ovEdges       = Map.size (gEdges g)
       , ovCommunities = if Map.null (lrCommunities lr) then length aggs else Map.size (lrCommunities lr)
       , ovAggregates  = aggs
       , ovDerived     = derived
       }

deriveAggregates :: LoadResult -> [CommunityAggregate]
deriveAggregates lr =
  [ CommunityAggregate
      { caId                   = T.pack (show cid)
      , caMemberCount          = length members
      , caCohesion             = Map.findWithDefault 0 cid (lrCohesion lr)
      , caBridgeCount          = 0
      , caColor                = colorForCommunity cid
      , caLabel                = case Map.lookup cid (lrCommunityLabels lr) of
                                   Just l | not (T.null l) -> l
                                   _ -> "Community " <> T.pack (show cid)
      , caRepresentativeLabels = take 3
          [ toText (nodeLabel n) | m <- members, Just n <- [Map.lookup m (gNodes (lrGraph lr))] ]
      , caInterCommunityEdges  = []
      , caDominantKind         = Nothing
      , caMixedRatio           = 0
      , caCodeDocEdges         = 0
      }
  | (cid, members) <- Map.toList (lrCommunities lr)
  ]

-- ───────────────────────────────────────────────
-- Community pages
-- ───────────────────────────────────────────────

-- | One page of a community, hubs first.
--
-- Members are ranked by (degree descending, id ascending). Each internal
-- edge is served exactly once, on the page of its later-ranked endpoint, so
-- walking every cursor yields every member and every internal edge once.
-- When the edge cap is reached the page ends at that member's boundary (or,
-- for a member whose own edges exceed the cap, inside its edge list) and the
-- cursor resumes exactly there.
-- Cost: O(M log M + E_M) for a community of M members and E_M incident
-- adjacency entries — never proportional to the graph.
communitySlice :: SliceLimits -> LoadResult -> CommunityId -> Maybe Int -> Maybe Text -> Either SliceError CommunityPage
communitySlice lim lr cid mSize mCursor =
  case Map.lookup cid (lrCommunities lr) of
    Nothing -> Left (SliceNotFound "community" [T.pack (show cid)])
    Just raw -> do
      let g = lrGraph lr
          hash = gHash g
      (offset, skip0) <- maybe (Right (0, 0)) (decodeCursorAt hash) mCursor
      let members = [ m | m <- raw, Map.member m (gNodes g) ]
          ranked = sortOn (\m -> (Down (nodeDegreeIn g m), m)) members
          rankOf = Map.fromList (zip ranked [0 :: Int ..])
          total = Map.size rankOf
          ps = clampPage (slDefaultPageNodes lim) (slMaxPageNodes lim) mSize
          edgeCap = max 1 (slMaxEdges lim)
          candidates = take (psEffective ps) (zip (drop offset ranked) [offset ..])
          -- edges of the pair {u,v} are emitted by the later-ranked endpoint
          earlierEdges (u, ru) =
            [ e
            | v <- Set.toList (neighbours g u)
            , Just rv <- [Map.lookup v rankOf]
            , rv <= ru
            , e <- pairEdges g u v
            ]
          -- Fill the page member by member. A member whose edges would push
          -- the page past the edge cap starts the next page instead, so no
          -- edge is dropped; a member that alone exceeds the cap is split
          -- across pages through the cursor's edge offset.
          fill _ [] = ([], [], Nothing)
          fill used ((u, ru) : rest) =
            let skip = if ru == offset then skip0 else 0
                es = drop skip (earlierEdges (u, ru))
                (taken, more) = takeCapped (edgeCap - used) es
                newMember = skip == 0
                sendNode = [ u | newMember ]
            in if not more
                 then let (ns, ess, nxt) = fill (used + length taken) rest
                      in (sendNode ++ ns, taken ++ ess, nxt)
                 else if used == 0
                   then (sendNode, taken, Just (ru, skip + length taken))
                   else ([], [], Just (ru, 0))
          (pageIds, pageEdges, cut) = fill 0 candidates
          edgesTrunc = maybe False (const True) cut
          totalInternal = length (concatMap earlierEdges (Map.toList rankOf))
          bridgesOf u = Map.toList $ Map.fromListWith (+)
            [ (communityOf lr v, 1 :: Int)
            | v <- Set.toList (neighbours g u)
            , not (Map.member v rankOf)
            ]
          (pageBridges, bridgesTrunc) = takeCapped (slMaxEdges lim)
            [ Bridge u c n | u <- pageIds, (c, n) <- bridgesOf u ]
          consumed = offset + length candidates
          next = case cut of
            Just (off', skip') -> Just (encodeCursorAt hash off' skip')
            Nothing | consumed < total -> Just (encodeCursor hash consumed)
                    | otherwise -> Nothing
      pure CommunityPage
        { cpHash             = hash
        , cpCommunity        = cid
        , cpTotalMembers     = total
        , cpTotalInternal    = totalInternal
        , cpOffset           = offset
        , cpPageSize         = ps
        , cpNodes            = mapMaybe (toSliceNode lr) pageIds
        , cpEdges            = map toSliceEdge pageEdges
        , cpBridges          = pageBridges
        , cpNextCursor       = next
        , cpEdgesTruncated   = edgesTrunc
        , cpLoadedThrough    = offset + length pageIds + (if skip0 > 0 then 1 else 0)
        , cpBridgesTruncated = bridgesTrunc
        }

-- ───────────────────────────────────────────────
-- Neighbourhoods
-- ───────────────────────────────────────────────

data Direction = DirOut | DirIn deriving (Eq)

-- | BFS around one node, both directions, capped in depth and node count.
-- Truncation is reported per direction (an outgoing or incoming neighbour
-- was dropped by the node cap) and past the depth limit. Cost is bounded by
-- the adjacency of the returned nodes; the scan stops as soon as both
-- direction flags are known.
neighborhoodSlice :: SliceLimits -> LoadResult -> NodeId -> Maybe Int -> Maybe Int -> Either SliceError NeighborhoodSlice
neighborhoodSlice lim lr focus mDepth mCap
  | not (Map.member focus (gNodes g)) = Left (SliceNotFound "node" [focus])
  | otherwise =
      let dps = clampPage (slDefaultDepth lim) (slMaxDepth lim) mDepth
          cps = clampPage (slDefaultNeighborhoodNodes lim) (slMaxNeighborhoodNodes lim) mCap
          cap = psEffective cps
          (visited, order, finalFrontier, tOut, tIn, depthReached) =
            bfs (psEffective dps) cap
          visitedSet = Map.keysSet visited
          beyond = depthReached && any (\u -> any (`Set.notMember` visitedSet) (Set.toList (neighbours g u))) finalFrontier
          edgesAll =
            [ e
            | u <- order
            , v <- Set.toList (Set.intersection (adjOut g u) visitedSet)
            , Just e <- [Map.lookup (u, v) (gEdges g)]
            ]
          (es, eTrunc) = takeCapped (slMaxEdges lim) edgesAll
      in Right NeighborhoodSlice
           { nsHash           = gHash g
           , nsFocus          = focus
           , nsDepth          = dps
           , nsNodeCap        = cps
           , nsNodes          = [ (n, d) | u <- order, Just n <- [toSliceNode lr u], let d = Map.findWithDefault 0 u visited ]
           , nsEdges          = map toSliceEdge es
           , nsTruncOut       = tOut
           , nsTruncIn        = tIn
           , nsBeyondDepth    = beyond
           , nsEdgesTruncated = eTrunc
           , nsFocusDegree    = nodeDegreeIn g focus
           }
  where
    g = lrGraph lr
    dirOf u v = if Map.member (u, v) (gEdges g) then DirOut else DirIn
    incident u =
      let out = adjOut g u
      in [ (DirOut, v) | v <- Set.toList out ]
         ++ [ (dirOf u v, v) | v <- Set.toList (Map.findWithDefault Set.empty u (gAdjBack g)), Set.notMember v out ]

    -- Returns (depth map, discovery order, last frontier, out-trunc, in-trunc,
    -- whether the depth limit — not the cap — ended the walk).
    bfs maxDepth cap = level 0 (Map.singleton focus 0) [focus] [focus] False False
      where
        level d visited order frontier tOut tIn
          | null frontier = (visited, order, [], tOut, tIn, False)
          | d >= maxDepth = (visited, order, frontier, tOut, tIn, True)
          | otherwise =
              let (visited', newRev, tOut', tIn') =
                    scan visited [] tOut tIn [ c | u <- frontier, c <- incident u ]
                  newNodes = reverse newRev
              in if tOut' || tIn' || null newNodes
                   then -- the cap stopped the walk (or nothing new): report this frontier
                        let (vis2, ord2, fr2) = (visited', order ++ newNodes, newNodes)
                        in if null newNodes
                             then (vis2, ord2, [], tOut', tIn', False)
                             else (vis2, ord2, fr2, tOut', tIn', d + 1 >= maxDepth)
                   else level (d + 1) visited' (order ++ newNodes) newNodes tOut' tIn'
          where
            scan vis acc o i [] = (vis, acc, o, i)
            scan vis acc o i ((dir, v) : rest)
              | Map.member v vis = scan vis acc o i rest
              | Map.size vis < cap = scan (Map.insert v (d + 1) vis) (v : acc) o i rest
              | otherwise =
                  let o' = o || dir == DirOut
                      i' = i || dir == DirIn
                  in if o' && i' then (vis, acc, o', i') else scan vis acc o' i' rest
