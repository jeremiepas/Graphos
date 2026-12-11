{-# LANGUAGE OverloadedStrings #-}
-- | Query groups (progressive-graph-interface §4, capability @query-groups@).
--
-- A group is a named query plus a color, Obsidian-style. Membership is the
-- candidate set of the scored query engine ('scopedMatches': every node
-- matching at least one query term, optionally restricted to a source-path
-- glob) evaluated over the /whole/ loaded graph — never over what a client
-- happens to hold — so totals and per-community counts are correct for
-- regions no browser has loaded.
--
-- Several groups resolve with first-match-wins precedence in list order: a
-- node belongs to the first group whose query it matches. Evaluation is
-- read-only and costs O(matches), not O(graph).
--
-- 'GroupSet' is the portable document (version 1) used for persistence beside
-- graph.json and for export/import.
module Graphos.UseCase.Query.Groups
  ( -- * Definitions
    QueryGroup(..)
  , GroupSet(..)
  , groupSetVersion
  , emptyGroupSet
  , validateGroupSet
    -- * Evaluation
  , groupMatches
  , GroupPage(..)
  , evaluateGroup
  , GroupResolution(..)
  , ResolvedGroup(..)
  , resolveGroups
  ) where

import Control.Monad (forM_, unless, when)
import Data.Aeson
  ( FromJSON(..), ToJSON(..), Value, object, withObject, (.:), (.:?), (.!=), (.=) )
import Data.Aeson.Types (Parser)
import Data.Char (isHexDigit)
import Data.Containers.ListUtils (nubOrd)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Ord (Down(..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Short (toText)

import Graphos.Domain.Types
import Graphos.Domain.Graph (Graph(..))
import Graphos.Domain.Graph.Score (normalizeScore, fullLabelBoostForTerms)
import Graphos.UseCase.Load (LoadResult(..))
import Graphos.UseCase.Query (queryTerms, scopedMatches)
import Graphos.UseCase.Query.Slice
  ( SliceLimits(..), SliceError(..), PageSize(..), clampPage
  , encodeCursor, decodeCursor, communityOf )

-- ───────────────────────────────────────────────
-- Definitions
-- ───────────────────────────────────────────────

-- | One group: name, query (the @/api/query@ language), color, optional
-- source-path scope, and the client's visibility flags (persisted, not
-- interpreted by the server).
data QueryGroup = QueryGroup
  { qgName     :: !Text
  , qgQuery    :: !Text
  , qgColor    :: !Text
  , qgScope    :: !(Maybe Text)
  , qgHidden   :: !Bool
  , qgIsolated :: !Bool
  } deriving (Eq, Show)

instance ToJSON QueryGroup where
  toJSON q = object $
    [ "name"     .= qgName q
    , "query"    .= qgQuery q
    , "color"    .= qgColor q
    , "hidden"   .= qgHidden q
    , "isolated" .= qgIsolated q
    ] ++ maybe [] (\sc -> ["scope" .= sc]) (qgScope q)

instance FromJSON QueryGroup where
  parseJSON = withObject "QueryGroup" $ \v -> QueryGroup
    <$> v .:  "name"
    <*> v .:  "query"
    <*> v .:  "color"
    <*> v .:? "scope"
    <*> v .:? "hidden"   .!= False
    <*> v .:? "isolated" .!= False

-- | An ordered group set; list order is precedence order.
data GroupSet = GroupSet
  { gsGraphHash :: !(Maybe Text)  -- ^ hash of the graph the set was saved against (informational)
  , gsGroups    :: ![QueryGroup]
  } deriving (Eq, Show)

-- | Document version written and accepted.
groupSetVersion :: Int
groupSetVersion = 1

emptyGroupSet :: GroupSet
emptyGroupSet = GroupSet Nothing []

instance ToJSON GroupSet where
  toJSON gs = object
    [ "version"    .= groupSetVersion
    , "graph_hash" .= gsGraphHash gs
    , "groups"     .= gsGroups gs
    ]

instance FromJSON GroupSet where
  parseJSON = withObject "GroupSet" $ \v -> do
    ver <- v .:? "version" .!= groupSetVersion :: Parser Int
    unless (ver == groupSetVersion) $
      fail ("unsupported group set version " ++ show ver ++ " (expected " ++ show groupSetVersion ++ ")")
    GroupSet <$> v .:? "graph_hash" <*> v .:? "groups" .!= []

-- | Reject sets a client could not render faithfully: too many groups,
-- empty names or queries, duplicate names, colors that are not @#rgb@ /
-- @#rrggbb@ hex.
validateGroupSet :: Int -> GroupSet -> Either Text GroupSet
validateGroupSet maxGroups gs = do
  let gs' = gsGroups gs
  when (length gs' > maxGroups) $
    Left ("too many groups: " <> tshow (length gs') <> " (max " <> tshow maxGroups <> ")")
  forM_ (zip [0 :: Int ..] gs') $ \(i, q) -> do
    when (T.null (T.strip (qgName q))) $ Left ("group " <> tshow i <> ": empty name")
    when (null (queryTerms (qgQuery q))) $
      Left ("group " <> tshow i <> " (" <> qgName q <> "): query has no term longer than two characters")
    unless (validColor (qgColor q)) $
      Left ("group " <> tshow i <> " (" <> qgName q <> "): color must be #rgb or #rrggbb, got " <> qgColor q)
  let names = map qgName gs'
  when (Set.size (Set.fromList names) /= length names) $ Left "group names must be unique"
  Right gs
  where
    validColor c = case T.uncons c of
      Just ('#', hex) -> T.length hex `elem` [3, 6] && T.all isHexDigit hex
      _ -> False

tshow :: Show a => a -> Text
tshow = T.pack . show

-- ───────────────────────────────────────────────
-- Evaluation
-- ───────────────────────────────────────────────

-- | Members of a query over the whole graph, best score first (ties by id).
-- Nodes removed by a mutation since load are dropped.
groupMatches :: Graph -> LoadResult -> Text -> Maybe Text -> [(NodeId, Double)]
groupMatches g lr query mScope =
  let -- Repeated terms add no members but multiply index work.
      terms = nubOrd (queryTerms query)
      nTerms = length terms
      scored =
        [ (nid, normalizeScore raw nTerms + fullLabelBoostForTerms terms (toText (nodeLabel n)))
        | (nid, raw) <- scopedMatches g (lrIndex lr) terms mScope
        , Just n <- [Map.lookup nid (gNodes g)]
        ]
  in sortOn (\(nid, sc) -> (Down sc, nid)) scored

-- | Per-community counts, largest first; @Nothing@ is "no community".
communityCounts :: LoadResult -> [NodeId] -> [(Maybe CommunityId, Int)]
communityCounts lr ids =
  sortOn (\(c, n) -> (Down n, c)) $ Map.toList $
    Map.fromListWith (+) [ (communityOf lr nid, 1 :: Int) | nid <- ids ]

countsJSON :: [(Maybe CommunityId, Int)] -> Value
countsJSON cs = toJSON [ object ["community" .= c, "count" .= n] | (c, n) <- cs ]

-- | One page of a single group's membership.
data GroupPage = GroupPage
  { gpHash        :: !Text
  , gpQuery       :: !Text
  , gpScope       :: !(Maybe Text)
  , gpTotal       :: !Int
  , gpCommunities :: ![(Maybe CommunityId, Int)]
  , gpOffset      :: !Int
  , gpPageSize    :: !PageSize
  , gpMembers     :: ![(NodeId, Maybe CommunityId, Double)]
  , gpNextCursor  :: !(Maybe Text)
  } deriving (Eq, Show)

instance ToJSON GroupPage where
  toJSON p = object $
    [ "graph_hash" .= gpHash p
    , "query"      .= gpQuery p
    , "scope"      .= gpScope p
    , "totals" .= object
        [ "members"     .= gpTotal p
        , "communities" .= length (gpCommunities p)
        ]
    , "community_counts" .= countsJSON (gpCommunities p)
    , "page" .= object
        [ "offset"   .= gpOffset p
        , "size"     .= gpPageSize p
        , "returned" .= length (gpMembers p)
        ]
    , "members" .= [ object ["id" .= i, "community" .= c, "score" .= sc] | (i, c, sc) <- gpMembers p ]
    , "truncated" .= object
        [ "page_size"  .= psCapped (gpPageSize p)
        , "more_pages" .= maybe False (const True) (gpNextCursor p)
        ]
    ] ++ maybe [] (\c -> ["next_cursor" .= c]) (gpNextCursor p)

-- | Evaluate one group query: total, per-community counts, one member page.
evaluateGroup :: SliceLimits -> LoadResult -> Text -> Maybe Text -> Maybe Int -> Maybe Text -> Either SliceError GroupPage
evaluateGroup lim lr query mScope mSize mCursor = do
  when (null (queryTerms query)) $
    Left (SliceBadRequest "query has no term longer than two characters")
  let g = lrGraph lr
      hash = gHash g
  offset <- maybe (Right 0) (decodeCursor hash) mCursor
  let matches = groupMatches g lr query mScope
      ids = map fst matches
      total = length matches
      ps = clampPage (slDefaultGroupPage lim) (slMaxGroupPage lim) mSize
      page = take (psEffective ps) (drop offset matches)
      consumed = offset + length page
  pure GroupPage
    { gpHash        = hash
    , gpQuery       = query
    , gpScope       = mScope
    , gpTotal       = total
    , gpCommunities = communityCounts lr ids
    , gpOffset      = offset
    , gpPageSize    = ps
    , gpMembers     = [ (nid, communityOf lr nid, sc) | (nid, sc) <- page ]
    , gpNextCursor  = if consumed < total then Just (encodeCursor hash consumed) else Nothing
    }

-- | One group after precedence.
data ResolvedGroup = ResolvedGroup
  { rgIndex       :: !Int
  , rgGroup       :: !QueryGroup
  , rgMatches     :: !Int   -- ^ nodes matching the query, ignoring precedence
  , rgEffective   :: !Int   -- ^ nodes this group colors (first match wins)
  , rgCommunities :: ![(Maybe CommunityId, Int)]  -- ^ effective members per community
  , rgEvaluated   :: !Bool  -- ^ False when the match budget ran out before this group
  } deriving (Eq, Show)

-- | A group set resolved over the whole graph, plus the assignment of the
-- node ids a client asked about (typically its resident nodes).
data GroupResolution = GroupResolution
  { grHash         :: !Text
  , grGroups       :: ![ResolvedGroup]
  , grAssignments  :: ![(NodeId, Maybe Int)]  -- ^ requested id → winning group index
  , grUnknownIds   :: ![NodeId]
  , grIdsTruncated :: !Bool
  , grBudgetHit    :: !Bool  -- ^ the match budget stopped evaluation before the last group
  } deriving (Eq, Show)

instance ToJSON GroupResolution where
  toJSON r = object
    [ "graph_hash" .= grHash r
    , "groups" .=
        [ object
            [ "index"            .= rgIndex rg
            , "name"             .= qgName (rgGroup rg)
            , "color"            .= qgColor (rgGroup rg)
            , "query"            .= qgQuery (rgGroup rg)
            , "matches"          .= rgMatches rg
            , "effective"        .= rgEffective rg
            , "community_counts" .= countsJSON (rgCommunities rg)
            , "evaluated"        .= rgEvaluated rg
            ]
        | rg <- grGroups r ]
    , "assignments" .= object' [ (nid, toJSON gi) | (nid, gi) <- grAssignments r ]
    , "unknown_ids" .= grUnknownIds r
    , "truncated" .= object
        [ "node_ids"     .= grIdsTruncated r
        , "match_budget" .= grBudgetHit r
        ]
    ]
    where
      object' kvs = toJSON (Map.fromList kvs)

-- | Resolve a group set with first-match-wins precedence (list order) over
-- the whole graph, and assign the requested node ids (at most the group page
-- cap; the rest is reported as truncated).
--
-- Work is bounded: at most 'slMaxResolveGroups' groups per request, and
-- groups are evaluated in order only while the matches seen so far stay
-- under 'slResolveMatchBudget'; later groups come back with
-- @evaluated = false@ and the response flags @truncated.match_budget@.
resolveGroups :: SliceLimits -> LoadResult -> [QueryGroup] -> [NodeId] -> Either SliceError GroupResolution
resolveGroups lim lr groups requested = do
  when (length groups > slMaxResolveGroups lim) $
    Left (SliceBadRequest ("too many groups to resolve: " <> tshow (length groups)
                           <> " (max " <> tshow (slMaxResolveGroups lim) <> ")"))
  case validateGroupSet (slMaxGroups lim) (GroupSet Nothing groups) of
    Left err -> Left (SliceBadRequest err)
    Right _  -> pure ()
  let g = lrGraph lr
      step (claimed, seen, acc) (i, q)
        | seen >= slResolveMatchBudget lim =
            (claimed, seen, ResolvedGroup i q 0 0 [] False : acc)
        | otherwise =
        let ids = map fst (groupMatches g lr (qgQuery q) (qgScope q))
            eff = [ nid | nid <- ids, not (Map.member nid claimed) ]
            claimed' = foldl' (\m nid -> Map.insert nid i m) claimed eff
            rg = ResolvedGroup
                   { rgIndex       = i
                   , rgGroup       = q
                   , rgMatches     = length ids
                   , rgEffective   = length eff
                   , rgCommunities = communityCounts lr eff
                   , rgEvaluated   = True
                   }
        in (claimed', seen + length ids, rg : acc)
      (owner, _, revGroups) = foldl' step (Map.empty, 0 :: Int, []) (zip [0 ..] groups)
      (asked, idsTrunc) =
        let (h, t) = splitAt (slMaxGroupPage lim) requested in (h, not (null t))
      known = [ nid | nid <- asked, Map.member nid (gNodes g) ]
      unknown = [ nid | nid <- asked, not (Map.member nid (gNodes g)) ]
  pure GroupResolution
    { grHash         = gHash g
    , grGroups       = reverse revGroups
    , grAssignments  = [ (nid, Map.lookup nid owner) | nid <- known ]
    , grUnknownIds   = unknown
    , grIdsTruncated = idsTrunc
    , grBudgetHit    = any (not . rgEvaluated) revGroups
    }
