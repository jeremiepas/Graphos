{-# LANGUAGE StrictData #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Response types of the explorer queries (explorer-queries): @graphos around@
-- (a node's structural neighbourhood in one document) and @graphos cluster@
-- (one community in detail).
--
-- Neither is a search, so neither carries a verdict or a score; both honour
-- the query family's flag surface and its single-JSON-document rule.
-- Node and edge objects are rendered compactly (no source text, no @extra@)
-- so the document stays bounded by the number of listed items.
module Graphos.Domain.Query.Explorer
  ( -- * around
    AroundResponse(..)
  , AroundEdge(..)
  , AroundCommunity(..)
    -- * cluster
  , ClusterResponse(..)
    -- * Compact JSON
  , compactNodeJSON
  , compactEdgeJSON
  ) where

import Data.Aeson (ToJSON(..), Value(..), object, (.=))
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Text.Short (toText)

import Graphos.Domain.Types
  ( NodeId, Node(..), Edge(..), CommunityId, Confidence(..), relationToText )
import Graphos.Domain.Community.Composition (CommunityComposition)

-- | One edge incident to the explored neighbourhood, with the node at its
-- far end and that node's BFS distance from the subject.
data AroundEdge = AroundEdge
  { aeEdge     :: Edge
  , aeNode     :: Node   -- ^ the neighbour: the source of an in-edge, the target of an out-edge
  , aeDistance :: Int    -- ^ hops from the subject (1 = direct)
  } deriving (Eq, Show)

-- | The community the subject belongs to.
data AroundCommunity = AroundCommunity
  { acId          :: CommunityId
  , acLabel       :: Maybe Text
  , acComposition :: Maybe CommunityComposition  -- ^ 'Nothing' on a graph without compositions
  , acSize        :: Int                         -- ^ member count
  } deriving (Eq, Show)

-- | @graphos around NODE@.
data AroundResponse = AroundResponse
  { arNode           :: Node
  , arInEdges        :: [AroundEdge]   -- ^ edges whose target is the subject (BFS backwards at depth > 1)
  , arOutEdges       :: [AroundEdge]   -- ^ edges whose source is the subject (BFS forwards at depth > 1)
  , arInTruncated    :: Bool           -- ^ more in-edges exist than the item cap
  , arOutTruncated   :: Bool
  , arCommunity      :: Maybe AroundCommunity
  , arBridges        :: [NodeId]       -- ^ articulation points of the community's induced subgraph
  , arBridgesTruncated :: Bool
  , arBridgesSkipped :: Bool           -- ^ community above the bridge-computation size cap
  , arDepth          :: Int
  } deriving (Eq, Show)

-- | @graphos cluster ID@.
data ClusterResponse = ClusterResponse
  { crId              :: CommunityId
  , crLabel           :: Maybe Text
  , crComposition     :: Maybe CommunityComposition
  , crMemberCount     :: Int                  -- ^ members passing the filter, before the item cap
  , crMembersByKind   :: Map Text [NodeId]    -- ^ kind-less members under @"unknown"@
  , crOmittedMembers  :: Int
  , crBridges         :: [NodeId]
  , crOmittedBridges  :: Int
  , crBridgesSkipped  :: Bool
  , crCrossTypeEdges  :: [Edge]               -- ^ @references@ edges between a code and a doc-like member
  , crOmittedCrossTypeEdges :: Int
  , crUnscannedMembers :: Int                 -- ^ members beyond the scan bound, not looked at
  , crEdgeScanTruncated :: Bool               -- ^ the cross-type edge scan hit its bound
  } deriving (Eq, Show)

-- | A node without its source text or free-form @extra@ payload.
compactNodeJSON :: Node -> Value
compactNodeJSON n = object
  [ "id"           .= nodeId n
  , "label"        .= toText (nodeLabel n)
  , "file_type"    .= nodeFileType n
  , "kind"         .= fmap toText (nodeKind n)
  , "source_file"  .= toText (nodeSourceFile n)
  , "line_start"   .= nodeLineStart n
  , "line_end"     .= nodeLineEnd n
  , "community_id" .= nodeCommunityId n
  ]

-- | An edge as @{source, target, relation, confidence}@.
compactEdgeJSON :: Edge -> Value
compactEdgeJSON e = object
  [ "source"     .= edgeSource e
  , "target"     .= edgeTarget e
  , "relation"   .= relationToText (edgeRelation e)
  , "confidence" .= unConfidence (edgeConfidence e)
  ]
  where unConfidence (Confidence c) = c

instance ToJSON AroundEdge where
  toJSON ae = object
    [ "edge"     .= compactEdgeJSON (aeEdge ae)
    , "node"     .= compactNodeJSON (aeNode ae)
    , "distance" .= aeDistance ae
    ]

instance ToJSON AroundCommunity where
  toJSON c = object
    [ "id"          .= acId c
    , "label"       .= acLabel c
    , "composition" .= acComposition c
    , "size"        .= acSize c
    ]

instance ToJSON AroundResponse where
  toJSON r = object
    [ "node"            .= compactNodeJSON (arNode r)
    , "in_edges"        .= arInEdges r
    , "out_edges"       .= arOutEdges r
    , "community"       .= arCommunity r
    , "bridges"         .= arBridges r
    , "bridges_skipped" .= arBridgesSkipped r
    , "depth"           .= arDepth r
    , "truncated"       .= object
        [ "in_edges"  .= arInTruncated r
        , "out_edges" .= arOutTruncated r
        , "bridges"   .= arBridgesTruncated r
        ]
    ]

instance ToJSON ClusterResponse where
  toJSON r = object
    [ "id"               .= crId r
    , "label"            .= crLabel r
    , "composition"      .= crComposition r
    , "member_count"     .= crMemberCount r
    , "members_by_kind"  .= crMembersByKind r
    , "bridges"          .= crBridges r
    , "bridges_skipped"  .= crBridgesSkipped r
    , "cross_type_edges" .= map compactEdgeJSON (crCrossTypeEdges r)
    , "omitted"          .= object
        [ "members"          .= crOmittedMembers r
        , "bridges"          .= crOmittedBridges r
        , "cross_type_edges" .= crOmittedCrossTypeEdges r
        , "unscanned_members" .= crUnscannedMembers r
        , "edge_scan_truncated" .= crEdgeScanTruncated r
        ]
    ]
