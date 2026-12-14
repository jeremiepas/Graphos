{-# LANGUAGE OverloadedStrings #-}
-- | @GET /api/payload@: the interned viewer payload of the graph
-- @graphos serve@ holds — the same JSON an embedded @graph.html@ inlines —
-- so the static viewer boots a remote-mode document the way it boots an
-- embedded one (openspec change @viewer-remote-payload@).
--
-- Wired by "Graphos.Infrastructure.Server.QueryAPI" as a read: it shares the
-- origin allow-list, the Host guard and the 405 behaviour of every other read
-- route. The payload is built from the loaded graph on each request and
-- encoded lazily into the response body. Above 'defaultPayloadServeCap'
-- (estimated from the node and edge counts, before anything is built) the
-- answer is 413: such a graph is for the progressive Studio viewer.
module Graphos.Infrastructure.Server.PayloadAPI
  ( handleViewerPayload
  , handleViewerPayloadWith
  ) where

import Data.Aeson (encode, object, (.=))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Network.HTTP.Types (status200, status413, hContentType, hCacheControl)
import Network.Wai (Response, responseLBS)

import Graphos.Domain.Graph (gNodes, gEdges)
import Graphos.Domain.HtmlMode (defaultPayloadServeCap, estimatePayloadBytes, payloadServable)
import Graphos.Infrastructure.Export.HTML (computePayloadFor, convertAggregate)
import Graphos.UseCase.Load (LoadResult(..))

-- | @GET /api/payload@ with the default cap.
handleViewerPayload :: LoadResult -> Response
handleViewerPayload = handleViewerPayloadWith defaultPayloadServeCap

-- | @GET /api/payload@ with an explicit cap on the estimated payload bytes.
handleViewerPayloadWith :: Int -> LoadResult -> Response
handleViewerPayloadWith cap lr
  | payloadServable cap nNodes nEdges =
      responseLBS status200 headers (encode payload)
  | otherwise =
      responseLBS status413 headers $ encode $ object
        [ "error" .= ("graph too large for the static viewer" :: Text)
        , "estimated_bytes" .= estimatePayloadBytes nNodes nEdges
        , "cap_bytes" .= cap
        , "hint" .= ("open this graph in graphos-studio, which loads it slice by slice" :: Text)
        ]
  where
    g = lrGraph lr
    nNodes = Map.size (gNodes g)
    nEdges = Map.size (gEdges g)
    labels = if Map.null (lrCommunityLabels lr) then Nothing else Just (lrCommunityLabels lr)
    payload = computePayloadFor g (lrCommunities lr) labels
                (map convertAggregate (lrCommunityAggregates lr))
    -- The graph can change under the server (mutations, watch): never cached.
    headers = [ (hContentType, "application/json; charset=utf-8"), (hCacheControl, "no-store") ]
