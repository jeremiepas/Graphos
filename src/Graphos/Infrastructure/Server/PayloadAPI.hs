{-# LANGUAGE OverloadedStrings #-}
-- | @GET /api/payload@: the interned viewer payload of the graph
-- @graphos serve@ holds — the same JSON an embedded @graph.html@ inlines —
-- so the static viewer boots a remote-mode document the way it boots an
-- embedded one (openspec change @viewer-remote-payload@).
--
-- Wired by "Graphos.Infrastructure.Server.QueryAPI" as a read: it shares the
-- origin allow-list, the Host guard and the 405 behaviour of every other read
-- route. Building and sending a payload costs memory and time in proportion
-- to the graph, so before anything is built the route:
--
-- * refuses (403) a request a browser marks @Sec-Fetch-Site: cross-site@ and
--   one whose @Origin@ the allow-list refuses — the CORS headers would keep
--   such a page from reading the answer, but not the server from building it
--   (an @<img>@ or no-cors fetch sends no @Origin@, @Sec-Fetch-Site@ still
--   marks it). Both are skipped under the explicit
--   @GRAPHOS_SERVE_ALLOWED_ORIGINS=*@ opt-in, which opens every read;
-- * refuses (413) a graph whose estimated payload ('payloadBytesEstimate',
--   an O(n) tally of the strings it would carry) exceeds the cap;
-- * builds at most one payload at a time: a request arriving while another
--   one is being built and sent gets 503 with @Retry-After@.
--
-- The payload is built from the loaded graph on each request and encoded
-- lazily into the response body; nothing is cached. @graphos serve@ loads
-- @graph.json@ once at startup, and only @/api/cypher/mutate@ replaces the
-- graph it serves, so an answer is never cached by the client either.
module Graphos.Infrastructure.Server.PayloadAPI
  ( PayloadGate
  , newPayloadGate
  , payloadGate
  , PayloadRequest(..)
  , handleViewerPayload
  , handleViewerPayloadWith
  ) where

import Control.Concurrent.MVar (MVar, newMVar, tryTakeMVar, putMVar)
import Control.Exception (mask, finally)
import Data.Aeson (encode, object, (.=))
import Data.Aeson.Types (Pair)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Network.HTTP.Types (Status, status200, status403, status413, status503, hContentType, hCacheControl, ResponseHeaders)
import Network.Wai (Response, responseLBS)
import System.IO.Unsafe (unsafePerformIO)

import Graphos.Domain.HtmlMode (defaultPayloadServeCap, payloadServable)
import Graphos.Infrastructure.Export.HTML (computePayloadFor, convertAggregate, payloadBytesEstimate)
import Graphos.UseCase.Load (LoadResult(..))

-- | The slot of the one payload build allowed at a time.
newtype PayloadGate = PayloadGate (MVar ())

newPayloadGate :: IO PayloadGate
newPayloadGate = PayloadGate <$> newMVar ()

-- | The process-wide gate @graphos serve@ uses: one payload build at a time
-- across every connection.
payloadGate :: PayloadGate
payloadGate = unsafePerformIO newPayloadGate
{-# NOINLINE payloadGate #-}

-- | What the route needs to know about the request before building.
data PayloadRequest = PayloadRequest
  { prOpenReads     :: Bool                  -- ^ @GRAPHOS_SERVE_ALLOWED_ORIGINS=*@ opt-in
  , prOriginRefused :: Bool                  -- ^ an @Origin@ the allow-list refuses
  , prFetchSite     :: Maybe BS.ByteString   -- ^ @Sec-Fetch-Site@, if sent
  }

-- | Seconds a client is asked to wait when the build slot is taken.
retryAfterSeconds :: Int
retryAfterSeconds = 5

-- | @GET /api/payload@ with the process-wide gate and the default cap.
handleViewerPayload :: PayloadRequest -> LoadResult -> (Response -> IO a) -> IO a
handleViewerPayload = handleViewerPayloadWith payloadGate defaultPayloadServeCap

-- | @GET /api/payload@ with an explicit gate and cap (bytes of estimate).
handleViewerPayloadWith :: PayloadGate -> Int -> PayloadRequest -> LoadResult -> (Response -> IO a) -> IO a
handleViewerPayloadWith (PayloadGate slot) cap pr lr respond
  | not (prOpenReads pr) && prFetchSite pr == Just "cross-site" =
      respond (errorResponse status403 [] "cross-site requests cannot read the graph payload" [])
  | not (prOpenReads pr) && prOriginRefused pr =
      respond (errorResponse status403 [] "this origin is not allowed to read the graph payload" [])
  | not (payloadServable cap estimate) =
      respond $ errorResponse status413 [] "graph too large for the static viewer"
        [ "estimated_bytes" .= estimate
        , "cap_bytes" .= cap
        , "hint" .= ("open this graph in graphos-studio, which loads it slice by slice" :: Text)
        ]
  | otherwise = mask $ \restore -> do
      got <- tryTakeMVar slot
      case got of
        Nothing -> restore $ respond $
          errorResponse status503 [("Retry-After", BSC.pack (show retryAfterSeconds))]
            "another graph payload is being built; retry shortly" []
        Just () -> restore (respond (responseLBS status200 headers (encode payload)))
                     `finally` putMVar slot ()
  where
    g = lrGraph lr
    aggregates = map convertAggregate (lrCommunityAggregates lr)
    estimate = payloadBytesEstimate g (lrCommunities lr) aggregates
    labels = if Map.null (lrCommunityLabels lr) then Nothing else Just (lrCommunityLabels lr)
    payload = computePayloadFor g (lrCommunities lr) labels aggregates
    headers = jsonHeaders ++ [(hCacheControl, "no-store")]

jsonHeaders :: ResponseHeaders
jsonHeaders = [(hContentType, "application/json; charset=utf-8")]

-- | A JSON error: @error@ plus any extra fields; never cached.
errorResponse :: Status -> ResponseHeaders -> Text -> [Pair] -> Response
errorResponse st extra msg fields =
  responseLBS st (jsonHeaders ++ [(hCacheControl, "no-store")] ++ extra)
    (encode (object (("error" .= msg) : fields)))
