-- | Viewer mode selection for the HTML export (progressive-graph-interface §3).
--
-- @graph.html@ is emitted in one of two modes:
--
--   * 'HtmlEmbedded' — today's document: the interned payload is inlined, so
--     the file is self-contained for graph data.
--   * 'HtmlRemote' — the same document skeleton with no payload: the static
--     viewer boots from @graphos serve@'s @/api/payload@ (up to
--     'defaultPayloadServeCap'); the progressive Studio viewer boots from the
--     slice API (@/api/slice/overview@) and fetches community and
--     neighbourhood slices on demand.
--
-- The default is 'HtmlModeEmbedded' (today's document), which works opened
-- from @file://@; a remote document needs @graphos serve@. 'HtmlModeAuto' (choose by size) and
-- 'HtmlModeRemote' are opt-in through @--html-mode@. In auto mode the choice
-- is made before anything is written, from a payload-size estimate computed
-- in O(1) from the node and edge counts, so an above-threshold graph never has
-- its payload built at all.
module Graphos.Domain.HtmlMode
  ( HtmlExportMode(..)
  , HtmlDocMode(..)
  , defaultHtmlEmbedThreshold
  , payloadBytesPerNode
  , payloadBytesPerEdge
  , estimatePayloadBytes
  , selectHtmlDocMode
  , parseHtmlExportMode
  , defaultPayloadServeCap
  , payloadServable
  ) where

-- | Requested export mode (@--html-mode@).
data HtmlExportMode
  = HtmlModeAuto      -- ^ choose by estimated payload size (opt-in)
  | HtmlModeEmbedded  -- ^ always embed the payload (default)
  | HtmlModeRemote    -- ^ never embed; data comes from the slice API
  deriving (Eq, Show)

-- | The mode actually emitted.
data HtmlDocMode
  = HtmlEmbedded
  | HtmlRemote
  deriving (Eq, Show)

-- | Upper bound of payload bytes per node asserted by the @html-lod-viewer@
-- "Embedded payload size budget" requirement.
payloadBytesPerNode :: Int
payloadBytesPerNode = 200

-- | Upper bound of payload bytes per edge (same requirement).
payloadBytesPerEdge :: Int
payloadBytesPerEdge = 24

-- | Default embed threshold on the estimated payload: 32 MiB. The budget
-- requirement makes a 104,101-node / 122,347-edge reference corpus fit in
-- 30 MB of payload; its estimate (23.7 MB) stays embedded, while graphs
-- roughly twice that size or more switch to remote mode.
defaultHtmlEmbedThreshold :: Int
defaultHtmlEmbedThreshold = 32 * 1024 * 1024

-- | Payload-size estimate from the counts alone, at the budgeted per-node
-- and per-edge bytes. O(1), so the decision never needs the payload itself.
-- Measured against emitted payloads it lands within -8%..+27% of the real
-- size (6.29 MB real vs 6.64 MB estimated on the Graphos repository graph,
-- 59.5 MB vs 75.3 MB on a 300k-node synthetic corpus).
estimatePayloadBytes :: Int -> Int -> Int
estimatePayloadBytes nNodes nEdges =
  nNodes * payloadBytesPerNode + nEdges * payloadBytesPerEdge

-- | Largest estimated payload @graphos serve@ hands to the static viewer at
-- @GET /api/payload@ (remote-mode boot): 256 MiB. The estimate is the
-- string-length tally of the served graph (the HTML export's
-- @payloadBytesEstimate@), not the count-based 'estimatePayloadBytes'. A browser parses a JSON
-- document of that size in one piece; above it the graph is for the
-- progressive Studio viewer, which never asks for the whole graph.
defaultPayloadServeCap :: Int
defaultPayloadServeCap = 256 * 1024 * 1024

-- | Whether a payload of this estimated size (bytes) may be served whole.
payloadServable :: Int -> Int -> Bool
payloadServable cap estimate = estimate <= cap

-- | Pick the emitted mode. A forced mode wins; 'HtmlModeAuto' embeds when the
-- estimate is at most the threshold.
selectHtmlDocMode :: HtmlExportMode -> Int -> Int -> Int -> HtmlDocMode
selectHtmlDocMode HtmlModeEmbedded _ _ _ = HtmlEmbedded
selectHtmlDocMode HtmlModeRemote   _ _ _ = HtmlRemote
selectHtmlDocMode HtmlModeAuto threshold nNodes nEdges
  | estimatePayloadBytes nNodes nEdges <= threshold = HtmlEmbedded
  | otherwise                                        = HtmlRemote

-- | Parse the @--html-mode@ argument.
parseHtmlExportMode :: String -> Either String HtmlExportMode
parseHtmlExportMode s = case s of
  "auto"     -> Right HtmlModeAuto
  "embedded" -> Right HtmlModeEmbedded
  "remote"   -> Right HtmlModeRemote
  _          -> Left ("--html-mode: expected auto|embedded|remote, got " ++ show s)
