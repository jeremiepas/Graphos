{-# LANGUAGE BangPatterns #-}
-- | Graph-description JSON views (json-view-ingest).
--
-- A view is a small graph a user, a script or an LLM produced outside the
-- pipeline, dropped as @views/<id>.json@ beside @graph.json@. Two input
-- shapes are accepted and normalized to one canonical 'ViewGraph':
--
-- * vis-network: @{"title"?, "nodes": [{"id", "label"?, ...}], "edges"?: [{"from", "to", "relation"?, ...}]}@
-- * Cytoscape.js: @{"title"?, "elements": [...]}@ or @{"elements": {"nodes": [...], "edges": [...]}}@
--
-- Everything here is pure. The byte bound and the nesting-depth scan run
-- before decoding, so hostile input costs at most one linear pass over at
-- most 'vlMaxBytes' bytes. Errors are single human-readable messages that
-- name the offending element by position (@nodes[3].id@, @edges[0].to@).
module Graphos.Domain.View
  ( -- * Identifiers
    ViewId
  , mkViewId
  , viewIdText
  , viewIdMaxLength
    -- * Canonical view
  , ViewNode(..)
  , ViewEdge(..)
  , ViewGraph(..)
    -- * Bounds and errors
  , ViewLimits(..)
  , defaultViewLimits
  , ViewError(..)
  , viewErrorMessage
    -- * Normalization
  , normalizeView
  , normalizeViewValue
  , jsonNestingDepth
  , defaultRelation
  ) where

import Data.Aeson (Value(..), ToJSON(..), object, (.=), eitherDecodeStrict')
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Control.Applicative ((<|>))
import Control.Monad (foldM, unless, when)
import qualified Data.Set as Set
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import Data.Word (Word8)

-- ───────────────────────────────────────────────
-- Identifiers
-- ───────────────────────────────────────────────

-- | A view identifier: the file name of a view without its @.json@
-- extension. Only 'mkViewId' builds one, so every 'ViewId' is safe to join
-- to the views directory: no separator, no @..@, no leading dot.
newtype ViewId = ViewId Text
  deriving (Eq, Ord, Show)

-- | Longest accepted identifier, in characters.
viewIdMaxLength :: Int
viewIdMaxLength = 128

-- | Accept @[A-Za-z0-9][A-Za-z0-9._-]{0,127}@ without a @..@ sequence.
mkViewId :: Text -> Maybe ViewId
mkViewId t
  | T.null t                       = Nothing
  | T.length t > viewIdMaxLength   = Nothing
  | not (isAlnum (T.head t))       = Nothing
  | not (T.all allowed t)          = Nothing
  | ".." `T.isInfixOf` t           = Nothing
  | otherwise                      = Just (ViewId t)
  where
    isAlnum c = isAsciiLower c || isAsciiUpper c || isDigit c
    allowed c = isAlnum c || c == '.' || c == '_' || c == '-'

viewIdText :: ViewId -> Text
viewIdText (ViewId t) = t

-- ───────────────────────────────────────────────
-- Canonical view
-- ───────────────────────────────────────────────

data ViewNode = ViewNode
  { viewNodeId         :: !Text
  , viewNodeLabel      :: !Text
  , viewNodeTitle      :: !(Maybe Text)
  , viewNodeGroup      :: !(Maybe Text)
  , viewNodeKind       :: !(Maybe Text)
  , viewNodeSourceFile :: !(Maybe Text)
  } deriving (Eq, Show)

data ViewEdge = ViewEdge
  { viewEdgeFrom     :: !Text
  , viewEdgeTo       :: !Text
  , viewEdgeRelation :: !Text
  , viewEdgeLabel    :: !(Maybe Text)
  } deriving (Eq, Show)

data ViewGraph = ViewGraph
  { viewGraphId    :: !ViewId
  , viewGraphTitle :: !Text
  , viewGraphNodes :: ![ViewNode]
  , viewGraphEdges :: ![ViewEdge]
  } deriving (Eq, Show)

instance ToJSON ViewNode where
  toJSON n = object $
    [ "id"    .= viewNodeId n
    , "label" .= viewNodeLabel n
    ] ++ catMaybes
    [ ("title" .=)       <$> viewNodeTitle n
    , ("group" .=)       <$> viewNodeGroup n
    , ("kind" .=)        <$> viewNodeKind n
    , ("source_file" .=) <$> viewNodeSourceFile n
    ]

instance ToJSON ViewEdge where
  toJSON e = object $
    [ "from"     .= viewEdgeFrom e
    , "to"       .= viewEdgeTo e
    , "relation" .= viewEdgeRelation e
    ] ++ catMaybes [ ("label" .=) <$> viewEdgeLabel e ]

-- | The canonical shape served by @GET /api/view@. It is itself an accepted
-- vis-network input, so normalizing it again yields the same view.
instance ToJSON ViewGraph where
  toJSON g = object
    [ "id"    .= viewIdText (viewGraphId g)
    , "title" .= viewGraphTitle g
    , "nodes" .= viewGraphNodes g
    , "edges" .= viewGraphEdges g
    ]

-- | Relation of an edge that names none.
defaultRelation :: Text
defaultRelation = "related"

-- ───────────────────────────────────────────────
-- Bounds and errors
-- ───────────────────────────────────────────────

data ViewLimits = ViewLimits
  { vlMaxBytes      :: !Int  -- ^ file size
  , vlMaxDepth      :: !Int  -- ^ array/object nesting
  , vlMaxNodes      :: !Int
  , vlMaxEdges      :: !Int
  , vlMaxIdChars    :: !Int  -- ^ node id and edge endpoint length
  , vlMaxLabelChars :: !Int  -- ^ label, title and other display strings
  } deriving (Eq, Show)

-- | 8 MiB, depth 64, 20,000 nodes, 50,000 edges, 1,024-char ids,
-- 4,096-char labels (design D3).
defaultViewLimits :: ViewLimits
defaultViewLimits = ViewLimits
  { vlMaxBytes      = 8 * 1024 * 1024
  , vlMaxDepth      = 64
  , vlMaxNodes      = 20000
  , vlMaxEdges      = 50000
  , vlMaxIdChars    = 1024
  , vlMaxLabelChars = 4096
  }

data ViewError
  = ViewTooLarge !Int !Int   -- ^ size in bytes, limit in bytes
  | ViewTooDeep !Int         -- ^ limit
  | ViewMalformed !Text      -- ^ positioned message
  deriving (Eq, Show)

viewErrorMessage :: ViewError -> Text
viewErrorMessage = \case
  ViewTooLarge size limit ->
    "the view file is " <> tshow size <> " bytes; the limit is " <> tshow limit
      <> " bytes (" <> tshow (limit `div` (1024 * 1024)) <> " MiB)"
  ViewTooDeep limit ->
    "the view nests arrays/objects deeper than the limit of " <> tshow limit <> " levels"
  ViewMalformed msg -> msg

tshow :: Show a => a -> Text
tshow = T.pack . show

-- ───────────────────────────────────────────────
-- Pre-decode checks
-- ───────────────────────────────────────────────

-- | Deepest array/object nesting of a JSON text, ignoring brackets inside
-- strings. Linear, allocation-free; it does not validate the JSON.
jsonNestingDepth :: BS.ByteString -> Int
jsonNestingDepth = (\(_, m, _, _) -> m) . BS.foldl' step (0 :: Int, 0 :: Int, False, False)
  where
    step :: (Int, Int, Bool, Bool) -> Word8 -> (Int, Int, Bool, Bool)
    step (!d, !m, inStr, esc) w
      | inStr = if esc then (d, m, True, False)
                else if w == backslash then (d, m, True, True)
                else if w == quote then (d, m, False, False)
                else (d, m, True, False)
      | w == quote                        = (d, m, True, False)
      | w == openBracket || w == openBrace =
          let d' = d + 1 in (d', max m d', False, False)
      | w == closeBracket || w == closeBrace = (max 0 (d - 1), m, False, False)
      | otherwise                         = (d, m, False, False)
    quote, backslash, openBracket, closeBracket, openBrace, closeBrace :: Word8
    quote = 34; backslash = 92; openBracket = 91; closeBracket = 93; openBrace = 123; closeBrace = 125

-- | Bound, decode and normalize the bytes of one view file.
normalizeView :: ViewLimits -> ViewId -> BS.ByteString -> Either ViewError ViewGraph
normalizeView lim vid bytes
  | BS.length bytes > vlMaxBytes lim = Left (ViewTooLarge (BS.length bytes) (vlMaxBytes lim))
  | jsonNestingDepth bytes > vlMaxDepth lim = Left (ViewTooDeep (vlMaxDepth lim))
  | otherwise = case eitherDecodeStrict' bytes of
      -- The decoder's message quotes the offending bytes; keep only the
      -- kind of failure so no file content is echoed (design D5).
      Left _ -> Left (ViewMalformed "the file is not valid JSON")
      Right v  -> normalizeViewValue lim vid v

-- ───────────────────────────────────────────────
-- Normalization
-- ───────────────────────────────────────────────

-- | A node or edge before the whole-graph checks, with the path that names
-- it in error messages.
data Located a = Located !Text a

type Check = Either ViewError

bad :: Text -> Check a
bad = Left . ViewMalformed

-- | Normalize an already decoded view document.
normalizeViewValue :: ViewLimits -> ViewId -> Value -> Either ViewError ViewGraph
normalizeViewValue lim vid = \case
  Object o -> do
    title <- optText lim "title" (KM.lookup "title" o)
    (nodes, edges) <- case (KM.lookup "nodes" o, KM.lookup "elements" o) of
      (Just _, Just _) ->
        bad "a view uses either nodes/edges or elements, not both"
      (Just ns, Nothing) -> visShape lim ns (KM.lookup "edges" o)
      (Nothing, Just es) -> cytoscapeShape lim es
      (Nothing, Nothing) ->
        bad "a view needs a \"nodes\" array (vis-network) or an \"elements\" key (Cytoscape.js)"
    checkGraph lim vid title nodes edges
  _ -> bad "the top level of a view must be a JSON object"

-- vis-network ------------------------------------------------------------

visShape :: ViewLimits -> Value -> Maybe Value -> Check ([Located ViewNode], [Located ViewEdge])
visShape lim nsV mEsV = do
  ns <- arrayAt "nodes" nsV
  es <- case mEsV of
    Nothing   -> pure V.empty
    Just Null -> pure V.empty
    Just v    -> arrayAt "edges" v
  boundCounts lim (V.length ns) (V.length es)
  nodes <- mapM (\(i, v) -> visNode lim (indexed "nodes" i) v) (V.toList (V.indexed ns))
  edges <- mapM (\(i, v) -> visEdge lim (indexed "edges" i) v) (V.toList (V.indexed es))
  pure (nodes, edges)

visNode :: ViewLimits -> Text -> Value -> Check (Located ViewNode)
visNode lim path = \case
  Object o -> do
    grp <- optText lim (path <> ".group") (KM.lookup "group" o)
    Located path <$> nodeFrom lim path o grp Nothing
  _ -> bad (path <> " must be an object")

visEdge :: ViewLimits -> Text -> Value -> Check (Located ViewEdge)
visEdge lim path = \case
  Object o -> Located path <$> edgeFrom lim path "from" "to" o
  _ -> bad (path <> " must be an object")

-- Cytoscape.js -----------------------------------------------------------

cytoscapeShape :: ViewLimits -> Value -> Check ([Located ViewNode], [Located ViewEdge])
cytoscapeShape lim = \case
  Array els -> do
    boundTotal (V.length els)
    classified <- mapM (\(i, v) -> cyElement lim (indexed "elements" i) Nothing v) (V.toList (V.indexed els))
    let nodes = [n | Left n <- classified]
        edges = [e | Right e <- classified]
    boundCounts lim (length nodes) (length edges)
    pure (nodes, edges)
  Object o -> do
    ns <- maybe (pure V.empty) (arrayAt "elements.nodes") (nonNull (KM.lookup "nodes" o))
    es <- maybe (pure V.empty) (arrayAt "elements.edges") (nonNull (KM.lookup "edges" o))
    boundCounts lim (V.length ns) (V.length es)
    nodes <- mapM (\(i, v) -> cyElement lim (indexed "elements.nodes" i) (Just False) v >>= expectNode) (V.toList (V.indexed ns))
    edges <- mapM (\(i, v) -> cyElement lim (indexed "elements.edges" i) (Just True) v >>= expectEdge) (V.toList (V.indexed es))
    pure (nodes, edges)
  _ -> bad "elements must be an array or an object with nodes and edges arrays"
  where
    -- The flat array holds nodes and edges together; bound it by both
    -- limits before classifying any element.
    boundTotal n
      | n > vlMaxNodes lim + vlMaxEdges lim =
          bad ("elements holds " <> tshow n <> " entries; the limit is "
               <> tshow (vlMaxNodes lim + vlMaxEdges lim) <> " (nodes plus edges)")
      | otherwise = pure ()
    expectNode = either pure (\(Located p _) -> bad (p <> " is an edge in the nodes list"))
    expectEdge = either (\(Located p _) -> bad (p <> " is a node in the edges list")) pure
    nonNull (Just Null) = Nothing
    nonNull m = m

-- | Classify and convert one Cytoscape.js element. @forced@ is the list it
-- came from in the grouped form (@Just True@ for edges).
cyElement :: ViewLimits -> Text -> Maybe Bool -> Value -> Check (Either (Located ViewNode) (Located ViewEdge))
cyElement lim path forced = \case
  Object el -> case KM.lookup "data" el of
    Just (Object d) -> do
      let dataPath = path <> ".data"
          groupField = KM.lookup "group" el
          isEdge = case forced of
            Just e -> e
            Nothing -> case groupField of
              Just (String "edges") -> True
              Just (String "nodes") -> False
              _ -> KM.member "source" d && KM.member "target" d
      if isEdge
        then Right . Located path <$> edgeFrom lim dataPath "source" "target" d
        else do
          parent <- optText lim (dataPath <> ".parent") (KM.lookup "parent" d)
          classes <- classesText (path <> ".classes") (KM.lookup "classes" el)
          name <- optText lim (dataPath <> ".name") (KM.lookup "name" d)
          Left . Located path <$> nodeFrom lim dataPath d (nonEmpty parent <|> classes) name
    _ -> bad (path <> ".data must be an object")
  _ -> bad (path <> " must be an object")

-- Shared field readers ----------------------------------------------------

-- | A node from its field object, the already-read group, and a fallback
-- label (Cytoscape.js @data.name@) used when @label@ is absent or empty.
nodeFrom :: ViewLimits -> Text -> KM.KeyMap Value -> Maybe Text -> Maybe Text -> Check ViewNode
nodeFrom lim path o grp fallbackLabel = do
  nid <- reqId lim (path <> ".id") (KM.lookup "id" o)
  label <- optText lim (path <> ".label") (KM.lookup "label" o)
  title <- optText lim (path <> ".title") (KM.lookup "title" o)
  kind <- optText lim (path <> ".kind") (KM.lookup "kind" o)
  src <- optText lim (path <> ".source_file") (KM.lookup "source_file" o)
  pure ViewNode
    { viewNodeId = nid
    , viewNodeLabel = maybe nid id (nonEmpty label <|> nonEmpty fallbackLabel)
    , viewNodeTitle = nonEmpty title
    , viewNodeGroup = nonEmpty grp
    , viewNodeKind = nonEmpty kind
    , viewNodeSourceFile = nonEmpty src
    }

edgeFrom :: ViewLimits -> Text -> Key.Key -> Key.Key -> KM.KeyMap Value -> Check ViewEdge
edgeFrom lim path fromK toK o = do
  from <- reqId lim (path <> "." <> Key.toText fromK) (KM.lookup fromK o)
  to <- reqId lim (path <> "." <> Key.toText toK) (KM.lookup toK o)
  rel <- optText lim (path <> ".relation") (KM.lookup "relation" o)
  label <- optText lim (path <> ".label") (KM.lookup "label" o)
  pure ViewEdge
    { viewEdgeFrom = from
    , viewEdgeTo = to
    , viewEdgeRelation = maybe defaultRelation id (nonEmpty rel)
    , viewEdgeLabel = nonEmpty label
    }

-- | Cytoscape.js @classes@: a string, or an array of strings joined with a
-- space; anything else is refused.
classesText :: Text -> Maybe Value -> Check (Maybe Text)
classesText path = \case
  Nothing -> pure Nothing
  Just Null -> pure Nothing
  Just (String t) -> pure (nonEmpty (Just (T.strip t)))
  Just (Array a) -> do
    parts <- mapM (\(i, v) -> case v of
                      String t -> pure t
                      _ -> bad (indexed path i <> " must be a string")) (V.toList (V.indexed a))
    pure (nonEmpty (Just (T.unwords (filter (not . T.null) (map T.strip parts)))))
  Just _ -> bad (path <> " must be a string or an array of strings")

-- | A required identifier: a non-empty string within the id bound.
reqId :: ViewLimits -> Text -> Maybe Value -> Check Text
reqId lim path = \case
  Just (String t)
    | T.null t -> bad (path <> " must be a non-empty string")
    | T.length t > vlMaxIdChars lim ->
        bad (path <> " is " <> tshow (T.length t) <> " characters long; the limit is " <> tshow (vlMaxIdChars lim))
    | otherwise -> pure t
  Nothing -> bad (path <> " is missing; it must be a non-empty string")
  Just _ -> bad (path <> " must be a non-empty string")

-- | An optional display string. @null@ counts as absent; a number or a
-- boolean is kept as its JSON text; an object or array is refused.
optText :: ViewLimits -> Text -> Maybe Value -> Check (Maybe Text)
optText lim path = \case
  Nothing -> pure Nothing
  Just Null -> pure Nothing
  Just (String t) -> bounded t
  Just (Number n) -> bounded (scalarText (Number n))
  Just (Bool b) -> pure (Just (if b then "true" else "false"))
  Just _ -> bad (path <> " must be a string")
  where
    bounded t
      | T.length t > vlMaxLabelChars lim =
          bad (path <> " is " <> tshow (T.length t) <> " characters long; the limit is " <> tshow (vlMaxLabelChars lim))
      | otherwise = pure (Just t)
    scalarText v = case v of
      Number n -> let s = T.pack (show n) in maybe s id (T.stripSuffix ".0" s)
      _ -> ""

nonEmpty :: Maybe Text -> Maybe Text
nonEmpty (Just t) | not (T.null t) = Just t
nonEmpty _ = Nothing

arrayAt :: Text -> Value -> Check (V.Vector Value)
arrayAt path = \case
  Array a -> pure a
  _ -> bad (path <> " must be an array")

indexed :: Text -> Int -> Text
indexed path i = path <> "[" <> tshow i <> "]"

boundCounts :: ViewLimits -> Int -> Int -> Check ()
boundCounts lim n e
  | n > vlMaxNodes lim =
      bad ("the view has " <> tshow n <> " nodes; the limit is " <> tshow (vlMaxNodes lim) <> " nodes")
  | e > vlMaxEdges lim =
      bad ("the view has " <> tshow e <> " edges; the limit is " <> tshow (vlMaxEdges lim) <> " edges")
  | otherwise = pure ()

-- Whole-graph checks ------------------------------------------------------

checkGraph :: ViewLimits -> ViewId -> Maybe Text -> [Located ViewNode] -> [Located ViewEdge] -> Check ViewGraph
checkGraph lim vid title nodes edges = do
  boundCounts lim (length nodes) (length edges)
  when (null nodes) (bad "a view needs at least one node")
  known <- foldM addNode Set.empty nodes
  mapM_ (checkEdge known) edges
  pure ViewGraph
    { viewGraphId = vid
    , viewGraphTitle = maybe (viewIdText vid) id (nonEmpty title)
    , viewGraphNodes = [n | Located _ n <- nodes]
    , viewGraphEdges = [e | Located _ e <- edges]
    }
  where
    addNode seen (Located path n) = do
      let nid = viewNodeId n
      if nid `Set.member` seen
        then bad (path <> ".id duplicates the node id " <> quoted nid)
        else pure (Set.insert nid seen)
    checkEdge known (Located path e) = do
      let (fromK, toK) = endpointNames path
      unless (viewEdgeFrom e `Set.member` known) $
        bad (path <> "." <> fromK <> " names the unknown node " <> quoted (viewEdgeFrom e))
      unless (viewEdgeTo e `Set.member` known) $
        bad (path <> "." <> toK <> " names the unknown node " <> quoted (viewEdgeTo e))
    -- Cytoscape.js edges name their endpoints source/target inside data.
    endpointNames path
      | "elements" `T.isPrefixOf` path = ("data.source", "data.target")
      | otherwise = ("from", "to")

quoted :: Text -> Text
quoted t = "\"" <> T.take 200 t <> "\""
