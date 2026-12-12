{-# LANGUAGE StrictData #-}
module Graphos.UseCase.Query.Render
  ( -- * Types
    CommonQueryOpts(..)
  , defaultCommonQueryOpts

    -- * Rendering
  , renderQueryResponseText
  , renderQueryResponseJSON
  , renderSymbolResultText
  , renderSymbolResultJSON
  , renderNeighborsResultText
  , renderNeighborsResultJSON
  , renderPathResultJSON
  , renderExplainResultJSON
  , renderCypherResultText
  , renderCypherResultJSON
  , renderCypherResultCSV
  , renderCypherResultTSV
  , tsvField
  , csvField
    -- * Cypher output format (consumable-graph-outputs)
  , CypherFormat(..)
  , parseCypherFormat
  , resolveCypherFormat
  , renderMutationResultText
  , renderMutationResultJSON
  , renderAmbiguousText
  , renderAmbiguousJSON
  , renderNotFoundText
  , renderNotFoundJSON
  , renderCallResultText
  , renderCallResultJSON

     -- * Truncation
   , truncateOutput
   , estimateTokens
    , encodeText

    -- * Response budget
  , enforceResponseBudget
     ) where

import Data.Aeson (toJSON, object, (.=), Value(..), encode)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TL (decodeUtf8)

import Graphos.Domain.Graph.Score (ScoredNode(..), QueryResponse(..), showVerdict, truncateLabel, enforceByteBudget)
import Graphos.Domain.Query.Cypher.Eval (CypherResult(..), MutationResult(..), MutationSummary(..))
import Graphos.Domain.Types.Node (Node(..), NodeId)
import Graphos.UseCase.Query (SymbolResult(..), NeighborsResult(..), CallDirection(..), CallRow(..), CallQueryResult(..))
import Graphos.UseCase.Query.Refine (EdgeMode(..))

data CommonQueryOpts = CommonQueryOpts
  { cqoGraphPath     :: !FilePath
  , cqoBudget        :: !Int
  , cqoJson          :: !Bool
  , cqoLabelWidth    :: !Int
  , cqoEdges         :: !EdgeMode
  , cqoStrictGraph   :: !Bool
  , cqoMaxNodes      :: Maybe Int
  , cqoMaxLabelChars :: Maybe Int
  , cqoPath          :: Maybe Text
  } deriving (Eq, Show)

defaultCommonQueryOpts :: CommonQueryOpts
defaultCommonQueryOpts = CommonQueryOpts
  { cqoGraphPath     = "graphos-out/graph.json"
  , cqoBudget        = 2000
  , cqoJson          = False
  , cqoLabelWidth    = 120
  , cqoEdges         = Semantic
  , cqoStrictGraph   = False
  , cqoMaxNodes      = Nothing
  , cqoMaxLabelChars = Nothing
  , cqoPath          = Nothing
  }

-- | Estimate token count from character count (rough: chars / 4).
estimateTokens :: Text -> Int
estimateTokens t = max 1 (T.length t `div` 4)

-- | Render a QueryResponse as human-readable text with budget-aware truncation.
renderQueryResponseText :: Int -> QueryResponse -> Text
renderQueryResponseText budget resp =
  let omittedLine = if qrespOmittedNodes resp > 0
                       then " [omitted: " <> T.pack (show (qrespOmittedNodes resp)) <> " nodes]"
                       else ""
      verdictLine = "Verdict: " <> showVerdict (qrespVerdict resp)
                          <> " (best score: " <> T.pack (show (qrespBestScore resp)) <> ")"
                          <> " [hash: " <> qrespHash resp <> "]" <> omittedLine
      nodes = qrespNodes resp
      edges = qrespEdges resp
      suggestions = qrespSuggestions resp
      nodeLines = map renderScoredNode nodes
      edgeLines = map renderEdge edges
      suggestionLine = if null suggestions then "" else "\nDid you mean: " <> T.intercalate ", " suggestions <> "?"
      header = verdictLine <> "\n\n"
      nodesHeader = if null nodes then "" else "Results (" <> T.pack (show (length nodes)) <> " nodes):\n"
      nodesText = T.unlines nodeLines
      edgesHeader = if null edges then "" else "\nConnections:\n"
      edgesText = T.unlines edgeLines
      fullText = header <> nodesHeader <> nodesText <> edgesHeader <> edgesText <> suggestionLine
  in truncateOutput budget fullText

-- | Render a QueryResponse as a single JSON document via Aeson.
renderQueryResponseJSON :: QueryResponse -> Text
renderQueryResponseJSON resp = encodeText (toJSON resp)

-- | Render a SymbolResult as human-readable text.
renderSymbolResultText :: Int -> SymbolResult -> Text
renderSymbolResultText budget sr =
  if srNotFound sr
    then "No symbol found." <> if null (srSuggestions sr) then "" else "\nDid you mean: " <> T.intercalate ", " (srSuggestions sr) <> "?"
    else let header = "Symbols found: " <> T.pack (show (length (srFound sr))) <> "\n\n"
             nodeLines = map renderScoredNode (srFound sr)
         in truncateOutput budget (header <> T.unlines nodeLines)

-- | Render a SymbolResult as a single JSON document.
renderSymbolResultJSON :: SymbolResult -> Text
renderSymbolResultJSON sr = encodeText (toJSON sr)

-- | Render a NeighborsResult as human-readable text.
renderNeighborsResultText :: Int -> NeighborsResult -> Text
renderNeighborsResultText budget nr =
  case nrCenterNode nr of
    Nothing -> "Node not found."
    Just cid ->
      let header = "Neighbors of " <> cid <> " (depth " <> T.pack (show (nrMaxDepth nr)) <> "):\n\n"
          nodeLines = map renderScoredNode (nrNodes nr)
          edgeLines = map renderEdge (nrEdges nr)
          nodesText = T.unlines nodeLines
          edgesHeader = if null (nrEdges nr) then "" else "Connections:\n"
          edgesText = T.unlines edgeLines
      in truncateOutput budget (header <> nodesText <> edgesHeader <> edgesText)

-- | Render a NeighborsResult as a single JSON document.
renderNeighborsResultJSON :: NeighborsResult -> Text
renderNeighborsResultJSON nr = encodeText (toJSON nr)

-- | Render a scored node as a text line.
renderScoredNode :: ScoredNode -> Text
renderScoredNode sn =
  T.pack (show (snScore sn)) <> "  " <> snLabel sn <> " [" <> snNodeId sn <> "] (" <> snSourceFile sn <> ")"

-- | Render an edge as a text line.
renderEdge :: (Text, Text, Text, Double) -> Text
renderEdge (src, tgt, rel, conf) =
  src <> " --" <> rel <> "--> " <> tgt <> " [" <> T.pack (show conf) <> "]"

-- | Truncate output to fit within a budget (estimated tokens).
-- Always keeps the header (first non-empty line); truncates from the end.
-- Appends a footer showing how many lines were omitted.
truncateOutput :: Int -> Text -> Text
truncateOutput budget text
  | budget <= 0 = text
  | otherwise =
      let textLines = T.lines text
          totalTokens = sum (map estimateTokens textLines)
      in if totalTokens <= budget
         then text
         else case textLines of
                []     -> text
                (h:tl) ->
                  let headerBudget = estimateTokens (h <> "\n")
                      remainingBudget = budget - headerBudget
                      keptLines = takeLinesFromTop remainingBudget tl
                      omitted = length tl - length keptLines
                      footer = if omitted > 0
                               then "\n... truncated: " <> T.pack (show omitted) <> " more lines (raise --budget)"
                               else ""
                  in T.unlines (h : keptLines) <> footer

takeLinesFromTop :: Int -> [Text] -> [Text]
takeLinesFromTop _ [] = []
takeLinesFromTop remaining (l:ls)
  | estimateTokens l > remaining = []
  | otherwise = l : takeLinesFromTop (remaining - estimateTokens l) ls

-- | Enforce a serialized-size budget on a query response.
--
-- Caps the node list to `maxNodes` (when > 0), then keeps the highest-scoring
-- nodes whose compact serialized size fits within `budget` bytes, dropping the
-- lowest-ranked results first. Edges incident to dropped nodes are dropped too,
-- and omitted counts are reported on the response.
--
-- Nodes are expected to already carry label-truncated text (the CLI/API refine
-- pipeline elides labels to `cqoMaxLabelChars`); this function also elides them
-- defensively so the byte accounting stays correct.
enforceResponseBudget :: Int -> Int -> Int -> QueryResponse -> QueryResponse
enforceResponseBudget maxChars budget maxNodes resp =
  let originalNodes = qrespNodes resp
      cappedNodes   = if maxNodes > 0 then take maxNodes originalNodes else originalNodes
      (keptNodes, _) = enforceByteBudget maxChars budget cappedNodes
      keptIds       = Set.fromList (map snNodeId keptNodes)
      allEdges      = qrespEdges resp
      keptEdges     = [ e | e <- allEdges, let (s, t, _, _) = e, s `Set.member` keptIds && t `Set.member` keptIds ]
   in resp
      { qrespNodes        = map (elideLabelTo maxChars) keptNodes
      , qrespEdges        = keptEdges
      , qrespOmittedNodes = length originalNodes - length keptNodes
      , qrespOmittedEdges = length allEdges - length keptEdges
      }

-- | Elide a scored node's label to at most n characters (defensive copy of the
-- pipeline's label truncation, so response-budget output never carries full text).
elideLabelTo :: Int -> ScoredNode -> ScoredNode
elideLabelTo n sn = sn { snLabel = truncateLabel n (snLabel sn) }

-- | Encode a JSON value to Text (compact, no spaces).
encodeText :: Value -> Text
encodeText = TL.toStrict . TL.decodeUtf8 . encode


-- | Render a path result as JSON.
-- Nothing yields {"path":null}; Just ids yields {"path":[...],"hops":n} where hops = length ids - 1.
renderPathResultJSON :: Maybe [NodeId] -> Text
renderPathResultJSON Nothing = encodeText (object ["path" .= (Null :: Value)])
renderPathResultJSON (Just ids) =
  let hops = if null ids then 0 else length ids - 1
  in encodeText (object ["path" .= ids, "hops" .= hops])

-- | Render an explain result as JSON.
-- Nothing yields null; Just node yields the node's id/label/source_file/community.
renderExplainResultJSON :: Maybe Node -> Text
renderExplainResultJSON Nothing = encodeText (Null :: Value)
renderExplainResultJSON (Just node) =
  encodeText (object
    [ "id"          .= nodeId node
    , "label"       .= nodeLabel node
    , "source_file" .= nodeSourceFile node
    , "community"   .= nodeCommunityId node
    ])

-- | Render a CypherResult as a human-readable table: a count line, the
-- column header, then one line per row (values as compact JSON).
renderCypherResultText :: Int -> CypherResult -> Text
renderCypherResultText budget cr =
  let header = T.intercalate "  " (crColumns cr)
      rowLines = [ T.intercalate "  " (map encodeText row) | row <- crRows cr ]
      countLine = "Results (" <> T.pack (show (length (crRows cr))) <> " rows)"
                  <> if crTruncated cr then " [truncated]" else ""
      body = if null rowLines then "(no rows)" else T.unlines rowLines
  in truncateOutput budget (countLine <> "\n" <> header <> "\n" <> body)

-- | Render a CypherResult as a single JSON document:
-- @{"columns":[...],"rows":[[...]],"truncated":bool}@.
renderCypherResultJSON :: CypherResult -> Text
renderCypherResultJSON cr = encodeText $ object
  [ "columns"   .= crColumns cr
  , "rows"      .= crRows cr
  , "truncated" .= crTruncated cr
  ]

-- | Render a CypherResult as RFC 4180 CSV: a header record of the column
-- names, then one record per row, CRLF line breaks. String values are
-- written raw, @null@ as an empty field, every other value as compact JSON;
-- fields containing a comma, a double quote, CR or LF are quoted with inner
-- quotes doubled.
renderCypherResultCSV :: CypherResult -> Text
renderCypherResultCSV cr =
  T.concat [ record r <> "\r\n" | r <- map csvField (crColumns cr) : map (map (csvField . cellText)) (crRows cr) ]
  where
    record = T.intercalate ","
    cellText v = case v of
      String t -> t
      Null     -> ""
      _        -> encodeText v

-- | Quote one CSV field per RFC 4180 when it needs quoting.
csvField :: Text -> Text
csvField t
  | T.any (`elem` (",\"\r\n" :: String)) t = "\"" <> T.replace "\"" "\"\"" t <> "\""
  | otherwise = t

-- | Render a CypherResult as tab-separated values: a header line of the
-- column names, then one line per row, LF line breaks, no summary line and
-- no budget truncation. Values are written like CSV cells (strings raw,
-- @null@ empty, everything else compact JSON) with backslash, tab, LF and
-- CR escaped as @\\@, @\t@, @\n@, @\r@, so every record is one line.
renderCypherResultTSV :: CypherResult -> Text
renderCypherResultTSV cr =
  T.concat [ T.intercalate "\t" r <> "\n" | r <- map tsvField (crColumns cr) : map (map (tsvField . cellText)) (crRows cr) ]
  where
    cellText v = case v of
      String t -> t
      Null     -> ""
      _        -> encodeText v

-- | Escape one TSV field (backslash first, then tab, LF, CR).
tsvField :: Text -> Text
tsvField = T.replace "\r" "\\r" . T.replace "\n" "\\n" . T.replace "\t" "\\t" . T.replace "\\" "\\\\"

-- | Output format of @graphos cypher@: the human text table (the default,
-- unchanged), one JSON document, RFC 4180 CSV, or plain tab-separated values.
data CypherFormat = CypherText | CypherJSON | CypherCSV | CypherTSV
  deriving (Eq, Show, Enum, Bounded)

parseCypherFormat :: String -> Either String CypherFormat
parseCypherFormat s = case s of
  "text" -> Right CypherText
  "json" -> Right CypherJSON
  "csv"  -> Right CypherCSV
  "tsv"  -> Right CypherTSV
  other  -> Left ("Unknown --format " ++ show other ++ ": expected text, json, csv or tsv")

-- | Combine @--json@ and @--format@: @--json@ is @--format json@; both given
-- with different values is an error; neither means the text table.
resolveCypherFormat :: Bool -> Maybe CypherFormat -> Either Text CypherFormat
resolveCypherFormat json mFmt = case (json, mFmt) of
  (False, Nothing)         -> Right CypherText
  (False, Just f)          -> Right f
  (True,  Nothing)         -> Right CypherJSON
  (True,  Just CypherJSON) -> Right CypherJSON
  (True,  Just f)          -> Left ("--json conflicts with --format " <> T.toLower (T.drop 6 (T.pack (show f)))
                                    <> ": pass one of them")

-- | Render a MutationResult as human-readable text: a summary line of
-- non-zero counts, then any RETURN rows.
renderMutationResultText :: Int -> MutationResult -> Text
renderMutationResultText budget mr =
  let s = mrSummary mr
      counts =
        [ ("nodes created", msNodesCreated s)
        , ("rels created", msRelsCreated s)
        , ("rels upserted", msRelsUpserted s)
        , ("properties set", msPropertiesSet s)
        , ("properties removed", msPropertiesRemoved s)
        , ("nodes deleted", msNodesDeleted s)
        , ("rels deleted", msRelsDeleted s)
        ]
      nonzero = [ (lbl, n) | (lbl, n) <- counts, n > 0 ]
      summaryLine = case nonzero of
        [] -> "OK (no changes)"
        _  -> T.intercalate ", " [ lbl <> ": " <> T.pack (show n) | (lbl, n) <- nonzero ]
      cr = mrResult mr
      rowsPart = case crColumns cr of
        [] -> ""
        _  ->
          let header = T.intercalate "  " (crColumns cr)
              rowLines = [ T.intercalate "  " (map encodeText row) | row <- crRows cr ]
          in "\n" <> header <> "\n"
             <> (if null rowLines then "(no rows)" else T.unlines rowLines)
      -- The caveat only matters when something actually changed.
      caveat = if null nonzero
                 then ""
                 else "\nNote: persisted mutations are overwritten by the next extraction run."
  in truncateOutput budget (summaryLine <> rowsPart <> caveat)

-- | Render a MutationResult as a single JSON document:
-- @{"summary":{...},"columns":[...],"rows":[[...]],"truncated":bool}@.
renderMutationResultJSON :: MutationResult -> Text
renderMutationResultJSON mr = encodeText $ object
  [ "summary"   .= object
      [ "nodes_created"      .= msNodesCreated s
      , "rels_created"       .= msRelsCreated s
      , "rels_upserted"      .= msRelsUpserted s
      , "properties_set"     .= msPropertiesSet s
      , "properties_removed" .= msPropertiesRemoved s
      , "nodes_deleted"      .= msNodesDeleted s
      , "rels_deleted"       .= msRelsDeleted s
      ]
  , "columns"   .= crColumns (mrResult mr)
  , "rows"      .= crRows (mrResult mr)
  , "truncated" .= crTruncated (mrResult mr)
  ]
  where s = mrSummary mr

-- | Render an ambiguous node-argument resolution as text: list every candidate
-- with its id and source location so the caller can re-run with a node id.
renderAmbiguousText :: [ScoredNode] -> Text
renderAmbiguousText candidates =
  "Ambiguous: " <> T.pack (show (length candidates))
    <> " nodes match. Re-run with a node id:\n"
    <> T.unlines
         [ "  " <> snLabel c <> " [" <> snNodeId c <> "]"
             <> maybe "" (" " <>) (snKind c) <> " (" <> snSourceFile c <> ")"
         | c <- candidates ]

-- | Render an ambiguous node-argument resolution as a single JSON document:
-- @{"ambiguous":true,"candidates":[{"id":..,"label":..,"source_file":..}]}@.
renderAmbiguousJSON :: [ScoredNode] -> Text
renderAmbiguousJSON candidates = encodeText $ object
  [ "ambiguous"  .= True
  , "candidates" .=
      [ object [ "id" .= snNodeId c, "label" .= snLabel c, "kind" .= snKind c, "source_file" .= snSourceFile c ]
      | c <- candidates ]
  ]

-- | Render a not-found node argument as text.
renderNotFoundText :: Text -> Text
renderNotFoundText arg = "Not found: no node id or label matches '" <> arg <> "'."

-- | Render a not-found node argument as a single JSON document: @{"not_found":<arg>}@.
renderNotFoundJSON :: Text -> Text
renderNotFoundJSON arg = encodeText $ object [ "not_found" .= arg ]

-- | Name of a call direction as the commands spell it.
callDirectionName :: CallDirection -> Text
callDirectionName Callers = "callers"
callDirectionName Callees = "callees"

-- | Text rendering of @graphos callers@ / @callees@ (function-call-graph).
-- One row per reached node: distance, label, kind, location, edge confidence.
renderCallResultText :: Int -> CallDirection -> Text -> CallQueryResult -> Text
renderCallResultText _ _ _ NoCallEdges =
  "No call edges: this graph holds no `calls` edge, so callers and callees cannot be answered."
    <> " Rebuild it with a version of graphos that emits them."
renderCallResultText budget dir subject (CallRows rows) =
  truncateOutput budget $ T.unlines $
    (callDirectionName dir <> " of " <> subject <> ": " <> T.pack (show (length rows)))
    : [ "  " <> T.pack (show (crDistance r)) <> "  " <> crLabel r
          <> maybe "" (\k -> " (" <> k <> ")") (crKind r)
          <> "  " <> crSourceFile r <> location r
          <> "  [" <> T.pack (show (crConfidence r)) <> "]"
      | r <- rows ]
  where
    location r = case (crLineStart r, crLineEnd r) of
      (Just a, Just b) | a /= b -> ":" <> T.pack (show a) <> "-" <> T.pack (show b)
      (Just a, _)               -> ":" <> T.pack (show a)
      _                         -> ""

-- | JSON rendering of @graphos callers@ / @callees@. A graph without call
-- edges is the error object @{"error":"no_call_edges",...}@ (D4).
renderCallResultJSON :: CallDirection -> NodeId -> Int -> CallQueryResult -> Text
renderCallResultJSON _ _ _ NoCallEdges = encodeText $ object
  [ "error"   .= ("no_call_edges" :: Text)
  , "message" .= ("this graph holds no calls edge; rebuild it to get call edges" :: Text)
  ]
renderCallResultJSON dir nid depth (CallRows rows) = encodeText $ object
  [ "direction" .= callDirectionName dir
  , "node"      .= nid
  , "depth"     .= depth
  , "results"   .= map toJSON rows
  ]

