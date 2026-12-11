-- | MCP (Model Context Protocol) server for graph access
-- Implements JSON-RPC over stdio (line-delimited).
-- Exposes tools: query_graph, cypher_query, cypher_mutate, get_node, get_neighbors,
--   get_community, god_nodes, graph_stats, shortest_path, bridge_nodes,
--   select_context, add_conversation, conversation_history
module Graphos.Infrastructure.Server.MCP
  ( startMCPServer
  , allTools
  , startMCPServerFromFile
  , startMCPServerFromFileIn
  , startMCPServerFromFileOn
  , defaultMCPMemoryDir
  , defaultMCPServerInfo
  -- * Handlers (exported for testing)
  , handleQueryGraph
  , handleSelectContext
  , handleCypherQuery
  , handleCypherMutate
  , McpState(..)
  , emptyMcpState
  ) where

import Data.Aeson (FromJSON(..), ToJSON(..), Value(..), object, (.=), (.:), (.:?), (.!=), withObject, encode, eitherDecode)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BSL
import qualified Data.ByteString.Lazy.Char8 as BSLC
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, catMaybes, listToMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Vector (toList)
import System.FilePath ((</>))
import System.IO (Handle, hFlush, hPutStrLn, stdout, stderr, isEOF)
import System.IO.Unsafe (unsafePerformIO)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Time (getCurrentTime, formatTime, defaultTimeLocale)
 
import Graphos.Domain.Config (defaultOutputDirName)
import Graphos.Domain.Types
import Graphos.Domain.Graph (Graph, gNodes, gEdges, neighbors, godNodes, articulationPoints, degree)
import Graphos.Domain.Analysis (analyze)
import Graphos.Domain.Context (QueryComplexity(..), ConversationNode(..), budgetForComplexity, SelectedContext(..)
                               , chatCommunityId, enrichWithChatHistory)
import Graphos.UseCase.Query (queryGraphWithIndexScoredScoped, pathQueryWithIndexCached, QueryResponse(..))
import Graphos.UseCase.Query.Budget (BudgetCtl(..), defaultBudgetCtl, boundedNodes, boundedEdges, nodeJsonBytes, capLabel)
import Graphos.UseCase.Load (loadGraphFromFile, lrGraph, lrCommunities, lrCohesion, lrIndex, lrCachedFGL, LoadResult(..))
import Graphos.UseCase.SelectContext (selectContextWithHistory, classifyComplexity)
import Graphos.UseCase.FormatContext (formatContextForLLMBudgeted, countContextTokens
                                      , EdgeMode(..), filterAndRankEdges
                                      , formatExpansionHintsBudgeted)
import Graphos.UseCase.Conversation (queryConversationsFromCommunity, summarizeConversation)
import Graphos.Domain.Graph.Index (GraphIndex, buildIndex)
import Graphos.Domain.Graph.Analysis (toCachedFGL)
import Graphos.Domain.Graph.Analysis (CachedFGL, articulationPointsWithCached)
import Graphos.Domain.Query.Cypher.Parser (parseStatement)
import Graphos.Domain.Query.Cypher.AST (CypherStatement(..), CypherQuery(..), ReturnClause(..))
import Graphos.Domain.Query.Cypher.Eval (evaluate, evaluateStatement, CypherResult(..), MutationResult(..), MutationSummary(..))
import Graphos.Infrastructure.FileSystem.Conversation (saveConversationToFile, loadConversationsFromDir)
import Graphos.Infrastructure.Export.PersistMutation (persistMutatedGraph)


-- | The default MCP conversation-memory directory: the legacy project-root
-- output name. Retained for callers without an effective output directory —
-- prefer 'startMCPServerFromFileIn' (multi-source-graphs 2.2).
defaultMCPMemoryDir :: FilePath
defaultMCPMemoryDir = defaultOutputDirName </> "memory"

-- | Service identity advertised in the MCP @initialize@ response.
defaultMCPServerInfo :: (Text, Text)
defaultMCPServerInfo = ("graphos", "0.1.0")

-- | Start MCP server from a graph file
startMCPServerFromFile :: FilePath -> IO ()
startMCPServerFromFile = startMCPServerFromFileIn defaultMCPMemoryDir

-- | 'startMCPServerFromFile' writing its JSON-RPC responses to @out@ instead
-- of the process stdout. The CLI passes a duplicate of the real stdout and
-- points stdout itself at stderr, so no log line, banner or background
-- thread can write into the protocol channel.
startMCPServerFromFileOn :: Handle -> FilePath -> IO ()
startMCPServerFromFileOn out path = do
  writeIORef mcpOutput out
  startMCPServerFromFile path

-- | Where 'sendBSL' writes the protocol messages (stdout unless the CLI set it).
mcpOutput :: IORef Handle
mcpOutput = unsafePerformIO (newIORef stdout)
{-# NOINLINE mcpOutput #-}

-- | Start an MCP server from a graph file with an explicit conversation-memory
-- directory (multi-source-graphs 2.2): callers resolve the effective output
-- directory and pass @<outDir>/memory@ so a configured @output:@ relocates the
-- conversations with the rest of the artifacts.
startMCPServerFromFileIn :: FilePath -> FilePath -> IO ()
startMCPServerFromFileIn memDir path = do
  result <- loadGraphFromFile path
  case result of
    Left err -> hPutStrLn stderr $ "Error loading graph: " ++ T.unpack err
    Right loaded -> do
      let g = lrGraph loaded
          cohesion = lrCohesion loaded
          idx = lrIndex loaded
          cfg = lrCachedFGL loaded
      -- Load chat history from disk and enrich community map
      diskConvs <- loadConversationsFromDir memDir
      let enrichedCommMap = enrichWithChatHistory (lrCommunities loaded) diskConvs
          analysis = analyze g enrichedCommMap cohesion
      startMCPServerWith (Just path) loaded g idx cfg enrichedCommMap analysis

-- | Start an MCP stdio server with a pre-loaded graph, community data, and analysis
startMCPServer :: Graph -> GraphIndex -> CachedFGL -> CommunityMap -> Analysis -> IO ()
startMCPServer g idx cfg commMap analysis = do
  ref <- newIORef (McpState (emptyLoadResult g idx cfg) g Nothing)
  requestLoop ref defaultMCPMemoryDir idx cfg commMap analysis

-- | An empty LoadResult wrapping the given warm graph state, for callers
-- that did not load from a file (persistence unavailable).
emptyLoadResult :: Graph -> GraphIndex -> CachedFGL -> LoadResult
emptyLoadResult g idx cfg = LoadResult
  g idx cfg Map.empty Map.empty [] Map.empty Nothing [] 0 0 0 0 Nothing

-- | Like 'startMCPServer', with the source LoadResult + graph.json path
-- threaded so @cypher_mutate persist@ can write the mutated graph back.
-- The IORef holds the (possibly mutated) live graph.
startMCPServerWith :: Maybe FilePath -> LoadResult -> Graph -> GraphIndex -> CachedFGL -> CommunityMap -> Analysis -> IO ()
startMCPServerWith mPath lr g idx cfg commMap analysis = do
  ref <- newIORef (McpState lr g mPath)
  requestLoop ref defaultMCPMemoryDir idx cfg commMap analysis

-- | Live MCP server state: the original LoadResult (for persistence
-- carry-over), the live (possibly mutated) graph, and the source path.
data McpState = McpState
  { mcpLoadResult :: LoadResult
  , mcpGraph      :: Graph
  , mcpGraphPath  :: Maybe FilePath
  }

-- | A test-friendly McpState with an empty LoadResult for the given
-- graph (persistence unavailable).
emptyMcpState :: Graph -> McpState
emptyMcpState g = McpState (emptyLoadResult g emptyIdx emptyCfg) g Nothing
  where
    emptyIdx = buildIndex g Map.empty
    emptyCfg = toCachedFGL g

-- ───────────────────────────────────────────────
-- Request loop
-- ───────────────────────────────────────────────

requestLoop :: IORef McpState -> FilePath -> GraphIndex -> CachedFGL -> CommunityMap -> Analysis -> IO ()
requestLoop stRef memDir idx cfg commMap analysis = do
  eof <- isEOF
  if eof
    then pure ()
    else do
      line <- getLine
      case eitherDecode (BSL.fromStrict (TE.encodeUtf8 (T.pack line))) of
        Left err -> do
          sendError (-32700) ("Parse error: " <> T.pack err) Nothing
          requestLoop stRef memDir idx cfg commMap analysis
        Right req -> do
          handleRequest stRef memDir idx cfg commMap analysis req
          requestLoop stRef memDir idx cfg commMap analysis

-- ───────────────────────────────────────────────
-- Request handling
-- ───────────────────────────────────────────────

handleRequest :: IORef McpState -> FilePath -> GraphIndex -> CachedFGL -> CommunityMap -> Analysis -> MCPRequest -> IO ()
handleRequest stRef memDir idx cfg commMap analysis req =
  case rqpMethod req of
    "initialize" -> sendBSL (encode (initializeResponse (rqpId req)))
    "tools/list" -> sendBSL (encode (toolsListResponse (rqpId req)))
    "tools/call" -> handleToolCall stRef memDir idx cfg commMap analysis (rqpId req) (rqpParams req)
    _ -> sendError (-32601) ("Method not found: " <> rqpMethod req) (Just (rqpId req))

-- ───────────────────────────────────────────────
-- Tool dispatch
-- ───────────────────────────────────────────────

handleToolCall :: IORef McpState -> FilePath -> GraphIndex -> CachedFGL -> CommunityMap -> Analysis -> Value -> KM.KeyMap Value -> IO ()
handleToolCall stRef memDir idx cfg commMap analysis reqId params = do
  st <- readIORef stRef
  let g = mcpGraph st
      toolName = case KM.lookup (Key.fromText "name") params of
                   Just (String s) -> s
                   _ -> "unknown"
      args = case KM.lookup (Key.fromText "arguments") params of
               Just (Object o) -> o
               _ -> KM.empty
  result <- case toolName of
    "query_graph"        -> handleQueryGraph g idx args
    "cypher_query"       -> handleCypherQuery g idx args
    "cypher_mutate"      -> handleCypherMutate stRef idx args
    "get_node"           -> handleGetNode g args
    "get_neighbors"      -> handleGetNeighbors g args
    "get_community"      -> handleGetCommunity g commMap args
    "god_nodes"          -> handleGodNodes g args
    "graph_stats"        -> handleGraphStats g args
    "shortest_path"      -> handleShortestPath g idx cfg args
    "bridge_nodes"       -> handleBridgeNodes g cfg
    "select_context"     -> handleSelectContext g commMap analysis args
    "add_conversation"   -> handleAddConversation memDir g commMap args
    "conversation_history" -> handleConversationHistory memDir g commMap args
    _ -> pure (Left ("Unknown tool: " <> toolName))
  case result of
    Right content -> sendToolResult reqId content
    Left err -> sendError (-32602) err (Just reqId)

-- ───────────────────────────────────────────────
-- Tool handlers
-- ───────────────────────────────────────────────

handleQueryGraph :: Graph -> GraphIndex -> KM.KeyMap Value -> IO (Either Text Value)
handleQueryGraph g idx args = do
  let question = textArg args "question"
      mode = fromMaybe "bfs" (textArgMaybe args "mode")
      budget = fromMaybe 2000 (intArgMaybe args "budget")
      mScope = textArgMaybe args "path"
  if T.null question
    then pure (Left "Missing required argument: question")
    else do
      let ctl = defaultBudgetCtl { bcByteBudget = budget }
          resp = queryGraphWithIndexScoredScoped g idx (toCachedFGL g) question mode budget mScope
          allNodes = qrespNodes resp
          allEdges = qrespEdges resp
          -- Apply an optional label-width cap, then a node-count cap, then the
          -- serialized byte budget. Nodes are already score-ranked, so the byte
          -- counter keeps the most relevant nodes first.
          labelled = case intArgMaybe args "max_label_chars" of
                       Just w -> map (capLabel (ctl { bcMaxLabelChars = w })) allNodes
                       Nothing -> allNodes
          capped = case intArgMaybe args "max_nodes" of
                     Just n -> take n labelled
                     Nothing -> labelled
          (nodesOut, omittedNodes) = boundedNodes ctl capped
          -- Edges share the byte budget with nodes: bound them to whatever
          -- remains after the node list so the whole response stays within
          -- the configured byte budget.
          nodeBytes = sum (map nodeJsonBytes nodesOut)
          edgeCtl = defaultBudgetCtl { bcByteBudget = max 0 (budget - nodeBytes) }
          (edgesOut, omittedEdges) = boundedEdges edgeCtl allEdges
      pure $ Right $ object
        [ "verdict"      .= qrespVerdict resp
        , "best_score"   .= qrespBestScore resp
        , "hash"         .= qrespHash resp
        , "nodes"        .= nodesOut
        , "edges"        .= edgesOut
        , "omitted"      .= object [ "nodes" .= omittedNodes
                                   , "edges" .= omittedEdges
                                   ]
        , "suggestions"  .= qrespSuggestions resp
        , "traverse"     .= mode
        ]

-- | Run a read-only openCypher/GQL query against the warm graph + index.
-- Reuses the loaded graph (no per-call rebuild). Returns columns, rows, and a
-- truncated flag. Mutation statements are rejected: this tool is read-only;
-- use 'cypher_mutate'.
handleCypherQuery :: Graph -> GraphIndex -> KM.KeyMap Value -> IO (Either Text Value)
handleCypherQuery g idx args = do
  let query = textArg args "query"
      budget = fromMaybe 2000 (intArgMaybe args "budget")
  if T.null query
    then pure (Left "Missing required argument: query")
    else case parseStatement query of
      Left err -> pure (Left ("Cypher parse error: " <> err))
      Right st -> case st of
        MutStatement _ ->
          pure (Left ("Write statements require the cypher_mutate tool; cypher_query is read-only"))
        _ -> do
          let result = evaluate budget (readStatementQuery st) g idx
          pure (Right (object
            [ "columns"   .= crColumns result
            , "rows"      .= crRows result
            , "truncated" .= crTruncated result
            ]))

-- | Evaluate an openCypher statement against the warm graph, applying
-- mutations in memory. With @persist@ set, the mutated graph is written
-- back to the loaded graph.json with a timestamped backup.
handleCypherMutate :: IORef McpState -> GraphIndex -> KM.KeyMap Value -> IO (Either Text Value)
handleCypherMutate stRef idx args = do
  st <- readIORef stRef
  let g = mcpGraph st
      query = textArg args "query"
      budget = fromMaybe 2000 (intArgMaybe args "budget")
      persist = boolArg args "persist"
  if T.null query
    then pure (Left "Missing required argument: query")
    else case parseStatement query of
      Left err -> pure (Left ("Cypher parse error: " <> err))
      Right st' -> case evaluateStatement budget st' g idx of
        Left err -> pure (Left ("Cypher error: " <> err))
        Right mr -> do
          backupMsg <- case (persist, mcpGraphPath st) of
            (True, Just path) -> do
              res <- persistMutatedGraph path (mcpLoadResult st) (mrGraph mr)
              case res of
                Left err  -> pure (Just (T.unpack err))
                Right bak -> pure (Just bak)
            _ -> pure Nothing
          writeIORef stRef st { mcpGraph = mrGraph mr }
          pure (Right (object
            ([ "summary"   .= mutationSummaryJSON (mrSummary mr)
             , "columns"   .= crColumns (mrResult mr)
             , "rows"      .= crRows (mrResult mr)
             , "truncated" .= crTruncated (mrResult mr)
             ] ++ maybe [] (\b -> ["backup" .= b]) backupMsg)))

-- | Extract the MATCH-less query from a read statement (total function
-- for statements that parsed as read).
readStatementQuery :: CypherStatement -> CypherQuery
readStatementQuery (ReadStatement q) = q
readStatementQuery _ = emptyReadQuery

-- | The canonical empty read query (MATCH nothing, RETURN nothing).
emptyReadQuery :: CypherQuery
emptyReadQuery = CypherQuery [] Nothing (ReturnClause False [] [] Nothing Nothing)

-- | Summary as a JSON object.
mutationSummaryJSON :: MutationSummary -> Value
mutationSummaryJSON s = object
  [ "nodes_created"      .= msNodesCreated s
  , "rels_created"       .= msRelsCreated s
  , "rels_upserted"      .= msRelsUpserted s
  , "properties_set"     .= msPropertiesSet s
  , "properties_removed" .= msPropertiesRemoved s
  , "nodes_deleted"      .= msNodesDeleted s
  , "rels_deleted"       .= msRelsDeleted s
  ]

handleGetNode :: Graph -> KM.KeyMap Value -> IO (Either Text Value)
handleGetNode g args = do
  let nid = textArg args "node_id"
  if T.null nid
    then pure (Left "Missing required argument: node_id")
    else case Map.lookup nid (gNodes g) of
           Just n  -> pure (Right (toJSON n))
           Nothing -> pure (Left ("Node not found: " <> nid))

handleGetNeighbors :: Graph -> KM.KeyMap Value -> IO (Either Text Value)
handleGetNeighbors g args = do
  let nid = textArg args "node_id"
  if T.null nid
    then pure (Left "Missing required argument: node_id")
    else case Map.lookup nid (gNodes g) of
           Nothing -> pure (Left ("Node not found: " <> nid))
           Just _ -> do
             let nbs = Set.toList (neighbors g nid)
                 neighborNodes = catMaybes [Map.lookup nb (gNodes g) | nb <- nbs]
             pure (Right (toJSON neighborNodes))

handleGetCommunity :: Graph -> CommunityMap -> KM.KeyMap Value -> IO (Either Text Value)
handleGetCommunity g commMap args = do
  let nid = textArg args "node_id"
  if T.null nid
    then pure (Left "Missing required argument: node_id")
    else case findCommunityForNode nid commMap of
           Nothing -> pure (Left ("Node not found in any community: " <> nid))
           Just cid -> case Map.lookup cid commMap of
             Just members -> pure (Right (object
               [ "community_id" .= cid
               , "members" .= length members
               , "member_ids" .= take 20 members
               , "is_bridge" .= (nid `elem` articulationPoints g)
               ]))
             Nothing -> pure (Left ("Community not found: " <> T.pack (show cid)))

findCommunityForNode :: NodeId -> CommunityMap -> Maybe CommunityId
findCommunityForNode nid commMap =
  listToMaybe [cid | (cid, members) <- Map.toList commMap, nid `elem` members]

handleGodNodes :: Graph -> KM.KeyMap Value -> IO (Either Text Value)
handleGodNodes g args = do
  let topN = fromMaybe 10 (intArgMaybe args "top_n")
  pure (Right (toJSON (godNodes g topN)))

handleGraphStats :: Graph -> KM.KeyMap Value -> IO (Either Text Value)
handleGraphStats g _args = do
  let nodeCount = Map.size (gNodes g)
      edgeCount = Map.size (gEdges g)
      avgDegree :: Double
      avgDegree = if nodeCount > 0
                  then fromIntegral edgeCount * 2.0 / fromIntegral nodeCount
                  else 0.0
  pure (Right (object
    [ "node_count"    .= nodeCount
    , "edge_count"   .= edgeCount
    , "avg_degree"   .= avgDegree
    ]))

handleShortestPath :: Graph -> GraphIndex -> CachedFGL -> KM.KeyMap Value -> IO (Either Text Value)
handleShortestPath g idx cfg args = do
  let from = textArg args "from"
      to = textArg args "to"
  if T.null from || T.null to
    then pure (Left "Missing required arguments: from, to")
    else case pathQueryWithIndexCached g idx cfg from to of
           Nothing  -> pure (Right (object ["found" .= False]))
           Just path -> pure (Right (object ["found" .= True, "path" .= path, "hops" .= (length path - 1)]))

handleBridgeNodes :: Graph -> CachedFGL -> IO (Either Text Value)
handleBridgeNodes _ cfg = do
  let bridgesWithCached = articulationPointsWithCached cfg
  pure (Right (object
    [ "bridge_count" .= length bridgesWithCached
    , "bridge_nodes" .= take 50 bridgesWithCached
    ]))

-- ───────────────────────────────────────────────
-- Context optimization tool handlers
-- ───────────────────────────────────────────────

-- | Select relevant context for a query using graph-based context optimization.
-- Returns a compact markdown representation of the selected subgraph,
-- suitable for inclusion in an LLM prompt.
-- By default excludes chat history community; set include_history=true to include it.
handleSelectContext :: Graph -> CommunityMap -> Analysis -> KM.KeyMap Value -> IO (Either Text Value)
handleSelectContext g commMap analysis args = do
  let question = textArg args "question"
      budget = fromMaybe 3000 (intArgMaybe args "budget")
      includeHistory = fromMaybe False (boolArgMaybe args "include_history")
      verbose = fromMaybe False (boolArgMaybe args "verbose")
      edgesMode = fromMaybe Semantic (edgeModeArg args)
      maxHintCommSize = fromMaybe 50 (intArgMaybe args "max_hint_community_size")
  if T.null question
    then pure (Left "Missing required argument: question")
    else do
      let complexity = classifyComplexity question g
          ctxBudget = budgetForComplexity complexity budget
          selectedCtx = selectContextWithHistory includeHistory g commMap analysis question ctxBudget
          -- Build a context with filtered/ranked edges and bounded hints for the budgeted formatter
          filteredCtx = selectedCtx
            { scEdges = filterAndRankEdges edgesMode (scEdges selectedCtx)
            }
          (formatted, _tokenEstimate, omittedCount, _) = formatContextForLLMBudgeted budget filteredCtx
          finalCtx = if edgesMode == Semantic
                     then filteredCtx
                     else selectedCtx
          nodeCommMap = buildNodeCommunityMap commMap
          bridgeSet = Set.fromList (scBridgeNodes finalCtx)
          nodeMetadata = buildNodeMetadata g nodeCommMap bridgeSet (scNodes finalCtx)
          hints = formatExpansionHintsBudgeted 8 maxHintCommSize finalCtx
          fullFormatted = if T.null hints
                          then formatted
                          else formatted <> "\n" <> hints
          fullTokenEstimate = countContextTokens fullFormatted
          baseResult = [ "context" .= fullFormatted
                       , "complexity" .= showComplexity complexity
                       , "nodes_selected" .= length (scNodes finalCtx)
                       , "edges_selected" .= length (scEdges finalCtx)
                       , "token_estimate" .= fullTokenEstimate
                       , "omitted" .= omittedCount
                       , "include_history" .= includeHistory
                       ]
          fullResult = if verbose
                       then baseResult ++ ["node_metadata" .= nodeMetadata]
                       else baseResult
      pure (Right (object fullResult))

-- | Store a conversation exchange in the graph for persistent cross-session memory.
-- Adds conversation to the chat history community (community 0) and saves to disk.
handleAddConversation :: FilePath -> Graph -> CommunityMap -> KM.KeyMap Value -> IO (Either Text Value)
handleAddConversation memDir _g commMap args = do
  let question = textArg args "question"
      summary = textArg args "answer_summary"
      sourceNodes = textListArg args "source_nodes"
  if T.null question
    then pure (Left "Missing required argument: question")
    else do
      now <- getCurrentTime
      let timestamp = T.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H%M%SZ" now)
          convId' = "conv_" <> T.replace ":" "" (T.replace "-" "" timestamp)
          conv = ConversationNode
            { convId            = convId'
            , convQuestion      = question
            , convSummary       = if T.null summary then "(no summary)" else summary
            , convTimestamp     = timestamp
            , convRelevantNodes = sourceNodes
            , convTokensUsed    = 0
            }
      -- Save to memory directory (disk persistence)
      saveConversationToFile memDir conv
      -- Verify the conversation is in the chat community
      let inCommunity = convId' `elem` Map.findWithDefault [] chatCommunityId commMap
      pure (Right (object
        [ "status" .= ("saved" :: Text)
        , "conversation_id" .= convId'
        , "question" .= question
        , "linked_nodes" .= length sourceNodes
        , "in_chat_community" .= inCommunity
        ]))

-- | Search conversation history for past exchanges matching a query.
-- Returns a list of past Q&A summaries relevant to the search terms.
-- Checks both the in-memory graph (chat community) and disk storage.
handleConversationHistory :: FilePath -> Graph -> CommunityMap -> KM.KeyMap Value -> IO (Either Text Value)
handleConversationHistory memDir g commMap args = do
  let query = textArg args "query"
      limit = fromMaybe 10 (intArgMaybe args "limit")
  if T.null query
    then pure (Left "Missing required argument: query")
    else do
      -- Search in-memory via chat community
      let inMemoryConvs = queryConversationsFromCommunity g commMap query
      -- Also search from disk
      diskConvs <- loadConversationsFromDir memDir
      let diskMatches = take limit [c | c <- diskConvs
                                      , not (T.null (convQuestion c))
                                      , any (`T.isInfixOf` T.toLower (convQuestion c))
                                            (T.words (T.toLower query))]
      pure (Right (object
        [ "total_matches" .= (length inMemoryConvs + length diskMatches)
        , "in_memory" .= map (summarizeConversation) inMemoryConvs
        , "from_disk" .= map (summarizeConversation) diskMatches
        ]))

-- ───────────────────────────────────────────────
-- JSON-RPC protocol types
-- ───────────────────────────────────────────────

data MCPRequest = MCPRequest
  { rqpId     :: Value
  , rqpMethod :: Text
  , rqpParams :: KM.KeyMap Value
  }

instance FromJSON MCPRequest where
  parseJSON = withObject "MCPRequest" $ \v -> MCPRequest
    <$> v .: "id"
    <*> v .: "method"
    <*> v .:? "params" .!= KM.empty

-- ───────────────────────────────────────────────
-- Response helpers
-- ───────────────────────────────────────────────

sendBSL :: BSL.ByteString -> IO ()
sendBSL bs = do
  out <- readIORef mcpOutput
  BSLC.hPutStrLn out bs
  hFlush out

sendError :: Int -> Text -> Maybe Value -> IO ()
sendError code msg mid = do
  let resp = object
        [ "jsonrpc" .= ("2.0" :: Text)
        , "id" .= fromMaybe Null mid
        , "error" .= object ["code" .= code, "message" .= msg]
        ]
  sendBSL (encode resp)

sendToolResult :: Value -> Value -> IO ()
sendToolResult reqId content = do
  let contentText = TE.decodeUtf8 (BSL.toStrict (encode content))
      resp = object
        [ "jsonrpc" .= ("2.0" :: Text)
        , "id" .= reqId
        , "result" .= object ["content" .= [object ["type" .= ("text" :: Text), "text" .= contentText]]]
        ]
  sendBSL (encode resp)

initializeResponse :: Value -> Value
initializeResponse reqId = object
  [ "jsonrpc" .= ("2.0" :: Text)
  , "id" .= reqId
  , "result" .= object
    [ "protocolVersion" .= ("2024-11-05" :: Text)
    , "capabilities" .= object ["tools" .= object []]
    , "serverInfo" .= object [ "name" .= fst defaultMCPServerInfo
                             , "version" .= snd defaultMCPServerInfo
                             ]
    ]
  ]

toolsListResponse :: Value -> Value
toolsListResponse reqId = object
  [ "jsonrpc" .= ("2.0" :: Text)
  , "id" .= reqId
  , "result" .= object ["tools" .= map toolDef allTools]
  ]

allTools :: [(Text, Text, [(Text, Text, Bool)])]
allTools =
  [ ("query_graph", "Query the knowledge graph using BFS or DFS traversal. Returns verdict, best_score, hash, ranked nodes/edges, and omitted counts. Set edges=semantic (default) to drop AMBIGUOUS/trivia edges; edges=all preserves everything. Set max_nodes to cap returned nodes; set budget (bytes) to cap serialized node size; set max_label_chars to truncate labels. Set path to a source-file glob (e.g. 'src/cli/**') to restrict candidate matches to that scope before traversal, so the budget is spent only on in-scope nodes.", [("question", "The search question", True), ("mode", "bfs or dfs", False), ("budget", "Byte budget for serialized nodes (default: 2000)", False), ("edges", "semantic or all", False), ("max_nodes", "Cap on returned nodes (0 = unlimited)", False), ("max_label_chars", "Max label length before truncation (0 = default 120)", False), ("path", "Optional source-file glob restricting candidate matches (e.g. 'src/cli/**')", False)])
  , ("cypher_query", "Run a read-only openCypher/GQL query (MATCH/WHERE/RETURN) against the graph. Returns columns, rows, and a truncated flag. Labels map to node kind, relationship types to edge relation, properties to node/edge fields. Write clauses are rejected; use cypher_mutate.", [("query", "The Cypher query", True), ("budget", "Row budget (default: 2000)", False)])
  , ("cypher_mutate", "Run an openCypher statement that may mutate the graph (CREATE/MERGE/SET/REMOVE/DELETE, optionally with MATCH). Mutations apply in memory; set persist=true to write graph.json back (a timestamped backup is kept; the next extraction run discards mutations). Returns a mutation summary and any RETURN rows.", [("query", "The Cypher statement", True), ("budget", "Row budget (default: 2000)", False), ("persist", "Write the mutated graph back to graph.json (default: false)", False)])
  , ("get_node", "Get details of a specific node", [("node_id", "Node ID to look up", True)])
  , ("get_neighbors", "Get all neighbors of a node", [("node_id", "Node ID", True)])
  , ("get_community", "Get community membership for a node", [("node_id", "Node ID", True)])
  , ("god_nodes", "Get highest-degree nodes in the graph", [("top_n", "Number of nodes", False)])
  , ("graph_stats", "Get graph statistics (nodes, edges, avg degree)", [])
  , ("shortest_path", "Find shortest path between two nodes", [("from", "Source concept", True), ("to", "Target concept", True)])
  , ("bridge_nodes", "Find articulation points (bridge nodes) whose removal disconnects the graph", [])
  , ("select_context", "Select relevant context from the graph for an LLM query. Returns compact markdown with key nodes, edges, communities, and bridge nodes, capped to the requested budget. Set include_history=true to include past conversation history. Set verbose=true for per-node metadata. Set edges=semantic (default) to drop AMBIGUOUS/trivia edges; edges=all preserves everything. Set max_hint_community_size to hide mega-communities (default 50).", [("question", "The query to select context for", True), ("budget", "Token budget (default: 3000)", False), ("include_history", "Include chat history in context (default: false)", False), ("verbose", "Include per-node metadata (default: false)", False), ("edges", "semantic or all", False), ("max_hint_community_size", "Max community size to suggest (default: 50)", False)])
  , ("add_conversation", "Store a conversation exchange in the graph for persistent cross-session memory. Saves to the output directory's memory/ folder (graphos-out/memory/ by default).", [("question", "The user's question", True), ("answer_summary", "Short summary of the answer", False), ("source_nodes", "List of code node IDs referenced", False)])
  , ("conversation_history", "Search past conversation exchanges matching a query", [("query", "Search terms", True), ("limit", "Max results (default: 10)", False)])
  ]

toolDef :: (Text, Text, [(Text, Text, Bool)]) -> Value
toolDef (name, desc, params) = object
  [ "name" .= name
  , "description" .= desc
  , "inputSchema" .= object
    [ "type" .= ("object" :: Text)
    , "properties" .= object [Key.fromText k .= object ["type" .= ("string" :: Text), "description" .= d] | (k, d, _) <- params]
    , "required" .= [k | (k, _, True) <- params]
    ]
  ]

-- ───────────────────────────────────────────────
-- Argument extraction helpers
-- ───────────────────────────────────────────────

textArg :: KM.KeyMap Value -> Text -> Text
textArg args key = fromMaybe "" $ case KM.lookup (Key.fromText key) args of
  Just (String s) -> Just s
  _ -> Nothing

textArgMaybe :: KM.KeyMap Value -> Text -> Maybe Text
textArgMaybe args key = case KM.lookup (Key.fromText key) args of
  Just (String s) -> Just s
  _ -> Nothing

intArgMaybe :: KM.KeyMap Value -> Text -> Maybe Int
intArgMaybe args key = case KM.lookup (Key.fromText key) args of
  Just (Number n) -> Just (round n)
  _ -> Nothing

-- | Extract a boolean argument (default false).
boolArg :: KM.KeyMap Value -> Text -> Bool
boolArg args key = case KM.lookup (Key.fromText key) args of
  Just (Bool b) -> b
  _ -> False

-- | Extract a list of text values from an array argument
textListArg :: KM.KeyMap Value -> Text -> [Text]
textListArg args key = case KM.lookup (Key.fromText key) args of
  Just (Array arr) -> [s | String s <- toList arr]
  _ -> []

-- | Extract a boolean value from an argument
boolArgMaybe :: KM.KeyMap Value -> Text -> Maybe Bool
boolArgMaybe args key = case KM.lookup (Key.fromText key) args of
  Just (Bool b) -> Just b
  _ -> Nothing

-- | Extract an edge mode from an argument (semantic or all).
edgeModeArg :: KM.KeyMap Value -> Maybe EdgeMode
edgeModeArg args = case textArgMaybe args "edges" of
  Just "all"      -> Just All
  Just "semantic" -> Just Semantic
  _               -> Nothing

-- | Convert QueryComplexity to a text label
showComplexity :: QueryComplexity -> Text
showComplexity Focused       = "focused"
showComplexity ModuleLevel   = "module"
showComplexity CrossModule   = "cross_module"
showComplexity Architectural = "architectural"
showComplexity Exploratory   = "exploratory"

-- | Build a reverse map: NodeId → CommunityId
buildNodeCommunityMap :: CommunityMap -> Map.Map NodeId CommunityId
buildNodeCommunityMap commMap = Map.fromList
  [(nid, cid) | (cid, nids) <- Map.toList commMap, nid <- nids]

-- | Build per-node metadata for verbose select_context responses
buildNodeMetadata :: Graph -> Map.Map NodeId CommunityId -> Set.Set NodeId -> [(NodeId, Node)] -> [Value]
buildNodeMetadata g nodeCommMap bridgeSet nodes =
  [ object
    [ "id" .= nid
    , "kind" .= nodeKind n
    , "signature" .= nodeSignature n
    , "line_start" .= nodeLineStart n
    , "line_end" .= nodeLineEnd n
    , "community_id" .= Map.lookup nid nodeCommMap
    , "degree" .= degree g nid
    , "is_bridge" .= Set.member nid bridgeSet
    ]
  | (nid, n) <- nodes
  ]