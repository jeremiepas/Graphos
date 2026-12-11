{-# LANGUAGE ScopedTypeVariables #-}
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
  , startMCPServerFromFileWith
  , defaultMCPMemoryDir
  , defaultMCPServerInfo
  -- * Handlers (exported for testing)
  , handleQueryGraph
  , handleSelectContext
  , handleCypherQuery
  , handleCypherMutate
  , handleSelectContextWith
  , handleGetNeighbors
  , handleGetCommunity
  , McpState(..)
  , emptyMcpState
  -- * Request limits and the request loop (mcp-request-resilience)
  , McpLimits(..)
  , defaultMcpLimits
  , mcpLimitsFromConfig
  , runMCPSession
  , readBoundedLine
  , newLineReader
  , LineReader
  , LineRead(..)
  , ToolOutcome(..)
  , runToolBounded
  ) where

import Control.Concurrent.STM (atomically, newTVarIO, readTVarIO, writeTVar)
import Control.DeepSeq (force)
import Control.Exception (AsyncException(..), IOException, SomeAsyncException, SomeException, catch, displayException, fromException, throwIO, try)
import qualified Control.Exception as E
import qualified Data.ByteString as BS
import System.Timeout (timeout)
import Text.Read (readMaybe)

import Data.Aeson (ToJSON(..), Value(..), object, (.=), encode, eitherDecodeStrict)
import Data.Aeson.Types (parseMaybe, parseJSON)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BSL
import qualified Data.ByteString.Lazy.Char8 as BSLC
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, catMaybes, listToMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Vector (toList)
import System.FilePath ((</>))
import System.IO (Handle, hFlush, hPutStrLn, hSetBinaryMode, stdin, stdout, stderr)
import Data.Time (getCurrentTime, formatTime, defaultTimeLocale)
 
import Graphos.Domain.Config (defaultOutputDirName, MCPConfig(..), defaultMCPConfig)
import Graphos.Domain.Types
import Graphos.Domain.Graph (Graph, gNodes, gEdges, godNodes, articulationPoints, degree)
import Graphos.Domain.Graph.Bounded (Capped(..), cappedTruncated, boundedNeighbors, boundedCommunityMembers)
import Graphos.Domain.Analysis (analyze)
import Graphos.Domain.Context (QueryComplexity(..), ConversationNode(..), budgetForComplexity, SelectedContext(..)
                               , chatCommunityId, enrichWithChatHistory)
import Graphos.UseCase.Query (queryGraphWithIndexScoredScoped, pathQueryWithIndexCached, QueryResponse(..))
import Graphos.UseCase.Query.Budget (BudgetCtl(..), defaultBudgetCtl, boundedNodes, boundedEdges, nodeJsonBytes, capLabel)
import Graphos.UseCase.Load (loadGraphFromFile, lrGraph, lrCommunities, lrCohesion, lrIndex, lrCachedFGL, LoadResult(..))
import Graphos.UseCase.SelectContext (selectContextBounded, classifyComplexity)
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
startMCPServerFromFileOn = startMCPServerFromFileWith defaultMCPConfig

-- | 'startMCPServerFromFileOn' under the graphos.yaml @mcp:@ request limits.
startMCPServerFromFileWith :: MCPConfig -> Handle -> FilePath -> IO ()
startMCPServerFromFileWith mcpCfg out =
  startFromFile (mcpLimitsFromConfig mcpCfg) out defaultMCPMemoryDir

-- | Start an MCP server from a graph file with an explicit conversation-memory
-- directory (multi-source-graphs 2.2): callers resolve the effective output
-- directory and pass @<outDir>/memory@ so a configured @output:@ relocates the
-- conversations with the rest of the artifacts.
startMCPServerFromFileIn :: FilePath -> FilePath -> IO ()
startMCPServerFromFileIn = startFromFile defaultMcpLimits stdout

startFromFile :: McpLimits -> Handle -> FilePath -> FilePath -> IO ()
startFromFile limits out memDir path = do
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
      ref <- newIORef (McpState loaded g (Just path))
      serve (ServerEnv ref memDir idx cfg enrichedCommMap analysis limits stdin out)

-- | Start an MCP stdio server with a pre-loaded graph, community data, and analysis
startMCPServer :: Graph -> GraphIndex -> CachedFGL -> CommunityMap -> Analysis -> IO ()
startMCPServer g idx cfg commMap analysis = do
  ref <- newIORef (McpState (emptyLoadResult g idx cfg) g Nothing)
  serve (ServerEnv ref defaultMCPMemoryDir idx cfg commMap analysis defaultMcpLimits stdin stdout)

-- | An empty LoadResult wrapping the given warm graph state, for callers
-- that did not load from a file (persistence unavailable).
emptyLoadResult :: Graph -> GraphIndex -> CachedFGL -> LoadResult
emptyLoadResult g idx cfg = LoadResult
  g idx cfg Map.empty Map.empty [] Map.empty Nothing [] 0 0 0 0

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
-- Request limits (mcp-request-resilience)
-- ───────────────────────────────────────────────

-- | Per-request bounds of the server.
data McpLimits = McpLimits
  { mlMaxRequestNodes :: Int        -- ^ Ceiling on nodes a tool call expands or returns
  , mlTimeoutMicros   :: Maybe Int  -- ^ Wall-clock ceiling per read-only tool call (Nothing = none)
  , mlMaxLineBytes    :: Int        -- ^ Largest accepted JSON-RPC message (one line)
  } deriving (Eq, Show)

-- | The limits for the default graphos.yaml @mcp:@ section.
defaultMcpLimits :: McpLimits
defaultMcpLimits = mcpLimitsFromConfig defaultMCPConfig

-- | Limits from the graphos.yaml @mcp:@ section. A timeout of 0 or less
-- disables it; messages are capped at 8 MiB.
mcpLimitsFromConfig :: MCPConfig -> McpLimits
mcpLimitsFromConfig c = McpLimits
  { mlMaxRequestNodes = max 0 (mcMaxRequestNodes c)
  , mlTimeoutMicros   = if mcRequestTimeout c > 0
                          then Just (min (maxBound `div` 1000000) (mcRequestTimeout c) * 1000000)
                          else Nothing
  , mlMaxLineBytes    = 8 * 1024 * 1024
  }

-- | The node cap of one call: the @maxRequestNodes@ argument may lower the
-- server ceiling, never raise it.
requestNodeCap :: McpLimits -> KM.KeyMap Value -> Int
requestNodeCap limits args =
  let ceiling' = mlMaxRequestNodes limits
  in case intArgMaybe args "maxRequestNodes" of
       Just n  -> max 0 (min ceiling' n)
       Nothing -> ceiling'

-- | The timeout of one call: the @requestTimeoutMs@ argument may lower the
-- server ceiling (or set one when the server has none), never raise it.
requestTimeout :: McpLimits -> KM.KeyMap Value -> Maybe Int
requestTimeout limits args =
  case intArgMaybe args "requestTimeoutMs" of
    Just ms | ms >= 0 ->
      let micros = min (maxBound `div` 1000) ms * 1000
      in Just (maybe micros (min micros) (mlTimeoutMicros limits))
    _ -> mlTimeoutMicros limits

-- ───────────────────────────────────────────────
-- Request loop
-- ───────────────────────────────────────────────

-- | Everything the request loop needs.
data ServerEnv = ServerEnv
  { seState    :: IORef McpState
  , seMemDir   :: FilePath
  , seIdx      :: GraphIndex
  , seCfg      :: CachedFGL
  , seCommMap  :: CommunityMap
  , seAnalysis :: Analysis
  , seLimits   :: McpLimits
  , seIn       :: Handle
  , seOut      :: Handle
  }

-- | Run the request loop over arbitrary handles until end of input (tests
-- drive it with files). The conversation memory lives in @memDir@.
runMCPSession :: McpLimits -> FilePath -> Graph -> CommunityMap -> Handle -> Handle -> IO ()
runMCPSession limits memDir g commMap inH outH = do
  ref <- newIORef (emptyMcpState g)
  let idx = buildIndex g Map.empty
      cfg = toCachedFGL g
      analysis = analyze g commMap Map.empty
  serve (ServerEnv ref memDir idx cfg commMap analysis limits inH outH)

-- | Read one message per line until end of input. Every message gets exactly
-- one JSON-RPC response (none for notifications); a malformed, oversized or
-- failing request gets a JSON-RPC error and the loop goes on. Only a broken
-- output channel (the client went away) ends it early.
serve :: ServerEnv -> IO ()
serve env = do
  hSetBinaryMode (seIn env) True
  reader <- newLineReader (seIn env)
  loop reader `catch` \(e :: IOException) ->
    hPutStrLn stderr ("[graphos] MCP session ended: " ++ displayException e)
  where
    loop reader = do
      r <- readBoundedLine (mlMaxLineBytes (seLimits env)) reader
      case r of
        LineEOF -> pure ()
        LineTooLong n -> do
          sendError env (-32600) ("Invalid Request: message of " <> T.pack (show n)
                                  <> " bytes exceeds the " <> T.pack (show (mlMaxLineBytes (seLimits env)))
                                  <> "-byte limit") Nothing
          loop reader
        Line bytes
          | BS.all isSpaceByte bytes -> loop reader
          | otherwise -> do
              handleMessage env bytes
              loop reader
    isSpaceByte w = w == 32 || w == 9 || w == 13

-- | Result of reading one line.
data LineRead
  = Line BS.ByteString  -- ^ A line, without its terminator
  | LineTooLong Int     -- ^ A line longer than the cap (its byte count); it was discarded
  | LineEOF             -- ^ End of input
  deriving (Eq, Show)

-- | A line reader over a handle: raw byte chunks plus the bytes read past
-- the last returned line.
data LineReader = LineReader Handle (IORef BS.ByteString)

newLineReader :: Handle -> IO LineReader
newLineReader h = LineReader h <$> newIORef BS.empty

-- | Read one newline-terminated line holding at most @cap@ bytes in memory:
-- a longer line is consumed and discarded ('LineTooLong'). A final line
-- without a terminator is still returned, and a trailing CR is dropped. Reads
-- raw bytes, so invalid UTF-8 cannot throw here.
readBoundedLine :: Int -> LineReader -> IO LineRead
readBoundedLine cap (LineReader h bufRef) = do
  buf0 <- readIORef bufRef
  go buf0 [] 0
  where
    -- chunks: the kept pieces of the line, reversed; n: its bytes so far
    go buf chunks n
      | BS.null buf = do
          more <- BS.hGetSome h 65536
          if BS.null more
            then do
              writeIORef bufRef BS.empty
              pure (if n == 0 then LineEOF else finish chunks n)
            else go more chunks n
      | otherwise = case BS.elemIndex 10 buf of
          Just i -> do
            let (piece, rest) = BS.splitAt i buf
                n' = n + BS.length piece
            writeIORef bufRef (BS.drop 1 rest)
            pure (finish (keep piece n' chunks) n')
          Nothing ->
            let n' = n + BS.length buf
            in go BS.empty (keep buf n' chunks) n'
    keep piece n' chunks = if n' > cap then [] else piece : chunks
    finish chunks n
      | n > cap   = LineTooLong n
      | otherwise = Line (stripCR (BS.concat (reverse chunks)))
    stripCR b = if not (BS.null b) && BS.last b == 13 then BS.init b else b

-- | A parsed JSON-RPC message.
data Incoming
  = Request Value Text (KM.KeyMap Value)  -- ^ id, method, params
  | Notification                          -- ^ no id: never answered
  | Ignored                               -- ^ a response from the client: never answered
  | Invalid Value Text                    -- ^ id (or null), reason

classifyMessage :: Value -> Incoming
classifyMessage (Object o) =
  case (KM.lookup "method" o, KM.lookup "id" o) of
    (Just (String m), mid)
      | Just bad <- mid, not (validId bad) -> Invalid Null "Invalid Request: id must be a string, number or null"
      | otherwise -> case KM.lookup "params" o of
          Nothing         -> withId mid m KM.empty
          Just Null       -> withId mid m KM.empty
          Just (Object p) -> withId mid m p
          Just _          -> invalid mid "Invalid Request: params must be an object"
    (Just _, mid) -> invalid mid "Invalid Request: method must be a string"
    (Nothing, mid)
      | KM.member "result" o || KM.member "error" o -> Ignored
      | otherwise -> invalid mid "Invalid Request: missing method"
  where
    withId mid m p = maybe Notification (\i -> Request i m p) mid
    invalid mid = Invalid (maybe Null (\i -> if validId i then i else Null) mid)
    validId = \case
      String _ -> True
      Number _ -> True
      Null     -> True
      _        -> False
classifyMessage (Array _) = Invalid Null "Invalid Request: batch requests are not supported"
classifyMessage _ = Invalid Null "Invalid Request: expected a JSON object"

handleMessage :: ServerEnv -> BS.ByteString -> IO ()
handleMessage env bytes =
  case eitherDecodeStrict bytes of
    Left err -> sendError env (-32700) ("Parse error: " <> T.take 500 (T.pack err)) Nothing
    Right v -> case classifyMessage v of
      Notification     -> pure ()
      Ignored          -> pure ()
      Invalid mid why  -> sendError env (-32600) why (Just mid)
      Request rid m ps -> handleRequest env rid m ps

-- ───────────────────────────────────────────────
-- Request handling
-- ───────────────────────────────────────────────

handleRequest :: ServerEnv -> Value -> Text -> KM.KeyMap Value -> IO ()
handleRequest env reqId method params =
  case method of
    "initialize" -> sendBSL env (encode (initializeResponse reqId))
    "tools/list" -> sendBSL env (encode (toolsListResponse reqId))
    "tools/call" -> handleToolCall env reqId params
    "ping"       -> sendBSL env (encode (object [ "jsonrpc" .= ("2.0" :: Text), "id" .= reqId
                                                , "result" .= object [] ]))
    _ -> sendError env (-32601) ("Method not found: " <> method) (Just reqId)

-- ───────────────────────────────────────────────
-- Tool dispatch
-- ───────────────────────────────────────────────

-- | How a bounded tool call ended.
data ToolOutcome a
  = ToolDone a                -- ^ Finished within the deadline (fully evaluated)
  | ToolTimedOut (Maybe Value) -- ^ Deadline hit; the last partial result published, if any
  | ToolFailed Text           -- ^ The call threw; the exception message

-- | Run a tool call under an optional wall-clock deadline (microseconds),
-- fully evaluating its result inside the deadline so no lazy work escapes it.
-- The action may publish partial results through its callback; on timeout the
-- last one is harvested (an STM snapshot, so a half-written value is never
-- seen). Synchronous exceptions, stack and heap overflow become 'ToolFailed';
-- other asynchronous exceptions propagate.
runToolBounded :: Maybe Int -> ((Value -> IO ()) -> IO (Either Text Value)) -> IO (ToolOutcome (Either Text Value))
runToolBounded mMicros act = do
  partialVar <- newTVarIO Nothing
  let publish v = do
        v' <- E.evaluate (force v)
        atomically (writeTVar partialVar (Just v'))
      guarded = do
        r <- try (act publish >>= E.evaluate . force)
        case r of
          Right x -> pure (Right x)
          Left e
            | Just StackOverflow <- fromException e -> pure (Left (T.pack (displayException e)))
            | Just HeapOverflow  <- fromException e -> pure (Left (T.pack (displayException e)))
            | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
            | otherwise -> pure (Left (T.pack (displayException (e :: SomeException))))
  r <- case mMicros of
         Nothing -> Just <$> guarded
         Just us -> timeout (max 0 us) guarded
  case r of
    Just (Right x) -> pure (ToolDone x)
    Just (Left msg) -> pure (ToolFailed msg)
    Nothing -> ToolTimedOut <$> readTVarIO partialVar

handleToolCall :: ServerEnv -> Value -> KM.KeyMap Value -> IO ()
handleToolCall env reqId params = do
  st <- readIORef (seState env)
  let g = mcpGraph st
      idx = seIdx env
      cfg = seCfg env
      commMap = seCommMap env
      limits = seLimits env
  case (KM.lookup "name" params, KM.lookup "arguments" params) of
    (Just (String toolName), mArgs)
      | Just args <- argsOf mArgs -> do
          let cap = requestNodeCap limits args
              -- Mutating tools are not interrupted half-way: a timeout could
              -- leave graph.json or the memory directory partially written.
              deadline = if toolName `elem` ["cypher_mutate", "add_conversation"]
                           then Nothing
                           else requestTimeout limits args
          outcome <- runToolBounded deadline $ \publish -> case toolName of
            "query_graph"        -> handleQueryGraph g idx args
            "cypher_query"       -> handleCypherQuery g idx args
            "cypher_mutate"      -> handleCypherMutate (seState env) idx args
            "get_node"           -> handleGetNode g args
            "get_neighbors"      -> handleGetNeighbors cap g args
            "get_community"      -> handleGetCommunity cap g commMap args
            "god_nodes"          -> handleGodNodes cap g args
            "graph_stats"        -> handleGraphStats g args
            "shortest_path"      -> handleShortestPath g idx cfg args
            "bridge_nodes"       -> handleBridgeNodes g cfg
            "select_context"     -> handleSelectContextWith cap publish g commMap (seAnalysis env) args
            "add_conversation"   -> handleAddConversation (seMemDir env) g commMap args
            "conversation_history" -> handleConversationHistory (seMemDir env) g commMap args
            _ -> pure (Left ("Unknown tool: " <> toolName))
          case outcome of
            ToolDone (Right content) -> sendToolResult env reqId content
            ToolDone (Left err)      -> sendError env (-32602) err (Just reqId)
            ToolFailed msg           -> sendError env (-32603)
                                          ("Internal error in " <> toolName <> ": " <> T.take 500 msg)
                                          (Just reqId)
            ToolTimedOut harvested   -> sendToolResult env reqId $ object
              [ "truncated" .= True
              , "timed_out" .= True
              , "timeout_ms" .= fmap (`div` 1000) deadline
              , "omitted"   .= Null
              , "partial"   .= harvested
              ]
      | otherwise -> sendError env (-32602) "Invalid params: arguments must be an object" (Just reqId)
    _ -> sendError env (-32602) "Invalid params: missing tool name" (Just reqId)
  where
    argsOf Nothing           = Just KM.empty
    argsOf (Just Null)       = Just KM.empty
    argsOf (Just (Object o)) = Just o
    argsOf _                 = Nothing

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

-- | Neighbours of a node, at most @cap@ of them (mcp-request-resilience).
handleGetNeighbors :: Int -> Graph -> KM.KeyMap Value -> IO (Either Text Value)
handleGetNeighbors cap g args = do
  let nid = textArg args "node_id"
  if T.null nid
    then pure (Left "Missing required argument: node_id")
    else case Map.lookup nid (gNodes g) of
           Nothing -> pure (Left ("Node not found: " <> nid))
           Just _ -> do
             let capped = boundedNeighbors cap g nid
                 neighborNodes = catMaybes [Map.lookup nb (gNodes g) | nb <- cappedItems capped]
             pure (Right (object
               [ "node_id"   .= nid
               , "neighbors" .= neighborNodes
               , "returned"  .= length neighborNodes
               , "truncated" .= cappedTruncated capped
               , "omitted"   .= cappedOmitted capped
               ]))

-- | Community of a node. @member_ids@ lists at most @min cap 20@ members by
-- default; a @maxRequestNodes@ argument asks for up to that many (still
-- bounded by the server ceiling).
handleGetCommunity :: Int -> Graph -> CommunityMap -> KM.KeyMap Value -> IO (Either Text Value)
handleGetCommunity cap g commMap args = do
  let nid = textArg args "node_id"
      memberCap = case intArgMaybe args "maxRequestNodes" of
                    Just _  -> cap
                    Nothing -> min defaultCommunityPreview cap
  if T.null nid
    then pure (Left "Missing required argument: node_id")
    else case findCommunityForNode nid commMap of
           Nothing -> pure (Left ("Node not found in any community: " <> nid))
           Just cid -> case Map.lookup cid commMap of
             Just members -> do
               let capped = boundedCommunityMembers memberCap members
               pure (Right (object
                 [ "community_id" .= cid
                 , "members" .= length members
                 , "member_ids" .= cappedItems capped
                 , "truncated" .= cappedTruncated capped
                 , "omitted" .= cappedOmitted capped
                 , "is_bridge" .= (nid `elem` articulationPoints g)
                 ]))
             Nothing -> pure (Left ("Community not found: " <> T.pack (show cid)))

-- | Members listed by @get_community@ when the caller sets no cap.
defaultCommunityPreview :: Int
defaultCommunityPreview = 20

findCommunityForNode :: NodeId -> CommunityMap -> Maybe CommunityId
findCommunityForNode nid commMap =
  listToMaybe [cid | (cid, members) <- Map.toList commMap, nid `elem` members]

handleGodNodes :: Int -> Graph -> KM.KeyMap Value -> IO (Either Text Value)
handleGodNodes cap g args = do
  let topN = max 0 (min cap (fromMaybe 10 (intArgMaybe args "top_n")))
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
handleSelectContext = handleSelectContextWith (mlMaxRequestNodes defaultMcpLimits) (\_ -> pure ())

-- | 'handleSelectContext' expanding at most @cap@ candidate nodes and
-- publishing the selection (node ids) before formatting it, so a timeout
-- still returns what was selected (mcp-request-resilience).
handleSelectContextWith :: Int -> (Value -> IO ()) -> Graph -> CommunityMap -> Analysis -> KM.KeyMap Value -> IO (Either Text Value)
handleSelectContextWith cap publish g commMap analysis args = do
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
          (selectedCtx, expansionOmitted) =
            selectContextBounded cap includeHistory g commMap analysis question ctxBudget
      publish (object
        [ "complexity"        .= showComplexity complexity
        , "node_ids"          .= map fst (scNodes selectedCtx)
        , "nodes_selected"    .= length (scNodes selectedCtx)
        , "expansion_omitted" .= expansionOmitted
        ])
      let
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
                       , "truncated" .= (expansionOmitted > 0)
                       , "expansion_omitted" .= expansionOmitted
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

-- ───────────────────────────────────────────────
-- Response helpers
-- ───────────────────────────────────────────────

-- | Write one protocol message (one line of JSON) to the output channel.
sendBSL :: ServerEnv -> BSL.ByteString -> IO ()
sendBSL env bs = do
  BSLC.hPutStrLn (seOut env) bs
  hFlush (seOut env)

sendError :: ServerEnv -> Int -> Text -> Maybe Value -> IO ()
sendError env code msg mid = do
  let resp = object
        [ "jsonrpc" .= ("2.0" :: Text)
        , "id" .= fromMaybe Null mid
        , "error" .= object ["code" .= code, "message" .= msg]
        ]
  sendBSL env (encode resp)

sendToolResult :: ServerEnv -> Value -> Value -> IO ()
sendToolResult env reqId content = do
  let contentText = TE.decodeUtf8 (BSL.toStrict (encode content))
      resp = object
        [ "jsonrpc" .= ("2.0" :: Text)
        , "id" .= reqId
        , "result" .= object ["content" .= [object ["type" .= ("text" :: Text), "text" .= contentText]]]
        ]
  sendBSL env (encode resp)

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
  , ("get_neighbors", "Get the neighbors of a node (ascending id order). Returns {node_id, neighbors, returned, truncated, omitted}. Bounded per call: maxRequestNodes (default 5000, graphos.yaml mcp.maxRequestNodes) caps nodes, requestTimeoutMs (default 30000, mcp.requestTimeout) caps wall-clock time; both may only be lowered. A capped result sets truncated=true with an omitted count; a timed-out call returns {truncated: true, timed_out: true, partial} instead of an error.", [("node_id", "Node ID", True), ("maxRequestNodes", "Lower the per-call node cap (default and ceiling: 5000, graphos.yaml mcp.maxRequestNodes)", False), ("requestTimeoutMs", "Lower the per-call timeout in ms (default and ceiling: 30000, graphos.yaml mcp.requestTimeout)", False)])
  , ("get_community", "Get community membership for a node. Returns {community_id, members (full count), member_ids, truncated, omitted, is_bridge}; member_ids lists 20 members unless maxRequestNodes asks for more (up to the server ceiling). Bounded per call: maxRequestNodes (default 5000, graphos.yaml mcp.maxRequestNodes) caps nodes, requestTimeoutMs (default 30000, mcp.requestTimeout) caps wall-clock time; both may only be lowered. A capped result sets truncated=true with an omitted count; a timed-out call returns {truncated: true, timed_out: true, partial} instead of an error.", [("node_id", "Node ID", True), ("maxRequestNodes", "Lower the per-call node cap (default and ceiling: 5000, graphos.yaml mcp.maxRequestNodes)", False), ("requestTimeoutMs", "Lower the per-call timeout in ms (default and ceiling: 30000, graphos.yaml mcp.requestTimeout)", False)])
  , ("god_nodes", "Get highest-degree nodes in the graph (top_n capped at maxRequestNodes)", [("top_n", "Number of nodes", False)])
  , ("graph_stats", "Get graph statistics (nodes, edges, avg degree)", [])
  , ("shortest_path", "Find shortest path between two nodes", [("from", "Source concept", True), ("to", "Target concept", True)])
  , ("bridge_nodes", "Find articulation points (bridge nodes) whose removal disconnects the graph", [])
  , ("select_context", "Select relevant context from the graph for an LLM query. Returns compact markdown with key nodes, edges, communities, and bridge nodes, capped to the requested budget. Set include_history=true to include past conversation history. Set verbose=true for per-node metadata. Set edges=semantic (default) to drop AMBIGUOUS/trivia edges; edges=all preserves everything. Set max_hint_community_size to hide mega-communities (default 50). Candidate expansion is capped: truncated=true and expansion_omitted report a cut. Bounded per call: maxRequestNodes (default 5000, graphos.yaml mcp.maxRequestNodes) caps nodes, requestTimeoutMs (default 30000, mcp.requestTimeout) caps wall-clock time; both may only be lowered. A capped result sets truncated=true with an omitted count; a timed-out call returns {truncated: true, timed_out: true, partial} instead of an error.", [("question", "The query to select context for", True), ("budget", "Token budget (default: 3000)", False), ("include_history", "Include chat history in context (default: false)", False), ("verbose", "Include per-node metadata (default: false)", False), ("edges", "semantic or all", False), ("max_hint_community_size", "Max community size to suggest (default: 50)", False), ("maxRequestNodes", "Lower the per-call node cap (default and ceiling: 5000, graphos.yaml mcp.maxRequestNodes)", False), ("requestTimeoutMs", "Lower the per-call timeout in ms (default and ceiling: 30000, graphos.yaml mcp.requestTimeout)", False)])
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

-- | An integer argument, as a JSON number or a numeric string (tool schemas
-- declare every parameter as a string). Out-of-range or non-integral values
-- are ignored: rounding a number like @1e1000000000@ would allocate without
-- bound.
intArgMaybe :: KM.KeyMap Value -> Text -> Maybe Int
intArgMaybe args key = case KM.lookup (Key.fromText key) args of
  Just v@(Number _) -> parseMaybe parseJSON v
  Just (String s) | T.length s <= 20 -> readMaybe (T.unpack (T.strip s))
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