{-# LANGUAGE ScopedTypeVariables #-}
-- | MCP (Model Context Protocol) server for graph access
-- Implements JSON-RPC over stdio (line-delimited).
-- Exposes tools: query_graph, cypher_query, cypher_mutate, get_node, get_neighbors,
--   get_community, god_nodes, graph_stats, shortest_path, bridge_nodes,
--   select_context, add_conversation, conversation_history, search_semantic
module Graphos.Infrastructure.Server.MCP
  ( allTools
  , startMCPServerFromFile
  , startMCPServerFromFileIn
  , startMCPServerFromFileOn
  , startMCPServerFromFileWith
  , defaultMCPMemoryDir
  , mcpMemoryDir
    -- * Startup with conversation restore (mcp-conversation-persistence)
  , openMcpServerFromFile
  , RestoreReport(..)
  , restoreReportLines
  , serveMcpServer
  , defaultMCPServerInfo
  -- * Handlers (exported for testing)
  , handleQueryGraph
  , handleSelectContext
  , handleCypherQuery
  , handleCypherMutate
  , handleSelectContextWith
  , handleSelectContextAt
  , handleGetNeighbors
  , handleGetCommunity
  , McpState(..)
  , mcpGraph
  , emptyMcpState
    -- * Live server state (mcp-mutable-graph-state)
  , McpServer
  , newMcpServer
  , newSessionServer
  , withTemporal
  , withHistoryBoost
    -- * Hybrid node search (semantic-node-search)
  , SemanticSearchSetup(..)
  , defaultSemanticSearchSetup
  , withSemanticSearch
    -- * Conversation summaries (conversation-summarization)
  , SummarizationSetup(..)
  , defaultSummarizationSetup
  , withSummarization
  , readMcpState
  , readSentContext
  , callTool
    -- * Runtime communities and background re-cluster (mcp-graph-mutation-tools)
  , ReclusterSetup(..)
  , defaultReclusterSetup
  , reclusterSetupFromConfig
  , withReclustering
  , awaitRecluster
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

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVar, readTVarIO, writeTVar, modifyTVar', retry)
import Control.Monad (void, when)
import Control.DeepSeq (NFData, force)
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
import Data.Maybe (fromMaybe, catMaybes)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Vector (toList)
import System.FilePath ((</>))
import System.IO (Handle, hFlush, hPutStrLn, hSetBinaryMode, stdin, stdout, stderr)
import Data.Time (getCurrentTime, formatTime, defaultTimeLocale)
 
import Graphos.Domain.Config (defaultOutputDirName, MCPConfig(..), defaultMCPConfig
                             , TemporalConfig, defaultTemporalConfig
                             , HistoryBoostConfig, defaultHistoryBoostConfig
                             , SemanticSearchConfig(..), defaultSemanticSearchConfig
                             , SummarizationConfig(..), defaultSummarizationConfig, summarizationEnabled)
import Graphos.Domain.Config.Clustering (ClusteringConfig, defaultClusteringConfig)
import Graphos.Domain.Types
import Graphos.Domain.Graph (Graph, gNodes, gEdges, godNodes, degree)
import Graphos.Domain.Graph.Bounded (Capped(..), cappedTruncated, boundedNeighbors, boundedCommunityMembers)
import Graphos.Domain.Analysis (analyze)
import Graphos.Domain.Context (QueryComplexity(..), ConversationNode(..), budgetForComplexity, SelectedContext(..)
                               , chatCommunityId)
import Graphos.UseCase.LiveGraph (LiveGraph(..), mkLiveGraph, refreshDerived, addConversationLive, isStructuralMutation
                                 , restoreConversations, RestoreSummary(..), discussedBoost, applyPartition)
import Graphos.UseCase.Cluster (reclusterGraph)
import Graphos.UseCase.Query (queryGraphWithIndexScoredScoped, pathQueryWithIndexCached, QueryResponse(..))
import Graphos.UseCase.Query.Budget (BudgetCtl(..), defaultBudgetCtl, boundedNodes, boundedEdges, nodeJsonBytes, capLabel)
import Graphos.UseCase.Load (loadGraphFromFile, LoadResult(..))
import Graphos.UseCase.SelectContext
  ( Recency(..), SelectionContext, prepareSelection, selectContextClassifiedWith
  , DiscussedBoost, noDiscussedBoost, selectionGraph, selectionNodeCommunity )
import Graphos.UseCase.DifferentialContext (SentContext, emptySent, recordSent, pruneSent, Differential(..)
                                          , differentialContext)
import Graphos.UseCase.FormatContext (formatContextForLLMRendered, Rendered(..), differentialReferenceLine
                                      , formatContextWithReference
                                      , countContextTokens
                                      , EdgeMode(..), filterAndRankEdges
                                      , formatExpansionHintsBudgeted)
import Graphos.UseCase.Conversation (queryConversationsFromCommunity, summarizeConversation, withOverlaySummaries
                                    , conversationsForNode, matchConversationScore
                                    , SummarySource, summarySourceName, chooseSummary, summaryProviderWanted
                                    , summaryPrompt, cleanProviderSummary)
import Graphos.UseCase.Port.LLMPort (LLMPort(..))
import Graphos.UseCase.SemanticSearch
  ( SearchMode(..), parseSearchMode, searchModeName, fallbackReasonName, QueryEmbedding(..)
  , needsQueryEmbedding, queryEmbeddingInput, semanticSearch, SearchHit(..), SearchResult(..) )
import qualified Data.Text.Short as TS
import Graphos.Domain.Graph.Index (GraphIndex, buildIndex)
import Graphos.Domain.Graph.Analysis (CachedFGL, toCachedFGL)
import Graphos.Domain.Query.Cypher.Parser (parseStatement)
import Graphos.Domain.Query.Cypher.AST (CypherStatement(..), CypherQuery(..), ReturnClause(..))
import Graphos.Domain.Query.Cypher.Eval (evaluate, evaluateStatement, CypherResult(..), MutationResult(..), MutationSummary(..))
import Graphos.Infrastructure.FileSystem.Conversation (saveNewConversation, loadConversationsFromDir
                                                      , LoadedConversations(..))
import Graphos.Infrastructure.Export.PersistMutation (persistMutatedGraphWith, LiveCommunities(..))


-- | The default MCP conversation-memory directory: the legacy project-root
-- output name. Used only by the fallback entry points without an effective
-- output directory ('startMCPServerFromFile', 'startMCPServerFromFileOn');
-- @graphos --mcp@ passes 'mcpMemoryDir' of its effective
-- output directory (mcp-conversation-persistence D3).
defaultMCPMemoryDir :: FilePath
defaultMCPMemoryDir = mcpMemoryDir defaultOutputDirName

-- | The conversation-memory directory of an output directory:
-- @<outDir>/memory@. Startup restore, @add_conversation@ and
-- @conversation_history@ all use this one directory.
mcpMemoryDir :: FilePath -> FilePath
mcpMemoryDir outDir = outDir </> "memory"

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
startMCPServerFromFileOn =
  startMCPServerFromFileWith defaultMCPConfig defaultClusteringConfig defaultTemporalConfig
                             defaultHistoryBoostConfig defaultSemanticSearchSetup defaultSummarizationSetup
                             defaultMCPMemoryDir

-- | 'startMCPServerFromFileOn' under the graphos.yaml @mcp:@ request limits
-- and re-cluster threshold, the project's @clustering:@ configuration (used
-- by the background re-cluster), @temporal:@ recency weighting and @history_boost:@ discussed-node boost of
-- @select_context@, and the @search_semantic@ setup (@semantic_search:@
-- weights, @embedding:@ config and the port that embeds queries), with the
-- conversation memory in @memDir@ (@graphos --mcp@ passes the effective
-- output directory's 'mcpMemoryDir') and @add_conversation@ summaries from
-- the given summarisation setup (@summarization:@, conversation-summarization).
startMCPServerFromFileWith :: MCPConfig -> ClusteringConfig -> TemporalConfig -> HistoryBoostConfig
                           -> SemanticSearchSetup -> SummarizationSetup -> FilePath -> Handle -> FilePath -> IO ()
startMCPServerFromFileWith mcpCfg clustering temporal hboost semantic summarization memDir out =
  startFromFile (mcpLimitsFromConfig mcpCfg) (reclusterSetupFromConfig mcpCfg clustering)
                temporal hboost semantic summarization out memDir

-- | Start an MCP server from a graph file with an explicit conversation-memory
-- directory (multi-source-graphs 2.2): callers resolve the effective output
-- directory and pass @<outDir>/memory@ so a configured @output:@ relocates the
-- conversations with the rest of the artifacts.
startMCPServerFromFileIn :: FilePath -> FilePath -> IO ()
startMCPServerFromFileIn =
  startFromFile defaultMcpLimits defaultReclusterSetup defaultTemporalConfig defaultHistoryBoostConfig
                defaultSemanticSearchSetup defaultSummarizationSetup stdout

startFromFile :: McpLimits -> ReclusterSetup -> TemporalConfig -> HistoryBoostConfig -> SemanticSearchSetup
              -> SummarizationSetup -> Handle -> FilePath -> FilePath -> IO ()
startFromFile limits recluster temporal hboost semantic summarization out memDir path = do
  opened <- openMcpServerFromFile limits temporal hboost semantic memDir path
  case opened of
    Left err -> hPutStrLn stderr $ "Error loading graph: " ++ T.unpack err
    Right (srv, report) -> do
      mapM_ (hPutStrLn stderr . T.unpack) (restoreReportLines report)
      serveMcpServer (withReclustering recluster (withSummarization summarization srv)) stdin out

-- | What startup restored from the memory directory.
data RestoreReport = RestoreReport
  { rrMemoryDir    :: FilePath
  , rrRestored     :: Int                  -- ^ Conversations now in the live state
  , rrDroppedEdges :: Int                  -- ^ References to node ids absent from the graph
  , rrRemappedLinks :: Int                 -- ^ Old-scheme references remapped to current ids (#362)
  , rrUnresolvedLegacyLinks :: Int         -- ^ Old-scheme references with no single current match
  , rrRejected     :: [(FilePath, Text)]   -- ^ Files skipped, with the reason
  } deriving (Eq, Show)

-- | The stderr lines of a restore: one summary line, a line on the links
-- saved under the 16-bit id scheme when there were any (#362), then one line
-- per skipped file.
restoreReportLines :: RestoreReport -> [Text]
restoreReportLines r =
  ( "[graphos] restored " <> showT (rrRestored r) <> " conversation(s) from "
      <> T.pack (rrMemoryDir r) <> "; dropped " <> showT (rrDroppedEdges r)
      <> " conversation edge(s) to unknown nodes; rejected "
      <> showT (length (rrRejected r)) <> " file(s)" )
  : [ "[graphos] " <> showT (rrRemappedLinks r)
        <> " conversation link(s) remapped to the new id scheme, "
        <> showT (rrUnresolvedLegacyLinks r) <> " unresolved"
    | rrRemappedLinks r + rrUnresolvedLegacyLinks r > 0 ]
  ++ [ "[graphos] skipped conversation file " <> T.pack f <> ": " <> why
    | (f, why) <- rrRejected r ]
  where showT = T.pack . show

-- | Load a graph file and restore the conversations of @memDir@ into the
-- live state (mcp-conversation-persistence): every conversation saved by an
-- earlier session becomes a community 0 conversation node with its one-way
-- edges, before the first request. Edges to node ids absent from the graph
-- are dropped and counted; unreadable files are skipped and named. The
-- server applies the given recency weighting and discussed-node boost
-- (graphos.yaml @temporal:@ and @history_boost:@) to @select_context@ and
-- the given setup to @search_semantic@.
openMcpServerFromFile :: McpLimits -> TemporalConfig -> HistoryBoostConfig -> SemanticSearchSetup
                      -> FilePath -> FilePath -> IO (Either Text (McpServer, RestoreReport))
openMcpServerFromFile limits temporal hboost semantic memDir path = do
  result <- loadGraphFromFile path
  case result of
    Left err -> pure (Left err)
    Right loaded -> do
      let g = lrGraph loaded
          commMap = lrCommunities loaded
          cohesion = lrCohesion loaded
          live0 = mkLiveGraph g (lrIndex loaded) (lrCachedFGL loaded) commMap
                              (lrCommunityLabels loaded) cohesion (analyze g commMap cohesion)
      stored <- loadConversationsFromDir memDir
      let (live, summary) = restoreConversations (lcConversations stored) live0
      srv <- withSemanticSearch semantic . withHistoryBoost hboost . withTemporal temporal
               <$> newMcpServer limits memDir (McpState loaded (Just path) live)
      pure (Right (srv, RestoreReport
        { rrMemoryDir = memDir
        , rrRestored = rsRestored summary
        , rrDroppedEdges = rsDroppedEdges summary
        , rrRemappedLinks = rsRemappedLinks summary
        , rrUnresolvedLegacyLinks = rsUnresolvedLegacyLinks summary
        , rrRejected = lcRejected stored }))

-- | Run the request loop of a server over the given handles until end of input.
serveMcpServer :: McpServer -> Handle -> Handle -> IO ()
serveMcpServer srv inH outH = serve (ServerEnv srv inH outH)

-- | An empty LoadResult wrapping the given warm graph state, for callers
-- that did not load from a file (persistence unavailable).
emptyLoadResult :: Graph -> GraphIndex -> CachedFGL -> LoadResult
emptyLoadResult g idx cfg = LoadResult
  g idx cfg Map.empty Map.empty [] Map.empty Nothing [] 0 0 0 0 Nothing

-- | Live MCP server state: the original LoadResult (for persistence
-- carry-over), the source path, and the live graph state — the (possibly
-- mutated) code graph, every structure derived from it and the session's
-- conversations, always consistent with each other (mcp-mutable-graph-state).
data McpState = McpState
  { mcpLoadResult :: LoadResult
  , mcpGraphPath  :: Maybe FilePath
  , mcpLive       :: LiveGraph
  }

-- | The live code graph of a state.
mcpGraph :: McpState -> Graph
mcpGraph = lgGraph . mcpLive

-- | A test-friendly McpState for the given graph: no communities, an
-- empty LoadResult (persistence unavailable).
emptyMcpState :: Graph -> McpState
emptyMcpState g = McpState (emptyLoadResult g idx cfg) Nothing (liveFromGraph g Map.empty)
  where
    idx = buildIndex g Map.empty
    cfg = toCachedFGL g

-- | A live state whose index, traversal cache and analysis are computed from
-- the graph and community map.
liveFromGraph :: Graph -> CommunityMap -> LiveGraph
liveFromGraph g commMap =
  mkLiveGraph g (buildIndex g commMap) (toCachedFGL g) commMap Map.empty Map.empty
              (analyze g commMap Map.empty)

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

-- | The live server (mcp-mutable-graph-state D1): one immutable 'McpState'
-- behind one 'TVar', replaced whole by a mutating call. Readers take one
-- snapshot per request and never wait for a writer; writers are serialized by
-- the write lock and build the next state, fully evaluated, outside any STM
-- transaction, so a reader sees the state before a mutation or the state
-- after it, never a mix.
data McpServer = McpServer
  { msState     :: TVar McpState
  , msWriteLock :: MVar ()
  , msMemDir    :: FilePath
  , msLimits    :: McpLimits
  , msTemporal  :: TemporalConfig  -- ^ Recency weighting of select_context (temporal-context-scoring)
  , msHistoryBoost :: HistoryBoostConfig
    -- ^ Discussed-node boost of history-aware select_context (conversation-reverse-index)
  , msSemantic  :: SemanticSearchSetup  -- ^ search_semantic weights and query embedder (semantic-node-search)
  , msSummarization :: SummarizationSetup
    -- ^ Provider of add_conversation summaries (conversation-summarization)
  , msSent      :: TVar SentContext
    -- ^ What select_context already returned in this session, the value of
    -- every node and edge included (differential-context-selection). One
    -- stdio server serves one client, so the server is the session.
  , msRecluster :: ReclusterSetup       -- ^ Background re-cluster policy (mcp-graph-mutation-tools)
  , msReclusterCount   :: TVar Int
    -- ^ Structural mutations since the last published re-cluster
  , msReclusterRunning :: TVar Bool
    -- ^ Whether the (single) re-cluster worker is running
  }

-- | When and how the server re-clusters the code graph after runtime
-- mutations (mcp-graph-mutation-tools D4).
data ReclusterSetup = ReclusterSetup
  { rsAfter   :: Int
    -- ^ Structural mutations that trigger a re-cluster (@mcp.recluster_after@);
    -- 0 or less disables it
  , rsCluster :: Graph -> IO (CommunityMap, CohesionMap)
    -- ^ The clusterer, run on a snapshot of the code graph in the worker thread
  }

-- | Every 50 structural mutations, with the default clustering configuration.
defaultReclusterSetup :: ReclusterSetup
defaultReclusterSetup = reclusterSetupFromConfig defaultMCPConfig defaultClusteringConfig

-- | The threshold of the @mcp:@ section and the project's clustering
-- configuration ('reclusterGraph').
reclusterSetupFromConfig :: MCPConfig -> ClusteringConfig -> ReclusterSetup
reclusterSetupFromConfig mcpCfg cc = ReclusterSetup
  { rsAfter = mcReclusterAfter mcpCfg
  , rsCluster = pure . reclusterGraph cc }

-- | Set the re-cluster policy of a server.
withReclustering :: ReclusterSetup -> McpServer -> McpServer
withReclustering r srv = srv { msRecluster = r }

-- | Wait until no re-cluster is running (tests; a re-cluster that keeps
-- being invalidated by mutations keeps this waiting).
awaitRecluster :: McpServer -> IO ()
awaitRecluster srv = atomically $ do
  running <- readTVar (msReclusterRunning srv)
  when running retry

-- | What @search_semantic@ needs beyond the graph (semantic-node-search D4):
-- the @semantic_search:@ section (weights, @embed_queries@), the embedding
-- configuration the sidecar was built with (model, endpoint, @queryPrefix@)
-- and the port that embeds the query. Without a port, or with
-- @embed_queries: false@, searches that need embeddings fall back to text
-- with @fallback_reason = "embeddings_disabled"@ and send nothing.
data SemanticSearchSetup = SemanticSearchSetup
  { sssConfig    :: SemanticSearchConfig
  , sssEmbedding :: EmbeddingConfig
  , sssPort      :: Maybe LLMPort
  }

-- | Default weights, default embedding config, no query embedder.
defaultSemanticSearchSetup :: SemanticSearchSetup
defaultSemanticSearchSetup =
  SemanticSearchSetup defaultSemanticSearchConfig defaultEmbeddingConfig Nothing

-- | Set what @search_semantic@ ranks and embeds with.
withSemanticSearch :: SemanticSearchSetup -> McpServer -> McpServer
withSemanticSearch s srv = srv { msSemantic = s }

-- | What @add_conversation@ summarises with (conversation-summarization):
-- the @summarization:@ section and the port that calls the provider. The
-- provider is asked only when the section names one (not @none@) and a
-- port is set; otherwise no answer text leaves the process.
data SummarizationSetup = SummarizationSetup
  { smsConfig :: SummarizationConfig
  , smsPort   :: Maybe LLMPort
  }

-- | @provider: none@, no port: summaries are the answer excerpt or the question.
defaultSummarizationSetup :: SummarizationSetup
defaultSummarizationSetup = SummarizationSetup defaultSummarizationConfig Nothing

-- | Set what @add_conversation@ summarises with.
withSummarization :: SummarizationSetup -> McpServer -> McpServer
withSummarization s srv = srv { msSummarization = s }

-- | A server over an initial state. The derived structures (node →
-- community map, bridge set, analysis) are forced here, before the first
-- request, never inside a request deadline (mcp-request-resilience).
newMcpServer :: McpLimits -> FilePath -> McpState -> IO McpServer
newMcpServer limits memDir st = do
  live <- forceLive (mcpLive st)
  stVar <- newTVarIO st { mcpLive = live }
  lock <- newMVar ()
  sent <- newTVarIO emptySent
  count <- newTVarIO 0
  running <- newTVarIO False
  pure McpServer { msState = stVar, msWriteLock = lock, msMemDir = memDir, msLimits = limits
                   , msTemporal = defaultTemporalConfig, msHistoryBoost = defaultHistoryBoostConfig
                   , msSemantic = defaultSemanticSearchSetup, msSent = sent
                   , msSummarization = defaultSummarizationSetup
                   , msRecluster = defaultReclusterSetup
                   , msReclusterCount = count, msReclusterRunning = running }

-- | Set the recency weighting @select_context@ applies (graphos.yaml @temporal:@).
withTemporal :: TemporalConfig -> McpServer -> McpServer
withTemporal t srv = srv { msTemporal = t }

-- | Set the discussed-node boost history-aware @select_context@ applies
-- (graphos.yaml @history_boost:@). 'newMcpServer' and 'newSessionServer'
-- start with 'defaultHistoryBoostConfig'; library callers building a server
-- that way set the configured boost with this, as with 'withTemporal'.
withHistoryBoost :: HistoryBoostConfig -> McpServer -> McpServer
withHistoryBoost h srv = srv { msHistoryBoost = h }

-- | An in-process server over a graph and its communities, the
-- conversation memory in @memDir@ (tests drive it with 'callTool').
newSessionServer :: McpLimits -> FilePath -> Graph -> CommunityMap -> IO McpServer
newSessionServer limits memDir g commMap =
  newMcpServer limits memDir ((emptyMcpState g) { mcpLive = liveFromGraph g commMap })

-- | The current state (one snapshot).
readMcpState :: McpServer -> IO McpState
readMcpState = readTVarIO . msState

-- | What @select_context@ already returned in this session
-- (differential-context-selection).
readSentContext :: McpServer -> IO SentContext
readSentContext = readTVarIO . msSent

-- | Evaluate a live state before it is published: every field to weak head
-- normal form (the record is strict) and the analysis, communities, node →
-- community map and bridge set in full.
forceLive :: LiveGraph -> IO LiveGraph
forceLive lg = do
  lg' <- E.evaluate lg
  _ <- E.evaluate (force (lgAnalysis lg', lgCommunities lg', lgNodeComm lg', lgBridges lg'))
  pure lg'

-- | Run a writer under the server-wide write lock.
withWriteLock :: McpServer -> IO a -> IO a
withWriteLock srv act = withMVar (msWriteLock srv) (const act)

-- | Publish a new state in one atomic replacement. In the same transaction
-- the session's sent record forgets every node and edge the new state no
-- longer holds with the value that was sent (differential-context-selection
-- D4): whatever path mutated the graph, a deleted, changed or re-created
-- node is never reported as already known.
publishState :: McpServer -> McpState -> IO ()
publishState srv st = atomically $ do
  writeTVar (msState srv) st
  modifyTVar' (msSent srv) (pruneSent (lgHistory (mcpLive st)))

-- | Everything the request loop needs.
data ServerEnv = ServerEnv
  { seServer :: McpServer
  , seIn     :: Handle
  , seOut    :: Handle
  }

seLimits :: ServerEnv -> McpLimits
seLimits = msLimits . seServer

-- | Run the request loop over arbitrary handles until end of input (tests
-- drive it with files). The conversation memory lives in @memDir@.
runMCPSession :: McpLimits -> FilePath -> Graph -> CommunityMap -> Handle -> Handle -> IO ()
runMCPSession limits memDir g commMap inH outH = do
  srv <- newSessionServer limits memDir g commMap
  serve (ServerEnv srv inH outH)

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
runToolBounded :: NFData a => Maybe Int -> ((Value -> IO ()) -> IO a) -> IO (ToolOutcome a)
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
handleToolCall env reqId params =
  case (KM.lookup "name" params, KM.lookup "arguments" params) of
    (Just (String toolName), mArgs)
      | Just args <- argsOf mArgs -> do
          outcome <- callTool (seServer env) toolName args
          case outcome of
            ToolDone (Right content) -> sendToolResult env reqId content
            ToolDone (Left err)      -> sendError env (-32602) err (Just reqId)
            ToolFailed msg           -> sendError env (-32603)
                                          ("Internal error in " <> toolName <> ": " <> T.take 500 msg)
                                          (Just reqId)
            ToolTimedOut harvested   -> sendToolResult env reqId $ object $
              [ "truncated" .= True
              , "timed_out" .= True
              , "timeout_ms" .= fmap (`div` 1000) (toolDeadline (seLimits env) toolName args)
              , "omitted"   .= Null
              , "partial"   .= harvested
              ] ++ [ "applied" .= False | toolName == "cypher_mutate" ]
      | otherwise -> sendError env (-32602) "Invalid params: arguments must be an object" (Just reqId)
    _ -> sendError env (-32602) "Invalid params: missing tool name" (Just reqId)
  where
    argsOf Nothing           = Just KM.empty
    argsOf (Just Null)       = Just KM.empty
    argsOf (Just (Object o)) = Just o
    argsOf _                 = Nothing

-- | The deadline of one call. add_conversation is never interrupted: a
-- timeout could leave the memory directory partially written. Its only
-- slow step, the optional summarisation request, is bounded on its own
-- (see 'summarizeConversationFor'). cypher_mutate
-- runs its pure evaluation under the deadline and applies the result
-- (state rebuild, optional persist) outside it.
toolDeadline :: McpLimits -> Text -> KM.KeyMap Value -> Maybe Int
toolDeadline limits toolName args
  | toolName == "add_conversation" = Nothing
  | otherwise = requestTimeout limits args

-- | Run one tool call against the live state. A read-only tool reads one
-- state snapshot and runs under the call deadline. @cypher_mutate@ and
-- @add_conversation@ take the write lock, compute the next state from the
-- current one and publish it whole (mcp-mutable-graph-state).
callTool :: McpServer -> Text -> KM.KeyMap Value -> IO (ToolOutcome (Either Text Value))
callTool srv toolName args =
  case toolName of
    "cypher_mutate" -> withWriteLock srv $ do
      st <- readMcpState srv
      let live = mcpLive st
      planned <- runToolBounded deadline $ \_ ->
        pure (planCypherMutate cap (lgGraph live) (lgIndex live) args)
      case planned of
        ToolDone (Right plan) ->
          runToolBounded Nothing $ \_ -> commitCypherMutate srv st (boolArg args "persist") plan
        ToolDone (Left err) -> pure (ToolDone (Left err))
        ToolFailed msg      -> pure (ToolFailed msg)
        ToolTimedOut p      -> pure (ToolTimedOut p)
    "add_conversation" ->
      runToolBounded Nothing $ \_ -> handleAddConversation srv (requestTimeout limits args) args
    "select_context" -> selectContextCall srv deadline cap args
    _ -> do
      live <- mcpLive <$> readMcpState srv
      runToolBounded deadline $ \publish ->
        if toolName == "search_semantic"
          then handleSearchSemantic cap publish (msSemantic srv) live args
          else readTool cap live toolName args
  where
    limits = msLimits srv
    cap = requestNodeCap limits args
    deadline = toolDeadline limits toolName args

-- | The read-only tools, over one state snapshot. Code-structure tools read
-- the code graph; history-aware reads (@select_context include_history=true@,
-- @conversation_history@) read the history view, code graph plus the
-- conversations restored at startup and recorded this session.
readTool :: Int -> LiveGraph -> Text -> KM.KeyMap Value -> IO (Either Text Value)
readTool cap live toolName args =
  case toolName of
    "query_graph"          -> handleQueryGraphWith cap g idx cfg args
    "cypher_query"         -> handleCypherQueryWith cap g idx args
    "get_node"             -> handleGetNode g args
    "get_neighbors"        -> handleGetNeighbors cap g args
    "get_community"        -> handleGetCommunity cap (lgNodeComm live) (lgBridges live) commMap args
    "god_nodes"            -> handleGodNodes cap g args
    "graph_stats"          -> handleGraphStats g args
    "shortest_path"        -> handleShortestPath g idx cfg args
    "bridge_nodes"         -> handleBridgeNodes (lgAnalysis live)
    "conversation_history" -> pure (handleConversationHistory cap live args)
    _ -> pure (Left ("Unknown tool: " <> toolName))
  where
    g = lgGraph live
    idx = lgIndex live
    cfg = lgCachedFGL live
    commMap = lgCommunities live

-- | @select_context@ in the session (differential-context-selection).
-- @reset=true@ first clears what the session was sent. The selection reads
-- one state snapshot under the call deadline, exactly as a read-only tool;
-- with @differential=true@ it then leaves out what the session already
-- holds. Only a call that completes records what it rendered: a failed or
-- timed-out call sent no context. Recording keeps only the nodes and edges
-- whose value the current state still holds, so a mutation published while
-- the call ran is never masked.
--
-- History-aware reads see the conversations (the history view); one clock
-- read per call weights them by recency (temporal-context-scoring). Undated
-- code nodes keep factor 1.0. The prepared selection context of the live
-- state is built once per state change and shared by every call
-- (context-selection-performance). History-aware calls also boost the code
-- nodes past conversations discussed (conversation-reverse-index).
selectContextCall :: McpServer -> Maybe Int -> Int -> KM.KeyMap Value -> IO (ToolOutcome (Either Text Value))
selectContextCall srv deadline cap args = do
  when (boolArg args "reset") $ atomically (writeTVar (msSent srv) emptySent)
  live <- mcpLive <$> readMcpState srv
  known <- readTVarIO (msSent srv)
  now <- getCurrentTime
  let withHistory = fromMaybe False (boolArgMaybe args "include_history")
      (sctx, boost)
        | withHistory = (lgHistorySelection live, discussedBoost (msHistoryBoost srv) live)
        | otherwise   = (lgSelection live, noDiscussedBoost)
      mKnown = if boolArg args "differential" then Just known else Nothing
  outcome <- runToolBounded deadline $ \publish ->
    selectContextSession mKnown boost (RecencyAt (msTemporal srv) now) cap publish sctx args
  case outcome of
    ToolDone (Right (v, nodes, edges)) -> do
      atomically $ do
        cur <- readTVar (msState srv)
        modifyTVar' (msSent srv) (recordSent (lgHistory (mcpLive cur)) nodes edges)
      pure (ToolDone (Right v))
    ToolDone (Left err) -> pure (ToolDone (Left err))
    ToolFailed msg      -> pure (ToolFailed msg)
    ToolTimedOut p      -> pure (ToolTimedOut p)

-- ───────────────────────────────────────────────
-- Tool handlers
-- ───────────────────────────────────────────────

handleQueryGraph :: Graph -> GraphIndex -> KM.KeyMap Value -> IO (Either Text Value)
handleQueryGraph g idx = handleQueryGraphWith (mlMaxRequestNodes defaultMcpLimits) g idx (toCachedFGL g)

-- | 'handleQueryGraph' returning at most @cap@ nodes (an explicit
-- @max_nodes@ may lower it; @0@ or absent means the cap) and reusing a warm
-- FGL instead of converting the graph per call.
handleQueryGraphWith :: Int -> Graph -> GraphIndex -> CachedFGL -> KM.KeyMap Value -> IO (Either Text Value)
handleQueryGraphWith cap g idx cfg args = do
  let question = textArg args "question"
      mode = fromMaybe "bfs" (textArgMaybe args "mode")
      budget = fromMaybe 2000 (intArgMaybe args "budget")
      mScope = textArgMaybe args "path"
  if T.null question
    then pure (Left "Missing required argument: question")
    else do
      let ctl = defaultBudgetCtl { bcByteBudget = budget }
          resp = queryGraphWithIndexScoredScoped g idx cfg question mode budget mScope
          allNodes = qrespNodes resp
          allEdges = qrespEdges resp
          -- Apply an optional label-width cap, then a node-count cap, then the
          -- serialized byte budget. Nodes are already score-ranked, so the byte
          -- counter keeps the most relevant nodes first.
          labelled = case intArgMaybe args "max_label_chars" of
                       Just w -> map (capLabel (ctl { bcMaxLabelChars = w })) allNodes
                       Nothing -> allNodes
          capped = case intArgMaybe args "max_nodes" of
                     Just n | n > 0 -> take (min n cap) labelled
                     _              -> take cap labelled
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
handleCypherQuery = handleCypherQueryWith (mlMaxRequestNodes defaultMcpLimits)

-- | 'handleCypherQuery' with the row budget clamped to @cap@.
handleCypherQueryWith :: Int -> Graph -> GraphIndex -> KM.KeyMap Value -> IO (Either Text Value)
handleCypherQueryWith cap g idx args = do
  let query = textArg args "query"
      budget = rowBudget cap args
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

-- | Evaluate an openCypher statement against the live graph through the
-- server's write path, applying mutations in memory. With @persist@ set, the
-- mutated graph is written back to the loaded graph.json with a timestamped
-- backup.
handleCypherMutate :: McpServer -> KM.KeyMap Value -> IO (Either Text Value)
handleCypherMutate srv args = do
  outcome <- callTool srv "cypher_mutate" args
  pure $ case outcome of
    ToolDone r       -> r
    ToolFailed msg   -> Left msg
    ToolTimedOut _   -> Left "cypher_mutate timed out; nothing was applied"

-- | A planned mutation: the mutated graph, whether nodes or relationships
-- changed (not only properties), and the response fields.
type MutationPlan = (Graph, Bool, KM.KeyMap Value)

-- | The pure half of @cypher_mutate@: parse and evaluate the statement
-- against the live graph (row budget clamped to @cap@), returning the mutated
-- graph and the response fields. Safe to interrupt: nothing is applied yet.
planCypherMutate :: Int -> Graph -> GraphIndex -> KM.KeyMap Value -> Either Text MutationPlan
planCypherMutate cap g idx args =
  let query = textArg args "query"
  in if T.null query
       then Left "Missing required argument: query"
       else case parseStatement query of
         Left err -> Left ("Cypher parse error: " <> err)
         Right st' -> case evaluateStatement (rowBudget cap args) st' g idx of
           Left err -> Left ("Cypher error: " <> err)
           Right mr
             | Just nid <- communityWritten g (mrGraph mr) -> Left
                 ("Cypher error: the community property is assigned by the server and cannot be written (node "
                  <> nid <> "); nodes join a community from their relationships (mcp-graph-mutation-tools)")
             | otherwise -> Right
             ( mrGraph mr
             , isStructuralMutation (mrSummary mr)
             , KM.fromList
                 [ ("summary",   mutationSummaryJSON (mrSummary mr))
                 , ("columns",   toJSON (crColumns (mrResult mr)))
                 , ("rows",      toJSON (crRows (mrResult mr)))
                 , ("truncated", toJSON (crTruncated (mrResult mr)))
                 ] )

-- | The first node whose @community@ a mutation wrote: an existing node
-- whose 'nodeCommunityId' changed (@SET@ / @REMOVE n.community@), or a
-- created node that carries one (@CREATE (n {community: 3})@). The live
-- community map owns that property (mcp-graph-mutation-tools), so such a
-- statement is rejected rather than leaving the record and the map apart.
communityWritten :: Graph -> Graph -> Maybe Text
communityWritten g g' =
  case [ nid | (nid, n') <- Map.toList (gNodes g')
             , let before = nodeCommunityId <$> Map.lookup nid (gNodes g)
             , maybe (nodeCommunityId n' /= Nothing) (/= nodeCommunityId n') before ] of
    (nid : _) -> Just nid
    []        -> Nothing

-- | The effectful half of @cypher_mutate@, run under the write lock and
-- never under a deadline: rebuild every structure the mutation invalidates
-- (fully evaluated, so a failure leaves the state untouched), which places
-- every created node in a community (mcp-graph-mutation-tools); optionally
-- persist the mutated graph with the live communities, then publish the
-- new state in one replacement. A structural mutation counts towards the
-- background re-cluster. The response gains @assigned_communities@ (created
-- node → community) and @recluster_scheduled@.
commitCypherMutate :: McpServer -> McpState -> Bool -> MutationPlan -> IO (Either Text Value)
commitCypherMutate srv st persist (g', structural, fields) = do
  let live = mcpLive st
  live' <- forceLive (refreshDerived structural g' live)
  backupMsg <- case (persist, mcpGraphPath st) of
    (True, Just path) -> do
      res <- persistMutatedGraphWith path (mcpLoadResult st) (liveCommunities live') (lgGraph live')
      case res of
        Left err  -> pure (Just (T.unpack err))
        Right bak -> pure (Just bak)
    _ -> pure Nothing
  publishState srv st { mcpLive = live' }
  scheduled <- if structural then noteStructuralMutation srv else pure False
  let created = Map.keysSet (gNodes g') `Set.difference` Map.keysSet (gNodes (lgGraph live))
      assigned = Map.restrictKeys (lgNodeComm live') created
      fields' = KM.insert "assigned_communities"
                  (object [ Key.fromText n .= c | (n, c) <- Map.toList assigned ])
              $ KM.insert "recluster_scheduled" (toJSON scheduled) fields
  pure (Right (Object (maybe fields' (\b -> KM.insert "backup" (toJSON b) fields') backupMsg)))

-- | The community sections @persist=true@ writes: the live ones
-- (mcp-graph-mutation-tools D5).
liveCommunities :: LiveGraph -> LiveCommunities
liveCommunities lg = LiveCommunities
  { lcCommunities = lgCommunities lg, lcCohesion = lgCohesion lg
  , lcLabels = lgCommunityLabels lg, lcPartitionReplaced = lgReclusters lg > 0 }

-- | Count one structural mutation. Once the count reaches the threshold a
-- re-cluster is pending: start the worker unless it already runs (it then
-- re-runs by itself). Returns whether a re-cluster is pending.
noteStructuralMutation :: McpServer -> IO Bool
noteStructuralMutation srv
  | after <= 0 = pure False
  | otherwise = do
      (pending, start) <- atomically $ do
        n <- (+ 1) <$> readTVar (msReclusterCount srv)
        writeTVar (msReclusterCount srv) n
        running <- readTVar (msReclusterRunning srv)
        let pending = n >= after
            start = pending && not running
        when start (writeTVar (msReclusterRunning srv) True)
        pure (pending, start)
      when start (void (forkIO (reclusterWorker srv)))
      pure pending
  where
    after = rsAfter (msRecluster srv)

-- | The background re-cluster (mcp-graph-mutation-tools D4): cluster a
-- snapshot of the code graph outside every lock, then publish under the
-- write lock. When nothing changed since the snapshot the state prepared
-- outside the lock is published as is; otherwise the partition is applied
-- to the current state ('applyPartition': nodes deleted since drop out,
-- nodes created since are placed by the runtime rule), so a re-cluster
-- always publishes and a stream of mutations faster than one clustering
-- cannot starve it. The count restarts at the number of structural
-- mutations the snapshot missed; the worker runs again while it is at the
-- threshold. The decision to stop and the running flag are one
-- transaction, so a mutation never sees a worker about to stop. A failing
-- clusterer is reported on stderr and stops the worker; the next
-- structural mutation starts a new one.
reclusterWorker :: McpServer -> IO ()
reclusterWorker srv = do
  r <- try runOnce
  case r of
    Left (e :: SomeException) -> do
      hPutStrLn stderr ("[graphos] re-cluster failed: " ++ displayException e)
      atomically (writeTVar (msReclusterRunning srv) False)
    Right () -> do
      again <- atomically $ do
        n <- readTVar (msReclusterCount srv)
        if n >= rsAfter (msRecluster srv)
          then pure True
          else writeTVar (msReclusterRunning srv) False >> pure False
      when again (reclusterWorker srv)
  where
    runOnce = do
      snapshot <- mcpLive <$> readMcpState srv
      (comm, coh) <- rsCluster (msRecluster srv) (lgGraph snapshot) >>= E.evaluate . force
      candidate <- forceLive (applyPartition comm coh snapshot)
      withWriteLock srv $ do
        st <- readMcpState srv
        let cur = mcpLive st
        next <- if lgVersion cur == lgVersion snapshot
                  then pure candidate
                  else forceLive (applyPartition comm coh cur)
        publishState srv st { mcpLive = next }
        atomically (writeTVar (msReclusterCount srv)
                      (lgStructuralVersion cur - lgStructuralVersion snapshot))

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
-- The node → community map and the bridge set are built once per session
-- ('newServerEnv'), so the call costs O(log n + members listed).
handleGetCommunity :: Int -> Map.Map NodeId CommunityId -> Set.Set NodeId -> CommunityMap -> KM.KeyMap Value -> IO (Either Text Value)
handleGetCommunity cap nodeComm bridges commMap args = do
  let nid = textArg args "node_id"
      memberCap = case intArgMaybe args "maxRequestNodes" of
                    Just _  -> cap
                    Nothing -> min defaultCommunityPreview cap
  if T.null nid
    then pure (Left "Missing required argument: node_id")
    else case Map.lookup nid nodeComm of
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
                 , "is_bridge" .= Set.member nid bridges
                 ]))
             Nothing -> pure (Left ("Community not found: " <> T.pack (show cid)))

-- | Members listed by @get_community@ when the caller sets no cap.
defaultCommunityPreview :: Int
defaultCommunityPreview = 20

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

-- | Bridge nodes from the session's precomputed analysis (no per-call pass).
handleBridgeNodes :: Analysis -> IO (Either Text Value)
handleBridgeNodes analysis = do
  let bridgesWithCached = analysisArticulation analysis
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
handleSelectContextWith = handleSelectContextAt NoRecency

-- | 'handleSelectContextWith' with recency weighting (temporal-context-scoring):
-- dated nodes' relevance is multiplied by their recency boost at the
-- reference time carried by the 'Recency'. The request loop reads the clock
-- once per call and passes 'RecencyAt'.
handleSelectContextAt :: Recency -> Int -> (Value -> IO ()) -> Graph -> CommunityMap -> Analysis -> KM.KeyMap Value
                      -> IO (Either Text Value)
handleSelectContextAt recency cap publish g commMap analysis =
  handleSelectContextPrepared recency cap publish (prepareSelection g commMap analysis)

-- | 'handleSelectContextAt' over a prepared selection context
-- (context-selection-performance): the live server passes the context kept
-- in its state, so a call does no whole-graph preparation.
handleSelectContextPrepared :: Recency -> Int -> (Value -> IO ()) -> SelectionContext -> KM.KeyMap Value
                            -> IO (Either Text Value)
handleSelectContextPrepared = handleSelectContextBoosted noDiscussedBoost

-- | 'handleSelectContextPrepared' with the discussed-node boost of
-- history-aware selection (conversation-reverse-index); the boost applies
-- only when the call sets @include_history=true@.
handleSelectContextBoosted :: DiscussedBoost -> Recency -> Int -> (Value -> IO ()) -> SelectionContext
                           -> KM.KeyMap Value -> IO (Either Text Value)
handleSelectContextBoosted boost recency cap publish sctx args =
  fmap (\(v, _, _) -> v) <$> selectContextSession Nothing boost recency cap publish sctx args

-- | 'handleSelectContextBoosted' against what the session already holds
-- (differential-context-selection): with @Just known@ the selection is
-- reduced by 'differentialContext', the context starts with the
-- 'differentialReferenceLine' and the response adds @strategy@ and the
-- @omitted_known@ counts; with 'Nothing' the response is exactly the
-- non-differential one. Also returns the nodes and edges the context
-- rendered, which the session records as sent.
selectContextSession :: Maybe SentContext -> DiscussedBoost -> Recency -> Int -> (Value -> IO ()) -> SelectionContext
                     -> KM.KeyMap Value -> IO (Either Text (Value, [(NodeId, Node)], [Edge]))
selectContextSession mKnown boost recency cap publish sctx args = do
  let question = textArg args "question"
      budget = fromMaybe 3000 (intArgMaybe args "budget")
      includeHistory = fromMaybe False (boolArgMaybe args "include_history")
      verbose = fromMaybe False (boolArgMaybe args "verbose")
      edgesMode = fromMaybe Semantic (edgeModeArg args)
      maxHintCommSize = fromMaybe 50 (intArgMaybe args "max_hint_community_size")
  if T.null question
    then pure (Left "Missing required argument: question")
    else do
      let g = selectionGraph sctx
          -- Classification and selection share one pass over the labels
          (complexity, (normalCtx, expansionOmitted)) =
            selectContextClassifiedWith boost recency cap includeHistory sctx question
              (`budgetForComplexity` budget)
          nodeCommMap = selectionNodeCommunity sctx
          mDiff = fmap (\known -> differentialContext known nodeCommMap normalCtx) mKnown
          selectedCtx = maybe normalCtx dfContext mDiff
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
          -- A differential context starts with its reference line, whose
          -- tokens come out of the formatter's budget. The selection itself
          -- keeps the full budget (the result stays a subset of the normal
          -- selection).
          (formatted, _tokenEstimate, omittedCount, _, rendered) = case mDiff of
            Nothing -> formatContextForLLMRendered budget filteredCtx
            Just d -> formatContextWithReference budget
                        (differentialReferenceLine (length (dfOmitted d)) (Map.keys (dfOmittedByCommunity d)))
                        filteredCtx
          finalCtx = if edgesMode == Semantic
                     then filteredCtx
                     else selectedCtx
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
          diffResult = case mDiff of
            Nothing -> []
            Just d -> [ "strategy" .= scStrategy selectedCtx
                      , "omitted_known" .= length (dfOmitted d)
                      , "omitted_known_edges" .= dfOmittedEdges d
                      , "omitted_known_communities" .= Map.keys (dfOmittedByCommunity d)
                      ]
          fullResult = if verbose
                       then baseResult ++ diffResult ++ ["node_metadata" .= nodeMetadata]
                       else baseResult ++ diffResult
      pure (Right (object fullResult, rNodes rendered, rEdges rendered))

-- | Store a conversation exchange for persistent cross-session memory.
-- The summary is chosen first, outside the write lock
-- (conversation-summarization): the caller's @answer_summary@, else the
-- summarisation provider's summary of @question@ and @answer@, else the
-- answer excerpt, else the question ('chooseSummary'). Then, under the write
-- lock, the conversation file is written once with that summary, and the
-- conversation is added to the live state (overlay, reverse index, chat
-- community 0, history view and its prepared selection context) so later
-- requests of the session see it (mcp-mutable-graph-state D4). A failed
-- write leaves the state unchanged.
handleAddConversation :: McpServer -> Maybe Int -> KM.KeyMap Value -> IO (Either Text Value)
handleAddConversation srv reqTimeout args = do
  let question = textArg args "question"
      provided = textArg args "answer_summary"
      answer = textArg args "answer"
      sourceNodes = textListArg args "source_nodes"
  if T.null question
    then pure (Left "Missing required argument: question")
    else do
      (summary, source, fallbackWhy) <-
        summarizeConversationFor (msSummarization srv) reqTimeout question provided answer
      withWriteLock srv $ do
        now <- getCurrentTime
        st <- readMcpState srv
        let live = mcpLive st
            timestamp = T.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H%M%SZ" now)
            baseId = "conv_" <> T.replace ":" "" (T.replace "-" "" timestamp)
            -- Ids are second-resolution: a second conversation within the same
            -- second gets a suffix instead of overwriting the first. An id is
            -- taken when the live state holds it or its file exists; the file
            -- is claimed with an exclusive create, so another process sharing
            -- the memory directory cannot overwrite it either (design D5).
            chatMembers = Set.fromList (Map.findWithDefault [] chatCommunityId (lgCommunities live))
            takenLive c = Set.member c chatMembers || Map.member c (gNodes (lgHistory live))
            mkConv cid = ConversationNode
              { convId            = cid
              , convQuestion      = question
              , convSummary       = summary
              , convTimestamp     = timestamp
              , convRelevantNodes = sourceNodes
              , convTokensUsed    = 0
              }
        -- Save to memory directory (disk persistence), then publish
        conv <- saveNewConversation (msMemDir srv) takenLive baseId mkConv
        let convId' = convId conv
        live' <- forceLive (addConversationLive conv live)
        publishState srv st { mcpLive = live' }
        let inCommunity = convId' `elem` Map.findWithDefault [] chatCommunityId (lgCommunities live')
        pure (Right (object (
          [ "status" .= ("saved" :: Text)
          , "conversation_id" .= convId'
          , "question" .= question
          , "summary" .= summary
          , "summary_source" .= summarySourceName source
          , "linked_nodes" .= length sourceNodes
          , "in_chat_community" .= inCommunity
          ] ++ [ "summary_fallback_reason" .= why | Just why <- [fallbackWhy] ])))

-- | The summary of a new conversation, its source and, when the provider
-- was asked but its reply was not used, why (@provider_error@, @timeout@ or
-- @empty_reply@). The provider is asked only when 'summaryProviderWanted'
-- holds and a port is set, under the shorter of @timeout_seconds@ and the
-- call's request timeout (graphos.yaml @mcp.requestTimeout@, lowered by
-- @requestTimeoutMs@). A synchronous exception from the port is a provider
-- error; asynchronous ones (a cancellation) propagate.
summarizeConversationFor :: SummarizationSetup -> Maybe Int -> Text -> Text -> Text
                         -> IO (Text, SummarySource, Maybe Text)
summarizeConversationFor setup reqTimeout question provided answer = do
  let cfg = smsConfig setup
      maxTokens = smMaxTokens cfg
      configured = min (maxBound `div` 1000000) (max 1 (smTimeoutSeconds cfg)) * 1000000
      micros = maybe configured (min configured) reqTimeout
  asked <- case smsPort setup of
    Just port | summaryProviderWanted (summarizationEnabled cfg) provided answer -> do
      r <- timeout (max 0 micros)
             (tryProvider (lpSummarize port cfg (summaryPrompt maxTokens question answer))
                >>= E.evaluate . force)
      pure (Just r)
    _ -> pure Nothing
  let providerResult = fmap (fromMaybe (Left "summarization timed out")) asked
      (summary, source) = chooseSummary maxTokens question provided answer providerResult
      fallback = case asked of
        Nothing -> Nothing
        Just Nothing -> Just ("timeout", "no reply within " <> T.pack (show (micros `div` 1000)) <> " ms")
        Just (Just (Left err)) -> Just ("provider_error", err)
        Just (Just (Right reply))
          | Nothing <- cleanProviderSummary maxTokens reply -> Just ("empty_reply", "blank reply")
          | otherwise -> Nothing
  -- One stderr line per unused provider call: the reason and the error
  -- text (curl's message or the exception; the API key and headers travel
  -- in a curl config file, never in these messages). stdout is the
  -- protocol channel and is never written here.
  mapM_ (\(why, detail) -> hPutStrLn stderr $ T.unpack $
           "[graphos] add_conversation: summarization " <> why <> " ("
             <> T.take 300 (T.unwords (T.words detail)) <> "); stored summary_source="
             <> summarySourceName source)
        fallback
  pure (summary, source, fmap fst fallback)
  where
    tryProvider act = do
      r <- try act
      case r of
        Right x -> pure x
        Left e
          | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
          | otherwise -> pure (Left (T.pack (displayException (e :: SomeException))))

-- | Search conversation history for past exchanges matching a query.
-- Returns a list of past Q&A summaries relevant to the search terms, from
-- the live state only: the conversations restored from the memory directory
-- at startup plus those recorded this session (mcp-conversation-persistence).
-- The memory directory is not re-read per call; @from_disk@ is kept, always
-- empty, for one release.
--
-- With @node_id@ (conversation-reverse-index) it returns the conversations
-- whose relevant nodes include that node, newest first, read from the
-- overlay's reverse index (cost proportional to the answer); a @query@ given
-- as well keeps only those that also match it. @query@ is required only
-- without @node_id@. @conversation_ids@ lists the ids of the returned
-- conversations, in the order of @in_memory@.
handleConversationHistory :: Int -> LiveGraph -> KM.KeyMap Value -> Either Text Value
handleConversationHistory cap live args =
  let query = textArg args "query"
      nodeId' = textArg args "node_id"
      limit = max 0 (min cap (fromMaybe 10 (intArgMaybe args "limit")))
      terms = filter ((> 2) . T.length) (T.words (T.toLower query))
      byNode = [ c | c <- conversationsForNode nodeId' (lgOverlay live)
                   , T.null query || matchConversationScore c terms > 0 ]
      matches
        | T.null nodeId' = withOverlaySummaries (lgOverlay live)
            (queryConversationsFromCommunity limit (lgHistory live) (lgCommunities live) query)
        | otherwise = take limit byNode
  in if T.null query && T.null nodeId'
       then Left "Missing required argument: query or node_id (give at least one)"
       else Right (object
         [ "total_matches" .= length matches
         , "in_memory" .= map summarizeConversation matches
         , "conversation_ids" .= map convId matches
         , "from_disk" .= ([] :: [Text])
         ])

-- | Hybrid node search (semantic-node-search): rank the code graph's nodes
-- against @query@ by text match, embedding similarity and community
-- proximity. The query is embedded (one request, with the configured
-- @queryPrefix@) only when the mode uses embeddings and the graph carries
-- vectors; every degraded case answers with text-mode results and a
-- @fallback_reason@, never an error. Before the embedding request the
-- text-mode ranking is published, so a timed-out call still returns it.
handleSearchSemantic :: Int -> (Value -> IO ()) -> SemanticSearchSetup -> LiveGraph -> KM.KeyMap Value
                     -> IO (Either Text Value)
handleSearchSemantic cap publish setup live args =
  case modeArg of
    _ | T.null (T.strip query) -> pure (Left "Missing required argument: query")
    Left err -> pure (Left err)
    Right mode -> do
      let g = lgGraph live
          cfg = sssConfig setup
          run qe = semanticSearch cfg (lgNodeComm live) g mode qe query limit
      qe <- if not (needsQueryEmbedding mode g)
        then pure QueryNotEmbedded
        else case sssPort setup of
          Just port | sscEmbedQueries cfg -> do
            -- Seen only if the deadline passes during the request
            -- (fallback_reason = "embedding_timeout")
            publish (searchResultJSON mode (run QueryEmbeddingPending))
            let (embCfg, text) = queryEmbeddingInput (sssEmbedding setup) query
            r <- tryEmbedding (lpGenerateEmbedding port embCfg text)
            pure (either QueryEmbeddingFailed QueryVector r)
          _ -> pure QueryEmbeddingDisabled
      pure (Right (searchResultJSON mode (run qe)))
  where
    query = textArg args "query"
    limit = max 0 (min cap (fromMaybe 10 (intArgMaybe args "limit")))
    modeArg = case KM.lookup "mode" args of
      Nothing -> Right HybridMode
      Just Null -> Right HybridMode
      Just (String m) | Just md <- parseSearchMode m -> Right md
      Just other -> Left ("Invalid argument mode: " <> TE.decodeUtf8 (BSL.toStrict (encode other))
                          <> " (accepted values: hybrid, text, embedding)")
    -- A synchronous exception from the port is a provider error, not a
    -- failed call; asynchronous ones (the request deadline) propagate.
    tryEmbedding act = do
      r <- try act
      case r of
        Right x -> pure x
        Left e
          | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
          | otherwise -> pure (Left (T.pack (displayException (e :: SomeException))))

-- | The @search_semantic@ response.
searchResultJSON :: SearchMode -> SearchResult -> Value
searchResultJSON requested r = object $
  [ "mode_requested" .= searchModeName requested
  , "mode_used"      .= searchModeName (srModeUsed r)
  , "returned"       .= length (srHits r)
  , "results"        .= map hitJSON (srHits r)
  ] ++ [ "fallback_reason" .= fallbackReasonName why | Just why <- [srFallback r] ]
  where
    hitJSON h = let n = shNode h in object
      [ "id"              .= nodeId n
      , "label"           .= TS.toText (nodeLabel n)
      , "kind"            .= fmap TS.toText (nodeKind n)
      , "source_file"     .= TS.toText (nodeSourceFile n)
      , "community_id"    .= shCommunity h
      , "score"           .= shScore h
      , "text_score"      .= shTextScore h
      , "embedding_score" .= shEmbeddingScore h
      , "community_score" .= shCommunityScore h
      ]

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
  [ ("query_graph", "Query the knowledge graph using BFS or DFS traversal. Returns verdict, best_score, hash, ranked nodes/edges, and omitted counts. Set edges=semantic (default) to drop AMBIGUOUS/trivia edges; edges=all preserves everything. Set max_nodes to cap returned nodes; set budget (bytes) to cap serialized node size; set max_label_chars to truncate labels. Set path to a source-file glob (e.g. 'src/cli/**') to restrict candidate matches to that scope before traversal, so the budget is spent only on in-scope nodes.", [("question", "The search question", True), ("mode", "bfs or dfs", False), ("budget", "Byte budget for serialized nodes (default: 2000)", False), ("edges", "semantic or all", False), ("max_nodes", "Cap on returned nodes (0 = the server cap, maxRequestNodes; larger values are clamped to it)", False), ("max_label_chars", "Max label length before truncation (0 = default 120)", False), ("path", "Optional source-file glob restricting candidate matches (e.g. 'src/cli/**')", False)])
  , ("cypher_query", "Run a read-only openCypher/GQL query (MATCH/WHERE/RETURN) against the graph. Returns columns, rows, and a truncated flag. Labels map to node kind, relationship types to edge relation, properties to node/edge fields. Write clauses are rejected; use cypher_mutate.", [("query", "The Cypher query", True), ("budget", "Row budget (default: 2000, clamped to maxRequestNodes)", False)])
  , ("cypher_mutate", "Run an openCypher statement that may mutate the graph (CREATE/MERGE/SET/REMOVE/DELETE, optionally with MATCH); use it to record nodes and relationships you learn. Mutations apply in memory; set persist=true to write graph.json back with the live communities (a timestamped backup is kept; the next extraction run discards mutations). Each created node joins the community of its most-connected neighbours (summed edge weight, ties to the lower id), or a new community when it has none; assigned_communities maps created node ids to their community. After mcp.recluster_after structural mutations the server re-clusters in the background (recluster_scheduled=true); community ids may change once it completes. The community property (n.community) reflects the live community and is read-only: writing it is rejected. Returns a mutation summary and any RETURN rows. Evaluation runs under the request timeout (requestTimeoutMs); a timed-out call applies nothing and reports applied=false.", [("query", "The Cypher statement", True), ("budget", "Row budget (default: 2000, clamped to maxRequestNodes)", False), ("persist", "Write the mutated graph back to graph.json (default: false)", False)])
  , ("get_node", "Get details of a specific node", [("node_id", "Node ID to look up", True)])
  , ("get_neighbors", "Get the neighbors of a node (ascending id order). Returns {node_id, neighbors, returned, truncated, omitted}. Bounded per call: maxRequestNodes (default 5000, graphos.yaml mcp.maxRequestNodes) caps nodes, requestTimeoutMs (default 30000, mcp.requestTimeout) caps wall-clock time; both may only be lowered. A capped result sets truncated=true with an omitted count; a timed-out call returns {truncated: true, timed_out: true, partial} instead of an error.", [("node_id", "Node ID", True), ("maxRequestNodes", "Lower the per-call node cap (default and ceiling: 5000, graphos.yaml mcp.maxRequestNodes)", False), ("requestTimeoutMs", "Lower the per-call timeout in ms (default and ceiling: 30000, graphos.yaml mcp.requestTimeout)", False)])
  , ("get_community", "Get community membership for a node. Returns {community_id, members (full count), member_ids, truncated, omitted, is_bridge}; member_ids lists 20 members unless maxRequestNodes asks for more (up to the server ceiling). Bounded per call: maxRequestNodes (default 5000, graphos.yaml mcp.maxRequestNodes) caps nodes, requestTimeoutMs (default 30000, mcp.requestTimeout) caps wall-clock time; both may only be lowered. A capped result sets truncated=true with an omitted count; a timed-out call returns {truncated: true, timed_out: true, partial} instead of an error.", [("node_id", "Node ID", True), ("maxRequestNodes", "Lower the per-call node cap (default and ceiling: 5000, graphos.yaml mcp.maxRequestNodes)", False), ("requestTimeoutMs", "Lower the per-call timeout in ms (default and ceiling: 30000, graphos.yaml mcp.requestTimeout)", False)])
  , ("god_nodes", "Get highest-degree nodes in the graph (top_n capped at maxRequestNodes)", [("top_n", "Number of nodes", False)])
  , ("graph_stats", "Get graph statistics (nodes, edges, avg degree)", [])
  , ("shortest_path", "Find shortest path between two nodes", [("from", "Source concept", True), ("to", "Target concept", True)])
  , ("bridge_nodes", "Find articulation points (bridge nodes) whose removal disconnects the graph", [])
  , ("select_context", "Select relevant context from the graph for an LLM query. Returns compact markdown with key nodes, edges, communities, and bridge nodes, capped to the requested budget. Set include_history=true to include past conversation history; code nodes past conversations discussed are then boosted by min(cap, 1 + weight * sum of their conversations' recency boosts) (graphos.yaml history_boost, defaults 0.25 and 2.0). Set verbose=true for per-node metadata. Set edges=semantic (default) to drop AMBIGUOUS/trivia edges; edges=all preserves everything. Set max_hint_community_size to hide mega-communities (default 50). Candidate expansion is capped: truncated=true and expansion_omitted report a cut. Bounded per call: maxRequestNodes (default 5000, graphos.yaml mcp.maxRequestNodes) caps nodes, requestTimeoutMs (default 30000, mcp.requestTimeout) caps wall-clock time; both may only be lowered. A capped result sets truncated=true with an omitted count; a timed-out call returns {truncated: true, timed_out: true, partial} instead of an error. The server remembers, for this session, every node and edge select_context returned; set differential=true to receive only what was not already sent (strategy=differential_context, omitted_known counts the skipped nodes, the context starts with an 'Already provided' line naming their communities). Nodes changed or deleted since they were sent count as new. Differential mode assumes you still hold the earlier answers: if your context dropped them, set reset=true to forget what was sent before selecting.", [("question", "The query to select context for", True), ("budget", "Token budget (default: 3000)", False), ("include_history", "Include chat history in context (default: false)", False), ("verbose", "Include per-node metadata (default: false)", False), ("differential", "Return only nodes and edges not already sent in this session (default: false)", False), ("reset", "Forget what this session was already sent before selecting (default: false)", False), ("edges", "semantic or all", False), ("max_hint_community_size", "Max community size to suggest (default: 50)", False), ("maxRequestNodes", "Lower the per-call node cap (default and ceiling: 5000, graphos.yaml mcp.maxRequestNodes)", False), ("requestTimeoutMs", "Lower the per-call timeout in ms (default and ceiling: 30000, graphos.yaml mcp.requestTimeout)", False)])
  , ("add_conversation", "Store a conversation exchange in the graph for persistent cross-session memory. Saves to the output directory's memory/ folder (graphos-out/memory/ by default); the next server started on that directory restores it as a graph node. The stored summary is answer_summary when given; otherwise, when answer is given and graphos.yaml summarization.provider names a provider (default none: nothing is sent), that provider's summary of the question and answer, capped at summarization.max_tokens and bounded by summarization.timeout_seconds; otherwise the first 200 characters of answer; otherwise the question. A provider error or timeout falls back to the excerpt and never fails the call. Returns {status, conversation_id, question, summary, summary_source (provided, llm, answer_excerpt or question), summary_fallback_reason? (provider_error, timeout, empty_reply), linked_nodes, in_chat_community}.", [("question", "The user's question", True), ("answer_summary", "Short summary of the answer; when given it is stored as is", False), ("answer", "The full answer text, summarised when answer_summary is empty", False), ("source_nodes", "List of code node IDs referenced", False)])
  , ("search_semantic", "Rank code-graph nodes against a free-text query by hybrid score: text_score (share of query terms longer than 2 characters found as substrings of the label), embedding_score (cosine between the query, embedded with the configured embedding model and queryPrefix, and the node vector from the embeddings sidecar, clamped at 0) and community_score (1 when the node shares a community with one of the top 5 hits). score = 1.0*text + 0.7*embedding + 0.3*community by default (graphos.yaml semantic_search). Finds nodes whose labels share no word with the query when the graph was built with --embed. mode=hybrid (default) uses all three, embedding drops the text score, text uses only the text score. Without vectors, embedder or a reachable provider, or on a dimension mismatch, or with graphos.yaml semantic_search.embed_queries=false (no request sent), results are text-ranked and mode_used=text with fallback_reason (no_embeddings, embeddings_disabled, provider_error, dimension_mismatch); a call timing out during the embedding request returns the text ranking as partial (embedding_timeout). Returns {mode_requested, mode_used, fallback_reason?, returned, results: [{id, label, kind, source_file, community_id, score, text_score, embedding_score, community_score}]}, ties broken by id.", [("query", "Free-text query", True), ("mode", "hybrid (default), text or embedding", False), ("limit", "Max results (default: 10, clamped to maxRequestNodes)", False), ("maxRequestNodes", "Lower the per-call node cap (default and ceiling: 5000, graphos.yaml mcp.maxRequestNodes)", False), ("requestTimeoutMs", "Lower the per-call timeout in ms (default and ceiling: 30000, graphos.yaml mcp.requestTimeout)", False)])
  , ("conversation_history", "Search past conversation exchanges matching a query, or list the conversations that discussed a node (node_id): those restored from the memory directory at startup and those recorded this session. With node_id the conversations referencing that node are returned newest first, filtered by query when one is given; give query, node_id or both. conversation_ids lists the returned ids. from_disk is always empty (kept for one release; earlier sessions are in in_memory)", [("query", "Search terms (required unless node_id is given)", False), ("node_id", "Return the conversations whose source nodes include this node id, newest first", False), ("limit", "Max results (default: 10, clamped to maxRequestNodes)", False)])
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

-- | The Cypher row budget: the @budget@ argument (default 2000) clamped to
-- the request node cap.
rowBudget :: Int -> KM.KeyMap Value -> Int
rowBudget cap args = max 0 (min cap (fromMaybe 2000 (intArgMaybe args "budget")))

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