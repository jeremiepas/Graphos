-- | Conversation memory — pure functions for managing conversation nodes.
-- Conversation exchanges are stored in a dedicated "chat history" community
-- (community 0) that is added AFTER Leiden detection to prevent pollution.
-- IO operations (file persistence) are in Infrastructure.FileSystem.Conversation.
module Graphos.UseCase.Conversation
  ( conversationEdges
  , queryConversations
  , queryConversationsFromCommunity
  , summarizeConversation
  , matchConversationScore
    -- * In-session conversation overlay (mcp-mutable-graph-state)
  , ConversationOverlay(..)
  , emptyOverlay
  , overlayIds
  , addConversationToState
  , addConversationsToState
  , historyView
  , withOverlaySummaries
    -- * Reverse index: code node → conversations (conversation-reverse-index)
  , conversationsForNode
  , conversationIdsForNode
  , invertReferences
  , discussedTimes
    -- * Links saved under the 16-bit id scheme (#362)
  , LegacyRemap(..)
  , remapLegacyReferences
  , legacyIdSuffix
    -- * Conversation summaries (conversation-summarization)
  , SummarySource(..)
  , summarySourceName
  , chooseSummary
  , summaryProviderWanted
  , summaryPrompt
  , cleanProviderSummary
  , answerExcerptChars
  , summaryPromptQuestionChars
  , summaryPromptAnswerChars
  ) where

import Data.Char (isDigit, isHexDigit, isLower)
import Data.List (sortOn)
import Data.Ord (Down(..))
import Data.Time (UTCTime)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Short (toText)

import qualified Data.Set as Set

import Graphos.Domain.Types (Node(..), Edge(..), Relation(..), Confidence(..), FileType(..), CommunityMap, EdgeId(..), NodeId)
import Graphos.Domain.Graph (Graph, gNodes, gEdges, addEdges)
import Graphos.Domain.Context (ConversationNode(..), chatCommunityId, chatEdgesForConversation, conversationNodeToNode)
import Graphos.Domain.Types.Node (nodeExtraCapturedAt)
import Graphos.UseCase.Temporal (parseCaptureTimestamp)

-- ───────────────────────────────────────────────
-- Edge creation (pure, one-way)
-- ───────────────────────────────────────────────

-- | Create one-way edges linking a conversation to code nodes it references.
-- Edges go conversation → code only, never the reverse.
conversationEdges :: ConversationNode -> [Edge]
conversationEdges conv =
  [ Edge
    { edgeId        = EdgeId (convId conv <> "->" <> codeNodeId <> ":references")
    , edgeSource    = convId conv
    , edgeTarget    = codeNodeId
    , edgeRelation  = References
    , edgeConfidence = Confidence 0.8
    , edgeWeight    = 1.0
    , edgeExtra     = Nothing
    }
  | codeNodeId <- convRelevantNodes conv
  ]

-- ───────────────────────────────────────────────
-- In-session overlay (pure)
-- ───────────────────────────────────────────────

-- | The conversations recorded during a server session, kept apart from the
-- code graph (mcp-mutable-graph-state D2): code-structure tools never see
-- them, so code node degrees, god nodes, bridges and Cypher rows over code
-- are unchanged by a conversation. History-aware reads use 'historyView'.
data ConversationOverlay = ConversationOverlay
  { coConversations :: Map.Map NodeId ConversationNode  -- ^ Session conversations by id
  , coNodes         :: Map.Map NodeId Node              -- ^ Their graph nodes
  , coEdges         :: [Edge]                            -- ^ Their one-way conversation → code edges
  , coReverse       :: Map.Map NodeId (Set.Set NodeId)
    -- ^ Reverse index (conversation-reverse-index): node id → ids of the
    -- conversations whose relevant-node list names it. Always the inversion
    -- of 'coConversations' ('invertReferences'); updated by the same
    -- functions that add conversations. It holds the recorded references,
    -- whether or not the code graph currently has the node, so a node
    -- deleted and re-created keeps its discussions. It is not graph edges:
    -- code node degrees are unaffected.
  } deriving (Eq, Show)

emptyOverlay :: ConversationOverlay
emptyOverlay = ConversationOverlay Map.empty Map.empty [] Map.empty

-- | Ids of the overlay's conversation nodes.
overlayIds :: ConversationOverlay -> Set.Set NodeId
overlayIds = Map.keysSet . coNodes

-- | Record a conversation in the overlay and in the chat community
-- (community 0). The code graph is not an input: it cannot change. Adding a
-- conversation whose id is already recorded replaces it (its edges too) and
-- does not list it twice in community 0.
addConversationToState :: ConversationNode -> ConversationOverlay -> CommunityMap
                       -> (ConversationOverlay, CommunityMap)
addConversationToState conv overlay commMap =
  let cid = convId conv
      overlay' = ConversationOverlay
        { coConversations = Map.insert cid conv (coConversations overlay)
        , coNodes         = Map.insert cid (conversationNodeToNode conv) (coNodes overlay)
        , coEdges         = filter ((/= cid) . edgeSource) (coEdges overlay)
                              ++ chatEdgesForConversation conv
        , coReverse       = addReferences conv
                              (maybe id removeReferences (Map.lookup cid (coConversations overlay))
                                 (coReverse overlay))
        }
      members = Map.findWithDefault [] chatCommunityId commMap
      commMap' = if cid `elem` members
                   then commMap
                   else Map.insert chatCommunityId (members ++ [cid]) commMap
  in (overlay', commMap')

-- | 'addConversationToState' for many conversations at once, in linear time
-- (startup restore, mcp-conversation-persistence). The result holds the same
-- conversations, nodes, edges and community 0 members as folding
-- 'addConversationToState' over the list (edges may come in another order);
-- a repeated id keeps its last record.
addConversationsToState :: [ConversationNode] -> ConversationOverlay -> CommunityMap
                        -> (ConversationOverlay, CommunityMap)
addConversationsToState [] overlay commMap = (overlay, commMap)
addConversationsToState convs overlay commMap =
  let new = Map.fromList [ (convId c, c) | c <- convs ]
      ids = Map.keysSet new
      overlay' = ConversationOverlay
        { coConversations = Map.union new (coConversations overlay)
        , coNodes         = Map.union (Map.map conversationNodeToNode new) (coNodes overlay)
        , coEdges         = filter ((`Set.notMember` ids) . edgeSource) (coEdges overlay)
                              ++ concatMap chatEdgesForConversation (Map.elems new)
        , coReverse       = foldr addReferences
                              (foldr removeReferences (coReverse overlay)
                                 (Map.elems (Map.restrictKeys (coConversations overlay) ids)))
                              (Map.elems new)
        }
      members = Map.findWithDefault [] chatCommunityId commMap
      newIds = firstOccurrences (Set.fromList members) (map convId convs)
      commMap' = Map.insert chatCommunityId (members ++ newIds) commMap
  in (overlay', commMap')
  where
    firstOccurrences _ [] = []
    firstOccurrences seen (x:xs)
      | Set.member x seen = firstOccurrences seen xs
      | otherwise = x : firstOccurrences (Set.insert x seen) xs

-- | The code graph plus the overlay: conversation nodes and their one-way
-- edges. Edges to code nodes absent from the graph are dropped. Without
-- conversations it is the code graph itself.
historyView :: Graph -> ConversationOverlay -> Graph
historyView g overlay
  | Map.null (coNodes overlay) = g
  | otherwise = addEdges (g { gNodes = Map.union (gNodes g) (coNodes overlay) }) (coEdges overlay)

-- ───────────────────────────────────────────────
-- Links saved under the 16-bit id scheme (pure, #362)
-- ───────────────────────────────────────────────

-- | What 'remapLegacyReferences' did to the relevant-node lists.
data LegacyRemap = LegacyRemap
  { lrRemapped   :: !Int  -- ^ Old-scheme references rewritten to a current node id
  , lrUnresolved :: !Int  -- ^ Old-scheme references left as they are (no match, or several)
  } deriving (Eq, Show)

-- | The part of an id after an old-scheme directory prefix: 1 to 5 decimal
-- digits and an underscore (@65227_db_Function:x@ gives @db_Function:x@).
-- 'Nothing' for any other id, including a current one (16 hex digits).
legacyIdSuffix :: NodeId -> Maybe Text
legacyIdSuffix nid =
  let (p, rest) = T.break (== '_') nid
   in if not (T.null p) && T.length p <= 5 && T.all isDigit p && not (T.null rest)
        then Just (T.drop 1 rest)
        else Nothing

-- | The part of an id after a current directory prefix: 16 lowercase hex
-- digits and an underscore.
currentIdSuffix :: NodeId -> Maybe Text
currentIdSuffix nid =
  let (p, rest) = T.splitAt 16 nid
   in if T.length p == 16 && T.all (\c -> isDigit c || (isHexDigit c && isLower c)) p
           && "_" `T.isPrefixOf` rest
        then Just (T.drop 1 rest)
        else Nothing

-- | Rewrite the relevant-node references that conversations saved before
-- node ids moved to a 64-bit directory hash (#362). A reference absent from
-- the given ids whose prefix is the old 1-5 digit hash is replaced by the
-- one current id with the same text after the prefix; when no current id or
-- several share that text (same-named files in several directories), it is
-- left as it is and counted as unresolved. Other references are untouched.
-- Only the in-memory records change: the files under @memory/@ are not
-- rewritten.
remapLegacyReferences :: Set.Set NodeId -> [ConversationNode] -> ([ConversationNode], LegacyRemap)
remapLegacyReferences present convs
  | Map.null candidates = (convs, LegacyRemap 0 0)
  | otherwise =
      ( map (\c -> c { convRelevantNodes = map remap (convRelevantNodes c) }) convs
      , LegacyRemap (length [ () | Remapped _ <- outcomes ])
                    (length [ () | Unresolved <- outcomes ]) )
  where
    stale nid = not (Set.member nid present)
    -- Old-scheme references to look up, by suffix
    candidates = Map.fromList
      [ (nid, suf) | c <- convs, nid <- convRelevantNodes c, stale nid
                   , Just suf <- [legacyIdSuffix nid] ]
    wanted = Set.fromList (Map.elems candidates)
    -- Current ids by suffix, restricted to the suffixes asked for
    bySuffix = Map.fromListWith (++)
      [ (suf, [nid]) | nid <- Set.toList present
                     , Just suf <- [currentIdSuffix nid], Set.member suf wanted ]
    outcome nid = case Map.lookup nid candidates of
      Nothing  -> Untouched
      Just suf -> case Map.findWithDefault [] suf bySuffix of
        [one] -> Remapped one
        _     -> Unresolved
    remap nid = case outcome nid of
      Remapped one -> one
      _             -> nid
    outcomes = [ outcome nid | c <- convs, nid <- convRelevantNodes c ]

-- | The fate of one reference in 'remapLegacyReferences'.
data RemapOutcome = Untouched | Remapped NodeId | Unresolved

-- | Replace conversations rebuilt from graph nodes (which lose the answer
-- summary) by the overlay's full records when the overlay holds them.
withOverlaySummaries :: ConversationOverlay -> [ConversationNode] -> [ConversationNode]
withOverlaySummaries overlay =
  map (\c -> Map.findWithDefault c (convId c) (coConversations overlay))

-- ───────────────────────────────────────────────
-- Reverse index (pure, conversation-reverse-index)
-- ───────────────────────────────────────────────

-- | Node id → ids of the conversations referencing it, computed from scratch.
-- 'coReverse' always equals @invertReferences (Map.elems (coConversations o))@.
invertReferences :: [ConversationNode] -> Map.Map NodeId (Set.Set NodeId)
invertReferences = foldr addReferences Map.empty

addReferences :: ConversationNode -> Map.Map NodeId (Set.Set NodeId) -> Map.Map NodeId (Set.Set NodeId)
addReferences conv idx =
  foldr (\nid -> Map.insertWith Set.union nid (Set.singleton (convId conv))) idx
        (convRelevantNodes conv)

removeReferences :: ConversationNode -> Map.Map NodeId (Set.Set NodeId) -> Map.Map NodeId (Set.Set NodeId)
removeReferences conv idx =
  foldr (Map.update (\s -> let s' = Set.delete (convId conv) s
                            in if Set.null s' then Nothing else Just s'))
        idx (convRelevantNodes conv)

-- | Ids of the conversations referencing a node (ascending id): one map lookup.
conversationIdsForNode :: NodeId -> ConversationOverlay -> Set.Set NodeId
conversationIdsForNode nid = Map.findWithDefault Set.empty nid . coReverse

-- | The conversations referencing a node, newest first (by parsed
-- timestamp; undated ones last; ties by id, descending). The cost depends on
-- the number of referencing conversations only.
conversationsForNode :: NodeId -> ConversationOverlay -> [ConversationNode]
conversationsForNode nid overlay =
  sortOn newestFirst
    [ c | cid <- Set.toList (conversationIdsForNode nid overlay)
        , Just c <- [Map.lookup cid (coConversations overlay)] ]
  where
    newestFirst c = Down (parseCaptureTimestamp (convTimestamp c), convTimestamp c, convId c)

-- | For every node referenced by a conversation, other than a conversation
-- itself, the parsed capture times of the conversations referencing it
-- ('Nothing' for an unparsable timestamp): the input of the discussed-node
-- boost of history-aware selection.
discussedTimes :: ConversationOverlay -> Map.Map NodeId [Maybe UTCTime]
discussedTimes overlay =
  Map.map (map timeOf . Set.toList)
          (coReverse overlay `Map.withoutKeys` Map.keysSet (coConversations overlay))
  where
    times = Map.map (parseCaptureTimestamp . convTimestamp) (coConversations overlay)
    timeOf cid = Map.findWithDefault Nothing cid times

-- ───────────────────────────────────────────────
-- Conversation queries (pure)
-- ───────────────────────────────────────────────

-- | Find conversations in the graph that match query terms.
-- Searches conversation node labels (questions) for matching terms.
queryConversations :: Graph -> Text -> [ConversationNode]
queryConversations g query =
  let terms = filter ((> 2) . T.length) (T.words (T.toLower query))
      -- Find all document nodes (conversations are stored as DocFile)
      convNodes = [(nid, n) | (nid, n) <- Map.toList (gNodes g)
                            , nodeFileType n == DocFile
                             , "memory/" `T.isPrefixOf` toText (nodeSourceFile n)]
      -- Score each conversation by how well it matches the query
      scored = [(conv, matchScore) | (_nid, n) <- convNodes
                                   , let conv = nodeToConversation n g
                                   , let matchScore = matchConversationScore conv terms
                                   , matchScore > 0]
      sorted = sortOn (\(_, s) -> negate s) scored
  in take 10 [conv | (conv, _) <- sorted]

-- | The best @limit@ conversations of the chat history community
-- (community 0) matching the query terms.
--   More efficient than queryConversations when you know conversations are in
--   the dedicated chat community.
queryConversationsFromCommunity :: Int -> Graph -> CommunityMap -> Text -> [ConversationNode]
queryConversationsFromCommunity limit g commMap query =
  let terms = filter ((> 2) . T.length) (T.words (T.toLower query))
      chatMemberIds = Map.findWithDefault [] chatCommunityId commMap
      convNodes = [(nid, n) | nid <- chatMemberIds
                            , Just n <- [Map.lookup nid (gNodes g)]]
      scored = [(conv, score) | (_nid, n) <- convNodes
                              , let conv = nodeToConversation n g
                              , let score = matchConversationScore conv terms
                              , score > 0]
      sorted = sortOn (\(_, s) -> negate s) scored
  in take (max 0 limit) [conv | (conv, _) <- sorted]

-- | Score a conversation against query terms
matchConversationScore :: ConversationNode -> [Text] -> Int
matchConversationScore conv terms =
  let questionMatches = matchTextScore (convQuestion conv) terms
      summaryMatches  = matchTextScore (convSummary conv) terms
  in questionMatches * 3 + summaryMatches

-- ───────────────────────────────────────────────
-- Summarization (pure)
-- ───────────────────────────────────────────────

-- | Create a compact summary of a conversation for context inclusion.
-- Format: "Q: {question}\nA: {summary} ({N} relevant nodes)"
summarizeConversation :: ConversationNode -> Text
summarizeConversation conv =
  T.concat
    [ "Q: ", convQuestion conv
    , "\nA: ", convSummary conv
    , " (", T.pack (show (length (convRelevantNodes conv))), " relevant nodes)"
    ]

-- ───────────────────────────────────────────────
-- Helpers
-- ───────────────────────────────────────────────

-- | Reconstruct a ConversationNode from a graph Node.
-- Uses naming convention: conversation nodes have source files starting with "memory/".
nodeToConversation :: Node -> Graph -> ConversationNode
nodeToConversation n g =
  let nid = nodeId n
      -- Find edges from this conversation to code nodes
      relatedNodes = [edgeTarget e | ((src, _), e) <- Map.toList (gEdges g)
                                   , src == nid
                                   , edgeRelation e == References]
  in ConversationNode
    { convId            = nid
    , convQuestion      = toText (nodeLabel n)
    , convSummary       = ""  -- Summary not stored in node label, needs separate storage
    , convTimestamp     = fromMaybe "" (nodeExtraCapturedAt n)
    , convRelevantNodes = relatedNodes
    , convTokensUsed    = 0   -- Token cost not stored in graph nodes
    }

-- | Score text against query terms (simple substring match)
matchTextScore :: Text -> [Text] -> Int
matchTextScore txt terms =
  let lower = T.toLower txt
  in sum [1 | t <- terms, T.isInfixOf t lower]

-- ───────────────────────────────────────────────
-- Conversation summaries (conversation-summarization)
-- ───────────────────────────────────────────────

-- | How the stored summary of a conversation was produced, in order of
-- preference.
data SummarySource
  = SummaryProvided       -- ^ The caller's non-empty @answer_summary@
  | SummaryLLM            -- ^ The configured summarisation provider's reply
  | SummaryAnswerExcerpt  -- ^ The first 'answerExcerptChars' characters of @answer@
  | SummaryQuestion       -- ^ The question text (no answer given)
  deriving (Eq, Show, Enum, Bounded)

-- | The @summary_source@ value of the @add_conversation@ response.
summarySourceName :: SummarySource -> Text
summarySourceName SummaryProvided      = "provided"
summarySourceName SummaryLLM           = "llm"
summarySourceName SummaryAnswerExcerpt = "answer_excerpt"
summarySourceName SummaryQuestion      = "question"

-- | Length of the answer excerpt used when no provider summary is available.
answerExcerptChars :: Int
answerExcerptChars = 200

-- | Character budget of the question inside the summarisation prompt.
summaryPromptQuestionChars :: Int
summaryPromptQuestionChars = 1000

-- | Character budget of the answer inside the summarisation prompt.
summaryPromptAnswerChars :: Int
summaryPromptAnswerChars = 6000

-- | Whether the summarisation provider is asked at all: only when one is
-- configured, the caller gave no summary and there is an answer to
-- summarise. Otherwise no text leaves the process.
summaryProviderWanted :: Bool -> Text -> Text -> Bool
summaryProviderWanted providerConfigured providedSummary answer =
  providerConfigured && blank providedSummary && not (blank answer)

-- | The stored summary and its source, from the question, the caller's
-- @answer_summary@, the @answer@ and the provider's result (@Nothing@ when
-- it was not asked). Order: a non-empty provided summary; a non-empty
-- provider reply, cleaned and capped at @maxTokens@; the answer excerpt;
-- the question. A provider error falls through to the next rule. The
-- provided summary and the question are stored verbatim; the excerpt is
-- taken after trimming the answer's surrounding whitespace.
chooseSummary :: Int -> Text -> Text -> Text -> Maybe (Either Text Text) -> (Text, SummarySource)
chooseSummary maxTokens question providedSummary answer providerResult
  | not (blank providedSummary) = (providedSummary, SummaryProvided)
  | not (blank answer), Just (Right reply) <- providerResult
  , Just s <- cleanProviderSummary maxTokens reply = (s, SummaryLLM)
  | not (blank answer) = (T.take answerExcerptChars (T.strip answer), SummaryAnswerExcerpt)
  | otherwise = (question, SummaryQuestion)

-- | A provider reply as a stored summary: a leading reasoning block
-- (@<think>…</think>@, or everything up to a stray @</think>@) dropped,
-- wrapping quotes or backticks removed, whitespace runs (newlines included)
-- collapsed to one space, capped at @maxTokens@ tokens estimated at four
-- characters per token (as "Graphos.Domain.Embedding" does). An empty
-- reply, or an unterminated @<think>@ block, is no summary.
cleanProviderSummary :: Int -> Text -> Maybe Text
cleanProviderSummary maxTokens reply =
  let unwrapped = unwrapQuotes (stripThinking reply)
      collapsed = T.unwords (T.words unwrapped)
      capped = T.strip (T.take (4 * max 1 maxTokens) collapsed)
  in if T.null capped then Nothing else Just capped

-- | Drop leading reasoning output of "thinking" models: every leading
-- @<think>…</think>@ block, and a reply's text up to a @</think>@ whose
-- opening tag is missing. An unterminated leading @<think>@ leaves nothing.
stripThinking :: Text -> Text
stripThinking = go (8 :: Int)
  where
    go 0 t = t
    go n t =
      let s = T.stripStart t
          (before, rest) = T.breakOn closeTag s
      in if "<think>" `T.isPrefixOf` s
           then if T.null rest then "" else go (n - 1) (T.drop (T.length closeTag) rest)
           else if not (T.null rest) && not ("<think>" `T.isInfixOf` before)
             then go (n - 1) (T.drop (T.length closeTag) rest)
             else s
    closeTag = "</think>"

-- | Remove matching wrapping quotes or backticks (@"…"@, @'…'@, @`…`@,
-- @```…```@), repeatedly, trimming whitespace in between.
unwrapQuotes :: Text -> Text
unwrapQuotes = go (8 :: Int) . T.strip
  where
    go 0 t = t
    go n t = case (T.uncons t, T.unsnoc t) of
      (Just (a, _), Just (_, z))
        | T.length t >= 2, a == z, a `elem` ['"', '\'', '`'] -> go (n - 1) (T.strip (T.init (T.tail t)))
        | T.length t >= 2, a == '\8220', z == '\8221' -> go (n - 1) (T.strip (T.init (T.tail t)))
      _ -> t

-- | The user prompt sent to the summarisation provider: instructions, then
-- the question and the answer, each truncated to its fixed character budget
-- ('summaryPromptQuestionChars', 'summaryPromptAnswerChars').
summaryPrompt :: Int -> Text -> Text -> Text
summaryPrompt maxTokens question answer = T.unlines
  [ "Summarise what the answer below teaches about the code, in one or two sentences"
      <> " (at most " <> T.pack (show (max 1 maxTokens)) <> " tokens)."
  , "Name the modules, functions or files involved. Reply with the summary only:"
      <> " no preamble, no markdown, no quotes."
  , ""
  , "Question:"
  , clip summaryPromptQuestionChars (T.strip question)
  , ""
  , "Answer:"
  , clip summaryPromptAnswerChars (T.strip answer)
  ]
  where
    clip n t
      | T.length t > n = T.take n t <> " [truncated]"
      | otherwise = t

blank :: Text -> Bool
blank = T.null . T.strip
