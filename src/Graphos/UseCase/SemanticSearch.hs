{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Hybrid node search (semantic-node-search, issue #7): rank the nodes of a
-- graph against a free-text query by combining a text score (share of query
-- terms found in the label), an embedding score (cosine between the query
-- vector and the node vector, clamped at 0) and a community bonus (sharing a
-- community with one of the top five hits).
--
-- Pure and deterministic: the query vector, or the reason there is none, is
-- an input. Embedding the query is the caller's job (the MCP handler calls
-- the 'Graphos.UseCase.Port.LLMPort'), so this module never touches the
-- network (design D1).
module Graphos.UseCase.SemanticSearch
  ( -- * Modes and fallback
    SearchMode(..)
  , parseSearchMode
  , searchModeName
  , FallbackReason(..)
  , fallbackReasonName
  , QueryEmbedding(..)
  , needsQueryEmbedding
  , resolveMode
  , storedDimension
  , queryEmbeddingInput
    -- * Ranking
  , SearchHit(..)
  , SearchResult(..)
  , searchTerms
  , textScore
  , rankNodes
  , semanticSearch
  , communityBonusSeeds
  ) where

import Data.Char (isAlphaNum)
import Data.List (nub, sortBy)
import qualified Data.Map.Strict as Map
import Data.Ord (Down(..), comparing)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Short as TS
import qualified Data.Vector.Unboxed as VU

import Graphos.Domain.Config (EmbeddingConfig(..), SemanticSearchConfig(..))
import Graphos.Domain.Context (chatCommunityId)
import Graphos.Domain.Graph (Graph, gNodes, gEmbeddings)
import Graphos.Domain.Types (Node(..), NodeId, CommunityId)

-- ───────────────────────────────────────────────
-- Modes and fallback
-- ───────────────────────────────────────────────

-- | Which components contribute to the total.
data SearchMode
  = TextMode       -- ^ Text score only
  | EmbeddingMode  -- ^ Embedding score plus community bonus
  | HybridMode     -- ^ All three components
  deriving (Eq, Show, Enum, Bounded)

-- | The mode named by a tool argument (@text@, @embedding@ or @hybrid@).
parseSearchMode :: Text -> Maybe SearchMode
parseSearchMode t = case T.toLower (T.strip t) of
  "text"      -> Just TextMode
  "embedding" -> Just EmbeddingMode
  "hybrid"    -> Just HybridMode
  _           -> Nothing

searchModeName :: SearchMode -> Text
searchModeName TextMode      = "text"
searchModeName EmbeddingMode = "embedding"
searchModeName HybridMode    = "hybrid"

-- | Why a search that asked for embeddings ran in text mode (design D3).
data FallbackReason
  = NoEmbeddings        -- ^ The graph carries no node vectors
  | EmbeddingsDisabled  -- ^ No query embedder is configured
  | ProviderError       -- ^ The query embedding request failed
  | DimensionMismatch   -- ^ The query vector's dimension differs from the stored vectors'
  | EmbeddingTimeout    -- ^ The call's deadline passed while the query was being embedded
  deriving (Eq, Show, Enum, Bounded)

fallbackReasonName :: FallbackReason -> Text
fallbackReasonName NoEmbeddings       = "no_embeddings"
fallbackReasonName EmbeddingsDisabled = "embeddings_disabled"
fallbackReasonName ProviderError      = "provider_error"
fallbackReasonName DimensionMismatch  = "dimension_mismatch"
fallbackReasonName EmbeddingTimeout   = "embedding_timeout"

-- | What the caller obtained when it tried to embed the query.
data QueryEmbedding
  = QueryNotEmbedded            -- ^ Not attempted (text mode, or the graph has no vectors)
  | QueryEmbeddingDisabled      -- ^ No embedder configured
  | QueryEmbeddingFailed Text   -- ^ The provider returned an error
  | QueryEmbeddingPending       -- ^ Still in flight: the ranking published in case the deadline passes
  | QueryVector (VU.Vector Double)
  deriving (Eq, Show)

-- | The dimension of the stored node vectors (that of the smallest node id
-- carrying a non-empty vector), or 'Nothing' when the graph has none.
storedDimension :: Graph -> Maybe Int
storedDimension g = do
  embs <- gEmbeddings g
  case filter (> 0) (map VU.length (Map.elems embs)) of
    (d : _) -> Just d
    []      -> Nothing

-- | Whether a search in this mode needs the query embedded: only when the
-- mode uses embeddings and the graph carries vectors to compare it with.
-- When it does not, the caller sends nothing on the network.
needsQueryEmbedding :: SearchMode -> Graph -> Bool
needsQueryEmbedding mode g = mode /= TextMode && storedDimension g /= Nothing

-- | The mode a search actually runs in (design D3): the requested one with
-- the query vector, or text mode with the reason. Checked in order: no
-- stored vectors, no embedder, provider error (including a returned vector
-- with a non-finite component or a zero norm, which cannot be compared),
-- dimension mismatch. A pending embedding resolves to 'EmbeddingTimeout':
-- that ranking is only ever seen when the call's deadline passed.
resolveMode :: SearchMode -> Graph -> QueryEmbedding -> Either FallbackReason (SearchMode, Maybe (VU.Vector Double))
resolveMode TextMode _ _ = Right (TextMode, Nothing)
resolveMode mode g qe = case storedDimension g of
  Nothing -> Left NoEmbeddings
  Just dim -> case qe of
    QueryEmbeddingDisabled -> Left EmbeddingsDisabled
    QueryNotEmbedded       -> Left EmbeddingsDisabled
    QueryEmbeddingFailed _ -> Left ProviderError
    QueryEmbeddingPending  -> Left EmbeddingTimeout
    QueryVector v
      | VU.any (\x -> isNaN x || isInfinite x) v -> Left ProviderError
      | VU.all (== 0) v    -> Left ProviderError
      | VU.length v /= dim -> Left DimensionMismatch
      | otherwise          -> Right (mode, Just v)

-- | The configuration and text to send to the embedding provider for a
-- query: the configured @queryPrefix@ prepended, and the document prefix
-- cleared, because the embedding client prepends @docPrefix@ to every text
-- it sends (it prepares documents, 'Graphos.Domain.Embedding.prepare').
queryEmbeddingInput :: EmbeddingConfig -> Text -> (EmbeddingConfig, Text)
queryEmbeddingInput cfg query = (cfg { embDocPrefix = "" }, embQueryPrefix cfg <> query)

-- ───────────────────────────────────────────────
-- Ranking
-- ───────────────────────────────────────────────

-- | One ranked node with its component scores (unweighted, each in [0, 1]).
data SearchHit = SearchHit
  { shNode           :: Node
  , shCommunity      :: Maybe CommunityId
  , shScore          :: Double  -- ^ Weighted total
  , shTextScore      :: Double
  , shEmbeddingScore :: Double
  , shCommunityScore :: Double
  } deriving (Eq, Show)

-- | A search: the mode actually used, the fallback reason when it differs
-- from the requested one, and the hits.
data SearchResult = SearchResult
  { srModeUsed :: SearchMode
  , srFallback :: Maybe FallbackReason
  , srHits     :: [SearchHit]
  } deriving (Eq, Show)

-- | The query terms: lower-cased alphanumeric runs longer than two
-- characters, duplicates removed (the length filter matches
-- 'Graphos.UseCase.Query.queryTerms').
searchTerms :: Text -> [Text]
searchTerms = nub . filter ((> 2) . T.length) . T.split (not . isAlphaNum) . T.toLower

-- | Share of the terms found (as substrings) in the lower-cased label; 0
-- when there are no terms.
textScore :: [Text] -> Text -> Double
textScore [] _ = 0
textScore terms lowerLabel =
  fromIntegral (length (filter (`T.isInfixOf` lowerLabel) terms)) / fromIntegral (length terms)

-- | Rank every node of the graph outside community 0 against the query in
-- the given (already resolved) mode. With no query vector, every embedding
-- score is 0. A node with no vector, or a vector of another dimension, scores
-- 0 on the embedding component. Nodes with a total of 0 are left out; the
-- rest are ordered by total descending, then node id ascending.
rankNodes :: SemanticSearchConfig -> Map.Map NodeId CommunityId -> Graph -> SearchMode
          -> Maybe (VU.Vector Double) -> Text -> [SearchHit]
rankNodes weights nodeComm g mode mQuery query =
  let terms = searchTerms query
      useText = mode /= EmbeddingMode
      useEmb = mode /= TextMode
      wText = if useText then sscTextWeight weights else 0
      wEmb = if useEmb then sscEmbeddingWeight weights else 0
      wComm = if useEmb then sscCommunityWeight weights else 0
      embs = maybe Map.empty id (gEmbeddings g)
      embScore = case mQuery of
        Just q | useEmb, qn <- norm q, qn > 0 -> \nid -> case Map.lookup nid embs of
          Just v | VU.length v == VU.length q -> max 0 (cosineWithNorm q qn v)
          _ -> 0
        _ -> const 0
      -- (node, community, text, embedding, partial total without the bonus)
      scored =
        [ (n, mc, t, e, wText * t + wEmb * e)
        | (nid, n) <- Map.toList (gNodes g)
        , let mc = Map.lookup nid nodeComm
        , mc /= Just chatCommunityId
        , let t = if useText then textScore terms (T.toLower (TS.toText (nodeLabel n))) else 0
              e = embScore nid
        ]
      seeds = communityBonusSeeds
        [ (nodeId n, mc, p) | (n, mc, _, _, p) <- scored ]
      hits =
        [ SearchHit { shNode = n, shCommunity = mc, shScore = p + wComm * c
                    , shTextScore = t, shEmbeddingScore = e, shCommunityScore = c }
        | (n, mc, t, e, p) <- scored
        , let c = case mc of
                    Just cid | wComm > 0, Set.member cid seeds -> 1
                    _ -> 0
        , p + wComm * c > 0
        ]
  in sortBy (comparing (\h -> (Down (shScore h), nodeId (shNode h)))) hits

-- | The communities of the top five nodes by text-plus-embedding score
-- (design D5), among nodes with a positive score; ties by node id.
communityBonusSeeds :: [(NodeId, Maybe CommunityId, Double)] -> Set.Set CommunityId
communityBonusSeeds partials =
  Set.fromList
    [ cid
    | (_, Just cid, _) <- take 5 (sortBy (comparing (\(nid, _, p) -> (Down p, nid)))
                                         [ x | x@(_, _, p) <- partials, p > 0 ])
    , cid /= chatCommunityId
    ]

-- | The whole search: resolve the mode from the requested one and the query
-- embedding outcome, rank, keep at most @limit@ hits.
semanticSearch :: SemanticSearchConfig -> Map.Map NodeId CommunityId -> Graph -> SearchMode
               -> QueryEmbedding -> Text -> Int -> SearchResult
semanticSearch weights nodeComm g requested qe query limit =
  let (used, fallback, mVec) = case resolveMode requested g qe of
        Right (m, v) -> (m, Nothing, v)
        Left reason  -> (TextMode, Just reason, Nothing)
  in SearchResult
       { srModeUsed = used
       , srFallback = fallback
       , srHits = take (max 0 limit) (rankNodes weights nodeComm g used mVec query)
       }

-- ───────────────────────────────────────────────
-- Vector helpers
-- ───────────────────────────────────────────────

norm :: VU.Vector Double -> Double
norm v = sqrt (dotLoop v v)

-- | Dot product of two vectors of the same length, as a strict index loop
-- (a zip-and-fold does not fuse into one unboxed loop at the library's -O1,
-- and costs about ten times as much on 768-dimension vectors).
dotLoop :: VU.Vector Double -> VU.Vector Double -> Double
dotLoop a b = go 0 0
  where
    n = min (VU.length a) (VU.length b)
    go !i !acc
      | i >= n = acc
      | otherwise = go (i + 1) (acc + VU.unsafeIndex a i * VU.unsafeIndex b i)

-- | Cosine of @q@ (whose norm is @qn > 0@) with @v@ of the same length; 0
-- when @v@ is the zero vector.
cosineWithNorm :: VU.Vector Double -> Double -> VU.Vector Double -> Double
cosineWithNorm q qn v = go 0 0 0
  where
    n = min (VU.length q) (VU.length v)
    go !i !dot !vv
      | i >= n = if vv == 0 then 0 else dot / (qn * sqrt vv)
      | otherwise =
          let a = VU.unsafeIndex q i
              b = VU.unsafeIndex v i
          in go (i + 1) (dot + a * b) (vv + b * b)
