-- | LLM labeling domain types — pure data, no IO.
-- Configuration for community labeling via OpenAI-compatible APIs.
module Graphos.Domain.Labeling
  ( LabelingResult(..)
  , labelPrompt
  , batchCommunities

    -- * Label cache
  , LabelCacheEntry(..)
  , LabelCacheFile(..)
  , MatchKind(..)
  , fingerprintOf
  , containmentRatio
  , matchCommunity
  ) where

import Data.List (sortOn, sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Short (toText)
import Data.Aeson (ToJSON(..), FromJSON(..), object, (.=), (.:), withObject)
import qualified Data.Set as Set
import Data.Set (Set)
import qualified Data.ByteString as BS
import Crypto.Hash.SHA256 (hash)
import Numeric (showHex)
import Data.Word (Word8)

import Graphos.Domain.Types (CommunityId, Node(..), CommunityMap, FileType(..))
import Graphos.Domain.Types.Node (NodeId)
import Graphos.Domain.Graph (Graph, gNodes, degree, gCompositions)
import Graphos.Domain.Community.Composition (CommunityComposition(..), CompositionMap, isDocLikeFileType)

-- | Result of LLM community labeling.
data LabelingResult = LabelingResult
  { lrLabels        :: Map CommunityId Text    -- ^ Community ID → effective label (cache-served or LLM)
  , lrTokensIn     :: Int                     -- ^ Total input tokens used
  , lrTokensOut    :: Int                     -- ^ Total output tokens used
  , llmRawResponses :: [Text]                 -- ^ Raw LLM responses for debugging
  , lrExactHits    :: Int                     -- ^ Communities served by an exact cache match
  , lrFuzzyHits    :: Int                     -- ^ Communities served by a fuzzy cache match
  , lrLlmLabeled   :: Int                     -- ^ Communities freshly labeled by the LLM this run
  } deriving (Eq, Show)

-- | Build a labeling prompt for a batch of communities.
--
-- Each community lists its top member nodes (by degree, at most 10) with its
-- cohesion and size. When the graph carries compositions (cluster-composition)
-- the prompt is composition-aware: the preamble frames the task as mixed
-- code-and-knowledge analysis and asks for the concept that unifies each
-- community, each community header carries a composition summary, and the top
-- nodes are tagged @(code)@ / @(doc)@ by 'nodeFileType' and split into
-- @Top code nodes:@ / @Top doc nodes:@ lines (an empty side is omitted; media
-- nodes go on a @Top other nodes:@ line). Without compositions (a legacy
-- graph) the prompt keeps the original flat format: one untagged
-- @Top nodes:@ line and the original preamble.
labelPrompt :: Graph -> CommunityMap -> Map CommunityId Double -> [CommunityId] -> Text
labelPrompt g commMap cohesion cids =
  case gCompositions g of
    Just comps | not (Map.null comps) ->
      renderPrompt compositionPreamble (map (formatCommunity g commMap cohesion (Just comps)) cids)
    _ ->
      renderPrompt legacyPreamble (map (formatCommunity g commMap cohesion Nothing) cids)
  where
    renderPrompt preamble sections = T.unlines $
      preamble ++
      [ ""
      , T.intercalate "\n" sections
      , "Respond ONLY with a JSON object mapping community IDs to labels."
      , "Example: {\"483\": \"Export Module\", \"484\": \"Config Parsing\"}"
      ]

-- | Preamble used when compositions are available.
compositionPreamble :: [Text]
compositionPreamble =
  [ "You are a code-and-knowledge architecture analyst. Given these communities of related nodes"
  , "(code and documentation), assign a concise 2-4 word label that names the CONCEPT that"
  , "unifies each community — not the most frequent word."
  ]

-- | The original preamble, kept for graphs without compositions.
legacyPreamble :: [Text]
legacyPreamble =
  [ "You are a code architecture analyst. Given these communities of related code nodes,"
  , "assign a concise 2-4 word label that describes each community's purpose."
  ]

-- | Corpus side of a top node in a composition-aware prompt.
data Corpus = CodeCorpus | DocCorpus | OtherCorpus
  deriving (Eq)

corpusOf :: FileType -> Corpus
corpusOf ft
  | ft == CodeFile        = CodeCorpus
  | isDocLikeFileType ft  = DocCorpus
  | otherwise             = OtherCorpus

-- | Format a single community for the labeling prompt. @Nothing@ compositions
-- selects the legacy flat format; a composition map without an entry for this
-- community also falls back to the flat format for that community.
formatCommunity :: Graph -> CommunityMap -> Map CommunityId Double -> Maybe CompositionMap -> CommunityId -> Text
formatCommunity g commMap cohesion mComps cid =
  case Map.lookup cid commMap of
    Nothing -> ""
    Just members ->
      let top = topNodes members
          coh = maybe "N/A" (T.pack . show) (Map.lookup cid cohesion)
          size = T.pack (show (length members))
          header extra = T.concat
            [ "Community ", T.pack (show cid), " (cohesion: ", coh, ", size: ", size, extra, "):" ]
          line name ns
            | null ns   = []
            | otherwise = ["\n  " <> name <> T.intercalate ", " ns]
          label n = toText (nodeLabel n)
          tagged tag corpus = [label n <> " (" <> tag <> ")" | n <- top, corpusOf (nodeFileType n) == corpus]
      in case mComps >>= Map.lookup cid of
        Just cc -> T.concat $
          [ header (", " <> compositionSummary cc) ]
          ++ line "Top code nodes: " (tagged "code" CodeCorpus)
          ++ line "Top doc nodes: " (tagged "doc" DocCorpus)
          ++ line "Top other nodes: " (tagged "other" OtherCorpus)
          ++ ["\n"]
        Nothing -> T.concat
          [ header ""
          , "\n  Top nodes: ", T.intercalate ", " (map label top)
          , "\n"
          ]
  where
    -- At most 10 members by descending degree; ties broken by node id so the
    -- prompt is deterministic.
    topNodes :: [NodeId] -> [Node]
    topNodes members = take 10
      [ n | (_, nid) <- sortOn (\(d, nid) -> (negate d, nid))
                          [(degree g nid, nid) | nid <- members, Map.member nid (gNodes g)]
          , Just n <- [Map.lookup nid (gNodes g)] ]

-- | The composition summary of a community header, e.g.
-- @composition: 12 code + 4 docs, 3 code↔doc links@.
compositionSummary :: CommunityComposition -> Text
compositionSummary cc = T.concat
  [ "composition: "
  , T.pack (show (ccCodeCount cc)), " code + "
  , T.pack (show (ccDocCount cc)), " docs, "
  , T.pack (show (ccCodeDocEdges cc)), " code↔doc links"
  ]

-- | Split community IDs into batches of given size.
batchCommunities :: [CommunityId] -> Int -> [[CommunityId]]
batchCommunities _ 0 = []
batchCommunities [] _ = []
batchCommunities cids size = take size cids : batchCommunities (drop size cids) size

-- | A persisted label-cache entry for a single community.
--
-- The cache is a last-run snapshot keyed by model: only entries whose
-- 'lceModel' equals the current labeling model are consulted, so a model
-- change invalidates every entry. 'lceFingerprint' and 'lceMembers' together
-- address the community's member set; 'lceLabeledAt' records when the label
-- was produced (ISO-8601 text).
data LabelCacheEntry = LabelCacheEntry
  { lceFingerprint :: !Text          -- ^ SHA-256 (hex) of sorted member NodeIds
  , lceMembers     :: ![NodeId]      -- ^ The community's member NodeIds
  , lceLabel       :: !Text          -- ^ The LLM-generated label
  , lceModel       :: !Text          -- ^ The labeling model that produced the label
  , lceLabeledAt   :: !Text          -- ^ ISO-8601 timestamp of labeling
  } deriving (Eq, Show)

-- | How a cached entry matched a new community.
data MatchKind
  = ExactMatch   -- ^ Sorted member set equals a cached entry exactly.
  | FuzzyMatch   -- ^ Bidirectional containment >= 0.8 against a cached entry.
  deriving (Eq, Show)

-- | The persisted label cache: a flat list of per-community entries.
--
-- Serialized as @<output>/cache/label-cache.json@ by the Infrastructure layer
-- (task 4.1). The UseCase treats this as a last-run snapshot: after a labeling
-- pass it is rewritten to contain exactly the current run's communities.
data LabelCacheFile = LabelCacheFile
  { lcfEntries :: [LabelCacheEntry]
  } deriving (Eq, Show)

instance ToJSON LabelCacheEntry where
  toJSON e = object
    [ "fingerprint" .= lceFingerprint e
    , "members"     .= lceMembers e
    , "label"       .= lceLabel e
    , "model"       .= lceModel e
    , "labeledAt"   .= lceLabeledAt e
    ]

instance FromJSON LabelCacheEntry where
  parseJSON = withObject "LabelCacheEntry" $ \v -> LabelCacheEntry
    <$> v .: "fingerprint"
    <*> v .: "members"
    <*> v .: "label"
    <*> v .: "model"
    <*> v .: "labeledAt"

instance ToJSON LabelCacheFile where
  toJSON (LabelCacheFile entries) = object ["entries" .= entries]

instance FromJSON LabelCacheFile where
  parseJSON = withObject "LabelCacheFile" $ \v -> LabelCacheFile <$> v .: "entries"

-- | SHA-256 (hex) of a community's sorted member NodeIds.
--
-- 'Set.toList' returns elements in ascending order, so the members are hashed
-- deterministically regardless of insertion order. A newline delimiter keeps
-- two members from merging across their boundary.
fingerprintOf :: Set NodeId -> Text
fingerprintOf members =
  T.pack (concatMap byteToHex (BS.unpack digest))
  where
    digest = hash (TE.encodeUtf8 (T.intercalate "\n" (Set.toList members))) :: BS.ByteString

-- | Hex-encode a single byte, zero-padding to two digits.
byteToHex :: Word8 -> String
byteToHex w =
  let s = showHex (fromIntegral w :: Integer) ""
  in if length s == 1 then '0' : s else s

-- | Containment ratio @|new ∩ old| / denom@, guarding divide-by-zero.
containmentRatio :: Int -> Int -> Double
containmentRatio _ 0 = 0.0
containmentRatio n d = fromIntegral n / fromIntegral d

-- | Size of the intersection between the new community and a cached entry's
-- members.
intersectionSizeOf :: Set NodeId -> LabelCacheEntry -> Int
intersectionSizeOf newMembers e =
  Set.size (Set.intersection newMembers (Set.fromList (lceMembers e)))

-- | Resolve a cached label for a new community.
--
-- The pipeline consults only entries recorded under the current model. An exact
-- fingerprint match short-circuits and wins over any fuzzy match. Otherwise the
-- best fuzzy candidate is chosen: the entry whose members satisfy the
-- bidirectional containment rule (both ratios >= 0.8) with the largest
-- intersection, tie-broken by the lowest community id.
--
-- 'LabelCacheEntry' carries no community id, so the caller passes entries in
-- ascending community-id order and this function treats the earliest matching
-- entry (lowest list position) as the lowest community id for the final
-- tie-break.
matchCommunity :: [LabelCacheEntry] -> Text -> Set NodeId -> Maybe (LabelCacheEntry, MatchKind)
matchCommunity entries model newMembers =
  let sameModel = filter (\e -> lceModel e == model) entries
      newFp     = fingerprintOf newMembers
  in case lookup newFp [(fingerprintOf (Set.fromList (lceMembers e)), e) | e <- sameModel] of
        Just e -> Just (e, ExactMatch)
        Nothing ->
          let indexed = zip [0 ..] sameModel
              scored  = map toScored indexed
              kept    = filter keep scored
          in case kept of
                [] -> Nothing
                _  -> case sortBy cmp kept of
                          ((_, _, e) :_) -> Just (e, FuzzyMatch)
                          []              -> Nothing
          where
            toScored :: (Int, LabelCacheEntry) -> (Int, Int, LabelCacheEntry)
            toScored (position, e) =
              let inter = intersectionSizeOf newMembers e
              in (inter, position, e)

            keep :: (Int, Int, LabelCacheEntry) -> Bool
            keep (inter, _, e) =
              let newSize = Set.size newMembers
                  oldSize = Set.size (Set.fromList (lceMembers e))
              in containmentRatio inter newSize >= 0.8
              && containmentRatio inter oldSize >= 0.8

            cmp :: (Int, Int, LabelCacheEntry) -> (Int, Int, LabelCacheEntry) -> Ordering
            cmp (i1, p1, _) (i2, p2, _)
              | i1 /= i2 = compare i2 i1
              | otherwise = compare p1 p2