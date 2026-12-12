-- | The node → conversations reverse index and the discussed-node boost
-- (conversation-reverse-index, tasks 1.1, 1.2, 3.1, 3.2): the index is the
-- inversion of every conversation's referenced nodes after any sequence of
-- additions, restores and code-graph mutations, and history-aware selection
-- boosts discussed code nodes, capped, without touching history-excluded
-- selection.
module Graphos.UseCase.ConversationReverseIndexSpec (spec) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Text.Short (fromText)
import Data.Time (UTCTime(..), addUTCTime, fromGregorian, secondsToDiffTime, formatTime, defaultTimeLocale)
import Test.Hspec
import Test.QuickCheck hiding (Confidence, label)

import Graphos.Domain.Analysis (analyze)
import Graphos.Domain.Config.Temporal (HistoryBoostConfig(..), defaultHistoryBoostConfig, defaultTemporalConfig)
import Graphos.Domain.Context (ConversationNode(..), SelectedContext(..), budgetForComplexity)
import Graphos.Domain.Graph (Graph, buildGraph, degree, gNodes)
import Graphos.Domain.Graph.Analysis (toCachedFGL)
import Graphos.Domain.Graph.Index (buildIndexWithLabels)
import Graphos.Domain.Types (Node(..), Edge(..), EdgeId(..), FileType(..), Relation(..), Confidence(..)
                            , CommunityMap, extractionFromLists)
import Graphos.UseCase.Conversation
import Graphos.UseCase.LiveGraph
import Graphos.UseCase.SelectContext
  ( Recency(..), DiscussedBoost(..), noDiscussedBoost, discussedFactor
  , selectContextClassified, selectContextClassifiedWith )
import Graphos.UseCase.Temporal (parseCaptureTimestamp)

-- ───────────────────────────────────────────────
-- Fixtures
-- ───────────────────────────────────────────────

-- | 2026-04-17T18:00:00Z
refTime :: UTCTime
refTime = UTCTime (fromGregorian 2026 4 17) (secondsToDiffTime (18 * 3600))

stamp :: Double -> T.Text
stamp hoursBefore = T.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H%M%SZ"
                              (addUTCTime (realToFrac (negate hoursBefore * 3600)) refTime))

codeNode :: T.Text -> T.Text -> Node
codeNode nid label = Node
  { nodeId = nid, nodeLabel = fromText label, nodeFileType = CodeFile
  , nodeSourceFile = fromText "src/Scoring.hs", nodeSource = Nothing
  , nodeLineStart = Nothing, nodeLineEnd = Nothing, nodeCommunityId = Nothing
  , nodeDegree = Nothing, nodeIsBridge = Nothing, nodeExtra = Nothing
  , nodeKind = Nothing, nodeSignature = Nothing, nodePresentBits = 0 }

mkEdge :: T.Text -> T.Text -> Edge
mkEdge s t = Edge (EdgeId (s <> "->" <> t)) s t Calls 1.0 (Confidence 1.0) Nothing

conv :: T.Text -> T.Text -> [T.Text] -> ConversationNode
conv cid ts nodes = ConversationNode
  { convId = cid, convQuestion = "what about it", convSummary = "s"
  , convTimestamp = ts, convRelevantNodes = nodes, convTokensUsed = 0 }

liveOf :: Graph -> CommunityMap -> LiveGraph
liveOf g comms = mkLiveGraph g (buildIndexWithLabels g comms Map.empty) (toCachedFGL g) comms
                             Map.empty Map.empty (analyze g comms Map.empty)

-- | Two code nodes matching "scoring" equally ("n_a" first on a tie), a
-- third unrelated one, all in one community.
twinGraph :: Graph
twinGraph = buildGraph False (extractionFromLists
  [ codeNode "n_a" "scoringAlpha", codeNode "n_b" "scoringBeta", codeNode "n_c" "renderPage" ]
  [ mkEdge "n_c" "n_a", mkEdge "n_c" "n_b" ])

twinComms :: CommunityMap
twinComms = Map.fromList [(1, ["n_a", "n_b", "n_c"])]

-- | Selected node ids, in selection order.
selectedIds :: DiscussedBoost -> Bool -> LiveGraph -> T.Text -> [T.Text]
selectedIds boost hist live q =
  let sctx = if hist then lgHistorySelection live else lgSelection live
      (_, (ctx, _)) = selectContextClassifiedWith boost (RecencyAt defaultTemporalConfig refTime)
                        maxBound hist sctx q (`budgetForComplexity` 3000)
  in map fst (scNodes ctx)

-- ───────────────────────────────────────────────
-- Random operation sequences
-- ───────────────────────────────────────────────

nodePool :: [T.Text]
nodePool = [ "n" <> T.pack (show i) | i <- [1 .. 6 :: Int] ]

genConv :: Gen ConversationNode
genConv = do
  cid <- elements [ "conv_" <> T.pack (show i) | i <- [1 .. 5 :: Int] ]
  hours <- chooseInt (0, 2000)
  ts <- frequency [(5, pure (stamp (fromIntegral hours))), (1, pure "not a date")]
  refs <- listOf (elements (nodePool ++ ["ghost", "conv_1"]))
  pure (conv cid ts refs)

data Op = AddOne ConversationNode | Restore [ConversationNode] | Mutate [T.Text]
  deriving Show

instance Arbitrary Op where
  arbitrary = frequency
    [ (4, AddOne <$> genConv)
    , (2, Restore <$> listOf genConv)
    , (1, Mutate <$> sublistOf nodePool) ]

applyOp :: LiveGraph -> Op -> LiveGraph
applyOp lg (AddOne c) = addConversationLive c lg
applyOp lg (Restore cs) = fst (restoreConversations cs lg)
applyOp lg (Mutate keep) =
  refreshDerived True (buildGraph False (extractionFromLists [ codeNode n n | n <- keep ] [])) lg

baseLive :: LiveGraph
baseLive = liveOf (buildGraph False (extractionFromLists [ codeNode n n | n <- nodePool ] []))
                  (Map.fromList [(1, nodePool)])

invariant :: LiveGraph -> Property
invariant lg =
  let o = lgOverlay lg
  in coReverse o === invertReferences (Map.elems (coConversations o))
     .&&. lgDiscussed lg === discussedTimes o

-- ───────────────────────────────────────────────
-- Spec
-- ───────────────────────────────────────────────

spec :: Spec
spec = describe "Conversation reverse index (conversation-reverse-index)" $ do
  describe "reverse map" $ do
    it "equals the inversion of every conversation's referenced nodes after any additions (QuickCheck)" $
      property $ \(NonEmpty steps) -> forAll (vectorOf (length steps) genConv) $ \convs ->
        let pick (single, c) (o, cm)
              | single    = addConversationToState c o cm
              | otherwise = addConversationsToState [c, c { convRelevantNodes = take 1 (convRelevantNodes c) }] o cm
            (overlay, _) = foldr pick (emptyOverlay, Map.empty) (zip (steps :: [Bool]) convs)
        in coReverse overlay === invertReferences (Map.elems (coConversations overlay))

    it "is maintained by every LiveGraph producer: add, restore and code-graph mutations (QuickCheck)" $
      property $ \ops -> conjoin (map invariant (scanl applyOp baseLive ops))

    it "replaces the references of a conversation recorded again under the same id" $ do
      let (o1, cm1) = addConversationToState (conv "c1" (stamp 1) ["n1", "n2"]) emptyOverlay Map.empty
          (o2, _) = addConversationToState (conv "c1" (stamp 1) ["n3"]) o1 cm1
      coReverse o2 `shouldBe` Map.fromList [("n3", Set.singleton "c1")]

    it "returns the conversations of a node newest first, undated ones last" $ do
      let convs = [ conv "c_old" (stamp 48) ["n1"], conv "c_new" (stamp 1) ["n1", "n2"]
                  , conv "c_undated" "sometime" ["n1"], conv "c_other" (stamp 0) ["n2"] ]
          (o, _) = addConversationsToState convs emptyOverlay Map.empty
      map convId (conversationsForNode "n1" o) `shouldBe` ["c_new", "c_old", "c_undated"]
      map convId (conversationsForNode "n9" o) `shouldBe` []

    it "keeps a deleted node's conversations and serves them again when it is re-created" $ do
      let live1 = addConversationLive (conv "c1" (stamp 2) ["n_b"]) (liveOf twinGraph twinComms)
          gone = buildGraph False (extractionFromLists [codeNode "n_a" "scoringAlpha"] [])
          live2 = refreshDerived True gone live1
          live3 = refreshDerived True twinGraph live2
      map convId (conversationsForNode "n_b" (lgOverlay live2)) `shouldBe` ["c1"]
      Map.member "n_b" (gNodes (lgGraph live2)) `shouldBe` False
      map convId (conversationsForNode "n_b" (lgOverlay live3)) `shouldBe` ["c1"]
      Map.keys (lgDiscussed live2) `shouldBe` ["n_b"]
      Map.keys (lgDiscussed live3) `shouldBe` ["n_b"]
      Map.member "n_b" (gNodes (lgHistory live3)) `shouldBe` True

    it "restores the index from conversations of an earlier session" $ do
      let (live, _) = restoreConversations [conv "c1" (stamp 30) ["n_a", "gone"], conv "c2" (stamp 3) ["n_a"]]
                                           (liveOf twinGraph twinComms)
      map convId (conversationsForNode "n_a" (lgOverlay live)) `shouldBe` ["c2", "c1"]
      map convId (conversationsForNode "gone" (lgOverlay live)) `shouldBe` ["c1"]
      Map.map length (lgDiscussed live) `shouldBe` Map.fromList [("gone", 1), ("n_a", 2)]

    it "leaves code node degrees untouched" $ do
      let live0 = liveOf twinGraph twinComms
          live = addConversationLive (conv "c1" (stamp 1) ["n_a", "n_b"]) live0
      map (degree (lgGraph live)) ["n_a", "n_b", "n_c"]
        `shouldBe` map (degree (lgGraph live0)) ["n_a", "n_b", "n_c"]

  describe "discussed-node boost" $ do
    it "ranks a node discussed 1 day before the reference time above an equal undiscussed one (Recently discussed node ranks higher)" $ do
      let live0 = liveOf twinGraph twinComms
          live = addConversationLive (conv "c1" (stamp 24) ["n_b"]) live0
          boosted = selectedIds (discussedBoost defaultHistoryBoostConfig live) True live "scoring"
          plain = selectedIds noDiscussedBoost True live "scoring"
          rank x xs = length (takeWhile (/= x) xs)
      -- without the boost the tie keeps ascending id order
      rank "n_a" plain `shouldSatisfy` (< rank "n_b" plain)
      rank "n_b" boosted `shouldSatisfy` (< rank "n_a" boosted)

    it "caps the factor at exactly 2.0 for twenty conversations of the last hour (Boost capped)" $ do
      let convs = [ conv (T.pack ("c" ++ show i)) (stamp (fromIntegral i / 30)) ["n_a"] | i <- [1 .. 20 :: Int] ]
          live = foldl (flip addConversationLive) (liveOf twinGraph twinComms) convs
          times = Map.findWithDefault [] "n_a" (lgDiscussed live)
      length times `shouldBe` 20
      discussedFactor defaultHistoryBoostConfig (RecencyAt defaultTemporalConfig refTime) times `shouldBe` 2.0

    it "is min(cap, 1 + weight * sum of recency boosts), 1.0 without conversations" $ do
      let recency = RecencyAt defaultTemporalConfig refTime
      discussedFactor defaultHistoryBoostConfig recency [] `shouldBe` 1.0
      -- captured at the reference time: recency boost 2.0, 1 + 0.25 * 2.0
      discussedFactor defaultHistoryBoostConfig recency [Just refTime] `shouldBe` 1.5
      -- unparsable timestamps count 1.0
      discussedFactor defaultHistoryBoostConfig recency [Nothing] `shouldBe` 1.25
      discussedFactor (HistoryBoostConfig 1 10) NoRecency [Nothing, Just refTime] `shouldBe` 3.0
      parseCaptureTimestamp (stamp 0) `shouldBe` Just refTime

    it "applies no boost without history, matching a selection over the graph with no conversations (No boost without history)" $
      property $ forAll (listOf genConv) $ \convs ->
        forAll (elements ["scoring", "render page", "how does the architecture work", "n1 n2"]) $ \q ->
        let live0 = liveOf twinGraph twinComms
            convOn c = c { convRelevantNodes = ["n_a", "n_b"] ++ convRelevantNodes c }
            liveConv = foldl (flip addConversationLive) live0 (map convOn convs)
        in selectedIds (discussedBoost defaultHistoryBoostConfig liveConv) False liveConv q
             === selectedIds noDiscussedBoost False live0 q

    it "equals selectContextClassified with noDiscussedBoost" $ do
      let live = addConversationLive (conv "c1" (stamp 24) ["n_b"]) (liveOf twinGraph twinComms)
          run hist = selectContextClassified (RecencyAt defaultTemporalConfig refTime) maxBound hist
                       (lgHistorySelection live) "scoring" (`budgetForComplexity` 3000)
      map fst (scNodes (fst (snd (run True)))) `shouldBe` selectedIds noDiscussedBoost True live "scoring"
