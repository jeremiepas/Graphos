{-# LANGUAGE StrictData #-}
module Graphos.Domain.Types.Graph
  ( -- * Extraction types
    Extraction(..)
  , ExtractionError(..)
  , PendingCall(..)
  , PendingScope(..)
  , emptyExtraction
  , extractionFromLists
  , extNodes
  , extEdges

     -- * Graph types
   , LabeledGraph(..)


     -- * Community types
   , CommunityId
   , CommunityMap
   , CohesionMap
   , NullModel(..)

    -- * Push mode
  , PushMode(..)

    -- * Diff types
  , GraphDiff(..)

    -- * Hyperedge types (legacy)
  , Hyperedge(..)
  ) where

import Control.DeepSeq (NFData(..))
import Data.Aeson (ToJSON(..), FromJSON(..), object, (.=), (.:), (.:?), (.!=), withObject, withText, Value(..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)

import Graphos.Domain.Types.Node (NodeId, Node(..))
import Graphos.Domain.Types.Edge (EdgeId(..), Edge(..), Confidence, Relation)

type CommunityId = Int

type CommunityMap = Map CommunityId [NodeId]

type CohesionMap = Map CommunityId Double

-- | Null models for the weighted modularity baseline (AVI-535 §5).
--
-- Both are degree-preserving configuration null models; they differ only in how
-- self-loops and cross-community edges are counted (undirected vs. directed).
data NullModel
  = DefaultNullModel        -- ^ Undirected degree-preserving configuration null model (§5.1)
  | DirectedNullModel       -- ^ Directed degree-preserving configuration null model (§5.3)
  deriving (Eq, Show, Generic)

instance ToJSON NullModel where
  toJSON DefaultNullModel = String "degree_config_undirected"
  toJSON DirectedNullModel = String "degree_config_directed"

instance FromJSON NullModel where
  parseJSON (String s) = case s of
    "degree_config_undirected" -> pure DefaultNullModel
    "degree_config_directed"   -> pure DirectedNullModel
    _                        -> fail ("unknown NullModel tag: " ++ T.unpack s)
  parseJSON _                = fail "expected a string tag for NullModel"

instance NFData NullModel

data Extraction = Extraction
  { extractionNodes  :: !(Map NodeId Node)
  , extractionEdges  :: !(Map EdgeId Edge)
  , extractionErrors :: ![ExtractionError]
  , extractionPendingCalls :: ![PendingCall]
    -- ^ Calls to an imported name whose callee definition lives in another
    -- file (function-call-graph D2). Resolved against the merged corpus by
    -- 'Graphos.UseCase.CallResolution.resolvePendingCalls' before the graph
    -- is built; never written to @graph.json@.
  } deriving (Eq, Show, Generic)

instance NFData Extraction

-- | A @calls@ edge whose callee is bound by an import (function-call-graph
-- D2). The extractor emitted the edge @caller -> importTarget@ (edge id
-- @caller->call:importTarget@); the build stage retargets it to the
-- definition named 'pcCallee' in the imported file when that file is in the
-- corpus and declares exactly one definition of that name.
--
-- A record with 'pcCandidates' (haskell-call-edges D3/D4) has no edge yet:
-- the extractor names every module the caller's imports make a candidate
-- for the name, and the build stage adds the edge only when exactly one of
-- those modules declares it. Tree-sitter records leave the list empty.
--
-- A record of scope 'ScopeIncludes' (c-declaration-prototypes D5) has no
-- edge yet either: a C/C++ call to a name the file neither defines nor
-- binds. 'pcImportTarget' is the caller file's module node; the build stage
-- looks the name up in the transitive closure of that file's in-corpus
-- @#include@ targets.
data PendingCall = PendingCall
  { pcCaller       :: !NodeId  -- ^ node of the calling definition
  , pcImportTarget :: !NodeId  -- ^ target the extractor gave the edge (the import's module node; the caller's module node for 'ScopeIncludes')
  , pcCallee       :: !Text    -- ^ the callee's name in the imported file (original name of a renamed import)
  , pcCandidates   :: ![NodeId]
    -- ^ module nodes that may define the callee (Haskell name-matched
    -- calls); empty for a record whose edge the extractor already emitted
  , pcRelation     :: !(Maybe Relation)
    -- ^ 'Nothing': the import-bound record above. @Just Calls@ / @Just
    -- References@: a COBOL @CALL "name"@ / @SET … TO ENTRY "name"@ site
    -- (cobol-language-support D5). No edge exists yet; the build stage looks
    -- the literal 'pcCallee' up among the programs of the corpus, nearest
    -- scope first, and adds one edge of that relation. 'pcImportTarget' is
    -- the caller's own file module node, unused.
  , pcScope        :: !PendingScope
    -- ^ how the build stage resolves a record without 'pcRelation'
    -- (c-declaration-prototypes D5)
  } deriving (Eq, Ord, Show, Generic)

instance NFData PendingCall

-- | How a 'PendingCall' is resolved (c-declaration-prototypes D5).
data PendingScope
  = ScopeImport      -- ^ edge emitted to the import's module node, retargeted to its single definition
  | ScopeCandidates  -- ^ no edge yet; exactly one of 'pcCandidates' must declare the name
  | ScopeIncludes    -- ^ no edge yet; looked up through the caller file's include closure
  deriving (Eq, Ord, Show, Enum, Bounded, Generic)

instance NFData PendingScope

-- | The scope a record written without a @scope@ key had: the candidate
-- list told the two older scopes apart.
impliedScope :: [NodeId] -> PendingScope
impliedScope cs = if null cs then ScopeImport else ScopeCandidates

instance ToJSON PendingCall where
  toJSON pc = object $
    [ "caller" .= pcCaller pc
    , "target" .= pcImportTarget pc
    , "callee" .= pcCallee pc
    ] ++ [ "candidates" .= pcCandidates pc | not (null (pcCandidates pc)) ]
      ++ [ "relation" .= r | Just r <- [pcRelation pc] ]
      ++ [ "scope" .= scopeName (pcScope pc) | pcScope pc /= impliedScope (pcCandidates pc) ]
    where
      scopeName s = case s of
        ScopeImport     -> "import" :: Text
        ScopeCandidates -> "candidates"
        ScopeIncludes   -> "includes"

instance FromJSON PendingCall where
  parseJSON = withObject "PendingCall" $ \v -> do
    caller <- v .: "caller"
    target <- v .: "target"
    callee <- v .: "callee"
    cands  <- v .:? "candidates" .!= []
    rel    <- v .:? "relation"
    scope  <- v .:? "scope"
    sc <- case scope :: Maybe Text of
      Nothing           -> pure (impliedScope cands)
      Just "import"     -> pure ScopeImport
      Just "candidates" -> pure ScopeCandidates
      Just "includes"   -> pure ScopeIncludes
      Just other        -> fail ("unknown pending call scope " ++ T.unpack other)
    pure (PendingCall caller target callee cands rel sc)

-- | A non-fatal extraction failure for one file (custom-extractors 1.4).
--
-- Recorded on 'Extraction' instead of aborting the build: one file's failing
-- extractor must never prevent the other files from contributing. The message
-- is human-readable (non-zero exit, timeout, invalid JSON, ABI mismatch, …).
data ExtractionError = ExtractionError
  { eeFile      :: !FilePath  -- ^ repository-relative path of the failing file
  , eeExtractor :: !Text      -- ^ extractor that failed (mode name, grammar, or extension)
  , eeMessage   :: !Text      -- ^ human-readable failure reason
  } deriving (Eq, Show, Generic)

instance NFData ExtractionError

instance ToJSON ExtractionError where
  toJSON err = object
    [ "file"      .= eeFile err
    , "extractor" .= eeExtractor err
    , "message"   .= eeMessage err
    ]

instance FromJSON ExtractionError where
  parseJSON = withObject "ExtractionError" $ \v -> ExtractionError
    <$> v .: "file"
    <*> v .: "extractor"
    <*> v .: "message"

emptyExtraction :: Extraction
emptyExtraction = Extraction
  { extractionNodes = Map.empty
  , extractionEdges = Map.empty
  , extractionErrors = []
  , extractionPendingCalls = []
  }

extractionFromLists :: [Node] -> [Edge] -> Extraction
extractionFromLists nodes edges = Extraction
  { extractionNodes = Map.fromList [(nodeId n, n) | n <- nodes]
  , extractionEdges = Map.fromList [(edgeId e, e) | e <- edges]
  , extractionErrors = []
  , extractionPendingCalls = []
  }

extNodes :: Extraction -> Map NodeId Node
extNodes = extractionNodes

extEdges :: Extraction -> Map EdgeId Edge
extEdges = extractionEdges

instance ToJSON Extraction where
  toJSON e = object $
    [ "nodes" .= extractionNodes e
    , "edges" .= extractionEdges e
    ] ++ [ "errors" .= extractionErrors e | not (null (extractionErrors e)) ]

instance FromJSON Extraction where
  parseJSON = withObject "Extraction" $ \v -> Extraction
    <$> v .: "nodes"
    <*> v .: "edges"
    <*> v .:? "errors" .!= []
    <*> pure []

data LabeledGraph = LabeledGraph
  { gNodes  :: !(Map NodeId Node)
  , gEdges  :: !(Map EdgeId Edge)
  , gAdjFwd :: !(Map NodeId (Set NodeId))
  , gAdjBack :: !(Map NodeId (Set NodeId))
  } deriving (Eq, Show, Generic)

instance NFData LabeledGraph

instance ToJSON LabeledGraph where
  toJSON g = object
    [ "nodes"   .= gNodes g
    , "edges"   .= gEdges g
    , "adj_fwd" .= gAdjFwd g
    , "adj_back" .= gAdjBack g
    ]

instance FromJSON LabeledGraph where
  parseJSON = withObject "LabeledGraph" $ \v -> LabeledGraph
    <$> v .: "nodes"
    <*> v .: "edges"
    <*> v .: "adj_fwd"
    <*> v .: "adj_back"

data PushMode
  = FullPush
  | SubgraphPush
  | CommunityPush
  deriving (Eq, Show, Generic, Ord, Bounded, Enum)

instance NFData PushMode

instance ToJSON PushMode where
  toJSON FullPush      = "full"
  toJSON SubgraphPush  = "subgraph"
  toJSON CommunityPush = "community"

instance FromJSON PushMode where
  parseJSON = withText "PushMode" $ \t -> case t of
    "full"      -> pure FullPush
    "subgraph"  -> pure SubgraphPush
    "community" -> pure CommunityPush
    _           -> fail $ "Unknown push mode: " ++ T.unpack t

data GraphDiff = GraphDiff
  { diffAddedNodes   :: !(Map NodeId Node)
  , diffRemovedNodes  :: !(Map NodeId Node)
  , diffAddedEdges   :: !(Map EdgeId Edge)
  , diffRemovedEdges  :: !(Map EdgeId Edge)
  } deriving (Eq, Show, Generic)

instance NFData GraphDiff

data Hyperedge = Hyperedge
  { hyperedgeId          :: !Text
  , hyperedgeLabel       :: !Text
  , hyperedgeNodes       :: ![NodeId]
  , hyperedgeRelation    :: !Text
  , hyperedgeConfidence  :: !Confidence
  } deriving (Eq, Show, Generic)

instance NFData Hyperedge

instance ToJSON Hyperedge where
  toJSON h = object
    [ "id"               .= hyperedgeId h
    , "label"            .= hyperedgeLabel h
    , "nodes"            .= hyperedgeNodes h
    , "relation"         .= hyperedgeRelation h
    , "confidence"       .= hyperedgeConfidence h
    ]

instance FromJSON Hyperedge where
  parseJSON = withObject "Hyperedge" $ \v -> Hyperedge
    <$> v .: "id"
    <*> v .: "label"
    <*> v .: "nodes"
    <*> v .: "relation"
    <*> v .: "confidence"