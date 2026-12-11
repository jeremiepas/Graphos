{-# LANGUAGE OverloadedStrings #-}
-- | Per-community composition metadata (cluster-composition).
--
-- A leaf module holding only the 'CommunityComposition' record and its JSON
-- codec, so that 'Graphos.Domain.Graph.Core' can carry a typed
-- @gCompositions@ field without importing 'Graphos.Domain.Community' (which
-- itself depends on the graph core). The computation over a graph,
-- 'Graphos.Domain.Community.computeCompositions', lives with the rest of the
-- community algorithms and re-exports this record.
module Graphos.Domain.Community.Composition
  ( CommunityComposition(..)
  , CompositionMap
  , mixedRatioOf
  , isDocLikeFileType
  , isOtherFileType
  ) where

import Control.DeepSeq (NFData)
import Data.Aeson (ToJSON(..), FromJSON(..), withObject, object, (.=), (.:), (.:?))
import Data.Map.Strict (Map)
import Data.Text (Text)
import GHC.Generics (Generic)

import Graphos.Domain.Types.Graph (CommunityId)
import Graphos.Domain.Types.Node (FileType(..))

-- | What a community is made of: member counts by corpus, the most frequent
-- node kind, how balanced code and docs are, and how many @references@ edges
-- inside the community cross code and doc-like nodes.
data CommunityComposition = CommunityComposition
  { ccCodeCount    :: !Int          -- ^ members with 'CodeFile'
  , ccDocCount     :: !Int          -- ^ members with 'DocFile', 'PaperFile' or 'OfficeFile'
  , ccOtherCount   :: !Int          -- ^ members with 'ImageFile', 'VideoFile' or 'AudioFile'
  , ccDominantKind :: !(Maybe Text) -- ^ most frequent non-Nothing @nodeKind@
  , ccMixedRatio   :: !Double       -- ^ @min code doc / max code doc@ (0 when both are 0)
  , ccCodeDocEdges :: !Int          -- ^ @references@ edges crossing code and doc-like members
  } deriving (Eq, Show, Generic)

instance NFData CommunityComposition

-- | Compositions keyed by community id, as persisted under the @compositions@
-- key of @graph.json@.
type CompositionMap = Map CommunityId CommunityComposition

instance ToJSON CommunityComposition where
  toJSON c = object
    [ "code"           .= ccCodeCount c
    , "doc"            .= ccDocCount c
    , "other"          .= ccOtherCount c
    , "dominant_kind"  .= ccDominantKind c
    , "mixed_ratio"    .= ccMixedRatio c
    , "code_doc_edges" .= ccCodeDocEdges c
    ]

instance FromJSON CommunityComposition where
  parseJSON = withObject "CommunityComposition" $ \v -> CommunityComposition
    <$> v .: "code"
    <*> v .: "doc"
    <*> v .: "other"
    <*> v .:? "dominant_kind"  -- absent on legacy graphs
    <*> v .: "mixed_ratio"
    <*> v .: "code_doc_edges"

-- | @min code doc / max code doc@, 0 when neither side has members.
-- 0 means a pure community, 1 a perfectly balanced one.
mixedRatioOf :: Int -> Int -> Double
mixedRatioOf code doc = case max code doc of
  0  -> 0.0
  mx -> fromIntegral (min code doc) / fromIntegral mx

-- | Doc-like corpora counted together in 'ccDocCount'.
isDocLikeFileType :: FileType -> Bool
isDocLikeFileType ft = ft == DocFile || ft == PaperFile || ft == OfficeFile

-- | Media corpora counted in 'ccOtherCount'.
isOtherFileType :: FileType -> Bool
isOtherFileType ft = ft == ImageFile || ft == VideoFile || ft == AudioFile
