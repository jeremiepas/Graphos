{-# LANGUAGE StrictData #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
module Graphos.Domain.Types.Edge
  ( -- * Edge types
    EdgeId(..)
  , Edge(..)
  , Relation(..)
  , relationToText
  , textToRelation
  , Confidence(..)
    -- * Relations absorbed by a kept edge (anonymous-and-module-level-callers)
  , alsoRelations
  , edgeCarries
  , absorbEdge
  ) where

import Control.DeepSeq (NFData(..))
import Data.Aeson (ToJSON(..), FromJSON(..), ToJSONKey, FromJSONKey, Value(..), object, (.=), (.:), (.:?), withObject, withText, withScientific)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.List (nub, sortOn)
import Data.Maybe (mapMaybe)
import qualified Data.Vector as V
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)

import Graphos.Domain.Types.Node (NodeId)

newtype EdgeId = EdgeId Text
  deriving (Eq, Show, Generic, Ord, ToJSONKey, FromJSONKey)

instance NFData EdgeId

instance ToJSON EdgeId where
  toJSON (EdgeId t) = toJSON t

instance FromJSON EdgeId where
  parseJSON = withText "EdgeId" (pure . EdgeId)

data Relation
  = Calls
  | Imports
  | Extends
  | Implements
  | References
  | Contains
  | DependsOn
  | Inferred
  -- Spec-artifact relations (spec-graph-verification):
  | Refines
  | ConflictsWith
  | Satisfies
  | Supersedes
  | Constrains
  | Documents
  -- Intent-graph relations (intent-graph-verification):
  | Tests
  | Maps
  deriving (Eq, Show, Generic, Ord, Bounded, Enum)

instance NFData Relation

instance ToJSON Relation where
  toJSON = toJSON . relationToText

instance FromJSON Relation where
  parseJSON = withText "Relation" $ \t ->
    case textToRelation t of
      Just r  -> pure r
      Nothing -> fail $ "Unknown relation: " ++ T.unpack t

relationToText :: Relation -> Text
relationToText = \case
  Calls      -> "calls"
  Imports    -> "imports"
  Extends    -> "extends"
  Implements -> "implements"
  References -> "references"
  Contains   -> "contains"
  DependsOn  -> "depends_on"
  Inferred   -> "inferred"
  Refines       -> "refines"
  ConflictsWith -> "conflicts_with"
  Satisfies     -> "satisfies"
  Supersedes    -> "supersedes"
  Constrains    -> "constrains"
  Documents     -> "documents"
  Tests         -> "tests"
  Maps          -> "maps"

textToRelation :: Text -> Maybe Relation
textToRelation = \case
  "calls"       -> Just Calls
  "imports"     -> Just Imports
  "extends"     -> Just Extends
  "implements"  -> Just Implements
  "references"  -> Just References
  "contains"    -> Just Contains
  "depends_on"  -> Just DependsOn
  "inferred"   -> Just Inferred
  "refines"        -> Just Refines
  "conflicts_with" -> Just ConflictsWith
  "satisfies"      -> Just Satisfies
  "supersedes"     -> Just Supersedes
  "constrains"     -> Just Constrains
  "documents"      -> Just Documents
  "tests"          -> Just Tests
  "maps"           -> Just Maps
  _            -> Nothing

newtype Confidence = Confidence Double
  deriving (Eq, Show, Generic, Ord)

instance NFData Confidence

instance ToJSON Confidence where
  toJSON (Confidence d) = toJSON d

instance FromJSON Confidence where
  parseJSON = withScientific "Confidence" $ \n -> pure (Confidence (realToFrac n))

data Edge = Edge
  { edgeId        :: !EdgeId
  , edgeSource    :: !NodeId
  , edgeTarget    :: !NodeId
  , edgeRelation  :: !Relation
  , edgeWeight    :: !Double
  , edgeConfidence :: !Confidence
  , edgeExtra       :: !(Maybe Value)
  } deriving (Eq, Ord, Show, Generic)

instance NFData Edge

instance ToJSON Edge where
  toJSON e = object
    [ "id"         .= edgeId e
    , "source"     .= edgeSource e
    , "target"     .= edgeTarget e
    , "relation"   .= edgeRelation e
    , "weight"     .= edgeWeight e
    , "confidence" .= edgeConfidence e
    , "extra"      .= edgeExtra e
    ]

instance FromJSON Edge where
  parseJSON = withObject "Edge" $ \v -> Edge
    <$> v .:  "id"
    <*> v .:  "source"
    <*> v .:  "target"
    <*> v .:  "relation"
    <*> v .:  "weight"
    <*> v .:  "confidence"
    <*> v .:? "extra"

-- ───────────────────────────────────────────────
-- Absorbed relations (anonymous-and-module-level-callers, D4)
-- ───────────────────────────────────────────────

-- | Key of the 'edgeExtra' object that lists the relations an edge stands
-- for besides its own: the relations of the edges the built graph dropped in
-- its favour because they had the same source and target.
alsoRelationsKey :: Key.Key
alsoRelationsKey = Key.fromText "also_relations"

-- | The relations recorded under @extra.also_relations@; empty when the key
-- is absent, and unknown names are ignored.
alsoRelations :: Edge -> [Relation]
alsoRelations e = case edgeExtra e of
  Just (Object km) | Just (Array xs) <- KM.lookup alsoRelationsKey km ->
    mapMaybe (\v -> case v of String t -> textToRelation t; _ -> Nothing) (V.toList xs)
  _ -> []

-- | Whether an edge stands for a relation: its own, or one it absorbed.
edgeCarries :: Relation -> Edge -> Bool
edgeCarries r e = edgeRelation e == r || r `elem` alsoRelations e

-- | The edge kept for a @(source, target)@ pair, recording the @calls@
-- relation of a dropped edge (its own or one it had absorbed) when the kept
-- edge is not itself a @calls@ edge. The kept edge's relation, id, weight and
-- confidence are unchanged; an edge that absorbs no call is returned as is.
-- The list stays sorted and without duplicates, so the result does not
-- depend on the order in which edges are folded. A kept edge whose @extra@
-- is a non-object JSON value is returned unchanged (no such edge is
-- produced today).
absorbEdge :: Edge -> Edge -> Edge
absorbEdge kept dropped
  | edgeRelation kept == Calls = kept
  | not (edgeCarries Calls dropped) = kept
  | Calls `elem` alsoRelations kept = kept
  | otherwise = case edgeExtra kept of
      Nothing          -> kept { edgeExtra = Just (Object (KM.singleton alsoRelationsKey (list [Calls]))) }
      Just (Object km) -> kept { edgeExtra = Just (Object (KM.insert alsoRelationsKey (list (Calls : alsoRelations kept)) km)) }
      Just _           -> kept
  where
    list rs = toJSON (map relationToText (nub (sortOn relationToText rs)))