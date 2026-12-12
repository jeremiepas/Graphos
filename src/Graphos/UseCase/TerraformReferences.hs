{-# LANGUAGE OverloadedStrings #-}
-- | Terraform block references (terraform-hcl-extraction D4).
--
-- A Terraform module is a directory, not a file: @outputs.tf@ references
-- @aws_vpc.this@ declared in @main.tf@. A per-file extractor cannot see the
-- sibling files, so the tree-sitter conversion keeps the addresses each
-- block's expressions reference on its node (@extra.tf_references@, see
-- "Graphos.Infrastructure.Extract.TreeSitter.Terraform"), and this pure pass
-- runs once over the merged corpus:
--
--   * the declarations of a directory are the @Resource@, @DataSource@,
--     @Variable@, @Local@ and @ModuleCall@ nodes of its @.tf@ files, keyed by
--     their Terraform address (their label);
--   * every address a node of a @.tf@ or @.tfvars@ file references becomes
--     one @references@ edge to the declaration of that address in the same
--     directory. An address declared nowhere in the directory, or declared
--     twice outside override files (@override.tf@, @*_override.tf@), yields
--     no edge; a declaration in an override file is used only when no other
--     file declares the address.
--
-- The addresses stay on the nodes, so the incremental pipeline, which
-- rebuilds the corpus from the retained graph and the changed files, finds
-- them again. The pass replaces rather than adds: the @references@ edges
-- leaving a node of a @.tf@ / @.tfvars@ file (the retained graph's, resolved
-- against the old corpus) are dropped first, so a declaration that appeared
-- or disappeared in a changed sibling file moves the edge as a full build
-- would.
module Graphos.UseCase.TerraformReferences
  ( resolveTerraformReferences
  , terraformReferenceCount
  , terraformReferencesKey
  , declarationKinds
  ) where

import Data.Aeson (Value(..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.Char (toLower)
import Data.List (isSuffixOf, nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Short (toText)
import qualified Data.Vector as V
import System.FilePath (takeDirectory, takeExtension, takeFileName)

import Graphos.Domain.Types
  ( Node(..), Edge(..), EdgeId(..), Extraction(..), NodeId, Relation(..), Confidence(..) )

-- | The @extra@ key of the referenced addresses; the converter writes the
-- same key (@Terraform.tfReferencesKey@).
terraformReferencesKey :: Text
terraformReferencesKey = "tf_references"

-- | Node kinds a Terraform reference can end on (@output.N@ is not an
-- address an expression can use).
declarationKinds :: [Text]
declarationKinds = ["Resource", "DataSource", "Variable", "Local", "ModuleCall"]

-- | Add the @references@ edges of the Terraform nodes (see module header)
-- and return how many the corpus holds.
resolveTerraformReferences :: Extraction -> (Extraction, Int)
resolveTerraformReferences ext
  | Map.null refsBySource && Map.null stale = (ext, 0)
  | otherwise =
      ( ext { extractionEdges = Map.union (Map.difference (extractionEdges ext) stale) newEdges }
      , Map.size newEdges )
  where
    nodes = Map.elems (extractionNodes ext)
    fileOf n = normaliseFile (T.unpack (toText (nodeSourceFile n)))
    extOf f = map toLower (takeExtension f)

    -- the converter emits no `references` edge from a Terraform node, so
    -- every such edge is this pass's, possibly from an older corpus
    stale = Map.filter (\e -> edgeRelation e == References && isTerraformNode (edgeSource e))
                       (extractionEdges ext)
    isTerraformNode i = maybe False (\n -> extOf (fileOf n) `elem` [".tf", ".tfvars"])
                              (Map.lookup i (extractionNodes ext))

    -- (directory, address) -> [(in an override file, node id)]
    decls = Map.fromListWith (++)
      [ ((takeDirectory f, toText (nodeLabel n)), [(isOverride f, nodeId n)])
      | n <- nodes, let f = fileOf n, extOf f == ".tf"
      , Just k <- [nodeKind n], toText k `elem` declarationKinds ]

    refsBySource = Map.fromList
      [ ((nodeId n, takeDirectory f), refs)
      | n <- nodes, let f = fileOf n, extOf f `elem` [".tf", ".tfvars"]
      , let refs = referencedAddresses n, not (null refs) ]

    target dir addr = case Map.lookup (dir, addr) decls of
      Just ds -> case [ d | (False, d) <- ds ] of
        [d] -> Just d
        []  -> case ds of
          [(_, d)] -> Just d
          _        -> Nothing
        _   -> Nothing
      Nothing -> Nothing

    newEdges = Map.fromList
      [ (edgeId e, e)
      | ((src, dir), refs) <- Map.toList refsBySource
      , tgt <- nub (mapMaybe (target dir) refs), tgt /= src
      , let e = referencesEdge src tgt ]

-- | The @references@ edges leaving a node of a @.tf@ / @.tfvars@ file.
terraformReferenceCount :: Extraction -> Int
terraformReferenceCount ext = Map.size (Map.filter isTf (extractionEdges ext))
  where
    isTf e = edgeRelation e == References
      && maybe False (\n -> map toLower (takeExtension (T.unpack (toText (nodeSourceFile n)))) `elem` [".tf", ".tfvars"])
               (Map.lookup (edgeSource e) (extractionNodes ext))

-- | The addresses a node's @extra@ lists under 'terraformReferencesKey'.
referencedAddresses :: Node -> [Text]
referencedAddresses n = case nodeExtra n of
  Just (Object o) | Just (Array xs) <- KM.lookup (Key.fromText terraformReferencesKey) o ->
    [ t | String t <- V.toList xs ]
  _ -> []

-- | @override.tf@ and @*_override.tf@ merge into the blocks they redeclare.
isOverride :: FilePath -> Bool
isOverride f = let b = takeFileName f in b == "override.tf" || "_override.tf" `isSuffixOf` b

-- | A @references@ edge of the shape the converter emits
-- (@Convert.mkReferencesEdge@).
referencesEdge :: NodeId -> NodeId -> Edge
referencesEdge src tgt = Edge
  { edgeId = EdgeId (src <> "->ref:" <> tgt)
  , edgeSource = src
  , edgeTarget = tgt
  , edgeRelation = References
  , edgeConfidence = Confidence 1.0
  , edgeWeight = 1.0
  , edgeExtra = Nothing
  }

-- | A path without a leading @./@, so @./main.tf@ and @main.tf@ share a
-- directory.
normaliseFile :: FilePath -> FilePath
normaliseFile ('.' : '/' : rest) = normaliseFile rest
normaliseFile p = p
