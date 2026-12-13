{-# LANGUAGE OverloadedStrings #-}
module Graphos.Domain.Graph.MutationSpec where

import Test.Hspec
import Data.Text (Text)
import Data.Text.Short (fromText)
import qualified Data.Map.Strict as Map

import Graphos.Domain.Types
import Graphos.Domain.Graph
import Graphos.Domain.Graph.Mutation (rebuildAdjacency)

node :: Text -> Node
node nid = Node
  { nodeId           = nid
  , nodeLabel        = fromText nid
  , nodeFileType     = CodeFile
  , nodeSourceFile   = fromText "test.hs"
  , nodeSource       = Nothing
  , nodeCommunityId  = Nothing
  , nodeDegree       = Nothing
  , nodeIsBridge     = Nothing
  , nodeExtra        = Nothing
  , nodeLineStart    = Just 1
  , nodeLineEnd      = Nothing
  , nodeKind         = Nothing
  , nodeSignature    = Nothing
  , nodePresentBits  = 0
  }

edge :: Text -> Text -> Edge
edge s t = Edge
  { edgeId        = EdgeId (s <> "->" <> t)
  , edgeSource    = s
  , edgeTarget    = t
  , edgeRelation  = Calls
  , edgeWeight    = 1.0
  , edgeConfidence = Confidence 1.0
  , edgeExtra     = Nothing
  }

spec :: Spec
spec = do
  describe "deleteNodeIncident canonical adjacency" $ do
    it "matches rebuildAdjacency after deletion (directed)" $ do
      let dir = True
          ns = [node "a", node "b", node "c", node "d"]
          es = [edge "a" "b", edge "b" "c", edge "c" "d", edge "d" "b"]
          g  = buildGraph dir (extractionFromLists ns es)
          (g', _) = deleteNodeIncident "b" g
          canon = rebuildAdjacency g'
      gAdjFwd g' `shouldBe` gAdjFwd canon
      gAdjBack g' `shouldBe` gAdjBack canon
    it "matches rebuildAdjacency after deletion (undirected)" $ do
      let dir = False
          ns = [node "a", node "b", node "c", node "d"]
          es = [edge "a" "b", edge "b" "c", edge "c" "d"]
          g0 = buildGraph dir (extractionFromLists ns es)
          -- Start from canonical adjacency so undirected rows include both
          -- directions (matches 'rebuildAdjacency' semantics).
          g  = rebuildAdjacency g0
          -- delete a leaf whose removal empties adjacency entries
          (g', _) = deleteNodeIncident "a" g
          canon = rebuildAdjacency g'
      gAdjFwd g' `shouldBe` gAdjFwd canon
      gAdjBack g' `shouldBe` gAdjBack canon
    it "drops empty adjacency entries (star centre removal)" $ do
      let dir = True
          ns = [node "a", node "b", node "c"]
          es = [edge "a" "b", edge "a" "c"]
          g  = buildGraph dir (extractionFromLists ns es)
          (g', _) = deleteNodeIncident "a" g
      Map.member "b" (gAdjFwd g') `shouldBe` False
      Map.member "c" (gAdjFwd g') `shouldBe` False
      Map.member "b" (gAdjBack g') `shouldBe` False
      Map.member "c" (gAdjBack g') `shouldBe` False
  describe "graph hash covers what a slice serves (#371)" $ do
    let ns = [node "a", node "b"]
        es = [edge "a" "b"]
        g0 = buildGraph True (extractionFromLists ns es)
        withNode nid f g = rebuildAdjacency g { gNodes = Map.adjust f nid (gNodes g) }
        withEdge f g = rebuildAdjacency g { gEdges = Map.map f (gEdges g) }
    it "is deterministic for the same content" $
      gHash (buildGraph True (extractionFromLists ns es)) `shouldBe` gHash g0
    it "changes on a relabel" $
      gHash (withNode "a" (\n -> n { nodeLabel = fromText "Renamed" }) g0) `shouldNotBe` gHash g0
    it "changes on a kind change" $
      gHash (withNode "a" (\n -> n { nodeKind = Just (fromText "Function") }) g0) `shouldNotBe` gHash g0
    it "changes on a community change" $
      gHash (withNode "a" (\n -> n { nodeCommunityId = Just 3 }) g0) `shouldNotBe` gHash g0
    it "changes on a source file or line change" $ do
      gHash (withNode "a" (\n -> n { nodeSourceFile = fromText "other.hs" }) g0) `shouldNotBe` gHash g0
      gHash (withNode "a" (\n -> n { nodeLineStart = Just 2 }) g0) `shouldNotBe` gHash g0
    it "changes on a file type change" $
      gHash (withNode "a" (\n -> n { nodeFileType = DocFile }) g0) `shouldNotBe` gHash g0
    it "changes on a bridge flag change" $ do
      let bridged = withNode "a" (\n -> n { nodeIsBridge = Just True }) g0
      gHash bridged `shouldNotBe` gHash g0
      gHash (withNode "a" (\n -> n { nodeIsBridge = Just False }) bridged) `shouldNotBe` gHash bridged
    it "treats a -0.0 weight as 0.0" $ do
      let zero = withEdge (\e -> e { edgeWeight = 0 }) g0
      gHash (withEdge (\e -> e { edgeWeight = -0.0 }) g0) `shouldBe` gHash zero
      gHash zero `shouldNotBe` gHash g0
    it "changes on an edge relation or weight change" $ do
      gHash (withEdge (\e -> e { edgeRelation = Imports }) g0) `shouldNotBe` gHash g0
      gHash (withEdge (\e -> e { edgeWeight = 0.5 }) g0) `shouldNotBe` gHash g0
    it "does not move a label's characters into the next field" $ do
      let shifted = withNode "a" (\n -> n { nodeLabel = fromText "ab", nodeSourceFile = fromText "c" })
                      (withNode "a" (\n -> n { nodeLabel = fromText "a", nodeSourceFile = fromText "bc" }) g0)
          other = withNode "a" (\n -> n { nodeLabel = fromText "a", nodeSourceFile = fromText "bc" }) g0
      gHash shifted `shouldNotBe` gHash other
    it "ignores fields no slice serves (signature, extra)" $
      gHash (withNode "a" (\n -> n { nodeSignature = Just (fromText "a :: Int") }) g0) `shouldBe` gHash g0
