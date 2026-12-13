{-# LANGUAGE OverloadedStrings #-}
-- | COBOL static calls resolve to programs by name, nearest scope first
-- (cobol-language-support, call-graph "COBOL static calls resolve to programs
-- by name", design D5).
module Graphos.UseCase.CobolCallResolutionSpec (spec) where

import Test.Hspec
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Text.Short (fromText, toText)

import Graphos.Domain.Types
import Graphos.UseCase.CallResolution (CallResolutionStats(..), resolvePendingCalls)

-- | A program node @file:name@ labelled @name@ in @file@.
program :: Text -> Text -> Node
program file name = Node
  { nodeId = file <> ":" <> name, nodeLabel = fromText name
  , nodeFileType = CodeFile, nodeSourceFile = fromText file, nodeSource = Nothing
  , nodeLineStart = Just 1, nodeLineEnd = Just 2, nodeCommunityId = Nothing
  , nodeDegree = Nothing, nodeIsBridge = Nothing, nodeExtra = Nothing
  , nodeKind = Just "Program", nodeSignature = Nothing, nodePresentBits = 0 }

contains :: Node -> Node -> Edge
contains p c = Edge (EdgeId (nodeId p <> "->" <> nodeId c <> ":contains")) (nodeId p) (nodeId c)
                    Contains 1.0 (Confidence 1.0) Nothing

-- | A COBOL call record from @caller@ naming @lit@.
site :: Relation -> Node -> Text -> PendingCall
site rel caller lit = PendingCall (nodeId caller) "" lit [] (Just rel) ScopeImport

-- | Resolve the records over the programs, return the new edges as
-- (source label, target node id, relation) and the stats.
run :: [Node] -> [Edge] -> [PendingCall] -> ([(Text, NodeId, Relation)], CallResolutionStats)
run ns es pcs =
  let ext = Extraction (Map.fromList [ (nodeId n, n) | n <- ns ])
                       (Map.fromList [ (edgeId e, e) | e <- es ]) [] pcs
      (out, stats) = resolvePendingCalls ext
      labelOf i = maybe i (toText . nodeLabel) (Map.lookup i (extractionNodes out))
      added = [ (labelOf (edgeSource e), edgeTarget e, edgeRelation e)
              | e <- Map.elems (extractionEdges out), edgeRelation e /= Contains ]
  in (sort added, stats)

spec :: Spec
spec = describe "COBOL call resolution by scope" $ do
  let server = program "src/server.cob" "Server"
      region = program "src/region.cob" "Region-Init"
      torch = program "src/blocks/torch.cob" "RegisterBlock-Torch"
      torchCb = program "src/blocks/torch.cob" "Callback-Destroy"
      door = program "src/blocks/door.cob" "RegisterBlock-Door"
      doorCb = program "src/blocks/door.cob" "Callback-Destroy"
      nested = [contains torch torchCb, contains door doorCb]
      allPrograms = [server, region, torch, torchCb, door, doorCb]

  it "ends a call into another file on the program" $ do
    let (es, st) = run allPrograms nested [site Calls server "Region-Init"]
    es `shouldBe` [("Server", nodeId region, Calls)]
    crsScopedResolved st `shouldBe` 1

  it "lets a nested program shadow a same-named program elsewhere" $ do
    let (es, _) = run allPrograms nested [site References torch "Callback-Destroy"]
    es `shouldBe` [("RegisterBlock-Torch", nodeId torchCb, References)]

  it "does not guess between duplicate names with no nearer scope" $ do
    let (es, st) = run allPrograms nested [site Calls server "Callback-Destroy"]
    es `shouldBe` []
    crsScopedAmbiguous st `shouldBe` 1

  it "counts a runtime routine as external" $ do
    let (es, st) = run allPrograms nested [site Calls server "CBL_OPEN_FILE"]
    es `shouldBe` []
    crsScopedExternal st `shouldBe` 1

  it "gives repeated calls one edge" $ do
    let (es, st) = run allPrograms nested (replicate 12 (site Calls server "Region-Init"))
    es `shouldBe` [("Server", nodeId region, Calls)]
    crsScopedResolved st `shouldBe` 12

  it "matches exactly first, then without case" $ do
    let lower = program "src/x.cob" "region-init"
        (es, _) = run [server, region, lower] [] [site Calls server "region-init"]
    es `shouldBe` [("Server", nodeId lower, Calls)]
    let (es2, _) = run [server, region] [] [site Calls server "REGION-INIT"]
    es2 `shouldBe` [("Server", nodeId region, Calls)]

  it "prefers a program of the same file over one elsewhere" $ do
    let local = program "src/server.cob" "Helper"
        far = program "src/other.cob" "Helper"
        (es, _) = run [server, local, far] [] [site Calls server "Helper"]
    es `shouldBe` [("Server", nodeId local, Calls)]

  it "never adds a call from a program to itself" $ do
    let (es, st) = run [server] [] [site Calls server "Server"]
    es `shouldBe` []
    crsScopedResolved st `shouldBe` 1

  it "resolves a recursive self-call to the caller, not to a homonym in another file" $ do
    let fact = program "src/fact.cob" "FACT"
        otherFact = program "src/other.cob" "FACT"
        (es, st) = run [fact, otherFact] [] [site Calls fact "FACT", site Calls fact "fact"]
    es `shouldBe` []
    (crsScopedResolved st, crsScopedAmbiguous st, crsScopedExternal st) `shouldBe` (2, 0, 0)

  it "never takes a function of another language, nor a COBOL user-defined function" $ do
    let helper = program "src/helper.cob" "Helper"
        pyFn name = (program "src/util.py" name) { nodeKind = Just "Function" }
        pyInit = pyFn "init"
        pyHelper = pyFn "Helper"
        pyProgram = program "src/util.py" "Pad"
        cobolFn = (program "src/pad.cob" "Pad") { nodeKind = Just "Function" }
        ns = [server, helper, pyInit, pyHelper, pyProgram, cobolFn]
        (es, st) = run ns [] [site Calls server "init", site Calls server "Helper", site Calls server "Pad"]
    -- a Python init does not capture CALL "init", a Python Helper does not
    -- make the COBOL Helper ambiguous, a FUNCTION-ID is no CALL target
    es `shouldBe` [("Server", nodeId helper, Calls)]
    (crsScopedResolved st, crsScopedAmbiguous st, crsScopedExternal st) `shouldBe` (1, 0, 2)
