{-# LANGUAGE OverloadedStrings #-}
-- | Shared fixtures for the consumable-graph-outputs specs: a small OLD/NEW
-- pair of graphs spanning source, test, doc and config files, and a golden
-- file helper.
--
-- OLD → NEW differences:
--
-- * @src/domain/design/plan.ts@: @oldThing@ removed, @newThing@ added,
--   @runPlan@ signature changed;
-- * @src/other/util.ts@: @helper@ span moved;
-- * @src/extra/fresh.ts@: new file with @fresh@.
module Graphos.ConsumableFixtures
  ( mkNode
  , mkEdge
  , oldGraph
  , newGraph
  , golden
  ) where

import Control.Monad (when)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Text.Short (fromText)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory)
import Test.Hspec

import Graphos.Domain.Graph (Graph, buildGraph)
import Graphos.Domain.Types

-- | A node: id, label, kind, source file, signature, line start.
mkNode :: Text -> Text -> Text -> Text -> Maybe Text -> Maybe Int -> Node
mkNode nid label kind file sig line = Node
  { nodeId = nid
  , nodeLabel = fromText label
  , nodeFileType = CodeFile
  , nodeSourceFile = fromText file
  , nodeSource = Nothing
  , nodeLineStart = line
  , nodeLineEnd = (+ 1) <$> line
  , nodeSignature = fromText <$> sig
  , nodeCommunityId = Nothing
  , nodeKind = Just (fromText kind)
  , nodeDegree = Nothing
  , nodeIsBridge = Nothing
  , nodeExtra = Nothing
  , nodePresentBits = bitNodeKind
  }

mkEdge :: Text -> Text -> Relation -> Edge
mkEdge s t r = Edge (EdgeId (s <> "->" <> t)) s t r 1.0 (Confidence 1.0) Nothing

planF, utilF, testF, docF, cfgF, freshF :: Text
planF  = "src/domain/design/plan.ts"
utilF  = "src/other/util.ts"
testF  = "tests/planSpec.ts"
docF   = "docs/plan.md"
cfgF   = "config/app.yaml"
freshF = "src/extra/fresh.ts"

baseNodes :: [Node]
baseNodes =
  [ mkNode "plan_mod"    "plan.ts"  "Module"   planF Nothing (Just 1)
  , mkNode "plan_stable" "stable"   "Function" planF (Just "(a)") (Just 9)
  , mkNode "util_mod"    "util.ts"  "Module"   utilF Nothing (Just 1)
  , mkNode "util_other"  "unrelated" "Function" utilF (Just "()") (Just 7)
  , mkNode "test_plan"   "testPlan" "Function" testF Nothing (Just 1)
  , mkNode "doc_plan"    "plan"     "File"     docF Nothing (Just 1)
  , mkNode "cfg_app"     "app"      "File"     cfgF Nothing (Just 1)
  ]

baseEdges :: [Edge]
baseEdges =
  [ mkEdge "plan_mod" "plan_runPlan" Contains
  , mkEdge "plan_mod" "plan_stable" Contains
  , mkEdge "util_mod" "util_helper" Contains
  , mkEdge "util_mod" "util_other" Contains
  , mkEdge "plan_runPlan" "util_helper" Calls
  , mkEdge "plan_stable" "util_helper" Calls
  , mkEdge "test_plan" "plan_runPlan" Calls
  , mkEdge "doc_plan" "plan_mod" References
  , mkEdge "cfg_app" "util_mod" References
  ]

oldGraph :: Graph
oldGraph = buildGraph False $ extractionFromLists
  ( baseNodes ++
    [ mkNode "plan_runPlan"  "runPlan"  "Function" planF (Just "(x)") (Just 2)
    , mkNode "plan_oldThing" "oldThing" "Function" planF (Just "()") (Just 5)
    , mkNode "util_helper"   "helper"   "Function" utilF (Just "(x)") (Just 2)
    ])
  ( baseEdges ++ [ mkEdge "plan_mod" "plan_oldThing" Contains ] )

newGraph :: Graph
newGraph = buildGraph False $ extractionFromLists
  ( baseNodes ++
    [ mkNode "plan_runPlan"  "runPlan"  "Function" planF (Just "(x, y)") (Just 2)
    , mkNode "plan_newThing" "newThing" "Function" planF (Just "()") (Just 5)
    , mkNode "util_helper"   "helper"   "Function" utilF (Just "(x)") (Just 4)
    , mkNode "extra_fresh"   "fresh"    "Function" freshF (Just "()") (Just 1)
    ])
  ( baseEdges ++
    [ mkEdge "plan_mod" "plan_newThing" Contains
    , mkEdge "extra_fresh" "plan_runPlan" Calls
    ] )

-- | Compare against a golden file under
-- @tests/fixtures/golden/consumable-graph-outputs/@. With
-- @GRAPHOS_ACCEPT_GOLDEN=1@ the file is (re)written instead.
golden :: FilePath -> Text -> Expectation
golden name actual = do
  let path = "tests/fixtures/golden/consumable-graph-outputs/" ++ name
  accept <- lookupEnv "GRAPHOS_ACCEPT_GOLDEN"
  exists <- doesFileExist path
  when (accept == Just "1" || not exists && accept /= Nothing) $ do
    createDirectoryIfMissing True (takeDirectory path)
    TIO.writeFile path actual
  present <- doesFileExist path
  if not present
    then expectationFailure ("missing golden file " ++ path ++ " (run with GRAPHOS_ACCEPT_GOLDEN=1)")
    else do
      expected <- TIO.readFile path
      when (expected /= actual) $
        expectationFailure (unlines
          [ "golden mismatch: " ++ path
          , "--- expected", T.unpack expected
          , "--- actual", T.unpack actual ])
