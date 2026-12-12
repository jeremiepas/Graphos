-- | Persistence for Cypher mutations: write the mutated graph back to
-- the loaded graph.json, with a timestamped backup of the previous file.
--
-- The document keeps the loaded file's schema_version (via the shared
-- incremental writer) and carries over the loaded derived sections
-- (communities, cohesion, god_nodes, community_labels,
-- community_aggregates); node degrees are recomputed from the mutated
-- edges and the adjacency/hash rebuilt by the caller (Eval's
-- rebuildAdjacency runs before persistence).
--
-- The re-extraction pipeline overwrites graph.json on the next run —
-- mutations are not replayed (documented caveat, surfaced to the user).
--
-- A long-running server persists its live communities instead
-- ('persistMutatedGraphWith', mcp-graph-mutation-tools D5): the communities
-- it assigned to runtime nodes or re-clustered, restricted to the code
-- graph's nodes, so community 0 conversations never reach the file.
module Graphos.Infrastructure.Export.PersistMutation
  ( persistMutatedGraph
  , persistMutatedGraphWith
  , LiveCommunities(..)
  ) where

import Data.Text (Text)
import qualified Data.Map.Strict as Map
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (formatTime, defaultTimeLocale)
import System.Directory (copyFile, doesFileExist)

import Data.Bits ((.|.))
import Graphos.Domain.Types (CommunityId, CommunityMap, CohesionMap, Node(..))
import Graphos.Domain.Types.Node (bitNodeCommunityId)
import Graphos.Domain.Graph (Graph(..), gNodes, gEdges)
import Graphos.Domain.Graph.Mutation (rebuildAdjacency)
import Graphos.UseCase.Load (LoadResult(..))
import Graphos.Infrastructure.Export.IncrementalJSON
  ( openWriter
  , closeWriter
  , abortWriter
  , writeNodes
  , writeEdges
  , writeCommunities
  , writeCohesion
  , writeGodNodes
  , writeAnalysisTail
  , writeCommunityAggregates
  , writeCompositions
  , writeCommunityHierarchy
  )

-- | Persist the mutated graph to the original graph.json path. Returns
-- the backup path on success.
--
-- The document is written to a temp file and renamed over the target only
-- on success, so a failed persistence leaves the existing graph intact.
persistMutatedGraph :: FilePath -> LoadResult -> Graph -> IO (Either Text FilePath)
persistMutatedGraph path lr = persistDoc path lr Nothing

-- | The community sections a persisted graph carries.
data LiveCommunities = LiveCommunities
  { lcCommunities :: CommunityMap
  , lcCohesion    :: CohesionMap
  , lcLabels      :: Map.Map CommunityId Text
  , lcPartitionReplaced :: Bool
    -- ^ The partition is no longer the loaded one plus runtime assignments
    -- (a re-cluster was published): the loaded per-community aggregates,
    -- compositions and hierarchy describe other communities and are not
    -- carried over
  }

-- | 'persistMutatedGraph' writing the given communities: each restricted to
-- the nodes of the mutated graph (empty ones dropped), with their cohesion
-- and labels, and every node's @community_id@ set from them. The loaded god
-- nodes are carried over; the loaded aggregates, compositions and hierarchy
-- too unless 'lcPartitionReplaced'.
persistMutatedGraphWith :: FilePath -> LoadResult -> LiveCommunities -> Graph -> IO (Either Text FilePath)
persistMutatedGraphWith path lr live = persistDoc path lr (Just live)

-- | Write the document: the loaded community sections when no live
-- communities are given, the live ones otherwise.
persistDoc :: FilePath -> LoadResult -> Maybe LiveCommunities -> Graph -> IO (Either Text FilePath)
persistDoc path lr mLive mutated = do
  backupPath <- timestampedBackupPath path
  exists <- doesFileExist path
  if exists
    then copyFile path backupPath
    else pure ()
  errOrUnit <- writeDoc
  case errOrUnit of
    Left err -> pure (Left err)
    Right () -> pure (Right backupPath)
  where
    mutated0 = rebuildAdjacency mutated
    (communities, cohesion, labels, mutated', replaced) = case mLive of
      Nothing -> (lrCommunities lr, lrCohesion lr, lrCommunityLabels lr, mutated0, False)
      Just live ->
        let comms = Map.filter (not . null)
                      (Map.map (filter (`Map.member` gNodes mutated0)) (lcCommunities live))
            nodeComm = Map.fromListWith min [ (n, c) | (c, ns) <- Map.toList comms, n <- ns ]
            withCommunity n = case Map.lookup (nodeId n) nodeComm of
              Just c  -> n { nodeCommunityId = Just c
                           , nodePresentBits = nodePresentBits n .|. bitNodeCommunityId }
              Nothing -> n
        in ( comms
           , Map.restrictKeys (lcCohesion live) (Map.keysSet comms)
           , Map.restrictKeys (lcLabels live) (Map.keysSet comms)
           , mutated0 { gNodes = Map.map withCommunity (gNodes mutated0) }
           , lcPartitionReplaced live )
    writeDoc = do
      let nodes = Map.elems (gNodes mutated')
          edges = Map.elems (gEdges mutated')
      iw <- openWriter path
      result <- writeAllSections iw nodes edges
      case result of
        Right () -> closeWriter iw >> pure (Right ())
        Left err -> abortWriter iw >> pure (Left err)
    writeAllSections iw nodes edges = do
      writeNodes iw nodes
      writeEdges iw edges
      writeCommunities iw communities
      writeCohesion iw cohesion
      writeGodNodes iw (lrGodNodes lr)
      writeAnalysisTail iw (Just labels)
      writeCommunityAggregates iw (if replaced then [] else lrCommunityAggregates lr)
      writeCompositions iw (if replaced then Nothing else lrCompositions lr)
      writeCommunityHierarchy iw (if replaced then Nothing else lrCommunityHierarchy lr)
      pure (Right ())

-- | A backup path like @graph.json.bak-20260904T120000Z@.
timestampedBackupPath :: FilePath -> IO FilePath
timestampedBackupPath path = do
  now <- getCurrentTime
  let stamp = formatTime defaultTimeLocale "%Y%m%dT%H%M%SZ" now
  pure (path ++ ".bak-" ++ stamp)