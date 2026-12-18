-- | Incremental pipeline — --watch mode and single-file ingestion.
{-# LANGUAGE ScopedTypeVariables #-}
module Graphos.UseCase.Pipeline.Incremental
  ( runIncrementalPipeline
  , createdFiles
  , runSingleFilePipeline
  , SingleFileResult(..)
  , clusterAndInfer
  , cleanInferred
  , communityMapFromGraph
  , affectedCommunities
  , boundedDeltaCommunityUpdate
  , boundedDeltaCommunityUpdate'
  , clusterAndInferIncremental
  , reclusterAffectedCommunities
  , boundedDeltaCommunities
  , clusterGraphBoundedDelta
  , incrementalCorpus
  , tickClusterOutput
  , carriedLabels
  , dropOutputPaths
  ) where

import Control.Exception (SomeException, catch, evaluate, try)
import Data.List (isPrefixOf)
import Control.Monad (filterM, when, void)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Text.Short (toText)
import qualified Data.Text as T
import qualified Data.Vector.Unboxed as VU
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesFileExist, makeAbsolute)
import System.FilePath ((</>), addTrailingPathSeparator, dropTrailingPathSeparator, normalise)

import Graphos.Domain.Types hiding (PushMode(..))
import Graphos.Domain.Types.Pipeline (Neo4jStreamingConfig(..), Neo4jPushMode(..))
import Graphos.Domain.Config (SemanticEdgesConfig(..))
import Graphos.Graph (buildGraph, gNodes, gEdges, Graph, gDirected, gCompositions, gEmbeddings, gEmbeddingsPath, gAdjFwd, gAdjBack, subgraph)
import Graphos.Graph.Core (mergeExtractions)
import Graphos.Infrastructure.Extract.ImportResolution (loadPathsConfigs, ResolutionStats(..), importersOfCreated)
import Graphos.Leiden (Resolution(..), buildReverseIndex, scoreAllCohesion, computeCompositions, resolutionEcho)
import Graphos.Domain.Community.Shape (resolveResolution, shapeCommunities, ShapeReport(..))
import Graphos.UseCase.AppEnv (AppEnv(..))
import Graphos.UseCase.Port.LoggingPort (LoggingPort(..))
import Graphos.UseCase.Port.ObservabilityPort (ObservabilityPort(..))
import Graphos.UseCase.Port.FileSystemPort (FileSystemPort(..))
import qualified Graphos.UseCase.Port.ExportPort as UEP
import Graphos.UseCase.Port.ExportPort (ExportPort(..))
import Graphos.UseCase.Extract (extractChangedFiles)
import Graphos.UseCase.Extract.Core (applyTaggingSources, watchExtractionSets, watchProvenance)
import Graphos.UseCase.Build (buildGraphFromExtractions, buildGraphFromExtractionsWithDrops)
import Graphos.UseCase.Pipeline.BuildDrops (reportBuildDrops)
import Graphos.UseCase.Cluster (clusterGraphWithResolution, clusterSingle, ShapeSettings(..), shapeSettingsFromConfig, shapeParamsFor, shapeLargeGraph, joinCommunitiesToNodes, computeCommunityAggregates, scorePartitionAs, clusterAlgorithmFromConfig, ClusterAlgorithm)
import Graphos.UseCase.Analyze (analyzeGraph)
import Graphos.UseCase.Infer (inferNonSemanticEdgesWith, inferSemanticEdgesForMode, semanticMode, SemanticMode(..))
import Graphos.UseCase.Ingest (ingestFile, FileIngestResult(..))
import Graphos.UseCase.Label (labelCommunities)
import Graphos.Domain.Labeling (LabelingResult(..))
import Graphos.UseCase.IngestIndex (loadIndex, saveIndex, mergeIndices)
import Graphos.UseCase.CallResolution (CallResolutionStats(..))
import Graphos.UseCase.Pipeline.Core
  ( PipelineResult(..)
  , ClusterOutput(..)
  , writeGraphJson
  , logSemanticInference
  , preFlightMemoryGuard
  , withHeapGuard
  , pipelineErrorHandler
  , generateGraphEmbeddings
  , resolveCorpusWithLinksIn
  , importScopeFor
  , callResolutionLogLine
  )
import Graphos.Infrastructure.System.Memory (readMemInfo)
import Graphos.UseCase.Load (loadGraphFromFile, LoadResult(..))

-- | Run incremental pipeline for --watch mode.
runIncrementalPipeline :: AppEnv -> PipelineConfig -> [FilePath] -> IO (Either Text PipelineResult)
runIncrementalPipeline appEnv config changedFiles0 = catch (do
  let lp = loggingPort appEnv
      _op = observabilityPort appEnv
      _fsp = fileSystemPort appEnv
      ep = exportPort appEnv

  let configWithStreaming = case (cfgNeo4j config, cfgNeo4jPush config) of
        (True, Just uri) -> config { cfgNeo4jStreaming = Just Neo4jStreamingConfig
                                              { neo4jsUri = uri
                                              , neo4jsUser = T.pack (neo4jUser (gcNeo4j (cfgGraphosConfig config)))
                                              , neo4jsPassword = T.pack (neo4jPassword (gcNeo4j (cfgGraphosConfig config)))
                                              } }
        (True, Nothing) -> let n4cfg = gcNeo4j (cfgGraphosConfig config)
                           in config { cfgNeo4jStreaming = Just Neo4jStreamingConfig
                                             { neo4jsUri = T.pack (neo4jUri n4cfg)
                                             , neo4jsUser = T.pack (neo4jUser n4cfg)
                                             , neo4jsPassword = T.pack (neo4jPassword n4cfg)
                                             } }
        _ -> config

  -- A COBOL change re-extracts every COBOL file, so the COPY and CALL
  -- edges of unchanged COBOL files are resolved again as a full build
  -- resolves them (cobol-language-support). The tick's own outputs are
  -- never inputs (GH #370).
  (changedOwn, cobolExtra) <- dropOutputPaths config changedFiles0 >>= watchExtractionSets config
  retainedLoad <- loadCleanRetainedGraph (cfgOutputDir configWithStreaming)
  when (not (null cobolExtra)) $
    lpLogInfo lp $ T.pack $ "[watch] A COBOL file changed: re-extracting the "
      ++ show (length cobolExtra) ++ " other COBOL file(s) of the corpus"
  let baseFiles = changedOwn ++ cobolExtra
  lpLogInfo lp $ T.pack $ "[watch] Re-extracting " ++ show (length baseFiles) ++ " changed files..."

  -- A deleted file is only removed from the graph; extracting it would
  -- leave a placeholder node behind.
  presentBase <- filterM doesFileExist baseFiles
  rawBase <- withHeapGuard lp (cfgActiveBudgetBytes config) "extract"
    (extractChangedFiles appEnv configWithStreaming presentBase)

  -- GH #385: a relative import naming no file leaves nothing in the graph,
  -- so when a file appears, the TS/JS files whose import names it are
  -- extracted again and the corpus pass resolves the import. A file is
  -- created when the retained graph has no node of it and its extraction
  -- gives it a file-level node (GH #393): a file nothing extracts (a `.css`
  -- asset) is never "created", however often it is saved, since no import
  -- could resolve to it.
  let created = createdFiles (fmap fst retainedLoad) rawBase presentBase
  importerCandidates <- filterM doesFileExist $
    importersOfCreated created
      [ (T.unpack (toText (nodeSourceFile n)), toText (nodeLabel n))
      | Just (old, _) <- [retainedLoad], n <- Map.elems (gNodes old)
      , fmap toText (nodeKind n) `elem` [Just "Import", Just "Export"] ]
  let importerExtra = [ f | f <- importerCandidates, f `notElem` baseFiles ]
      changedFiles = baseFiles ++ importerExtra
  rawExtra <- if null importerExtra then pure emptyExtraction else do
    lpLogInfo lp $ T.pack $ "[watch] New file(s) named by an unresolved import: re-extracting "
      ++ show (length importerExtra) ++ " importing file(s)"
    withHeapGuard lp (cfgActiveBudgetBytes config) "extract"
      (extractChangedFiles appEnv configWithStreaming importerExtra)

  -- A sources: build tags the changed files' nodes with their source, as
  -- the full build does, and its graph spells them by the qualified path.
  provenance <- watchProvenance configWithStreaming changedFiles
  let extraction = applyTaggingSources provenance (mergeExtractions rawBase rawExtra)
  let graphSpelling f = maybe (T.pack f) snd (provenance >>= Map.lookup (T.pack f))

  let directed = cfgDirected configWithStreaming
  let retained = fmap fst retainedLoad
      retainedLabels = maybe Map.empty snd retainedLoad
  -- Derive the removed/replaced node set R from the retained graph and the
  -- churned file set (node source file ownership); 'incrementalCorpus'
  -- replaces it with the new extraction of those files.
  let changedSet = Set.fromList (map (pathNormalize . graphSpelling) changedFiles)
      retainedOldP = maybe Map.empty communityMapFromGraph retained
      removedR = case retained of
        Just old -> [ nid | (nid, n) <- Map.toList (gNodes old)
                          , pathNormalize (toText (nodeSourceFile n)) `Set.member` changedSet ]
        Nothing -> []
      corpus = incrementalCorpus (Set.fromList removedR) retained extraction
  -- GH #305: the corpus passes of the full build (import targets, then
  -- cross-file callees) run over the merged corpus, since the callee of a
  -- changed file's call usually lives in an unchanged file.
  pathsConfigs <- loadPathsConfigs corpus
  scope <- importScopeFor configWithStreaming (fileSystemPort appEnv)
  let (resolvedCorpus, resolution, declLinks, callResolution) = resolveCorpusWithLinksIn scope pathsConfigs corpus
      (graph, (_, watchDuplicateDrops), watchHanded, watchDropped) =
        buildGraphFromExtractionsWithDrops directed [resolvedCorpus]
      addedA = [nid | nid <- Map.keys (gNodes graph)
                   , case retained of
                       Just old -> not (Map.member nid (gNodes old))
                       Nothing  -> True ]
  let cobolSites = crsScopedResolved callResolution + crsScopedAmbiguous callResolution
                     + crsScopedExternal callResolution
  lpLogInfo lp $ T.pack $ "  [watch] Corpus import resolution: "
    ++ show (rsExtension resolution + rsAlias resolution + rsPaths resolution)
    ++ " import target(s) resolved, " ++ show (rsUnresolved resolution)
    ++ " relative import(s) naming no file of the corpus; " ++ callResolutionLogLine declLinks callResolution
    ++ (if cobolSites > 0
          then "; COBOL call sites: " ++ show (crsScopedResolved callResolution) ++ " resolved, "
               ++ show (crsScopedAmbiguous callResolution) ++ " ambiguous, "
               ++ show (crsScopedExternal callResolution) ++ " external"
          else "")
  -- build-drop-diagnostics: a watch tick rebuilds the whole corpus into the
  -- same output, so it reports its drops and refreshes cache/build-drops.jsonl
  -- like the full build.
  reportBuildDrops lp (cfgOutputDir configWithStreaming) watchHanded watchDuplicateDrops watchDropped

  -- Wire-incremental-update 5.2: when embeddings are enabled, generate
  -- embeddings for the merged graph through the content-addressed cache.
  -- Unchanged texts are disk hits; only changed nodes' texts reach the API.
  -- Vectors go into the sidecar and the sidecar pointer travels with the
  -- graph (bounded-embedding-memory: the in-memory table is detached by
  -- clusterAndInfer after semantic inference consumed it).
  graphWithEmbs <- if not (cfgEmbed configWithStreaming)
    then pure graph
    else do
      let embCfg = gcEmbedding (cfgGraphosConfig configWithStreaming)
          embCacheRoot = cfgOutputDir configWithStreaming ++ "/cache"
          sidecar = cfgOutputDir configWithStreaming ++ "/embeddings.json"
      lpLogInfo lp "[watch] Generating embeddings for changed nodes..."
      embs <- generateGraphEmbeddings (llmPort appEnv) embCfg graph embCacheRoot sidecar
      lpLogInfo lp $ T.pack $ "  [watch] Wrote " ++ show (Map.size embs)
                       ++ " node embeddings to embeddings.json"
      pure graph { gEmbeddings = Just embs, gEmbeddingsPath = Just "embeddings.json" }

  when (cfgNeo4jStreaming configWithStreaming /= Nothing) $ do
    lpLogInfo lp "  [neo4j-stream] Running edge repair pass for incremental update..."
    (_msg, stmts, batches) <- epPushEdgeRepair ep graph
      (case cfgNeo4jStreaming configWithStreaming of
         Just s -> neo4jsUri s
         Nothing -> "http://localhost:7474")
      (case cfgNeo4jStreaming configWithStreaming of
         Just s -> neo4jsUser s
         Nothing -> "neo4j")
      (case cfgNeo4jStreaming configWithStreaming of
         Just s -> neo4jsPassword s
         Nothing -> "graphos_dev")
    lpLogInfo lp $ T.pack $ "  [neo4j-stream] Edge repair: " ++ show stmts ++ " statements in " ++ show batches ++ " batches"

  (enrichedGraph0, finalCommMap) <-
    if cfgNoCluster configWithStreaming
      then pure (graph, Map.empty)
      else do
        let res = resolveResolution (Map.size (gNodes graphWithEmbs))
                    (cfgResolution configWithStreaming) (cfgMinCommSize configWithStreaming)
                    (cfgMaxLeidenIterations configWithStreaming)
            shapeCfg = (shapeSettingsFromConfig (gcClustering (cfgGraphosConfig configWithStreaming)))
                         { ssCapEnabled  = cfgCommunityCapEnabled configWithStreaming
                         , ssCapFraction = cfgMaxCommunityFraction configWithStreaming }
        lpLogInfo lp $ T.pack $ resolutionEcho (resGamma res)
        let seCfg = (gcSemanticEdges (cfgGraphosConfig configWithStreaming)) { seEnabled = not (cfgNoSemanticEdges configWithStreaming) }
            force = cfgForceSemanticEdges configWithStreaming
            density = cfgEdgeDensity configWithStreaming
            oldG = maybe graphWithEmbs id retained
            deltaCommMap = boundedDeltaCommunityUpdate res oldG graphWithEmbs retainedOldP (removedR ++ addedA)
            -- On a large graph the shape post-pass runs on the incremental
            -- partition too (community-shape-control D6); it leaves an
            -- already-shaped carried partition unchanged.
            (boundedCommMap, shapeRep)
              | shapeLargeGraph graphWithEmbs =
                  shapeCommunities graphWithEmbs (shapeParamsFor shapeCfg (Map.size (gNodes graphWithEmbs))) deltaCommMap
              | otherwise = (deltaCommMap, ShapeReport 0 [] 0 0 True)
            mode = semanticMode seCfg force graphWithEmbs
            semanticEdges = inferSemanticEdgesForMode mode seCfg graphWithEmbs
            allInferred = inferNonSemanticEdgesWith density seCfg Map.empty graphWithEmbs boundedCommMap ++ semanticEdges
            enriched = if null allInferred
              then graphWithEmbs { gEmbeddings = Nothing }
              else (buildGraphFromExtractions directed
                    [extractionFromLists (Map.elems (gNodes graphWithEmbs))
                                        (Map.elems (gEdges graphWithEmbs) ++ allInferred)])
                   { gEmbeddings = Nothing }
        logSemanticInference lp seCfg mode semanticEdges
        when (srMerges shapeRep > 0 || not (null (srOversized shapeRep))) $
          lpLogInfo lp $ T.pack $ "  Shape: " ++ show (length (srOversized shapeRep)) ++ " oversized split, "
                               ++ show (srMerges shapeRep) ++ " merges, " ++ show (srFinalCount shapeRep) ++ " communities"
        withHeapGuard lp (cfgActiveBudgetBytes config) "cluster" $ do
          _ <- evaluate (Map.size (gNodes enriched) + Map.size boundedCommMap)
          pure (enriched, boundedCommMap)

  -- The sections a full build writes (GH #370): communities joined to the
  -- nodes, cohesion, analysis, compositions, aggregates.
  let algo = clusterAlgorithmFromConfig (gcClustering (cfgGraphosConfig configWithStreaming))
      labels = carriedLabels retainedOldP retainedLabels finalCommMap
      clusterOut = tickClusterOutput algo labels enrichedGraph0 finalCommMap
      enrichedGraph = coGraph clusterOut
      analysis = coAnalysis clusterOut
      outDir = cfgOutputDir configWithStreaming
      embeddingsPath = if cfgEmbed configWithStreaming then Just "embeddings.json" else Nothing
  createDirectoryIfMissing True outDir
  -- graph.json through the full build's writer, committed atomically (temp
  -- file then rename): the next tick's retained graph and any reader that
  -- loads the file read this tick's graph, not the initial build's
  -- (GH #370). Each tick re-encodes and fsyncs the whole graph.
  withHeapGuard lp (cfgActiveBudgetBytes config) "export" $
    writeGraphJson ep (outDir </> "graph.json") clusterOut embeddingsPath
  lpLogInfo lp $ T.pack $ "  [watch] Wrote " ++ (outDir </> "graph.json")
  -- The checkpoint only serves --cluster-only: it is refreshed when the
  -- output has one, so a later --cluster-only clusters the current graph,
  -- and a tick otherwise pays for graph.json alone. Like a full build's, it
  -- holds the graph before clustering, without communities.
  let checkpointPath = outDir </> "graph.checkpoint.json"
  hasCheckpoint <- doesFileExist checkpointPath
  when hasCheckpoint $
    epSaveCheckpoint ep (joinCommunitiesToNodes graphWithEmbs Map.empty) checkpointPath
      (T.pack (cfgInputPath configWithStreaming))
  exports <- withHeapGuard lp (cfgActiveBudgetBytes config) "export" $
    UEP.epExportAll ep enrichedGraph outDir analysis configWithStreaming
      (Detection (length changedFiles) 0 True Nothing Map.empty Map.empty emptyExclusionCounts Map.empty)
      (extractionErrors extraction) (coLabels clusterOut) (coAggregates clusterOut)

  when (cfgNeo4j configWithStreaming && not (cfgNoCluster configWithStreaming)) $ do
    let n4cfg = gcNeo4j (cfgGraphosConfig configWithStreaming)
        uri = case cfgNeo4jPush configWithStreaming of
                Just u -> u
                Nothing -> T.pack (neo4jUri n4cfg)
        user = T.pack (neo4jUser n4cfg)
        pass = T.pack (neo4jPassword n4cfg)
        cohesion = coCohesion clusterOut
    case cfgNeo4jPushMode configWithStreaming of
      FullPush -> do
        lpLogInfo lp "[neo4j] Push mode: full (incremental)"
        void $ epPushToNeo4jFull ep enrichedGraph finalCommMap cohesion uri user pass
      SubgraphPush -> do
        let artPoints = analysisArticulation analysis
        void $ epPushToNeo4jSubgraph ep enrichedGraph finalCommMap cohesion (cfgNeo4jSubgraphSize configWithStreaming) artPoints uri user pass
      CommunityPush ->
        void $ epPushToNeo4jCommunity ep enrichedGraph finalCommMap cohesion uri user pass

  let result = PipelineResult
        { prNodes       = Map.size (gNodes enrichedGraph)
        , prEdges       = Map.size (gEdges enrichedGraph)
        , prCommunities = Map.size finalCommMap
        , prReportPath  = UEP.erReport exports
        , prGraphPath   = UEP.erJSON exports
        , prHtmlPath    = UEP.erHTML exports
        , prNeo4jPath   = UEP.erNeo4j exports
        , prLspFallbackTotal = False
        }
  lpLogInfo lp "[watch] Incremental pipeline complete!"
  pure $ Right result
  ) (pipelineErrorHandler "Incremental pipeline error")

-- | The 'ClusterOutput' of a watch tick: what 'clusterGraph' gives a full
-- build, from the tick's partition (the bounded-delta update of the
-- retained one) instead of a fresh clustering run, so the tick writes the
-- same @graph.json@ sections. An empty partition (@--no-cluster@) gives the
-- unclustered output of a full build.
--
-- Differences from a full build, by design: the communities are the
-- bounded-delta partition (and so are the inferred edges, cohesion,
-- compositions and aggregates that read it); the partition is scored as the
-- configured algorithm scores its own ('scorePartitionAs') but carries no
-- Bunch hierarchy; and a tick does not call the LLM: the labels are those of
-- the communities it carries over ('carriedLabels').
--
-- Retained nodes carry the community of the graph they were read from; it
-- is cleared first, as a full build's nodes carry none until the join.
tickClusterOutput :: ClusterAlgorithm -> Maybe (Map.Map CommunityId Text) -> Graph -> CommunityMap -> ClusterOutput
tickClusterOutput algo labels graph0 commMap
  | Map.null commMap =
      ClusterOutput
        { coGraph = graph, coCommunities = Map.empty
        , coCohesion = Map.empty, coAnalysis = analyzeGraph graph Map.empty Map.empty
        , coLabels = Nothing, coAggregates = [] }
  | otherwise =
      let withComps = withCompositions graph commMap
          cohesion = scoreAllCohesion withComps commMap
          analysis = (analyzeGraph withComps commMap cohesion)
                       { analysisPartitionQuality = Just (scorePartitionAs algo withComps commMap) }
          joined = joinCommunitiesToNodes withComps commMap
      in ClusterOutput
           { coGraph = joined, coCommunities = commMap
           , coCohesion = cohesion, coAnalysis = analysis, coLabels = labels
           , coAggregates = computeCommunityAggregates joined commMap cohesion (analysisArticulation analysis) labels }
  where graph = joinCommunitiesToNodes graph0 Map.empty

-- | The labels of the previous graph that still name a community of the
-- tick's partition: a community whose id the previous partition had and
-- whose members all belonged to it, as a bounded-delta update carries an
-- unaffected community over (less its deleted members). A re-clustered
-- community gets no label, even when its new id was once another
-- community's; a later labelled full build names it. 'Nothing' when no
-- label carries over, as for an unlabelled build.
carriedLabels :: CommunityMap -> Map.Map CommunityId Text -> CommunityMap -> Maybe (Map.Map CommunityId Text)
carriedLabels oldP oldLabels newP =
  let kept = Map.filterWithKey keep oldLabels
      keep cid _ = case (Map.lookup cid oldP, Map.lookup cid newP) of
        (Just old, Just new) -> not (null new) && Set.fromList new `Set.isSubsetOf` Set.fromList old
        _ -> False
  in if Map.null kept then Nothing else Just kept

-- | The changed paths a tick re-extracts: those outside the output
-- directory. The output directory may sit inside the watched tree; the
-- tick's own writes there (@graph.json@, its temp file, the checkpoint, the
-- report) would otherwise come back as changes and start another tick
-- (GH #370). Paths are compared normalised against the output directory as
-- configured, absolute and canonical.
dropOutputPaths :: PipelineConfig -> [FilePath] -> IO [FilePath]
dropOutputPaths config paths = do
  let out = cfgOutputDir config
  absOut <- makeAbsolute out
  canonOut <- either (const absOut) id <$> (try (canonicalizePath out) :: IO (Either SomeException FilePath))
  let outs = [ addTrailingPathSeparator (dropTrailingPathSeparator (normalise o)) | o <- [out, absOut, canonOut] ]
      inside p = any (`isPrefixOf` (addTrailingPathSeparator (normalise p))) outs
  pure (filter (not . inside) paths)

-- | The corpus an incremental run resolves against: the retained graph
-- without the nodes R of the changed files, merged with the new extraction
-- of those files (whose pending calls it carries).
--
-- The edges of R's nodes go with them, except those whose source stays: an
-- unchanged caller's @calls@ edge (or an importer's @imports@ edge) into a
-- changed file reattaches to the re-extracted node of the same id, and is
-- dropped by the graph build only when that node is gone (GH #305).
-- Retained nodes win on a shared id; 'mergeExtractions' still prefers a
-- declaration over a line-less placeholder.
incrementalCorpus :: Set.Set NodeId -> Maybe Graph -> Extraction -> Extraction
incrementalCorpus _ Nothing new = new
incrementalCorpus removed (Just old) new =
  let keptNodes = [ n | n <- Map.elems (gNodes old), not (nodeId n `Set.member` removed) ]
      keptEdges = [ e | e <- Map.elems (gEdges old), not (edgeSource e `Set.member` removed) ]
  in mergeExtractions (extractionFromLists keptNodes keptEdges) new

-- | Cluster then infer edges on a single graph. Pure and deterministic in its graph
-- input: folding incremental batches into the running graph yields the same enriched
-- graph as a full build over the merged source (AVI-533 / G2 confluence).
clusterAndInfer :: Resolution -> SemanticEdgesConfig -> Bool -> EdgeDensity -> Bool -> Graph 
                 -> (Graph, CommunityMap, SemanticMode, [Edge])
clusterAndInfer res seCfg force density directed graph =
  let (commMap, _cohesion) = clusterGraphWithResolution graph res
      mode = semanticMode seCfg force graph
      semanticEdges = inferSemanticEdgesForMode mode seCfg graph
      allInferred = inferNonSemanticEdgesWith density seCfg Map.empty graph commMap ++ semanticEdges
      -- Detach the embedding table after semantic inference consumed it
      -- (bounded-embedding-memory): the enriched graph never retains vectors.
      enriched = if null allInferred
        then graph { gEmbeddings = Nothing }
        else (buildGraphFromExtractions directed
              [extractionFromLists (Map.elems (gNodes graph))
                                  (Map.elems (gEdges graph) ++ allInferred)])
             { gEmbeddings = Nothing }
  in (enriched, commMap, mode, semanticEdges)

-- | The changed files a watch tick creates (GH #385, #393): the retained
-- graph has no node of them and their fresh extraction gives them a
-- file-level node (module, document, file). A file nothing extracts (a
-- `.css` asset) is never created, however often it is saved: no import can
-- resolve to it, so its importers are not extracted again for nothing.
createdFiles :: Maybe Graph -> Extraction -> [FilePath] -> [FilePath]
createdFiles retained fresh present =
  let known = maybe Set.empty
        (Set.fromList . map (pathNormalize . toText . nodeSourceFile) . Map.elems . gNodes) retained
      fileLevel = Set.fromList
        [ pathNormalize (toText (nodeSourceFile n))
        | n <- Map.elems (extractionNodes fresh)
        , maybe False ((`elem` ["Module", "Document", "File"]) . toText) (nodeKind n) ]
  in [ f | f <- present, let p = pathNormalize (T.pack f)
         , not (p `Set.member` known), p `Set.member` fileLevel ]

-- | Load the persisted graph from the output directory (if present), with its
-- community labels, stripping any edges previously marked Inferred. Re-inferring on top of a retained graph would
-- otherwise compound prior inference and diverge from a full build (AVI-533 / G2).
loadCleanRetainedGraph :: FilePath -> IO (Maybe (Graph, Map.Map CommunityId Text))
loadCleanRetainedGraph outputDir = do
  let graphPath = outputDir </> "graph.json"
  exists <- doesFileExist graphPath
  if not exists
    then pure Nothing
    else loadGraphFromFile graphPath >>= \case
      Left _ -> pure Nothing
      Right lr -> pure (Just (cleanInferred (lrGraph lr), lrCommunityLabels lr))

-- | Drop edges whose Relation is Inferred, rebuilding a plain source graph.
cleanInferred :: Graph -> Graph
cleanInferred g =
  let keptEdges = Map.filter (\e -> edgeRelation e /= Inferred) (gEdges g)
  in buildGraph (gDirected g) (extractionFromLists (Map.elems (gNodes g)) (Map.elems keptEdges))

-- | Result of single-file ingestion pipeline
data SingleFileResult = SingleFileResult
  { sfrNodes       :: Int
  , sfrEdges       :: Int
  , sfrCommunities :: Int
  , sfrGraphPath   :: FilePath
  , sfrIndexPath   :: FilePath
  , sfrEmbeddingCount :: Int
  } deriving (Eq, Show)

-- | Run the single-file ingestion pipeline.
runSingleFilePipeline :: AppEnv -> PipelineConfig -> FilePath -> IO (Either Text SingleFileResult)
runSingleFilePipeline appEnv config filePath = catch (do
  let lp = loggingPort appEnv
      op = observabilityPort appEnv
      fsp = fileSystemPort appEnv
      ep = exportPort appEnv

  mInfo <- readMemInfo
  preFlight <- preFlightMemoryGuard lp mInfo (cfgActiveBudgetBytes config) (cfgFailOnLowMemory config)
  case preFlight of
   Left pfErr -> pure (Left pfErr)
   Right () -> do
    lpLogInfo lp $ T.pack $ "[ingest] Starting single-file pipeline for: " ++ filePath

    ingestResult <- withHeapGuard lp (cfgActiveBudgetBytes config) "extract" $
      ingestFile appEnv config filePath
    case ingestResult of
     Left err -> pure $ Left err
     Right fir -> do
      let graph = buildGraphFromExtractions (cfgDirected config) [firExtraction fir]

      lpLogInfo lp $ T.pack $ "  Graph: " ++ show (Map.size (gNodes graph)) ++ " nodes, "
                                ++ show (Map.size (gEdges graph)) ++ " edges"

      (enrichedGraph0, finalCommMap) <-
        if cfgNoCluster config
          then pure (graph, Map.empty)
          else do
            let nodesMap = extractionNodes (firExtraction fir)
            case Map.elems nodesMap of
              (seedNode: _) -> do
                let res = resolveResolution (Map.size (gNodes graph)) (cfgResolution config)
                            (cfgMinCommSize config) (cfgMaxLeidenIterations config)
                lpLogInfo lp $ T.pack $ resolutionEcho (resGamma res)
                let (commMap, _cohesion) = clusterSingle graph (nodeId seedNode) 3 res
                    seCfg = (gcSemanticEdges (cfgGraphosConfig config)) { seEnabled = not (cfgNoSemanticEdges config) }
                    force = cfgForceSemanticEdges config
                    mode = semanticMode seCfg force graph
                    semanticEdges = inferSemanticEdgesForMode mode seCfg graph
                    allInferred = inferNonSemanticEdgesWith (cfgEdgeDensity config) seCfg Map.empty graph commMap ++ semanticEdges
                    enriched = if null allInferred
                      then graph { gEmbeddings = Nothing }
                      else (buildGraphFromExtractions (cfgDirected config)
                            [extractionFromLists (Map.elems (gNodes graph))
                                                 (Map.elems (gEdges graph) ++ allInferred)])
                           { gEmbeddings = Nothing }
                logSemanticInference lp seCfg mode semanticEdges
                lpLogInfo lp $ T.pack $ "  Clusters: " ++ show (Map.size commMap)
                pure (enriched, commMap)
              [] -> pure (graph, Map.empty)

      createDirectoryIfMissing True (cfgOutputDir config)
      let indexPath = cfgOutputDir config ++ "/index.json"
      existingIndex <- loadIndex indexPath
      let mergedIndex = mergeIndices existingIndex (firIndex fir)
      saveIndex indexPath mergedIndex
      lpLogInfo lp $ T.pack $ "  Index: " ++ show (Map.size (iiNodes mergedIndex)) ++ " entries → " ++ indexPath

      -- Per-community composition (cluster-composition): feeds the
      -- composition-aware labeling prompt and the exported graph.json.
      -- Nodes carry their community, as in a full build's graph.json, so
      -- graph.html reads the same assignment (GH #404).
      let enrichedGraph = joinCommunitiesToNodes (withCompositions enrichedGraph0 finalCommMap) finalCommMap

      llmLabels <- if cfgLabel config
        then do
          let lblCfg = gcLabeling (cfgGraphosConfig config)
          result <- labelCommunities appEnv enrichedGraph finalCommMap Map.empty lblCfg (cfgOutputDir config)
          pure $ if Map.null (lrLabels result) then Nothing else Just (lrLabels result)
        else pure Nothing

      let analysis = analyzeGraph enrichedGraph finalCommMap (scoreAllCohesion enrichedGraph finalCommMap)
          detection = Detection
            { detectionTotalFiles = 1
            , detectionTotalWords = 0
            , detectionNeedsGraph = True
            , detectionWarning = Nothing
            , detectionFiles = Map.empty
            , detectionClassification = Map.empty
            , detectionExclusions = emptyExclusionCounts
            , detectionScriptExtensions = Map.empty
            }
      exports <- UEP.epExportAll ep enrichedGraph (cfgOutputDir config) analysis config detection
        (extractionErrors (firExtraction fir)) llmLabels []

      fspClearCheckpoint fsp (cfgOutputDir config)
      opShutdownObservability op

      let embWithVectors = length $ filter (not . VU.null . ieVector) (firEmbeddings fir)
      lpLogInfo lp "[ingest] Single-file pipeline complete!"

      pure $ Right SingleFileResult
        { sfrNodes       = Map.size (gNodes enrichedGraph)
        , sfrEdges       = Map.size (gEdges enrichedGraph)
        , sfrCommunities = Map.size finalCommMap
        , sfrGraphPath   = UEP.erJSON exports
        , sfrIndexPath   = indexPath
        , sfrEmbeddingCount = embWithVectors
        }
  ) (pipelineErrorHandler "Single-file pipeline error")
-- | Attach per-community compositions to a clustered graph; an unclustered
-- graph (empty community map) keeps 'Nothing'.
withCompositions :: Graph -> CommunityMap -> Graph
withCompositions g commMap
  | Map.null commMap = g
  | otherwise        = g { gCompositions = Just (computeCompositions g commMap) }

-- ---------------------------------------------------------------------------
-- Incremental community reconciliation (bounded delta)
-- ---------------------------------------------------------------------------

communityMapFromGraph :: Graph -> CommunityMap
communityMapFromGraph g =
  Map.fromListWith (++)
    [ (cid, [nid]) | (nid, n) <- Map.toList (gNodes g), Just cid <- [nodeCommunityId n] ]

affectedCommunities :: Graph -> Graph -> CommunityMap -> [NodeId] -> Set.Set CommunityId
affectedCommunities oldGraph newGraph oldP churnNodes =
  let invertOld = buildReverseIndex oldP
      neigh n g = Set.union (Map.findWithDefault Set.empty n (gAdjFwd g))
                            (Map.findWithDefault Set.empty n (gAdjBack g))
      affectedFrom n =
        maybe [] (\cid -> [cid]) (Map.lookup n invertOld)
          ++ [ cid | u <- Set.toList (Set.union (neigh n oldGraph) (neigh n newGraph))
               , Just cid <- [Map.lookup u invertOld] ]
  in Set.fromList (concatMap affectedFrom churnNodes)

boundedDeltaCommunityUpdate :: Resolution -> Graph -> Graph -> CommunityMap -> [NodeId] -> CommunityMap
boundedDeltaCommunityUpdate res oldGraph newGraph oldP churnNodes =
  let affected = affectedCommunities oldGraph newGraph oldP churnNodes
      carried =
        Map.map (filter (`Map.member` gNodes newGraph))
          (Map.filterWithKey (\cid _ -> not (Set.member cid affected)) oldP)
      carriedMembers = Set.fromList (concat (Map.elems carried))
      affectedNodes = Set.difference (Map.keysSet (gNodes newGraph)) carriedMembers
      sub = subgraph newGraph affectedNodes
      (subComm, _) = clusterGraphWithResolution sub res
      offset =
        case Map.keys carried of
          [] -> 0
          ks -> maximum ks + 1
      reclustered = Map.mapKeys (+ offset) subComm
  in Map.union carried reclustered

-- Backwards-compatible alias: behave as a no-op old graph (full recluster) when
-- no explicit old graph is available.
boundedDeltaCommunityUpdate' :: Resolution -> Graph -> CommunityMap -> [NodeId] -> CommunityMap
boundedDeltaCommunityUpdate' res newGraph oldP churnNodes =
  boundedDeltaCommunityUpdate res newGraph newGraph oldP churnNodes

-- Also exported convenience: incremental clustering on an already-merged graph,
-- treating churn nodes as all nodes (fresh detection). Useful for tests.
clusterAndInferIncremental :: Resolution -> SemanticEdgesConfig -> Bool -> EdgeDensity -> Bool
                           -> Graph -> Graph -> CommunityMap -> [NodeId] -> [NodeId]
                           -> (Graph, CommunityMap, SemanticMode, [Edge])
clusterAndInferIncremental res seCfg force density directed newGraph _oldGraph _oldP _r _a =
  clusterAndInfer res seCfg force density directed newGraph

pathNormalize :: Text -> Text
pathNormalize p =
  let noTrailingSlash = T.dropWhileEnd (== '/') p
      noDotSlash = if T.isPrefixOf "./" noTrailingSlash then T.drop 2 noTrailingSlash else noTrailingSlash
  in noDotSlash

-- Compatibility aliases for alternative naming conventions.
reclusterAffectedCommunities :: Resolution -> Graph -> Graph -> CommunityMap -> [NodeId] -> CommunityMap
reclusterAffectedCommunities = boundedDeltaCommunityUpdate

boundedDeltaCommunities :: Resolution -> Graph -> Graph -> CommunityMap -> [NodeId] -> CommunityMap
boundedDeltaCommunities = boundedDeltaCommunityUpdate

clusterGraphBoundedDelta :: Resolution -> Graph -> Graph -> CommunityMap -> [NodeId] -> CommunityMap
clusterGraphBoundedDelta = boundedDeltaCommunityUpdate
