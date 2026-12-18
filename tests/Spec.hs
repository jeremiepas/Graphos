-- | Full test runner for the `graphos-test` suite.
--
-- Originally driven by "-F -pgmF hspec-discover", a build-time GHC preprocessor
-- that scanned tests/ for *Spec.hs modules. That approach is fragile: it requires
-- the hspec-discover executable to be on PATH at the preprocessor step, but in this
-- project's build environment the exe only lives in the cabal store, so the step
-- failed ("Haskell pre-processor: could not execute: hspec-discover"). This explicit
-- runner mirrors the pattern already used by graphos-test-focus (FocusMain.hs): import
-- each declared spec module and run its "spec". The module list is kept in sync with
-- the cabal other-modules block of this suite.
module Main where

import qualified Test.Hspec
import qualified DocsSpec
import qualified Graphos.Domain.TypesSpec
import qualified Graphos.Domain.ViewSpec
import qualified Graphos.Domain.SpecCheckSpec
import qualified Graphos.Domain.IntentGraphVerificationSpec
import qualified Graphos.Domain.ConfigSpec
import qualified Graphos.Domain.EmbeddingSpec
import qualified Graphos.Domain.Config.IngestSpec
import qualified Graphos.Domain.Config.SourceSpec
import qualified Graphos.Domain.Config.CacheSpec
import qualified Graphos.Domain.Config.TemporalSpec
import qualified Graphos.Domain.Config.HistoryBoostSpec
import qualified Graphos.Domain.Config.MCPReclusterSpec
import qualified Graphos.Domain.Config.SemanticSearchSpec
import qualified Graphos.Domain.Config.SummarizationSpec
import qualified Graphos.Domain.Config.MemorySpec
import qualified Graphos.Infrastructure.System.MemorySpec
import qualified Graphos.Infrastructure.System.ReexecSpec
import qualified Graphos.Infrastructure.System.EncodingSpec
import qualified Graphos.Domain.Types.IngestSpec
import qualified Graphos.Domain.GraphSpec
import qualified Graphos.Domain.CommunitySpec
import qualified Graphos.Domain.ModularityCrossCheckSpec
import qualified Graphos.Domain.Community.LabelSpec
import qualified Graphos.Domain.Community.ClusterInvarianceSpec
import qualified Graphos.Domain.Community.DeterminismSpec
import qualified Graphos.Domain.Community.PermutationSpec
import qualified Graphos.Domain.Community.PartitionSpec
import qualified Graphos.Domain.Community.AgglomerativeSpec
import qualified Graphos.Domain.Community.MQSpec
import qualified Graphos.Domain.Community.ShapeSpec
import qualified Graphos.Domain.Community.RuntimeSpec
import qualified Graphos.Domain.Community.BunchSpec
import qualified Graphos.Domain.Community.BunchHierarchySpec
import qualified Graphos.Domain.Community.LandscapeSpec
import qualified Graphos.Domain.RandomSpec
import qualified Graphos.Domain.LabelingSpec
import qualified Graphos.Domain.AnalysisSpec
import qualified Graphos.Domain.CritiqueSpec
import qualified Graphos.Infrastructure.Critique.LeanSpec
import qualified Graphos.Domain.ContextSpec
import qualified Graphos.UseCase.PipelineSpec
import qualified Graphos.UseCase.StagingSpec
import qualified Graphos.UseCase.ExtractSpec
import qualified Graphos.UseCase.ExtractErrorReportingSpec
import qualified Graphos.UseCase.CodeReviewGraphSpec
import qualified Graphos.UseCase.InferSpec
import qualified Graphos.UseCase.InferDocumentSpec
import qualified Graphos.UseCase.DocLinkParitySpec
import qualified Graphos.UseCase.Extract.HaskellSpec
import qualified Graphos.UseCase.Extract.HaskellCallsSpec
import qualified Graphos.UseCase.SourceSpec
import qualified Graphos.Infrastructure.FileSystem.SourceReaderSpec
import qualified Graphos.UseCase.Extract.ImageSpec
import qualified Graphos.UseCase.Extract.CacheSoundnessSpec
import qualified Graphos.UseCase.QuerySpec
import qualified Graphos.UseCase.ClusterSpec
import qualified Graphos.UseCase.ClusterEvalSpec
import qualified Graphos.UseCase.Query.RefineSpec
import qualified Graphos.UseCase.Query.ExplorerSpec
import qualified Graphos.UseCase.Query.RenderSpec
import qualified Graphos.UseCase.SelectContextSpec
import qualified Graphos.UseCase.SelectContextNoiseSpec
import qualified Graphos.UseCase.SelectContextTemporalSpec
import qualified Graphos.UseCase.SelectContextEquivalenceSpec
import qualified Graphos.UseCase.TemporalSpec
import qualified Graphos.UseCase.SemanticSearchSpec
import qualified Graphos.UseCase.ConversationSummarySpec
import qualified Graphos.UseCase.FormatContextSpec
import qualified Graphos.UseCase.FormatContextBudgetSpec
import qualified Graphos.UseCase.FormatContextHintsSpec
import qualified Graphos.UseCase.DifferentialContextSpec
import qualified Graphos.UseCase.ConversationSpec
import qualified Graphos.UseCase.ConversationReverseIndexSpec
import qualified Graphos.UseCase.LoadSpec
import qualified Graphos.UseCase.ReportSpec
import qualified Graphos.UseCase.StartupValidationSpec
import qualified Graphos.Domain.Graph.ScoreSpec
import qualified Graphos.Domain.Graph.BoundedSpec
import qualified Graphos.Domain.Graph.IndexSpec
import qualified Graphos.Domain.Graph.CollisionSpec
import qualified Graphos.Domain.Graph.DirHashSpec
import qualified Graphos.Domain.Graph.NaturTransformationSpec
import qualified Graphos.Domain.Graph.SCCSpec
import qualified Graphos.Domain.Graph.StructuralSpec
import qualified Graphos.Domain.Graph.ColimitPropertySpec
import qualified Graphos.Domain.Graph.MergeConfluenceSpec
import qualified Graphos.Domain.Graph.ConflictSpec
import qualified Graphos.Domain.Graph.MergeIdempotencySpec
import qualified Graphos.Domain.Graph.UQICohesionSpec
import qualified Graphos.Domain.Graph.UQIFreshRedetectionSpec
import qualified Graphos.Domain.Community.UQICommunitySpec
import qualified Graphos.Domain.Graph.MutationSpec
import qualified Graphos.Domain.Graph.UQIOrderSpec
import qualified Graphos.Domain.Graph.UQIProjectionSpec
import qualified Graphos.Domain.Graph.UQISupportSpec
import qualified Graphos.UseCase.LabelSpec
import qualified Graphos.Domain.Graph.BoundedDeltaCommunitySpec
import qualified Graphos.Domain.Query.Cypher.MappingSpec
import qualified Graphos.Domain.Query.Cypher.ParserSpec
import qualified Graphos.Domain.Query.Cypher.EvalSpec
import qualified Graphos.Infrastructure.Extract.TreeSitter.ConvertSpec
import qualified Graphos.Infrastructure.Extract.TreeSitter.GrammarsSpec
import qualified Graphos.Infrastructure.Extract.TreeSitter.MoreGrammarsSpec
import qualified Graphos.Infrastructure.Extract.TreeSitter.ShapeSpec
import qualified Graphos.Infrastructure.Extract.TreeSitter.ImportsSpec
import qualified Graphos.Infrastructure.Extract.TreeSitter.ComponentSpec
import qualified Graphos.Infrastructure.Extract.TreeSitter.PythonImportsSpec
import qualified Graphos.Infrastructure.Extract.TreeSitter.RuntimeGrammarSpec
import qualified Graphos.Infrastructure.Extract.ImportResolutionSpec
import qualified Graphos.Infrastructure.Extract.ResolveConfigSpec
import qualified Graphos.Infrastructure.Extract.CommandExtractorSpec
import qualified Graphos.Infrastructure.Extract.CobolSpec
import qualified Graphos.Infrastructure.Extract.CobolGrammarSpec
import qualified Graphos.Infrastructure.Extract.TreeSitterSpec
import qualified Graphos.Infrastructure.LSP.ClientSpec
import qualified Graphos.Infrastructure.LSP.TransportSpec
import qualified Graphos.Infrastructure.LSP.SessionSpec
import qualified Graphos.Infrastructure.LLM.EmbeddingSpec
import qualified Graphos.Infrastructure.LLM.EmbeddingCacheSpec
import qualified Graphos.Infrastructure.Observability.SDKSpec
import qualified Graphos.Infrastructure.Server.MCPQuerySpec
import qualified Graphos.Infrastructure.Server.MCPResilienceSpec
import qualified Graphos.Infrastructure.Server.MCPStateSpec
import qualified Graphos.Infrastructure.Server.MCPSemanticSearchSpec
import qualified Graphos.Infrastructure.Server.MCPConversationSummarySpec
import qualified Graphos.Infrastructure.Server.MCPConversationPersistenceSpec
import qualified Graphos.Infrastructure.Server.MCPConversationReverseIndexSpec
import qualified Graphos.Infrastructure.Server.MCPRuntimeCommunitySpec
import qualified Graphos.Infrastructure.Server.MCPDifferentialContextSpec
import qualified Graphos.Infrastructure.Server.QueryAPISpec
import qualified Graphos.Infrastructure.Server.SliceAPISpec
import qualified Graphos.Infrastructure.Server.PayloadAPISpec
import qualified Graphos.UseCase.Query.SliceSpec
import qualified Graphos.UseCase.Query.GroupsSpec
import qualified Graphos.Infrastructure.Server.StaticSpec
import qualified Graphos.Infrastructure.Server.OriginPolicySpec
import qualified Graphos.Infrastructure.Server.ViewAPISpec
import qualified Graphos.Infrastructure.FileSystem.OfficeConvertSpec
import qualified Graphos.Infrastructure.Extract.OfficeSpec
import qualified Graphos.UseCase.OfficeXmlExtractionSpec
import qualified Graphos.Infrastructure.FileSystem.IgnoreSpec
import qualified Graphos.Infrastructure.FileSystem.AtomicWriteSpec
import qualified Graphos.Infrastructure.Scaffold.WriterSpec
import qualified Graphos.Domain.ScaffoldSpec
import qualified Graphos.UseCase.ScaffoldSpec
import qualified Graphos.CLI.ParserSpec
import qualified Graphos.UseCase.OpenSpecViewSpec
import qualified Graphos.UseCase.CallGraphSpec
import qualified Graphos.UseCase.CDeclarationsSpec
import qualified Graphos.Regression.ContextNoiseRegressionSpec
import qualified Graphos.Infrastructure.Export.HTMLSpec
import qualified Graphos.Infrastructure.Export.JGFSpec
import qualified Graphos.Infrastructure.Export.Neo4jSpec
import qualified Graphos.Infrastructure.Export.PersistMutationSpec
import qualified Graphos.Infrastructure.Export.ResearchHTMLSpec
import qualified Graphos.UseCase.SubgraphSpec
import qualified Graphos.UseCase.DiffSpec
import qualified Graphos.UseCase.SubgraphSeedSpec
import qualified Graphos.UseCase.Query.CypherFormatSpec
import qualified Graphos.Infrastructure.Export.CanvasSpec
import qualified Graphos.Infrastructure.Export.GraphMLSpec
import qualified Graphos.CLI.SubcommandHelpSpec
import qualified Graphos.CLI.GraphOutputsSpec
import qualified Graphos.UseCase.ResearchSpec
import qualified Graphos.CLI.ResearchSpec
import qualified Graphos.Infrastructure.Server.ResearchAPISpec
import qualified Graphos.Domain.Query.ResearchSpec
import qualified Graphos.UseCase.DetectSpec
import qualified Graphos.Domain.ShebangSpec
import qualified Graphos.Domain.CobolSpec
import qualified Graphos.UseCase.CobolCallResolutionSpec
import qualified Graphos.UseCase.CobolWatchSpec
import qualified Graphos.UseCase.WatchGraphJsonSpec
import qualified Graphos.UseCase.CobolLspDispatchSpec
import qualified Graphos.UseCase.LSPUnusableServerSpec
import qualified Graphos.CLI.LServersSpec
import qualified Graphos.UseCase.LSPExtractionEdgesSpec
import qualified Graphos.UseCase.TerraformReferencesSpec
import qualified Graphos.UseCase.DetectClassificationSpec
import qualified Graphos.Fidelity.ImportEdgesSpec
import qualified Graphos.Fidelity.GraphCoverageSpec
import qualified Graphos.Fidelity.CobolCorpusSpec
import qualified Graphos.UseCase.ExportSpec
import qualified Graphos.UseCase.PipelineIncrementalSpec
import qualified Graphos.UseCase.InferBetweennessWiringSpec
import qualified Graphos.UseCase.IngestSpec
import qualified Graphos.UseCase.IngestViewSpec
import qualified Graphos.Infrastructure.FileSystem.CacheSpec
import qualified Graphos.UseCase.LabelCacheSpec
import qualified Graphos.UseCase.UpdateConfluenceSpec
import qualified Graphos.UseCase.ClusterOnlySpec
import qualified Graphos.UseCase.BuildDropsSpec
import qualified Graphos.UseCase.WatchCacheSpec
import qualified Graphos.Domain.Intent.ClassifierSpec
import qualified Graphos.Domain.Intent.ProjectionSpec
import qualified Graphos.Domain.Config.OutputSpec
import qualified Graphos.Infrastructure.FileSystem.OutputPlacementSpec
import qualified Graphos.Infrastructure.FileSystem.WatcherSpec

main :: IO ()
main = Test.Hspec.hspec $ do
  Graphos.Domain.TypesSpec.spec
  Graphos.Domain.ViewSpec.spec
  Graphos.Domain.SpecCheckSpec.spec
  Graphos.Domain.IntentGraphVerificationSpec.spec
  Graphos.Domain.ConfigSpec.spec
  Graphos.Domain.EmbeddingSpec.spec
  Graphos.Domain.Config.IngestSpec.spec
  Graphos.Domain.Config.SourceSpec.spec
  Graphos.Domain.Config.CacheSpec.spec
  Graphos.Domain.Config.TemporalSpec.spec
  Graphos.Domain.Config.HistoryBoostSpec.spec
  Graphos.Domain.Config.MCPReclusterSpec.spec
  Graphos.Domain.Config.SemanticSearchSpec.spec
  Graphos.Domain.Config.SummarizationSpec.spec
  Graphos.Domain.Config.MemorySpec.spec
  Graphos.Infrastructure.System.MemorySpec.spec
  Graphos.Infrastructure.System.ReexecSpec.spec
  Graphos.Infrastructure.System.EncodingSpec.spec
  Graphos.Domain.Types.IngestSpec.spec
  Graphos.Domain.GraphSpec.spec
  Graphos.Domain.CommunitySpec.spec
  Graphos.Domain.ModularityCrossCheckSpec.spec
  Graphos.Domain.Community.LabelSpec.spec
  Graphos.Domain.Community.ClusterInvarianceSpec.spec
  Graphos.Domain.Community.DeterminismSpec.spec
  Graphos.Domain.Community.PermutationSpec.spec
  Graphos.Domain.Community.PartitionSpec.spec
  Graphos.Domain.Community.AgglomerativeSpec.spec
  Graphos.Domain.Community.MQSpec.spec
  Graphos.Domain.Community.ShapeSpec.spec
  Graphos.Domain.Community.RuntimeSpec.spec
  Graphos.Domain.Community.BunchSpec.spec
  Graphos.Domain.Community.BunchHierarchySpec.spec
  Graphos.Domain.Community.LandscapeSpec.spec
  Graphos.Domain.RandomSpec.spec
  Graphos.Domain.LabelingSpec.spec
  Graphos.Domain.AnalysisSpec.spec
  Graphos.Domain.CritiqueSpec.spec
  Graphos.Infrastructure.Critique.LeanSpec.spec
  Graphos.Domain.ContextSpec.spec
  Graphos.UseCase.PipelineSpec.spec
  Graphos.UseCase.StagingSpec.spec
  Graphos.UseCase.ExtractSpec.spec
  Graphos.UseCase.ExtractErrorReportingSpec.spec
  Graphos.UseCase.CodeReviewGraphSpec.spec
  Graphos.UseCase.InferSpec.spec
  Graphos.UseCase.InferDocumentSpec.spec
  Graphos.UseCase.DocLinkParitySpec.spec
  Graphos.UseCase.Extract.HaskellSpec.spec
  Graphos.UseCase.Extract.HaskellCallsSpec.spec
  Graphos.UseCase.SourceSpec.spec
  Graphos.Infrastructure.FileSystem.SourceReaderSpec.spec
  Graphos.UseCase.Extract.ImageSpec.spec
  Graphos.UseCase.Extract.CacheSoundnessSpec.spec
  Graphos.UseCase.QuerySpec.spec
  Graphos.UseCase.ClusterSpec.spec
  Graphos.UseCase.ClusterEvalSpec.spec
  Graphos.UseCase.Query.RefineSpec.spec
  Graphos.UseCase.Query.ExplorerSpec.spec
  Graphos.UseCase.Query.RenderSpec.spec
  Graphos.UseCase.SelectContextSpec.spec
  Graphos.UseCase.SelectContextNoiseSpec.spec
  Graphos.UseCase.SelectContextTemporalSpec.spec
  Graphos.UseCase.SelectContextEquivalenceSpec.spec
  Graphos.UseCase.TemporalSpec.spec
  Graphos.UseCase.SemanticSearchSpec.spec
  Graphos.UseCase.ConversationSummarySpec.spec
  Graphos.UseCase.FormatContextSpec.spec
  Graphos.UseCase.FormatContextBudgetSpec.spec
  Graphos.UseCase.FormatContextHintsSpec.spec
  Graphos.UseCase.DifferentialContextSpec.spec
  Graphos.UseCase.ConversationSpec.spec
  Graphos.UseCase.ConversationReverseIndexSpec.spec
  Graphos.UseCase.LoadSpec.spec
  Graphos.UseCase.ReportSpec.spec
  Graphos.UseCase.StartupValidationSpec.spec
  Graphos.Domain.Graph.ScoreSpec.spec
  Graphos.Domain.Graph.BoundedSpec.spec
  Graphos.Domain.Graph.IndexSpec.spec
  Graphos.Domain.Graph.CollisionSpec.spec
  Graphos.Domain.Graph.DirHashSpec.spec
  Graphos.Domain.Graph.NaturTransformationSpec.spec
  Graphos.Domain.Graph.SCCSpec.spec
  Graphos.Domain.Graph.StructuralSpec.spec
  Graphos.Domain.Graph.ColimitPropertySpec.spec
  Graphos.Domain.Graph.MergeConfluenceSpec.spec
  Graphos.Domain.Graph.ConflictSpec.spec
  Graphos.Domain.Graph.MergeIdempotencySpec.spec
  Graphos.Domain.Graph.UQICohesionSpec.spec
  Graphos.Domain.Graph.UQIFreshRedetectionSpec.spec
  Graphos.Domain.Community.UQICommunitySpec.spec
  Graphos.Domain.Graph.MutationSpec.spec
  Graphos.Domain.Graph.UQIOrderSpec.spec
  Graphos.Domain.Graph.UQIProjectionSpec.spec
  Graphos.Domain.Graph.UQISupportSpec.spec
  Graphos.UseCase.LabelSpec.spec
  Graphos.Domain.Graph.BoundedDeltaCommunitySpec.spec
  Graphos.Domain.Query.Cypher.MappingSpec.spec
  Graphos.Domain.Query.Cypher.ParserSpec.spec
  Graphos.Domain.Query.Cypher.EvalSpec.spec
  Graphos.Infrastructure.Extract.TreeSitter.ConvertSpec.spec
  Graphos.Infrastructure.Extract.TreeSitter.GrammarsSpec.spec
  Graphos.Infrastructure.Extract.TreeSitter.MoreGrammarsSpec.spec
  Graphos.Infrastructure.Extract.TreeSitter.ShapeSpec.spec
  Graphos.Infrastructure.Extract.TreeSitter.ImportsSpec.spec
  Graphos.Infrastructure.Extract.TreeSitter.ComponentSpec.spec
  Graphos.Infrastructure.Extract.TreeSitter.PythonImportsSpec.spec
  Graphos.Infrastructure.Extract.TreeSitter.RuntimeGrammarSpec.spec
  Graphos.Infrastructure.Extract.ImportResolutionSpec.spec
  Graphos.Infrastructure.Extract.ResolveConfigSpec.spec
  Graphos.Infrastructure.Extract.CommandExtractorSpec.spec
  Graphos.Infrastructure.Extract.CobolSpec.spec
  Graphos.Infrastructure.Extract.CobolGrammarSpec.spec
  Graphos.Infrastructure.Extract.TreeSitterSpec.spec
  Graphos.Infrastructure.LSP.ClientSpec.spec
  Graphos.Infrastructure.LSP.TransportSpec.spec
  Graphos.Infrastructure.LSP.SessionSpec.spec
  Graphos.Infrastructure.LLM.EmbeddingSpec.spec
  Graphos.Infrastructure.LLM.EmbeddingCacheSpec.spec
  Graphos.Infrastructure.Observability.SDKSpec.spec
  Graphos.Infrastructure.Server.MCPQuerySpec.spec
  Graphos.Infrastructure.Server.MCPResilienceSpec.spec
  Graphos.Infrastructure.Server.MCPStateSpec.spec
  Graphos.Infrastructure.Server.MCPSemanticSearchSpec.spec
  Graphos.Infrastructure.Server.MCPConversationSummarySpec.spec
  Graphos.Infrastructure.Server.MCPConversationPersistenceSpec.spec
  Graphos.Infrastructure.Server.MCPConversationReverseIndexSpec.spec
  Graphos.Infrastructure.Server.MCPRuntimeCommunitySpec.spec
  Graphos.Infrastructure.Server.MCPDifferentialContextSpec.spec
  Graphos.Infrastructure.Server.QueryAPISpec.spec
  Graphos.Infrastructure.Server.SliceAPISpec.spec
  Graphos.Infrastructure.Server.PayloadAPISpec.spec
  Graphos.UseCase.Query.SliceSpec.spec
  Graphos.UseCase.Query.GroupsSpec.spec
  Graphos.Infrastructure.Server.StaticSpec.spec
  Graphos.Infrastructure.Server.OriginPolicySpec.spec
  Graphos.Infrastructure.Server.ViewAPISpec.spec
  Graphos.Infrastructure.FileSystem.OfficeConvertSpec.spec
  Graphos.Infrastructure.Extract.OfficeSpec.spec
  Graphos.UseCase.OfficeXmlExtractionSpec.spec
  Graphos.Infrastructure.FileSystem.IgnoreSpec.spec
  Graphos.Infrastructure.FileSystem.AtomicWriteSpec.spec
  Graphos.Infrastructure.Scaffold.WriterSpec.spec
  Graphos.Domain.ScaffoldSpec.spec
  Graphos.UseCase.ScaffoldSpec.spec
  Graphos.CLI.ParserSpec.spec
  Graphos.UseCase.OpenSpecViewSpec.spec
  Graphos.UseCase.CallGraphSpec.spec
  Graphos.UseCase.CDeclarationsSpec.spec
  Graphos.Regression.ContextNoiseRegressionSpec.spec
  Graphos.Infrastructure.Export.HTMLSpec.spec
  Graphos.Infrastructure.Export.JGFSpec.spec
  Graphos.Infrastructure.Export.Neo4jSpec.spec
  Graphos.Infrastructure.Export.PersistMutationSpec.spec
  Graphos.Infrastructure.Export.ResearchHTMLSpec.spec
  Graphos.UseCase.SubgraphSpec.spec
  Graphos.UseCase.DiffSpec.spec
  Graphos.UseCase.SubgraphSeedSpec.spec
  Graphos.UseCase.Query.CypherFormatSpec.spec
  Graphos.Infrastructure.Export.CanvasSpec.spec
  Graphos.Infrastructure.Export.GraphMLSpec.spec
  Graphos.CLI.SubcommandHelpSpec.spec
  Graphos.CLI.GraphOutputsSpec.spec
  Graphos.UseCase.ResearchSpec.spec
  Graphos.CLI.ResearchSpec.spec
  Graphos.Infrastructure.Server.ResearchAPISpec.spec
  Graphos.Domain.Query.ResearchSpec.spec
  Graphos.UseCase.DetectSpec.spec
  Graphos.Domain.ShebangSpec.spec
  Graphos.Domain.CobolSpec.spec
  Graphos.UseCase.CobolCallResolutionSpec.spec
  Graphos.UseCase.CobolWatchSpec.spec
  Graphos.UseCase.WatchGraphJsonSpec.spec
  Graphos.UseCase.CobolLspDispatchSpec.spec
  Graphos.UseCase.LSPUnusableServerSpec.spec
  Graphos.CLI.LServersSpec.spec
  Graphos.UseCase.LSPExtractionEdgesSpec.spec
  Graphos.UseCase.TerraformReferencesSpec.spec
  Graphos.UseCase.DetectClassificationSpec.spec
  Graphos.Fidelity.ImportEdgesSpec.spec
  Graphos.Fidelity.GraphCoverageSpec.spec
  Graphos.Fidelity.CobolCorpusSpec.spec
  Graphos.UseCase.ExportSpec.spec
  Graphos.UseCase.PipelineIncrementalSpec.spec
  Graphos.UseCase.InferBetweennessWiringSpec.spec
  Graphos.UseCase.IngestSpec.spec
  Graphos.UseCase.IngestViewSpec.spec
  Graphos.Infrastructure.FileSystem.CacheSpec.spec
  Graphos.UseCase.LabelCacheSpec.spec
  Graphos.UseCase.UpdateConfluenceSpec.spec
  Graphos.UseCase.ClusterOnlySpec.spec
  Graphos.UseCase.BuildDropsSpec.spec
  Graphos.UseCase.WatchCacheSpec.spec
  Graphos.Domain.Intent.ClassifierSpec.spec
  Graphos.Domain.Intent.ProjectionSpec.spec
  Graphos.Domain.Config.OutputSpec.spec
  Graphos.Infrastructure.FileSystem.OutputPlacementSpec.spec
  Graphos.Infrastructure.FileSystem.WatcherSpec.spec
  DocsSpec.spec

