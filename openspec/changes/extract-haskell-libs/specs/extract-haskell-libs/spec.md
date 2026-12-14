## ADDED Requirements

### Requirement: Library repository scaffold

Each extracted library repository SHALL carry its own scaffold: a Cabal 3.0
library with an hspec-discover test suite, `cabal.project`, `devenv.nix` /
`devenv.yaml` / `devenv.lock` / `.envrc` providing the same GHC 9.10
toolchain as Graphos, an MIT `LICENSE` with the same copyright holder as
Graphos, `README.md` (including the manual Hackage release steps),
`CHANGELOG.md` and `.gitignore`.

#### Scenario: a fresh clone builds and tests
- **WHEN** a library repository is cloned into an empty directory with no
  sibling checkout
- **THEN** `devenv shell -- bash -c 'cabal build all && cabal test all'`
  succeeds
- **AND** the build is warning-free with `--flag dev` (`-Werror`)

### Requirement: Library CI

Each library repository SHALL have a `.github/workflows/ci.yml` that runs on
every push and pull request on a GitHub-hosted runner, builds and tests the
package with the toolchain from `devenv.nix`, pins every action to a full
commit SHA and declares `permissions: contents: read`. No workflow on a
repository's default branch SHALL upload to Hackage or require a secret, and
this change SHALL NOT add secrets. Pre-existing Hackage publishing in the
`graphos-types` repository (an Actions secret, a stale `main` branch with a
publish workflow, older branches and an open pull request with a Hackage
workflow) is outside this change; removing it is the owner's decision.

#### Scenario: CI builds and tests the package
- **WHEN** a push triggers the CI workflow
- **THEN** the job runs `cabal build`, `cabal test`, `cabal check` and
  `cabal sdist`
- **AND** every `uses:` reference is pinned to a 40-character commit SHA

#### Scenario: graphos-types CI runs for its default branch only
- **WHEN** a commit is pushed to the stale `main` branch of `graphos-types`
- **THEN** the CI workflow of `master` does not run for it

### Requirement: graphos-types package

The system SHALL extract `Domain/Types/*` (Node, Edge, Graph, Analysis,
GraphFile, JGF, Writer, Ingest), `Domain/Community/Composition.hs` and the
graph algebra `Domain/Graph.hs` + `Domain/Graph/{Core,Query,Analysis,FGL,
Index,Mutation,Diff,DirHash,Bounded}.hs` into a separate package
`graphos-types`, exposing `Graphos.Types.*` and `Graphos.Graph.*`, with the
shared `Node`, `Edge`, `Graph`, `Relation`, `Confidence`, `CommunityId`,
`NodeId`, `EdgeId`, `FileType` and `CommunityMap` types and their
`FromJSON`/`ToJSON` instances. The package SHALL have zero dependencies on
any other `graphos-*` package. Graphos' configuration and pipeline types
SHALL stay in Graphos.

#### Scenario: graphos-types builds standalone
- **WHEN** `cabal build` is run in the `graphos-types` repo
- **THEN** it compiles without referencing the `graphos` package
- **AND** all type modules and their Aeson instances are exposed

#### Scenario: graphos-types is published
- **WHEN** the maintainer releases a version
- **THEN** `graphos-types` is uploaded to Hackage
- **AND** `cabal install graphos-types` succeeds in a clean shell

### Requirement: graphos-leiden package

The system SHALL extract `Domain/Community.hs` and `Domain/Community/Label.hs`
into a separate package `graphos-leiden` implementing the Leiden
community-detection algorithm. The package SHALL depend on `graphos-types` and
expose `detectCommunities`, `detectCommunitiesWithResolution`,
`cohesionScore`, `scoreAllCohesion`, `Resolution`, `MergeStrategy`,
`mergeSmallCommunities`, `selectRepresentatives`, `filterEdgesByNodeSet`,
`CommunityStats`, and `computeCommunityStats`.

#### Scenario: graphos-leiden builds standalone
- **WHEN** `cabal build` is run in the `graphos-leiden` repo
- **THEN** it compiles depending only on `graphos-types` and external libs
- **AND** `cabal test` passes the community-detection test suite

#### Scenario: graphos-leiden is published
- **WHEN** the maintainer releases a version
- **THEN** `graphos-leiden` is uploaded to Hackage
- **AND** `cabal install graphos-leiden` succeeds in a clean shell without
  installing the `graphos` executable package

### Requirement: graphos-cypher package

The system SHALL extract `Domain/Query/Cypher/AST.hs`,
`Domain/Query/Cypher/Parser.hs`, `Domain/Query/Cypher/Eval.hs`, and
`Domain/Query/Cypher/Mapping.hs` into a separate package `graphos-cypher`
providing an OpenCypher subset AST, parser, and evaluator. The package SHALL
depend on `graphos-types` and expose `CypherQuery`, `PatternElem`, `NodePat`,
`RelPat`, `RelDir`, `HopRange`, `Predicate`, `CompareOp`, `PropRef`,
`ReturnClause`, `ReturnItem`, `OrderItem`, and `Expr`.

#### Scenario: graphos-cypher builds standalone
- **WHEN** `cabal build` is run in the `graphos-cypher` repo
- **THEN** it compiles depending only on `graphos-types` and external libs
- **AND** `cabal test` passes the Cypher parser and evaluator tests

#### Scenario: graphos-cypher is published
- **WHEN** the maintainer releases a version
- **THEN** `graphos-cypher` is uploaded to Hackage
- **AND** `cabal install graphos-cypher` succeeds in a clean shell

### Requirement: graphos-context package

The system SHALL extract `Domain/Context.hs`, `UseCase/SelectContext.hs`,
`UseCase/FormatContext.hs`, and the temporal boost they use
(`UseCase/Temporal.hs`, `Domain/Config/Temporal.hs`) into a separate package
`graphos-context` providing LLM context-graph selection and token-budgeted
formatting. The package SHALL depend on `graphos-types` and expose
`QueryComplexity`, `ContextBudget`, `SelectedContext`, `SelectionStrategy`,
`ConversationNode`, `ConversationRelation`, `defaultBudget`,
`budgetForComplexity`, and `emptySelectedContext`.

#### Scenario: graphos-context builds standalone
- **WHEN** `cabal build` is run in the `graphos-context` repo
- **THEN** it compiles depending only on `graphos-types` and external libs
- **AND** `cabal test` passes the context-selection and formatting tests

#### Scenario: graphos-context is published
- **WHEN** the maintainer releases a version
- **THEN** `graphos-context` is uploaded to Hackage
- **AND** `cabal install graphos-context` succeeds in a clean shell

### Requirement: graphos-lsp-extract package

The system SHALL extract `Infrastructure/LSP/Protocol.hs`,
`Infrastructure/LSP/Transport.hs`, `Infrastructure/LSP/Client.hs`,
`Infrastructure/LSP/Capabilities.hs`, `Infrastructure/LSP/CapabilityParse.hs`,
`Infrastructure/LSP/Extraction.hs`, and `Infrastructure/LSP/ServerMap.hs` into
a separate package `graphos-lsp-extract` providing an LSP client
specialized for code-structure extraction. Because extraction produces graph
nodes and edges, the package SHALL depend on `graphos-types` and on no other
`graphos-*` package, and SHALL expose `LSPClient`, `LSPClientConfig`,
`defaultLSPConfig`, `connectToLSP`, `disconnectLSP`,
`extractDocumentSymbols`, `extractCallHierarchy`, `extractReferences`,
`extractWorkspaceSymbols`, `parseServerCapabilities`, `findLSPServer`, and
`languageIdFromExt`.

#### Scenario: graphos-lsp-extract builds standalone
- **WHEN** `cabal build` is run in the `graphos-lsp-extract` repo
- **THEN** it compiles depending only on `graphos-types` and external libs
- **AND** `cabal test` passes the LSP transport tests

#### Scenario: graphos-lsp-extract is published
- **WHEN** the maintainer releases a version
- **THEN** `graphos-lsp-extract` is uploaded to Hackage
- **AND** `cabal install graphos-lsp-extract` succeeds in a clean shell

### Requirement: graphos-graph-export package

The system SHALL extract `Infrastructure/Export/Neo4j.hs`,
`Infrastructure/Export/GraphML.hs`, `Infrastructure/Export/JSON.hs` and
`Domain/CypherHash.hs` into a separate package `graphos-graph-export`
unifying Neo4j Cypher statement generation, GraphML and `graph.json` / JGF
output. The package SHALL depend on `graphos-types` and `graphos-leiden` and
expose `exportCypher`, `pushToNeo4j`, `exportGraphML`, and the JSON / JGF
serializer. The Obsidian exporter SHALL stay in Graphos, since it depends on
Graphos' diff use case through the canvas writer.

#### Scenario: graphos-graph-export builds standalone
- **WHEN** `cabal build` is run in the `graphos-graph-export` repo
- **THEN** it compiles depending only on `graphos-types`, `graphos-leiden`
  and external libs
- **AND** `cabal test` passes the export test suite

#### Scenario: graphos-graph-export is published
- **WHEN** the maintainer releases a version
- **THEN** `graphos-graph-export` is uploaded to Hackage
- **AND** `cabal install graphos-graph-export` succeeds in a clean shell

### Requirement: Graphos depends on the extracted packages

The `graphos.cabal` SHALL add `graphos-types`, `graphos-leiden`,
`graphos-cypher`, `graphos-context`, `graphos-lsp-extract`, and
`graphos-graph-export` to its `build-depends` and SHALL remove the
corresponding modules from `exposed-modules` and from `src/`. Until the
packages are published on Hackage, `cabal.project` SHALL fetch them with
`source-repository-package` stanzas pinned to commits. The Graphos CLI
behaviour and output formats SHALL remain unchanged.

#### Scenario: Graphos builds with the extracted packages
- **WHEN** `cabal build all` is run in the Graphos repo with `--flag dev`
- **THEN** it compiles importing the extracted packages
- **AND** no extracted source files remain under `src/Graphos/`

#### Scenario: Graphos tests pass
- **WHEN** `cabal test graphos-test` is run in the Graphos repo
- **THEN** all existing Hspec specs pass with no regressions
