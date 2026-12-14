## Context

Graphos is a single 0.1.0.0 Cabal package exposing ~110 modules across Domain,
UseCase, and Infrastructure layers. Several module clusters are self-contained,
depend on few external libraries, and fill ecosystem gaps that no existing
Hackage package covers. Keeping them private in the `graphos` package means no
other Haskell tool can reuse them and the module boundaries are informal rather
than enforced by Cabal.

The homelab repository already manages K3s-deployed self-hosted GitHub Actions
runners via `scripts/create-runner.sh`, so each new library repo can get CI
without external services.

## Goals / Non-Goals

**Goals:**
- Publish 6 reusable Haskell libraries on Hackage, each in its own public repo.
- Create a Haskell-library template + scaffolding script in the homelab.
- Wire Graphos to consume the published packages and remove duplicated source.
- Enforce clean interface boundaries via Cabal package borders.

**Non-Goals:**
- Splitting Graphos itself into multiple in-repo sub-libraries (polyrepo only).
- Publishing a binary/executable package (all 6 are libraries).
- Changing Graphos's public CLI or output formats.
- Supporting GHC versions other than 9.10 (matches Graphos's Nix shell).

## Decisions

### D1: Separate repos (polyrepo), not monorepo

Each library lives in its own public GitHub repository (`jeremiepas/<name>`)
and is published to Hackage independently. Graphos depends on Hackage versions.

- *Alternative: monorepo under Graphos `libs/`* — rejected: the user explicitly
  requested separate repos with public visibility and independent Hackage
  releases.
- *Alternative: umbrella repo with per-lib subpackages* — rejected: more
  coupling than desired; defeats the goal of independent versioning and
  discoverability on Hackage.

### D2: Shared `graphos-types` foundation package

A sixth package (`graphos-types`) holds the Node/Edge/Graph/Relation/
Confidence types. The other type-dependent packages (`graphos-leiden`,
`graphos-cypher`, `graphos-context`, `graphos-graph-export`) depend on it.

- *Alternative: each lib defines its own minimal Node/Edge record* — rejected:
  duplicated types break composability; consumers mixing libs would face
  conversion overhead.
- *Alternative: skip coupled libs* — rejected: the Leiden and Cypher packages
  are the highest-value extractions and both need the types.

### D3: Dependency extraction order

```
graphos-types          (no intra-Graphos deps)
  ├── graphos-leiden        (depends on graphos-types)
  ├── graphos-cypher        (depends on graphos-types)
  ├── graphos-context       (depends on graphos-types)
  └── graphos-graph-export   (depends on graphos-types)
graphos-lsp-extract    (no intra-Graphos deps — can proceed in parallel)
```

Phase B extracts `graphos-types`. Phase C extracts the 5 dependents (4 depend
on types, 1 is independent). This ordering prevents circular dependencies and
lets each Hackage package pin a concrete `graphos-types` version.

### D4: Template lives in homelab, not Graphos

The library template + scaffolding script are homelab assets
(`templates/haskell-lib-template/`, `scripts/create-haskell-lib.sh`) because
they serve all Haskell projects, not just Graphos.

- *Alternative: template inside Graphos* — rejected: the template is general
  infrastructure, not Graphos-specific.

### D5: CI via self-hosted K3s runners (one per repo)

Each library repo gets a GitHub Actions self-hosted runner deployed via the
existing `scripts/create-runner.sh` pattern. CI runs `cabal build` and
`cabal test` on push.

- *Alternative: GitHub-hosted runners* — rejected: the homelab already runs
  self-hosted runners for Graphos and other repos; consistency is better.
- *Alternative: single shared runner for all 6 repos* — rejected: labels
  allow per-repo isolation and independent scaling.

### D6: devenv.nix as the dev-shell format

The template uses `devenv.nix` (devenv.sh) mirroring Graphos's existing setup
(GHC 9.10, cabal, HLS, hspec-discover).

- *Alternative: plain `shell.nix`* — rejected: Graphos already uses devenv;
  consistency reduces onboarding friction.

### D7: MIT license

All 6 libraries use MIT, matching Graphos.

- *Alternative: BSD-3-Clause* — rejected: consistency with the parent project
  is preferred.
- *Alternative: Apache-2.0* — rejected: adds patent-clause complexity
  unnecessary for these small libs.

### D8: Hackage release via manual tag-triggered workflow

A `.github/workflows/hackage.yml` runs `cabal sdist` + `cabal upload` on
git tags. Releases are manual (not auto-published on every push) to keep
versioning deliberate.

## Risks / Trade-offs

- **Circular dependency between `graphos-types` and Graphos** → mitigated by
  extracting types as a leaf package with zero Graphos imports; Graphos imports
  it, never the reverse.
- **Version skew** (Graphos pinned to an older `graphos-types` while a lib
  moves ahead) → mitigated by PVP version bounds in each `.cabal` and
  deliberate tag-based releases.
- **Extraction breaks Graphos build** → mitigated by extracting in order and
  running `cabal build --flag dev && cabal test` after each wiring step.
- **Maintenance overhead of 6+1 repos** → accepted; the template + scaffold
  script reduce per-repo setup to minutes, and CI is already automated.
- **Hackage namespace collision** → `graphos-*` names are currently unused on
  Hackage (verified); `graphos` itself is not published yet either.

## Migration Plan

1. **Phase A — Template + scaffold** (homelab):
   - Create `templates/haskell-lib-template/`.
   - Create `scripts/create-haskell-lib.sh`.
   - Create 6 runner deployments via `scripts/create-runner.sh`.

2. **Phase B — `graphos-types`**:
   - Scaffold repo, copy `Domain/Types.hs` + `Types/*`.
   - Publish `graphos-types-0.1.0.0` to Hackage.

3. **Phase C — 5 dependent libs** (parallelizable):
   - Scaffold each repo, copy source modules, adapt imports to
     `graphos-types`.
   - Publish each to Hackage.

4. **Phase D — Graphos integration**:
   - Add Hackage deps to `graphos.cabal`.
   - Remove extracted source from `src/`.
   - Verify: `cabal build --flag dev && cabal test`.

## Verification Strategy

- Each library: `cabal build --flag dev && cabal test` in its own repo.
- Graphos after wiring: `cabal build --flag dev && cabal test` passes with no
  regressions (existing Hspec suite covers Community, Cypher, Context, LSP,
  Export, Types).
- Hackage: `cabal sdist` produces a clean tarball; `cabal upload --publish`
  succeeds; a fresh `cabal install graphos-leiden` in a clean shell builds
  without Graphos present.
## Implementation decisions (2026-12, owner-approved scope)

The owner approved a reduced scope for this change: create the six public
GitHub repositories and push the packages, wire Graphos onto them, but **do
not publish to Hackage** and **do not touch the homelab repository** (no
template, no scaffolding script, no runner deployments, no secrets). The
decisions below record how the implementation departs from the plan above
and why. They supersede D4, D5 and D8 where they conflict.

### D9: No homelab template; scaffold written per repository

Each repository carries the scaffold directly: Cabal 3.0 library +
hspec-discover test suite, `cabal.project`, `devenv.nix` / `devenv.yaml` /
`devenv.lock` / `.envrc` (the same GHC 9.10 toolchain and nixpkgs pin as
Graphos), MIT `LICENSE` (same copyright holder as Graphos), `README.md`,
`CHANGELOG.md`, `.gitignore`.

### D10: CI on GitHub-hosted runners, no Hackage workflow

`.github/workflows/ci.yml` runs on `ubuntu-latest` (no self-hosted runners
were approved), with every action pinned to the same full commit SHAs as
Graphos' workflows and `permissions: contents: read`. It bootstraps devenv
from `devenv.lock`'s nixpkgs revision, then runs `cabal build all --flag dev`,
`cabal test all --flag dev`, `cabal check` and `cabal sdist`. No Hackage
workflow is shipped: every README documents the manual `cabal upload` steps,
and this change adds no secret anywhere. The `graphos-types` CI runs for
`master` (its default branch) only.

The `graphos-types` repository predates this change and still carries
Hackage publishing that contradicts this decision: a repository Actions
secret `HACKAGE_API_KEY`, a stale `main` branch whose `publish.yml` uploads
with it, and older feature branches plus open pull request #3 that carry a
`hackage.yml`. They belong to the owner and were left in place (nothing was
deleted or closed); removing the secret and retiring those branches and the
pull request is an owner action, tracked as task 9.5. The five new
repositories have none of these.

### D11: The graph algebra lives in `graphos-types`

Since this change was written, `Graphos.Domain.Community`, the Cypher
evaluator and context selection all came to depend on the in-memory `Graph`
value and its algebra (`Graphos.Domain.Graph.{Core,Query,Analysis,FGL,
Index,Mutation,Diff,DirHash,Bounded}`), and `Graph.Core` carries the
per-community `CompositionMap`. These modules depend only on the type
modules, so they move into `graphos-types` as `Graphos.Graph.*`, with
`Graphos.Domain.Community.Composition` as `Graphos.Types.Composition`
(task 4.3 allowed moving the graph interface there). The alternative, a
minimal local `Graph` record per package, would duplicate the algebra and
force conversions in Graphos.

`Graphos.Domain.Graph.Conflict` (imports the Leiden module) and
`Graphos.Domain.Graph.Score` stay in Graphos.

### D12: `Graphos.Domain.Types` stays as a Graphos facade

`Graphos.Domain.Types` re-exported the type modules together with Graphos'
configuration (`Graphos.Domain.Config`) and pipeline types
(`Graphos.Domain.Types.Pipeline`, which depends on configuration, the HTML
mode and the ignore-file reader). Configuration and pipeline types are
Graphos-specific and stay in Graphos. `graphos-types` ships its own hub,
`Graphos.Types`, without them; in Graphos, `Graphos.Domain.Types` remains a
re-export facade over `Graphos.Types` plus the configuration and pipeline
types, so the ~150 modules that import it are unchanged.
`Graphos.Domain.Types.Pipeline` stays in Graphos under its name.

`FileEntry` (the ingest-index record) moves from `Graphos.Domain.Config.Ingest`
to `Graphos.Types.Ingest`, which needs it; `Config.Ingest` re-exports it.

### D13: `graphos-lsp-extract` depends on `graphos-types`

The extraction half of the LSP client turns symbols into Graphos nodes and
edges, so it needs the node and edge types. Rather than local copies of
those types (and conversions at the boundary), `graphos-lsp-extract`
depends on `graphos-types`; the spec's "zero graphos-* dependencies" is
amended accordingly. The session settings it needs from Graphos'
configuration (`CallHierarchyMode`, `callHierarchyModeFromText`,
`defaultLSPTimeoutSeconds`, `defaultCallHierarchyMaxSymbols`) move to
`Graphos.LSP.Settings`; `Graphos.Domain.Config.Extraction` re-exports them.
The four-line COBOL extension normaliser (`normaliseCobolExtension`) now
lives once, in `Graphos.LSP.ServerMap` (graphos-lsp-extract 0.1.1.0);
`Graphos.Domain.Cobol` re-exports it instead of keeping its own copy, so
the two cannot drift.

### D14: `graphos-context` carries the temporal boost

Context selection depends on the recency boost
(`Graphos.UseCase.Temporal`) and its configuration
(`Graphos.Domain.Config.Temporal`); both are small and self-contained, so
they move into `graphos-context` as `Graphos.Context.Temporal` and
`Graphos.Context.TemporalConfig`. Graphos' configuration imports the latter.

### D15: `graphos-graph-export` without Obsidian

`Infrastructure/Export/Obsidian.hs` writes a vault canvas through
`Infrastructure/Export/Canvas.hs`, which uses the diff use case
(`Graphos.UseCase.Diff`, itself built on `Graphos.UseCase.Subgraph`). Pulling
that chain into an export library would drag pipeline use cases with it, so
the Obsidian exporter stays in Graphos and `graphos-graph-export` ships the
Neo4j, GraphML and JSON/JGF exporters. The Neo4j-only content hash
(`Graphos.Domain.CypherHash`) moves with it as `Graphos.Export.CypherHash`.
The atomic-write helpers the exporters use are copied as private modules
(`Graphos.Export.Internal.*`), since Graphos uses its own copy for all of
its other file writes.

### D16: Version numbers

The `graphos-types` repository already had an unpublished `v0.1.0.0` tag on
an older, different module set (and an open pull request extending it).
Tags are never moved, so the re-extracted package is `graphos-types-0.2.0.0`;
the five new packages start at `0.1.0.0` and depend on
`graphos-types >= 0.2 && < 0.3`.

### D17: Dependencies before Hackage: `source-repository-package`

Nothing is on Hackage, so the dependent repositories and Graphos fetch the
packages from GitHub with `source-repository-package` stanzas pinned to
commits, the mechanism Graphos already uses for `openspec-view`. Each repo
builds from a fresh clone with no sibling checkout. When the packages are
published, the stanzas are dropped and the PVP bounds in the `.cabal` files
take over.

### D18: Tests

Each package carries the Graphos specs that exercise only its modules (and
its dependencies), renamed to the package's module names. Specs that need
Graphos internals (Lean cross-check fixtures, the tree-sitter extractors,
the MCP server, the loader) stay in Graphos only. Graphos keeps all of its
specs, imports rewritten, so the Graphos suite also exercises the packages
end to end.
