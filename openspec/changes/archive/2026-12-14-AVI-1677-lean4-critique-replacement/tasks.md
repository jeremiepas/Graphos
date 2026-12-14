# Tasks: AVI-1677 lean4 critique replacement

## 0. Feasibility spike
- [x] 0.1 Pick one critique function (e.g. surpriseScore) and reduce it to a crisp predicate in Lean
- [x] 0.2 Compile it to C with `@[export]` in a standalone Lean project
- [x] 0.3 Link it into a minimal Haskell consumer (Cabal extra-libraries)
- [x] 0.4 Invoke via `foreign import ccall` and match the Haskell result on a fixture

## 1. Public OSS project bootstrap (bridge repository only — no new Graphos repo; AVI-1677-D7)
- [x] 1.1 Create the public repository (name, org, license decided): https://github.com/jeremiepas/graphos-lean-critique (MIT, personal org)
- [x] 1.2 Pin the Lean toolchain (leanprover/lean4:v4.29.1)
- [x] 1.3 Build Lean + selected libraries, export a stable C ABI, publish versioned releases
  - [x] Static (`libgraphoslean.a`) and shared (`libgraphoslean.so`) libraries from one extracted module; selected Lean runtime libraries (Init/Std/Lean/leanrt/leancpp) captured in `graphos-lean-critique.pc` `Libs.private`
  - [x] Stable C ABI layer `src/abi_shim.c` defines the public entry points (`graphos_lean_critique_abi_version`, `graphos_lean_critique_semver`, `graphos_surprise_score`); Lean exports renamed to `*_impl` scalars, argument normalisation in one reviewed place
  - [x] Fixed the ABI v0 version query: a nullary `@[export]` is a Lean data symbol written by the module initialiser, so the header's function declaration was UB. Version exports now return literals (`graphos_surprise_score` unchanged)
  - [x] `VERSION` is the single source of truth; `graphos-lean-critique v0.2.1` published (tag + release with header, `.a`, `.so`, `.pc`, docs bundle, SHA256SUMS): https://github.com/jeremiepas/graphos-lean-critique/releases/tag/v0.2.1
- [x] 1.4 CI, docs, governance
  - [x] CI: `lake build` with warnings as errors, no `sorry`/`admit`, ABI module stays import-free, header valid as C99 + C++17, ABI smoke test over the full input domain, pkg-config validation, bundle build
  - [x] Release workflow: tag must equal `VERSION`, extracted bundle is re-linked and run before publishing, checksums attached
  - [x] Docs: `docs/abi.md` (frozen contract), `docs/building.md`, `docs/releasing.md`, `docs/governance.md` (SemVer + ABI compatibility + deprecation), `SECURITY.md`, `CHANGELOG.md`
  - [x] Executable `#guard` fixtures and spec theorems gate the ABI surface at build time (no CI-only guarantees)

## 2. Contract inventory
- [x] 2.1 Freeze decision IDs, Haskell source references, theorem obligations (contract-inventory.md)
- [x] 2.2 Freeze ABI input/output encodings, error codes, memory ownership (contract-inventory.md)
- [x] 2.3 Freeze determinism/ordering guarantees (contract-inventory.md)

## 3. Lean implementation
- [x] 3.1 Use Mathlib/external Lean where it improves proofs/algorithms — evaluated, **not adopted**: every v0 obligation is closed by Lean core (`simp`/`decide`/`split`, ~0.2 s, no `sorry`), Mathlib would pin the toolchain, add a multi-GB dependency and no extracted algorithm; revisit when the ABI covers ordering or reason masks (design.md, "Mathlib / external Lean libraries")
- [x] 3.2 Keep the extracted ABI surface primitive and serializable (Lean module uses Nat scalars)
- [x] 3.3 Exclude proof-only definitions from extraction (theorems are proof-only)
- [x] 3.4 Maintain theorem gates per lean-proof-methodology (confBonus buckets, nonneg, fixtures, ABI version)

## 4. Compilation bridge
- [x] 4.1 Expose `graphos_lean_critique.h`, symbol naming/version macros (header + contract inventory)
- [x] 4.2 Provide `graphos_lean_critique_abi_version` (Lean exported; C header declares; full string via macro)
- [x] 4.3 Document linker inputs and NixOS build notes (README + contract inventory)

## 5. Graphos consumption
- [x] 5.1 Add Infrastructure FFI adapter (`src/Graphos/Infrastructure/Critique/Lean.hs`, Cabal `lean-critique` flag)
- [x] 5.2 Keep Haskell implementation as reference/optional fallback (flag defaults to False)
- [x] 5.3 Parity tests and version checks
  - [x] 5.3a Haskell surpriseScore numeric-arm baseline (fixtures 6/10/1) — AnalysisSpec
  - [x] 5.3b Default suite `Graphos.Domain.CritiqueSpec`: ABI v0 encoding (`surpriseInputs`, `confidenceX10`) + Haskell ABI model = reference `surpriseScore` (20,000 QuickCheck cases, boundary/NaN/inf confidences), model scorer through the `AbiScoring` path reproduces the golden fixtures
  - [x] 5.3c Flag-only suite `graphos-lean-parity`: library ABI = header ABI (`capi`) = adapter ABI 0; library SemVer = header SemVer = pin 0.2.1; Lean = model on 131,072 exhaustive + 100,000 random byte inputs; Lean = reference on 50,000 encoded edges
- [x] 5.4 Rollout via configuration and build flags — Cabal flag `lean-critique` (default off) links the pinned release; `GRAPHOS_CRITIQUE_BACKEND=auto|haskell|lean` selects at run time (`haskell` = kill switch); ABI mismatch or an unknown value falls back to Haskell (logged as a warning), SemVer drift warns; the pipeline logs the selection; only `clusterGraph` (full pipeline, `--cluster-only`) honours the switch, the other analysis paths keep the Haskell reference (`Graphos.Infrastructure.Critique.Backend`, `docs/reference/lean-critique-backend.md`)

## 6. Parity, performance, cutover
- [x] 6.1 Golden fixture parity — `tests/fixtures/golden/lean-critique/` (88-row score table; `boundary`, `single-source`, `generated` fixtures: per-edge scores + ranked surprises) written only by the Haskell reference; Lean reproduces all four byte for byte and `analyzeWith` Lean = `analyze`; 3 real graphs (86,281 edges) 0 mismatches, identical top-1000 surprises
- [x] 6.2 Memory/leak and performance checks — 0 B Haskell allocation per call over 2 x 20M calls, RSS flat (+4 KiB), valgrind on the C ABI: 0 errors / 0 leaks; Lean FFI 14 ns/call vs 3 ns inlined Haskell, graph-level surprises unchanged (1.58 s vs 1.52-1.65 s on 82,854 edges) (design.md, evidence table)
- [x] 6.3 Decide cutover (delete Haskell path or keep fallback) — **decided by the owner on 2026-12-14: keep the Haskell path as the default, Lean stays opt-in** behind the `lean-critique` flag (evidence in design.md "Cutover recommendation"; parity exact on 86,281 real edges, no run-time gain)
- [x] 6.4 Update docs/PRD/workflow references — new `docs/reference/lean-critique-backend.md` (indexed in `docs/README.md`), Stage 6 of `docs/workflows/01-full-pipeline.md`, spike README, CHANGELOG, contract inventory (Graphos pin); no PRD document exists in the repository for this change, so there was none to update

## 7. Governance
- [x] 7.1 Semantic versioning, ABI compatibility policy — verified in the bridge's `docs/governance.md` (SemVer table, `VERSION` single source, ABI policy, never-decreasing ABI version) and enforced by its `check-version-sync.sh`; Graphos pins an exact release + checksum and rejects an ABI mismatch
- [x] 7.2 Public issue tracker and releases, deprecation process — verified: Issues enabled on the public repo, deprecation process and tag-driven immutable releases in `docs/governance.md` / `docs/releasing.md`; issue forms enforcing the report fields added in jeremiepas/graphos-lean-critique#7

## Verification
- [x] V.1 OSS: `lake build`, zero errors/warnings/sorry, ABI smoke tests — at `0c06ac3` (tag v0.2.1) with Lean 4.29.1: `lake build` 0 errors / 0 warnings, `check-no-sorry.sh`, `check-version-sync.sh`, header C99 + C++17, `make test` (ABI smoke), `make test-haskell` (GHC consumer 6/10/1, semver 201), `pkg-config --validate`; valgrind memcheck on `abi_smoke` clean
- [x] V.2a Graphos: default `cabal build lib:graphos` passes (no Lean toolchain dependency).
- [x] V.2b Graphos: `cabal build lib:graphos -flean-critique --extra-lib-dirs=...` passes and registers; FFI round-trip verified (spike consumer prints 6/10/1).
- [x] V.2c Graphos: parity tests against Haskell `surpriseScore` and fallback selection.
  - [x] V.2c-a Haskell surpriseScore numeric-arm baseline (fixtures 6/10/1) passes.
  - [x] V.2c-b `graphos-lean-parity` (21 examples) green with `-flean-critique`; fallback selection covered in both builds (flag off: every request → Haskell, `lean` logged as fallback; flag on: `auto` → Lean, `haskell` kill switch, ABI mismatch → Haskell)
- [x] V.3 Cross-repo: pin OSS version in Graphos integration branch and test — `scripts/lean-critique/pin.env` (0.2.1, tag commit, SHA256 of asset, SHA256SUMS, archive, header), `fetch.sh` verifies all of them (tag commit via `git ls-remote`, `SHA256SUMS` entry), `test.sh` builds and runs the parity suite (`devenv shell -- scripts/lean-critique/test.sh`); report-only CI job `.github/workflows/lean-critique.yml`; flag-on `graphos` executable built and run end to end
