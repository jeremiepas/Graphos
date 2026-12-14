# Design: Lean 4 compile-time bridge for the critique path

## Reconciled strategy

1. Mathlib/external Lean is allowed.
2. If a bridge is required, build it as a public OSS project.
3. That project produces a versioned C ABI library from Lean.
4. Graphos uses a compilation bridge: GHC links the external Lean library at build time
   and Haskell FFI declares the foreign calls.
5. No dynamic runtime bridge/plugin loading. Dependency resolved at compile/link time,
   with version checks and fallback controlled by build flags.

## Repository topology (AVI-1677-D7)

- No new Graphos repository. Graphos remains in its existing repository; all Graphos-side work
  (FFI adapter, Cabal linkage, parity tests, docs) lands there.
- A separate repository is created only for the Lean-Haskell bridge, and only because the bridge
  needs an independently buildable Lean 4 project (toolchain pin, `lake` build, versioned C ABI).
  That repository is `graphos-lean-critique` and is consumed by Graphos as an external build
  dependency.

## Bridge

- OSS library exposes `graphos_lean_critique.h`, symbol naming/version macros, and a
  version queries `graphos_lean_critique_abi_version` and
  `graphos_lean_critique_semver`.
- Haskell side: thin FFI module marshals Domain types to C arrays and back; backend
  selection is a Cabal flag or a runtime capability check against the linked library
  version.

## Stages

0. Feasibility spike: one critique function defined in Lean, compiled to C with
   `@[export]`, built in the OSS library, linked into a tiny Haskell consumer, invoked
   via `foreign import ccall`, matched to the Haskell result on a fixture.
1. Public OSS project bootstrap (toolchain pin, CI, docs, license, releases).
2. Contract inventory (decision IDs, sources, theorem obligations, ABI encodings,
   error codes, ownership, determinism).
3. Lean implementation (Mathlib where useful; ABI surface primitive/serializable;
   proof-only definitions noncomputable or excluded).
4. Compilation bridge design (headers, linker inputs, NixOS notes).
5. Graphos consumption and fallback (Infrastructure FFI adapter, parity, version checks).
6. Parity, performance, cutover (golden fixtures, leak/perf checks, cutover decision).
7. OSS governance (semver, ABI policy, deprecation).

## Risks

- Build coupling to an externally installed/vendored library.
- ABI compatibility requires semver discipline.
- Mathlib runtime size: keep extraction ABI small.
- NixOS toolchain: document `leancc` and library paths.
- Natural-language critique stays out of scope unless reduced to crisp predicates.

## Mathlib / external Lean libraries (task 3.1, decided: not used)

AVI-1677-D1 allows Mathlib and other external Lean libraries; it does not
require them. They were evaluated for the bridge (`graphos-lean-critique`
0.2.1, `lake-manifest.json` has zero packages) and not adopted:

- Every v0 obligation in the contract inventory (bucket theorems, component
  bounds, totality, determinism, version literals) is a statement over
  `UInt8`/`UInt64` and a few `if` branches. Lean core closes all of them with
  `simp`, `decide`, `split` and core `Nat` lemmas; `GraphosLeanCritique.Theorems`
  builds in about 0.2 s with no `sorry`. No obligation needs Mathlib's
  algebra, order theory or analysis, and none is out of reach without it.
- Cost of adopting it: Mathlib pins the Lean toolchain release by release (the
  bridge's toolchain could no longer be chosen for the ABI), adds a multi-GB
  dependency and cache, and turns a seconds-long CI build into tens of
  minutes. The design's "Mathlib runtime size" risk does not arise only
  because nothing would be extracted from it, which also shows it would add
  no algorithm to the ABI.
- Revisit when the ABI grows beyond the score arm: proving the candidate
  ordering (`selectTopNOn` stability, best-per-community-pair) or a reason
  mask over lists would benefit from `Batteries`/Mathlib list and order
  lemmas. Until then the honest answer to "where it improves proofs" is
  nowhere.

## Rollout and fallback in Graphos (tasks 5.3, 5.4)

- Domain: `Graphos.Domain.Critique` holds the ABI v0 encoding
  (`SurpriseInputs`, `confidenceX10`), a Haskell model of the ABI including
  the shim's normalisation (`abiV0ReferenceScore`), the scoring choice
  (`SurpriseScoring`: `ReferenceScoring` or `AbiScoring scorer`) and the pure
  backend decision `decideCritiqueBackend`. `Graphos.Domain.Analysis`
  gains `analyzeWith` / `surprisingConnectionsWith` and the encoder
  `surpriseInputs`; `analyze` is `analyzeWith ReferenceScoring`, so the
  default path is the unchanged reference code. Only the score comes from
  the scorer; reasons, filtering and ordering stay in Haskell (D5, D6).
- `confidenceX10` counts the decimal thresholds `0.1 .. 1.0` that a
  confidence reaches instead of computing `floor (c * 10)`, so the bucket
  comparisons are the reference's own `Double` literals (exact by
  construction, NaN encoded in the reference's "otherwise" bucket).
- Infrastructure: `Graphos.Infrastructure.Critique.Lean` (flag-only) imports
  the three C entry points and, through `capi`, the header's
  `GRAPHOS_LEAN_CRITIQUE_ABI_VERSION` / `GRAPHOS_LEAN_CRITIQUE_SEMVER`.
  `Graphos.Infrastructure.Critique.Backend` (always compiled, CPP) reports
  the linked library and reads `GRAPHOS_CRITIQUE_BACKEND`.
- Switches: the Cabal flag `lean-critique` (default off) decides whether the
  library is linked; `GRAPHOS_CRITIQUE_BACKEND=auto|haskell|lean` chooses at
  run time (`haskell` is the kill switch). An ABI mismatch between adapter,
  header and library falls back to Haskell; a release-version mismatch keeps
  Lean and warns; an unknown value falls back to Haskell (never Lean). The
  pipeline logs the choice at the start of the analyze stage (warning for
  every fallback, info for Lean and the kill switch, debug for the default
  flag-off case). Scope: only `clusterGraph` (full pipeline and
  `--cluster-only`) honours the switch; the incremental/watch pipeline,
  `merge`, the live graph and the MCP server keep the Haskell reference.
- Pin (V.3): `scripts/lean-critique/pin.env` pins release 0.2.1 by tag,
  tag commit and SHA256 of the asset, `SHA256SUMS`, the archive and the
  header; `fetch.sh` verifies all of them (tag commit through
  `git ls-remote`, `SHA256SUMS` hash and its entry for the asset, then the
  asset, archive and header hashes). The static archive links without
  a Lean toolchain (the ABI entry points need no Lean runtime symbols and
  GHC links with `--gc-sections`, which drops the module initialiser); the flag-on `graphos` executable needs
  only GHC's own `libgmp` at run time.
- Tests: the default `graphos-test` runs `Graphos.Domain.CritiqueSpec`
  (encoding vs reference, golden writer, model scorer through the ABI path,
  selection/fallback with a fake linked library, pin consistency). The
  flag-only `graphos-lean-parity` suite runs the same contract against the
  real library. Locally: `devenv shell -- scripts/lean-critique/test.sh`;
  in CI: `.github/workflows/lean-critique.yml`, path-filtered and
  `continue-on-error` (report-only, never a merge gate).

## Parity, memory and performance evidence (tasks 6.1, 6.2; 2026-12-13)

Library: release 0.2.1 (asset SHA256 `85eb615a…91b4`), linked statically.

| check | result |
| --- | --- |
| golden score table (all 88 normalised ABI v0 inputs) | Lean = Haskell reference, byte-identical |
| golden fixtures `boundary` (378 edges on/around 0.3 and 0.8, ±inf, NaN, out of range), `single-source` (5), `generated` (fixed-seed LCG, 600 draws) | edge scores and top-25 surprises byte-identical; `analyzeWith` Lean renders the same `Analysis` as `analyze` |
| C ABI domain | 131,072 exhaustive (every confidence byte x 8 flag values^3) + 100,000 random calls = Haskell ABI model |
| encoded random edges | 50,000 QuickCheck cases, Lean = reference `surpriseScore` (and 20,000 more for the model in the default build) |
| real graphs | Graphos self graph (23,253 nodes, 82,854 edges), langgraph (1,368 / 1,457), langchain-core (1,835 / 1,970): 0 score mismatches over 86,281 edges, identical top-1000 surprises |
| end to end | flag-on `graphos` over `test-corpus/`: `auto`/`lean`/`haskell` give the same "Surprising Connections" report section; selection and an invalid value are logged |
| version checks | library ABI = header ABI = adapter ABI = 0; library SemVer = header SemVer = pin = 0.2.1 (201) |
| Haskell-side allocation | 0 bytes per call over 2 x 20,000,000 calls |
| resident memory | RSS 17,796 KiB after run 1, 17,800 KiB after run 2 (+4 KiB, page noise); live heap 179 KB |
| C-side leaks | valgrind memcheck on the bridge's ABI smoke test: 0 errors, 0 bytes in use at exit |
| scalar cost | Lean FFI 14 ns/call (unsafe ccall, not inlinable) vs 3 ns/call for the inlined Haskell model |
| graph-level cost | surprises over the 82,854-edge graph: reference 1.52-1.65 s, Lean 1.58 s (scoring is noise next to traversal and ranking) |
| bridge `lake build` (V.1) | 0 errors, 0 warnings, no `sorry`/`admit`; header C99/C++17, ABI smoke test, GHC consumer, pkg-config and version-sync checks pass |

## Cutover decision (task 6.3)

Decided by the owner on 2026-12-14: the recommendation below is adopted. The Haskell
implementation stays the default and the reference; Lean stays opt-in behind the
`lean-critique` Cabal flag and `GRAPHOS_CRITIQUE_BACKEND`. Revisit (flag on for release
builds) only after the report-only parity job has stayed green for a sustained period.

### Recommendation that was adopted

Recommendation: **keep the Haskell path, keep Lean opt-in.** Do not delete the
Haskell implementation and do not flip the `lean-critique` default in this
change.

- Parity is complete for what Lean owns: the score arm is equal on its whole
  normalised domain and on every byte input tested, and on real graphs. There
  is no correctness reason to prefer either backend at run time.
- Deleting the Haskell path would make every Graphos build depend on an
  externally downloaded library, against the spec scenario "Default Graphos
  build stays toolchain-free", and would remove the oracle that writes the
  golden fixtures and that the parity suite checks Lean against.
- Lean brings no run-time benefit (graph-level time is unchanged, the scalar
  call is slower than inlined Haskell); its value is the machine-checked
  theorems in the bridge, which hold whichever backend serves the report.
- What Lean owns today is ten lines of Haskell. A cutover that removes code
  becomes meaningful only when the ABI covers more of the critique surface
  (reason mask v0.1, ordering, question predicates).

Options for the decision:

1. Keep fallback, flag default off (recommended now): no change after this PR.
2. Enable the flag in release builds (release workflow fetches the pin) once
   the report-only `lean-critique` job has been green over a sustained window
   (for example ten runs or four weeks), keeping `GRAPHOS_CRITIQUE_BACKEND`
   as the kill switch and Haskell as the reference.
3. Delete the Haskell score path: not recommended while ABI v0 is the score
   arm only; it would also need a new oracle for the golden fixtures.

## Governance (tasks 7.1, 7.2)

The bridge repository's `docs/governance.md` (shipped in the 0.2.1 docs
bundle) defines SemVer with `VERSION` as the single source of truth, the ABI
compatibility policy (the header is the public surface, normalisation changes
are breaking, the ABI version never decreases, compile-time linkage only),
the deprecation process (announce, keep one MINOR, remove in the next MAJOR
with the ABI bump), tag-driven immutable releases (`docs/releasing.md`) and
GitHub Issues as the public tracker, with `SECURITY.md` for private reports.
Issues are enabled on the public repository. Issue forms that require the
fields governance lists were added in
https://github.com/jeremiepas/graphos-lean-critique/pull/7. Graphos follows the
policy from its side by pinning an exact release and checksum and by refusing
an ABI mismatch at selection time.
