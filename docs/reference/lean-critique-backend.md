# Lean critique backend

Graphos can score surprising connections with a Lean 4 implementation of the
surprise score, linked at build time from the public
[`graphos-lean-critique`](https://github.com/jeremiepas/graphos-lean-critique)
library (OpenSpec change `AVI-1677-lean4-critique-replacement`). The Haskell
implementation (`Graphos.Domain.Analysis.surpriseScore`) is the reference
and the default. Nothing in this page is needed for a normal build.

## What Lean owns

Only the numeric arm of the surprise score: a pure function of four bytes
(ABI v0, `graphos_surprise_score`). Candidate filtering, the reason strings,
community mapping and the top-N ordering stay in Haskell. The cross-community
ranking does not use the score and is identical under both backends.

The encoding of an edge into the four ABI arguments is
`Graphos.Domain.Analysis.surpriseInputs`; the contract is frozen in
`openspec/changes/AVI-1677-lean4-critique-replacement/contract-inventory.md`.

## Switches

| switch | values | default | effect |
| --- | --- | --- | --- |
| Cabal flag `lean-critique` | on / off | off | off: Lean is not linked and every request resolves to Haskell. On: `libgraphoslean.a` is linked statically and the adapter `Graphos.Infrastructure.Critique.Lean` is compiled. |
| `GRAPHOS_CRITIQUE_BACKEND` | `auto`, `haskell`, `lean` | `auto` | `auto`: Lean when linked and compatible. `haskell`: the reference, even when Lean is linked (kill switch, no rebuild). `lean`: Lean, falling back to Haskell with a logged reason when it is not linked or incompatible. Any other value is a fallback to `haskell`, logged as a warning: a typo never switches backends. |

The pipeline logs its choice when the analyze stage starts:

```text
[ INFO] Critique backend: lean (graphos-lean-critique 0.2.1 linked (ABI 0))
[ INFO] Critique backend: haskell (Haskell reference requested (GRAPHOS_CRITIQUE_BACKEND=haskell))
[ WARN] Critique backend: haskell (fallback: Lean backend requested but this build does not link graphos-lean-critique (cabal flag lean-critique is off))
[ WARN] Critique backend: haskell (fallback: unknown GRAPHOS_CRITIQUE_BACKEND value "bogus" (expected auto, haskell or lean); serving the Haskell reference)
```

Every fallback is a warning; the default case (flag off, nothing requested)
is logged at debug level only.

## Where the switch applies

Only the clustering + analysis stage of the pipeline (`clusterGraph` in
`Graphos.UseCase.Pipeline.Core`) selects the backend, so it applies to a full
build (`graphos <path>`) and to `--cluster-only`. Every other analysis path
uses the Haskell reference regardless of the flag and the variable:

- the incremental / `--watch` pipeline (`Graphos.UseCase.Pipeline.Incremental`),
- `graphos merge` (`Graphos.UseCase.Merge`),
- the live graph behind the MCP server's mutation tools
  (`Graphos.UseCase.LiveGraph`) and the MCP server's own analysis
  (`Graphos.Infrastructure.Server.MCP`).

The scores are identical under both backends (see the parity suite), so the
difference is which code computes them, not what the report says.

## Version checks

At selection time the adapter compares three values:

- the ABI version in the header Graphos compiled against
  (`GRAPHOS_LEAN_CRITIQUE_ABI_VERSION`, read through a `capi` import),
- the ABI version the linked library reports
  (`graphos_lean_critique_abi_version()`),
- the ABI version the adapter implements (`0`).

Any disagreement selects the Haskell fallback. A release-version difference
(library `graphos_lean_critique_semver()` against the header's
`GRAPHOS_LEAN_CRITIQUE_SEMVER` or the pinned release) keeps Lean and logs a
warning, as the `lean-critique-bridge` spec requires.

## The pinned release

`scripts/lean-critique/pin.env` pins the exact release, the commit its tag
names, and the SHA256 of the release asset, of `SHA256SUMS`, and of the
archive and header inside it. `fetch.sh` checks every one: the tag resolves
to the pinned commit (`git ls-remote`, peeled tag), `SHA256SUMS` has its
pinned hash and lists the asset with the asset's pinned hash, and the asset,
archive and header match. Offline (`LEAN_CRITIQUE_ASSET_FILE` and
`LEAN_CRITIQUE_SUMS_FILE` set) every check but the tag commit runs, with a
warning. The default test suite checks that the pin,
`pinnedLeanCritiqueVersion` and the adapter ABI agree.

| file | role |
| --- | --- |
| `scripts/lean-critique/pin.env` | version, tag commit, checksums |
| `scripts/lean-critique/fetch.sh` | check the tag commit, download, verify `SHA256SUMS` and every checksum, stage `include/` and `static/` under `.lean-critique/<version>/` |
| `scripts/lean-critique/test.sh` | fetch, build with the flag in `dist-newstyle-lean-critique/`, run `graphos-lean-parity` |

The static archive links without a Lean toolchain: the ABI entry points need
no Lean runtime symbols and GHC links with `--gc-sections`, which drops the
module initialiser, so the only system library involved is GHC's own `gmp`. To bump the pin, update every value in `pin.env` together with
`pinnedLeanCritiqueVersion` / `pinnedLeanCritiqueSemver` in
`Graphos.Infrastructure.Critique.Backend`, then run the parity suite.

## Running the parity suite

Locally, no CI involved:

```bash
devenv shell -- scripts/lean-critique/test.sh
```

Extra arguments go to hspec (`-m golden`). To compare real graphs as well,
pass `graph.json` files:

```bash
GRAPHOS_LEAN_PARITY_GRAPHS=graphos-out/graph.json devenv shell -- scripts/lean-critique/test.sh
```

The suite checks the ABI and release versions, compares Lean with the Haskell
model over the byte domain (131,072 exhaustive combinations plus 100,000
random ones) and with the reference `surpriseScore` on 50,000 random edges,
reproduces the golden fixtures under `tests/fixtures/golden/lean-critique/`
(written only by the Haskell reference, `GRAPHOS_ACCEPT_GOLDEN=1` on the
default suite), exercises backend selection, and prints allocation, resident
memory and timing figures.

To build Graphos itself with the backend:

```bash
prefix=$(scripts/lean-critique/fetch.sh)
cabal build --builddir=dist-newstyle-lean-critique --flags=+lean-critique \
  --extra-lib-dirs="$prefix/static" --extra-include-dirs="$prefix/include" exe:graphos
```

In CI, `.github/workflows/lean-critique.yml` runs the same script,
report-only (`continue-on-error`), when the critique code, the pin or the
golden fixtures change. It never gates a merge.

## Upstream

The library's SemVer and ABI compatibility policy, deprecation process,
release process and public issue tracker are defined in its
[`docs/governance.md`](https://github.com/jeremiepas/graphos-lean-critique/blob/main/docs/governance.md)
and [`docs/releasing.md`](https://github.com/jeremiepas/graphos-lean-critique/blob/main/docs/releasing.md).
