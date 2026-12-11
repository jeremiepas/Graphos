## Context

Leiden clustering exposes `resGamma` (default 1.0) via `--resolution`. The help
text claims "higher = fewer larger communities" and recommends 0.3–0.5 for large
graphs. Empirically, lowering to 0.4 enlarged the biggest community and 2.0 did
not split it, so the guidance is misleading and possibly the mapping is inverted
relative to standard Leiden (where higher resolution yields more, smaller
communities).

Verified against the implementation (`src/Graphos/Domain/Community.hs`,
`bestCommunityFor`): the gain `δQ = σ_in/m − γ·(σ_tot·k_i)/2m²` matches standard
Leiden signed gain, so **higher γ gives more, smaller communities** — the help
text's direction is inverted while the code is not. The accepted
`community-detection` spec requirement "Resolution data type and defaults" also
prescribes size-based auto-tuning (`100k+ → γ 0.3–0.5`); no auto-tune exists in
the code (the pipeline uses `cfgResolution`/`--resolution` only), so that
requirement is unimplemented and unrelated to observed behavior.

## Goals / Non-Goals

**Goals:**
- Documentation that matches real behavior, verified by measurement.
- A runtime echo of the effective resolution.
- A clear caveat about dense subgraphs.

**Non-Goals:**
- Redesigning the clustering algorithm.
- The community-size cap itself (separate change, referenced here).
- Implementing or revising the `community-detection` spec's unimplemented
  auto-tune gamma table — recorded as a separate follow-up if the sweep
  contradicts it (task 2.4).

## Decisions

- **Verify empirically first**, then align docs to observed behavior; only change
  code if the mapping is provably inverted relative to intent.
  - *Alternative considered:* assume standard Leiden and rewrite docs — rejected,
    the observed behavior must be the source of truth.
  - *Verification update:* code inspection shows the mapping already matches
    standard Leiden, so the expected outcome is a docs-only fix; task 4 stays
    conditional for the sweep to confirm.
- **Add an INFO echo of effective resolution** so runs are self-documenting.
  - *Alternative considered:* debug-only — rejected, low-cost and broadly useful.
- **Reference the community-size cap** for the dense-blob case rather than
  implying resolution can fix it.
  - *Alternative considered:* omit caveat — rejected, this was the exact source of
    wasted runs this session.

## Risks / Trade-offs

- [Correcting a code mapping could change existing users' results] → prefer a docs
  fix unless the mapping is clearly inverted; if code changes, note it as behavior
  change and keep the default (1.0) stable.
- [Empirical check depends on a representative graph] → use a known large graph
  with a dense component for verification.

## Migration Plan

- Docs-first; optional code correction gated on the empirical finding.
- Rollback: revert doc/log changes.
- Verify with a measured `--cluster-only` sweep (e.g. 0.5 / 1.0 / 2.0) recording
  largest-community size, and confirm the help text matches the trend.

## Conflict with the accepted `community-detection` spec (task 2.4)

`openspec/specs/community-detection/spec.md`, requirement "Domain.Community —
Resolution data type and defaults", prescribes auto-tuning gamma by graph size
(`<1k → 1.0`, `1k–10k → 0.8`, `10k–100k → 0.5`, `100k+ → 0.3–0.5`) with the
scenario "Auto-tune resolution for 50k-node graph". The code has no auto-tune:
`detectCommunities` uses `defaultResolution` (gamma 1.0) and the pipeline uses
`cfgResolution` (`--resolution`, default 1.0) as given. The measured sweep
(tasks.md 1.2) shows that lowering gamma makes the largest community larger, so
the spec's 100k+ row is a "fewer, larger communities" setting: it is consistent
with the corrected direction, but contradicts the old help text's advice to use
it for oversized communities, and it cannot by itself split a dense blob.

This change does not edit that requirement. The follow-up is the existing open
change `community-shape-control` (`openspec/changes/community-shape-control/`),
whose proposal already lists `community-detection` as a modified capability:
it wires the auto-tune table with pinned 100k+ values and pairs it with the
post-Leiden size cap. That change must carry the documented direction (lower
gamma = fewer, larger) and keep the size cap as the remedy for dense blobs. The
user-facing docs that repeated the unimplemented table
(`docs/workflows/01-full-pipeline.md`, "Tuning by graph size") are corrected
here to describe the shipped behaviour.
