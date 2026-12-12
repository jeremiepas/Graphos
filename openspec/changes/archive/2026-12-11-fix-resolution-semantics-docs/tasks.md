## 1. Empirical verification

- [x] 1.1 Run a `--cluster-only` resolution sweep (0.5 / 1.0 / 2.0) on a known large graph
      — swept 0.25 / 0.4 / 0.5 / 1.0 / 2.0 / 4.0 on the Graphos repository checkpoint
      (23,253 nodes, 27,295 edges; `graphos . --cluster-only --no-viz --resolution G`,
      each run on its own copy of `graph.checkpoint.json`), with and without
      `--no-community-cap`; community sizes counted from `graph.json` `community_id`.
- [x] 1.2 Record largest-community size per value; determine the true direction of effect
      — no cap: 0.25 → 128 communities / largest 13,469; 0.4 → 169 / 12,876;
      0.5 → 197 / 12,404; 1.0 → 401 / 8,992; 2.0 → 1,054 / 2,019; 4.0 → 1,278 / 355.
      Default cap (0.05): largest 196 (0.25–0.5), 255 (1.0), 589 (2.0), 355 (4.0).
      Direction: **higher gamma = more, smaller communities; lower = fewer, larger**,
      matching standard Leiden and the gain in `bestCommunityFor`. The old help text
      ("higher = fewer larger", "try 0.3–0.5") was inverted; the code is not.

## 2. Documentation

- [x] 2.1 Correct the `--resolution` help text to match measured behavior
      — `src/Graphos/CLI/Parser.hs` (pipeline and `merge` parsers; the "try 0.3-0.5"
      advice removed) and the `cfgResolution` field comment in
      `src/Graphos/Domain/Types/Pipeline.hs`.
- [x] 2.2 Update README/workflow clustering section accordingly
      — `README.md` capabilities row, `docs/reference/cli.md` flag table,
      `docs/workflows/01-full-pipeline.md` (the unimplemented "Tuning by graph size"
      table replaced by the measured sweep and the real semantics).
- [x] 2.3 Add the dense-subgraph caveat referencing the community-size cap
      — `--resolution` help, `docs/reference/cli.md` and
      `docs/workflows/01-full-pipeline.md` point to `--max-community-fraction` /
      `--no-community-cap` (both rows added to the flag tables).
- [x] 2.4 Reconcile with the accepted `community-detection` spec: its unimplemented
      auto-tune table (`100k+ → γ 0.3–0.5`) contradicts docs-matching-behavior; record
      the conflict and open a follow-up change for that spec (do not silently edit it here)
      — conflict recorded in `design.md` ("Conflict with the accepted
      `community-detection` spec"). The follow-up already exists as the open change
      `community-shape-control`, which modifies that requirement (wires the table with
      pinned 100k+ values plus the size cap); no duplicate change opened.

## 3. Runtime echo

- [x] 3.1 Log effective resolution at INFO before clustering
      — `resolutionEcho` (`src/Graphos/Domain/Community.hs`) logged after
      "Step 4: Detecting communities..." in `UseCase/Pipeline/Core.hs` (full and
      `--cluster-only` runs), before both clustering sites in
      `UseCase/Pipeline/Incremental.hs`, and in `graphos merge` (`app/Main.hs`).
      Seen in the sweep logs, e.g. `[ INFO] Leiden resolution (gamma): 0.4 (below
      default 1.0: expect fewer, larger communities)`.

## 4. Optional code correction

- [x] 4.1 If the mapping is provably inverted relative to intent, fix the resGamma mapping
      — not applicable: the mapping is not inverted (sweep 1.2, and the gain
      `σ_in/m − γ·σ_tot·k_i/2m²` in `bestCommunityFor`); no code change.
- [x] 4.2 Keep default (1.0) behavior stable; note any behavior change
      — default unchanged; the only runtime change is the added INFO log line.
- [x] 4.3 Tests: resolution mapping direction
      — `tests/Graphos/Domain/CommunitySpec.hs`, "higher resolution gives more,
      smaller communities" (community count non-decreasing in gamma, strictly finer
      at 16 than at 0.05) and "resolutionEcho states the effective gamma and its
      direction".

## 5. Verification

- [x] 5.1 `cabal build --flag dev` with `-Werror`
      — `devenv shell -- cabal build all` (`+dev` via cabal.project.local) clean.
- [x] 5.2 `cabal test` green
      — `devenv shell -- cabal test graphos-test`: 2143 examples, 0 failures,
      5 pending (DocsSpec included).
- [x] 5.3 Confirm help text and measured sweep agree
      — `graphos --help` now reads "higher = more, smaller communities; lower =
      fewer, larger"; the sweep (1.2) shows community count rising and the largest
      community shrinking as gamma rises.
