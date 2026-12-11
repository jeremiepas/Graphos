## Context

See `proposal.md` — *Why* (motivation) and `specs/01-full-pipeline/spec.md` — *What*
(requirements). This design explains **how** the change is realised.

`buildGraphWithStats` (`src/Graphos/Domain/Graph/Core.hs`) is the single entry point that
turns an `Extraction` into a `Graph` inside the **Domain** layer (pure, no IO —
Clean Architecture rule: Domain has ZERO IO). Its shape is a linear filter pipeline:

```
edgeList (extEdges)
   │  filter → validEdges   (drop dangling + collapse duplicates)
   ▼
candidateMap (dedup by (source,target), keepStronger)   = gEdges
   │  derive adjacency from candidateMap
   ▼
gAdjFwd / gAdjBack   (fwdAdj, and bwdAdj for directed or undirected)
   ▼
Graph { gNodes = nodes, gEdges = edgeMap, gAdjFwd, gAdjBack, … }
```

Key structural facts that shape the approach:

- `gNodes = nodes`, where `nodes = extNodes extraction`. The node set is derived from the
  extraction **independently of the edge list**, so any node is present whenever it
  appears in the extraction — regardless of whether its incident edges survive the filter.
- `validEdges` feeds both the dedup (`candidateMap`) and every adjacency derivation
  (forward and backward). It is the one chokepoint upstream of the view-specific
  adjacency construction.
- Two adjacency views are built from `validEdges`/`edgeMap`: the forward view (always)
  and the backward view, which differs only in whether `directed` swaps source↔target.

## Goals / Non-Goals

**Goals:**
- Keep the undirected support graph `G_s` **irreflexive**: no node is its own neighbour
  (`adj v v == False`, Phase 1 `SupportGraph` contract), via the Lean seam `NoSelfLoops`
  (`ℓ = 0`).
- Apply the self-edge drop in **both** the undirected and directed (`buildGraph True`)
  views, with no per-view branching logic.
- Preserve the node when only its self-edge is dropped (degree 0).
- Keep the change confined to the **Build** capability: an additive predicate on the
  `validEdges` filter, no signature change, no behaviour outside Build.

**Non-Goals:**
- Not line-by-line implementation guidance — task decomposition lives in `tasks.md`.
- Not downstream refactors. The SCC/acyclicity self-loop clause (INV-C5) and
  `query-noise-control` output guard are intentionally left in place as defense-in-depth.
- Not a change to the drop-stat counters (see Decisions).

## Decisions

### D1 — Drop the self-edge in the `validEdges` filter (single chokepoint)
The self-edge predicate `edgeSource e /= edgeTarget e` is added to the `validEdges`
comprehension, alongside the existing dangling-edge predicate.

- **Why here over elsewhere?** `validEdges` is the unique filter that gates the edge set
  before the view-specific adjacency is derived. Adding the predicate there makes the
  drop apply automatically to every downstream derivation (dedup, `gAdjFwd`, `gAdjBack`)
  with no duplication, and keeps the logic inside the pure Domain.
- **Alternatives considered:**
  1. *Filter after dedup, on `candidateMap`/`edgeMap`* — rejected: it would require a
     second pass and could reintroduce a self-edge if the same node were reachable via a
     kept edge; filtering upstream is simpler and total.
  2. *Filter in the FGL adapter* — rejected: the Domain `Graph` is a plain record of
     `Map`/`Set`, not an FGL graph here; the FGL adapter sits downstream. Doing it in
     `Core.hs` keeps the change at the Domain boundary and avoids touching the adapter.
  3. *A separate `dropSelfEdges` step* — rejected: the predicate is a pure membership test
     that composes directly with the existing `and`-style filter; folding it in avoids an
     extra data structure and a second traversal.

### D2 — Node preservation is automatic (no explicit action)
Because `gNodes = extNodes extraction` is derived before and independently of edge
filtering, dropping the self-edge leaves the node in `gNodes` with an empty neighbour set
→ `degree 0`. No node bookkeeping is required: the filter only selects edges, never nodes.

### D3 — Both views share the predicate; no `directed` branching
The self-edge predicate depends only on the endpoints of `e`, not on the direction of
traversal. Since `validEdges` is computed **before** the `directed`-dependent adjacency is
built, the same filtered `validEdges` feeds both `gAdjFwd` and `gAdjBack`. Therefore a
single filter addition covers both `buildGraph False` and `buildGraph True` — there is no
branch on `directed` for this predicate.

### D4 — Doc-comment update, no signature change
The function doc-comment is extended to state that self-edges are dropped to keep `G_s`
irreflexive (Phase 1 `SupportGraph`, `adj v v == False`; Lean seam `NoSelfLoops`),
referencing the existing contract and the AVI-1324 / `NoSelfLoops` seam so the intent is
discoverable alongside the code. The type signature is unchanged (no new parameters or
return shape).

## Risks / Trade-offs

- **[Risk]** The self-edge removal is not reflected in the drop-stat counters
  (`unknownDropCount`, `duplicateDropCount`), which are scoped to dangling and duplicate
  edges respectively. A lone self-edge counts toward neither, so `buildGraphStats` reports
  it as "not dropped" even though it is excluded from the graph.
  → **Mitigation**: Accept as-is; the counters are intentionally descriptive of dangling
    and duplicate edges, and the change does not alter their signatures or semantics. The
    irreflexive invariant itself is unaffected.

- **[Risk]** Downstream self-edge guards (INV-C5 acyclicity self-loop clause,
  `query-noise-control` output guard) become redundant once `G_s` is irreflexive at the
  source, and a future reader might remove them as dead code.
  → **Mitigation**: Treat them as defense-in-depth and leave them in place; the change does
    not delete or weaken them.

- **[Risk]** A domain self-reference (e.g. an idempotent/self-relational operation) loses
    representation in `G_s`.
  → **Mitigation**: The irreflexive `SupportGraph` contract is an explicit, accepted
    domain decision; modelling self-refs as a distinct construct is out of scope for this
    Build-only change and would require a separate capability/spec.

## Migration Plan

- **Apply**: Make the `validEdges` filter change and the doc-comment update (tasks 1.1, 1.2),
  then add the regression cases (tasks 2.1–2.3). This is a pure Domain change — no schema,
  config, or data migration.
- **Verify**: `cabal build --flag dev` with `-Werror` clean; `cabal test` green (covering
  the lone self-edge, self-edge coexisting with a real edge, and directed mode);
  `openspec validate` passes the delta spec.
- **Rollback**: Revert the one-line predicate addition (and the doc-comment sentence); the
  graph regains prior behaviour with no data migration to undo.

## Open Questions

None. The change is a single additive predicate on an existing filter with a well-defined
node-preservation property; the task breakdown in `tasks.md` covers the remaining
implementation and verification steps.
