## 1. Baseline

- [ ] 1.1 Add the `select-context-timing` benchmark stanza and synthetic graph generator (10k, 50k, 100k nodes, fixed seed); check: `devenv shell -- cabal bench select-context-timing` runs and prints medians per size and complexity class
- [ ] 1.2 Record baseline medians in `BENCHMARK.md` with date and hardware; check: file present in this change directory

## 2. Safety net

- [ ] 2.1 Move the current selection functions into a test-only reference module and add the QuickCheck equivalence property against the production entry point; check: property passes before any optimisation

## 3. Optimisations (UseCase), each re-running 2.1

- [ ] 3.1 Introduce the prepared `SelectionContext` (index, node → community map, bridge set from `analysisArticulation`) and use it in every strategy; check: equivalence property passes and no `articulationPoints` call remains in `SelectContext`
- [ ] 3.2 Score outgoing edges through `gAdjFwd` instead of scanning `gEdges`; check: equivalence property passes
- [ ] 3.3 Match labels through the index in `classifyComplexity` and the strategies; check: equivalence property passes
- [ ] 3.4 Select edges from the selected nodes' adjacency; check: equivalence property passes and regression fixtures are unchanged

## 4. MCP (Infrastructure)

- [ ] 4.1 Build the `SelectionContext` once per state change and use the bridge set and node → community map in `get_community`; check: existing MCP tests pass

## 5. Verification

- [ ] 5.1 Re-run the benchmark and record results; check: medians under 50 ms at 10k and 200 ms at 100k for every complexity class, plus the brute-force embedding timing at 50k and 100k
- [ ] 5.2 Run `devenv shell -- cabal test graphos-test` and `openspec validate context-selection-performance --strict`; check: both pass
