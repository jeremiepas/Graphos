## 1. Configuration (Domain)

- [x] 1.1 Add `TemporalConfig` (defaults 7 / 2.0 / 0.1), parse the `temporal` section and validate it; check: config tests for absent, valid and invalid (`half_life_days: 0`, `min_boost > max_boost`) sections

## 2. Recency boost (UseCase)

- [x] 2.1 Write failing tests for "Decay values at the defaults", "Future timestamp", and a QuickCheck property for "Boost never increases with age"
- [x] 2.2 Implement `UseCase.Temporal` (boost and a parser for ISO 8601 and the compact form); check: tests from 2.1 pass plus parser tests for both forms and an unparsable string

## 3. Selection integration (UseCase)

- [x] 3.1 Thread a reference time and `TemporalConfig` through `selectContextWithHistory` and multiply dated nodes' relevance by the boost in every strategy; check: test for "Recent conversation ranks above an old one"
- [x] 3.2 Add a regression test that code-only selection is unchanged on the existing fixtures; check: "Code-only selection unchanged" passes and `ContextNoiseRegressionSpec` still passes

## 4. Wiring and verification (Infrastructure)

- [x] 4.1 Read the clock once per `select_context` call in the MCP handler and pass the loaded `TemporalConfig`; check: `cabal build --flag dev` passes
- [x] 4.2 Run `devenv shell -- cabal test graphos-test` and `openspec validate temporal-context-scoring --strict`; check: both pass
