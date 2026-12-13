## Context

See proposal.md - Why. The corpus pass (`Infrastructure/Extract/ImportResolution.resolveCorpusImports`) is pure and sees only the merged extraction; the scan root and ignore rules live with detection (`UseCase/Detect`, through the `FileSystemPort`). Watch mode (`UseCase/Pipeline/Incremental`) re-extracts the changed files and resolves the retained graph plus them.

## Goals / Non-Goals

**Goals:** a missing module of the scanned tree is dropped, everything else that names a real or plausible file keeps its edge; healing covers every import form that yields an edge; created files are told apart from saved ones.

**Non-Goals:** template-literal specifiers (`import(\`./${x}\`)`).

## Decisions

| Decision | Choice | Alternatives considered |
|---|---|---|
| Scope plumbing | `ImportScope { root, ignored }` passed to a new `resolveCorpusImportsIn` / `resolveCorpusWithLinksIn`; the old entry points keep the directory fallback, so the many test callers are unchanged | Change every caller's signature — churn across a dozen specs for the same behaviour |
| Ignore predicate | `Detect.pathIgnoredUnder`: the walk's own pruning test (`isIgnoredEntryRoot`) on each directory of the path, then the file pattern test — the same rules detection applies | Re-implement the rules in Infrastructure — two copies that drift |
| Assets | A fixed list of asset extensions keeps its target node everywhere | Drop everywhere — loses real stylesheet/image dependencies; keep only if in the corpus — CSS and images are never extracted, so it is "drop everywhere" |
| Above-root paths | `resolveDots` keeps a `..` that climbs above the start of a relative path (its only callers: TS/JS resolution, Ruby `require_relative`, Rust crate paths, corpus path normalisation; all compare paths spelled the same way, so in-tree results are unchanged) | Turn them into `external:` nodes — loses which file is meant |
| New import forms | For a JS-family file (by path: TS/JS extensions and `.svelte` / `.vue` script blocks), the conversion walks the whole tree, function bodies included, for `require` / `import` calls with one `string` argument and appends one synthetic `import_call` node per specifier (its only child the string) to the file's root, skipping specifiers an `import` statement already names; the generic walk then emits a module-level `Import` node and an `imports` edge from the module, as for ESM. `normalizeTree` renames an `export_statement` with a `source` and no declaration to `export_from_statement` | Rename calls in place — invisible inside bodies at function granularity, edges from whatever definition encloses them, one node per call; match in every grammar — a Scala `require(…)` assertion would become an import |
| Created files | Decided after extracting the changed files: no retained node, and a file-level node in the fresh extraction; importers are extracted in a second call and merged before tagging | Track watcher event kinds — would thread `Added`/`Modified` through the watcher callback, and a `.css` "Added" event would still trigger useless work |
| Cache | Fingerprint entry `relativeImports=1` | No bump — cached TS/JS extractions would lack the new nodes |

## Risks / Trade-offs

- [A `.json` / `.md` import of a missing file is now kept instead of dropped] → It names an asset path a bundler may produce; consistent with the asset rule.
- [More nodes in JS/TS graphs] → One `Import` node per required or dynamically imported specifier not already imported, and one `Export` node per re-export, as for `import` statements.

## Verification

- `devenv shell -- cabal build all`
- `devenv shell -- cabal test graphos-test` (full suite); new examples in `ImportResolutionSpec` ("import-resolution edge cases") and `DetectSpec` ("pathIgnoredUnder").
