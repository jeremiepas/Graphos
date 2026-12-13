## Context

See proposal.md - Why. Per-file conversion (`Infrastructure/Extract/TreeSitter/Convert`) emits, for every import, a placeholder target node under the id the target file's module node would have, so a resolved import needs no rewrite. `Infrastructure/Extract/ImportResolution.resolveCorpusImports` runs once on the merged corpus (full and incremental pipelines alike, `UseCase/Pipeline/Core.resolveCorpus`), rewrites placeholders it can resolve and drops those left without edges. A relative placeholder it cannot resolve keeps its edge, so it survives into the graph as a module of a file that does not exist. Svelte and Vue script blocks go through the same conversion and the same pass, which is why they match TypeScript.

## Goals / Non-Goals

**Goals:**
- No `Module` node for a missing relative target of a TS/JS-family importer, `.svelte` / `.vue` included.
- No dangling edge or pending call record left by the removal; a count in the build log.

**Non-Goals:**
- Unresolved `external:` specifiers (packages, aliases with no match): they are a real external dependency or are handed to the declarative `resolve:` pass.
- Importers of other languages (Python, C, Go, …), which have their own resolvers.

## Decisions

| Decision | Choice | Alternatives considered |
|---|---|---|
| Layer | Infrastructure, in the corpus pass that already owns placeholder resolution and dropping | Per-file conversion — cannot know whether the target file exists; graph build — would drop the node but not the count, and runs after call resolution |
| What "unresolved" means | `resolvePlaceholder` (rule 1 for a relative target: as written, `.<ext>`, `/index.<ext>`) finds no corpus file | Any placeholder not rewritten — would also drop a self-import whose rewrite is skipped on purpose |
| Edges removed | Every edge from a TS/JS-family importer into the placeholder (`imports` and bound `calls`), plus pending call records targeting a dropped node | Retarget to an `External` node — the import names a repository path, not a package, and would create the same fabricated node under another kind |
| Which missing paths are dropped | Only a path whose directory holds files of the corpus; a path leaving the scanned tree or in a directory without corpus files keeps its placeholder | Thread the scan root and ignore matcher into the pass — more plumbing through every caller of `resolveCorpus`, for the same answer on directories; an ignored *file* next to code is the one case the directory rule drops |
| Files without a module node | Index the document / file node of `.json`, `.yaml`, `.md` files and resolve rule 1 to it | Leave them unresolved — would drop real dependencies on data files |
| Watch mode | When the watcher sees a created file, re-extract the TS/JS files whose `Import` node's relative specifier names it (`importersOfCreated`), so the corpus pass resolves the import with its calls | Keep unresolved placeholders in the persisted graph for later rewiring — reintroduces the phantom node this change removes |
| Count | `ResolutionStats.rsUnresolved` (number of removed `imports` edges), logged with the pass's line | No count — the existing scenario asks for one |
| Cache | No fingerprint bump: per-file extraction output is unchanged and the pass runs at every build | Bump — would re-extract every file for nothing |

## Risks / Trade-offs

- [An import of a non-code asset (`./app.css`) used to leave a phantom module; now it leaves nothing] → Consistent with the existing "not fabricated" scenario; the count in the log makes the drop visible.
- [A file excluded from the corpus next to code (an ignored or minified file in a scanned directory) is dropped like a missing one] → The graph holds no node for it either way; excluded directories keep their placeholder.
- [Watch mode re-extracts more files when a file is created] → Only the TS/JS files whose relative import names the created file.

## Verification

- `devenv shell -- cabal build all`
- `devenv shell -- cabal test graphos-test` (full suite); new examples in `ImportResolutionSpec` and `ComponentSpec`.
- Reproduction: `graphos` on a directory with `App.svelte` importing `./x` (missing) and `./y` (present) and `main.ts` importing `./z` (missing) and `./y`: no `Module` node `x` or `z`.
