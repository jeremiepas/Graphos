## Why

In a `.svelte` file, `import x from "./x"` where `./x` does not exist leaves a `Module` node for `./x` (no source file, no line span) and an `imports` edge to it (GH #385). Reproduction on main shows a `.ts` file does exactly the same (`import z from "./z"` leaves a `Module` node `z`), so the Svelte script block is consistent with TypeScript — both fabricate a module for a file that does not exist, contrary to the `import-resolution` scenario "Unresolvable specifier is counted, not fabricated". Phantom modules inflate in-repo module counts, attract `calls` edges and show up as dependencies in views and slices.

## What Changes

- The corpus-wide import pass removes a relative import from a TS/JS-family file (`.ts`, `.tsx`, `.js`, `.jsx`, `.mjs`, `.cjs`, `.mts`, `.cts`, `.vue`, `.svelte`) whose path matches no corpus file: its `imports` edge, the `calls` edges and pending call records bound to it, and the placeholder `Module` node.
- Only a path in a directory holding files of the corpus counts as missing: a path leaving the scanned tree (monorepo `../../shared/x`) or in a directory with no corpus file (ignored, generated) keeps its placeholder.
- Rule 1 also tries `.d.ts`, ignores bundler query suffixes (`?worker`, `?raw`), and resolves a path naming a file without a module node (`.json`, `.yaml`, `.md`) to that file's node.
- Watch mode re-extracts the importers of a newly created file, so an import dropped while its target was missing is resolved when the file appears.
- The full and watch build logs count unresolved imports ("relative import(s) naming no file of the corpus").
- Unchanged: relative imports that resolve (as written, by extension, by `index`), aliases, tsconfig `paths`, packages and builtins (`external:`), and non-TS/JS importers.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `import-resolution`: "Corpus-aware import target resolution" — an unresolved relative target no longer stays unchanged; it is removed and counted, for component script blocks as for `.ts` files.

## Impact

- `src/Graphos/Infrastructure/Extract/ImportResolution.hs` (`resolveCorpusImports`, `ResolutionStats` gains `rsUnresolved`, `importersOfCreated`), `src/Graphos/UseCase/Pipeline/Core.hs` (log line), `src/Graphos/UseCase/Pipeline/Incremental.hs` (watch: importers of created files, log line).
- Graph output of TS/JS/Svelte/Vue corpora: line-less `Module` nodes of missing relative targets disappear with their edges. Relative imports of files no extractor emits any node for (a `.css` or `.svg` asset next to code) are unresolved too, and lose their edge to the phantom node.
- Per-file extraction output is unchanged (the pass runs on the merged corpus at every build), so no cache fingerprint changes.
