## ADDED Requirements

### Requirement: Scope of unresolved relative imports

A relative import from a TS/JS-family file whose path names no corpus file SHALL be removed (with its `calls` edges and pending call records) only when its path lies in the scanned tree, is not ignored by the scan (hard-coded directories, `.gitignore`, `.graphosignore`, `--ignore`) and does not name an asset. An import of an asset (`.css`, `.scss`, `.svg`, `.png`, fonts, media, `.json`, `.yaml`, `.md`, `.txt`, `.wasm`, …) SHALL keep its target node wherever the asset lies and whether or not it is in the corpus. A relative path climbing above the start of the importing file's path SHALL keep its `..` components, so it never names a file of the scanned tree it does not name. When the build reads several source trees (`sources:`), the scanned tree is approximated by the directories holding corpus files.

#### Scenario: Ignored file next to scanned code
- **WHEN** `src/a.ts` imports `./generated` and `./b`, `src/b.ts` is in the corpus and `src/generated.ts` is ignored by the scan
- **THEN** `src/a.ts` keeps both `imports` edges, and no import is counted as unresolved

#### Scenario: Path leaving the scanned tree
- **WHEN** the scan root is `app` and `app/src/a.ts` imports `../../shared/x`
- **THEN** the import keeps its edge to a target node for `shared/x`, and is not counted as unresolved

#### Scenario: Missing asset in any directory
- **WHEN** `src/a.ts` imports `./app.css` and `../assets/logo.svg`, neither of which is in the corpus
- **THEN** both imports keep their edge, with or without a known scan root

#### Scenario: Missing module of the scanned tree
- **WHEN** the scan root is known and `src/a.ts` imports `./typo` and `./nowhere/deep`, neither of which exists
- **THEN** both imports are removed and counted as unresolved

#### Scenario: No clamping above the start of a path
- **WHEN** `src/a.ts` imports `../../shared/x`
- **THEN** the resolved path is `../shared/x`, not `shared/x`

### Requirement: CommonJS, dynamic imports and re-exports produce import edges

In a JavaScript or TypeScript file (Svelte and Vue script blocks included), `require("…")` and `import("…")` with a single string-literal argument, wherever they stand (top level, function bodies, arrow functions, object literals), SHALL produce an `imports` edge from the file's module node, at every granularity that emits imports, and an `Import` node labelled with the specifier, contained in the module node: one per specifier, and none when an `import` statement of the file already names it. `export { … } from "…"` and `export * from "…"` SHALL produce an `Export` node labelled with the specifier and a re-export `imports` edge from the module node. All SHALL resolve through the same corpus pass as `import` statements. A `require("…")` call in a file of another language SHALL NOT be read as an import.

#### Scenario: The three forms
- **WHEN** `src/m.ts` holds `export { c } from './ea'`, `export * from './sa'`, `const r = require('./ra')` and `const d = import('./da')`, and the four files exist
- **THEN** there are `Export` nodes `./ea` and `./sa` and `Import` nodes `./ra` and `./da`, and the four `imports` edges leave the module of `m.ts`

#### Scenario: Calls inside function bodies
- **WHEN** `src/app.tsx` holds `lazy(() => import('./Page'))`, `[{ component: () => import('./View') }]`, `async function boot() { await import('./Boot') }` and `function run() { return require('./b').b() }`, and the four files exist
- **THEN** the module of `app.tsx` has `imports` edges to `Page.tsx`, `View.ts`, `Boot.ts` and `b.ts` at function granularity

#### Scenario: One node per specifier
- **WHEN** `src/m.ts` holds `import './a'` and two `require('./a')`
- **THEN** it has a single `Import` node `./a` and a single `imports` edge to `a.ts`

#### Scenario: Other languages
- **WHEN** a Scala file calls `require("./x")`
- **THEN** no `Import` node is emitted for it

### Requirement: Watch mode re-extracts the importers of created files only

In watch mode, a changed file SHALL count as created only when the retained graph has no node of it and its fresh extraction gives it a module, document or file node. The TS/JS-family files whose relative `import`, `require`, dynamic `import` or `export … from` names a created file SHALL be extracted again in the same tick, so the import resolves as in a full build. A file no extractor emits a node for SHALL never cause importers to be extracted again.

#### Scenario: Saving an asset
- **WHEN** `src/app.css`, which no extractor reads, is saved again while `src/a.ts` imports it
- **THEN** `src/app.css` is not counted as created and `src/a.ts` is not extracted again

#### Scenario: Creating a required module
- **WHEN** `src/a.ts` holds `require('./missing')`, the graph was built without `src/missing.ts`, and the watcher then sees `src/missing.ts` created
- **THEN** `src/a.ts` is among the files extracted again in that tick
