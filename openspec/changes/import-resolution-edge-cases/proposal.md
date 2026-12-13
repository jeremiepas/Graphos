## Why

The corpus-wide import pass of `svelte-unresolved-imports` (GH #385, PR #389) drops a relative import from a TS/JS-family file when its path names no file of the corpus. The review left five edge cases (GH #393):

1. In watch mode, a changed file with no graph node (a `.css` asset) counted as "created" on every save, so every TS/JS file importing it was extracted again each time, for an import that still could not resolve.
2. A missing asset import was dropped or kept depending on whether its directory held a corpus file (`./app.css` next to code dropped, `../assets/logo.svg` kept).
3. Watch-mode healing reads `Import` nodes, but `require("./x")`, `import("./x")` and `export … from "./x"` produced no node and no `imports` edge at all (the re-export case contradicts the existing "Re-export declarations produce import edges" requirement).
4. Path resolution clamped `..` above the start of the importing file's path: `../../shared/x` from `src/a.ts` became the in-tree `shared/x`, which could be dropped or resolved to the wrong file.
5. Without the scan root and ignore rules, an ignored file next to scanned code was dropped like a typo.

## What Changes

- Watch mode: a changed file is "created" only when the retained graph has no node of it and its fresh extraction gives it a file-level node; a file nothing extracts never triggers importer re-extraction.
- An import of an asset (stylesheet, image, font, media, data, text, wasm, shader, GraphQL extensions) keeps its target node wherever it lies, whether or not the file is in the corpus.
- `require("./x")` and dynamic `import("./x")` with a literal specifier, wherever they stand (function bodies and lazy-route arrow functions included), give the file's module an `imports` edge and one module-level `Import` node per specifier (none when an `import` statement already names it), in JS-family files only; `export { … } from "./x"` / `export * from "./x"` are `Export` nodes with a re-export `imports` edge from the module. All three heal in watch mode.
- `..` above the start of a relative path is kept (`../shared/x`), for every caller of the shared path resolver (TS/JS, Svelte/Vue, Ruby `require_relative`, Rust crate paths), instead of being clamped into the tree.
- The full and watch builds pass the scan root and ignore rules (hard-coded directories, `.gitignore`, `.graphosignore`, `--ignore`) to the corpus pass: an unresolved relative import is dropped only when its path is in the scanned tree, is not ignored and names no asset. A `sources:` build keeps the directory fallback.
- The extraction fingerprint gains `relativeImports=1`.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `import-resolution`: ADDED requirements for the scope of unresolved relative imports, CommonJS / dynamic import / re-export edges, and watch-mode creation (the pending `svelte-unresolved-imports` delta already modifies "Corpus-aware import target resolution", so these are added next to it rather than modifying it again).

## Impact

- `Infrastructure/Extract/TreeSitter/Convert.hs` (new node forms), `Infrastructure/Extract/TreeSitter/Resolver.hs` (`resolveDots`), `Infrastructure/Extract/ImportResolution.hs` (`ImportScope`, `resolveCorpusImportsIn`, `isAssetPath`), `UseCase/Detect.hs` (`pathIgnoredUnder`), `UseCase/Pipeline/Core.hs` (`importScopeFor`, `resolveCorpusWithLinksIn`), `UseCase/Pipeline/Incremental.hs` (`createdFiles`), `UseCase/Extract/Core.hs` (fingerprint).
- Graph output: new `Import` / `Export` nodes and `imports` edges for CommonJS, dynamic imports and re-exports; asset imports and imports of ignored or out-of-tree files keep a target node; above-root placeholders have a `..` path and a distinct id.
- PR #391 (new grammars) also calls the path resolver: a path climbing above the start of its importer's path now keeps its `..` there too.
