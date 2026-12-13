## MODIFIED Requirements

### Requirement: Corpus-aware import target resolution

After extraction and before graph build, the system SHALL resolve every
`imports` target that per-file resolution left as an extension-less path, a
directory, or an `external:` specifier, against the set of extracted file paths
of the corpus. Per-file resolution is `resolveImport`, plus the canonical
target identity of `usable-graph-for-code-review`, which rewrites `.js` to the
source extension and resolves `/index`. These rules run after it, as built-in
resolvers of the `resolve:` framework of `avi-1766-custom-extractors`, so a
`resolve:` entry for the same extension overrides them. Java imports are out of
scope here: `avi-1765` resolves them through source roots. The system SHALL
apply, in order:

1. **Extension-less and directory targets.** `p` resolves to `p` itself, then
   to `p.<ext>` for the extensions of the TS/JS family
   (`.ts .tsx .js .jsx .mjs .cjs .mts .cts .vue .svelte`), then to
   `p/index.<ext>`; the first existing file wins, as in TypeScript's own
   lookup. A code extension already on `p` that names no corpus file is
   dropped first, so `./x.js` reaches `x.js` in a JavaScript project.
2. **Root aliases.** `@/x`, `~/x` and `#/x` resolve by stripping the alias
   root, then by a unique path-suffix match of `x`; `$lib/x` matches the
   suffix `lib/x`. An explicit code extension in `x` is ignored for matching.
3. **tsconfig / jsconfig `paths`.** When a `tsconfig.json` or `jsconfig.json`
   with `compilerOptions.paths` is in the corpus, a specifier matching one of
   its patterns resolves through the mapped location, relative to its
   `baseUrl`, using the nearest config enclosing the importing file
   (`extends` is not followed). Otherwise a specifier containing `/` resolves
   by a unique path-suffix match.

Only imports from files of the TS/JS family are considered. A suffix match
(rules 2–3) SHALL resolve only when exactly one corpus file matches. A target
with no match, or several suffix matches, SHALL stay unchanged, except a
relative one. Rule 1 SHALL ignore a bundler query suffix (`./w?worker`,
`./a.svg?raw`), SHALL also try `p.d.ts` and `p/index.d.ts`, and SHALL resolve
a path naming a corpus file that has no module node (`.json`, `.yaml`, `.md`)
to that file's document or file node. A relative import (`./x`, `../x`, from
a `.ts`, `.js`, `.svelte`, `.vue` or other TS/JS-family file, including a
component's `<script>` block) whose path then names no corpus file, in a
directory that holds files of the corpus, is unresolved: its `imports` edge,
the `calls` edges and pending call records bound to it are removed, no
`Module` node SHALL stand for the missing file, and the full and watch build
logs SHALL count such imports. A relative path leaving the scanned tree, or in
a directory holding no file of the corpus (an ignored or generated
directory), SHALL keep its placeholder. In watch mode, when a file is
created, every TS/JS-family file with a relative import naming it SHALL be
extracted again, so the import resolves as in a full build. Scoped
package specifiers (`@scope/name`) that match no `paths` pattern, `node:`
builtins and bare package names SHALL stay `external:`. Every edge into a
resolved placeholder is rewritten (`calls` edges bound to an import too), and
a resolved edge SHALL keep its `EdgeId`. An `External` node, or a placeholder
`Module` node of an unresolved path, left with no edge SHALL be dropped.
Resolution SHALL read only paths and configuration files of the corpus, and
SHALL execute nothing. (PRD §3.2, §3.3)

#### Scenario: extension-less relative import
- **WHEN** `src/app/a.ts` imports `./b` and `src/app/b.ts` exists
- **THEN** the `imports` edge targets the module node of `src/app/b.ts`, not an `External` node

#### Scenario: Next.js root alias
- **WHEN** `app/page.tsx` imports `@/lib/utils` and the corpus has exactly one `lib/utils.ts`
- **THEN** the edge targets `lib/utils.ts`; and a scoped package `@remix-run/react` stays `external:@remix-run/react`

#### Scenario: SvelteKit `$lib` with an extension
- **WHEN** `src/routes/+page.js` imports `$lib/api.js` and `src/lib/api.js` exists
- **THEN** the edge targets `src/lib/api.js`

#### Scenario: Angular tsconfig paths
- **WHEN** `tsconfig.json` maps `app/*` to `src/main/webapp/app/*` and a file imports `app/config/error.constants`
- **THEN** the edge targets `src/main/webapp/app/config/error.constants.ts`

#### Scenario: ambiguous suffix stays external
- **WHEN** a specifier `utils` would match both `src/a/utils.ts` and `src/b/utils.ts`
- **THEN** the target is left unchanged

#### Scenario: measured corpus baseline
- **WHEN** the pipeline builds `taxonomy` (Next.js, `@/` aliases) and `jhipster-sample-app` (tsconfig `app/*`) from `dataset-discovery`
- **THEN** taxonomy has at least 100 files joined by file-to-file `imports` edges (0 before this change) and jhipster gains at least 200 internal `imports` edges

#### Scenario: missing relative import from a TypeScript file
- **WHEN** `src/main.ts` imports `./z` and `./y`, `src/y.ts` exists and no corpus file matches `src/z`
- **THEN** `src/main.ts` has one `imports` edge, to the module node of `src/y.ts`; no `Module` node has the source file `src/z`; and the build log counts one unresolved relative import

#### Scenario: missing relative import from a Svelte component
- **WHEN** `src/App.svelte` has `<script lang="ts">` importing `x` from `./x` and `y` from `./y`, `src/y.ts` exists and no corpus file matches `src/x`
- **THEN** the component has one `imports` edge, to the module node of `src/y.ts`, and no `Module` node has the source file `src/x`, exactly as for the same imports in a `.ts` file

#### Scenario: call through a missing relative import
- **WHEN** `src/a.ts` imports `m` from `./missing`, calls `m(b)`, and no corpus file matches `src/missing`
- **THEN** the extraction has no edge and no pending call record whose target is a node absent from it

#### Scenario: declaration file, query suffix and data file
- **WHEN** `src/a.ts` imports `./types` (with `src/types.d.ts`), `./w?worker` (with `src/w.ts`) and `./data.json` (with `src/data.json`)
- **THEN** the three imports end on the module nodes of `types.d.ts` and `w.ts` and on the document node of `data.json`, and none is counted as unresolved

#### Scenario: path outside the scanned tree or in a directory without corpus files
- **WHEN** `src/app/a.ts` imports `../../../shared/x` and `./generated/api`, and no corpus file lies in those directories
- **THEN** both imports keep their edge to a placeholder, and none is counted as unresolved

#### Scenario: watch mode heals an import once its file appears
- **WHEN** `src/a.ts` imports `m` from `./missing` and calls it, the graph was built while `src/missing.ts` did not exist, and the watcher then sees `src/missing.ts` created
- **THEN** `src/a.ts` is extracted again with it, and the graph has the `imports` edge from `a.ts` to `missing.ts` and the `calls` edge from `run` to `m`, as a full build gives
