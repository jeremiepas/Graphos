## 1. Corpus pass

- [x] 1.1 Remove the edges and pending call records of a relative import from a TS/JS-family file whose path names no corpus file, and drop its placeholder; verify `ImportResolutionSpec` "a relative import naming no corpus file leaves no module node, edge or call for it" passes
- [x] 1.2 Count those imports in `ResolutionStats` and in the build log line of the pass; verify the same example's `rsUnresolved` assertion and the log line in a reproduction run
- [x] 1.3 Merge test extractions as the pipeline does (`mergeExtractions`) so a declared module wins over a placeholder; verify the existing `ImportResolutionSpec` examples pass unchanged

- [x] 1.4 Rule 1 tries `.d.ts`, strips a bundler query, resolves a file without a module node to its file node; verify the `.d.ts`, `?worker` and `data.json` examples pass
- [x] 1.5 Keep the placeholder of a path outside the scanned tree or in a directory without corpus files; verify "a relative import leaving the scanned tree … keeps its placeholder" passes
- [x] 1.6 Watch mode re-extracts the importers of a created file; verify "re-extracting the importer with the created file gives the full build's edges" passes, and print the count in the watch log line

## 2. Components

- [x] 2.1 Svelte script block importing a missing `./x`: verify `ComponentSpec` "Svelte: an import of a missing ./x leaves no module node for it, as in a .ts file" passes

## 3. Docs and verification

- [x] 3.1 CHANGELOG.md Unreleased entry naming GH #385
- [x] 3.2 `cabal build all` succeeds and `cabal test graphos-test` passes in the devenv shell
