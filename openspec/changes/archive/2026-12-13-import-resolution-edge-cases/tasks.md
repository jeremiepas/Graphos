## 1. Extraction

- [x] 1.1 `require("…")` / `import("…")` as `Import` nodes and `export … from` as `Export` nodes with `imports` edges; verify "require(), import() and export … from are Import / Export nodes with imports edges" passes
- [x] 1.1a Collect require / import() calls anywhere in a JS-family file (function bodies included) as module-level `Import` nodes, one per specifier, edges from the module; verify "require() and import() inside function bodies …", "a specifier imported and required gets one Import node" and "a require(\"…\") call of another language is no import" pass
- [x] 1.2 Keep `..` above the start of a relative path in `resolveDots`; verify "a path above the start of the importing file's path stays above it" and the `Fidelity` import examples pass

## 2. Corpus pass

- [x] 2.1 `ImportScope` (root, ignore predicate) and `resolveCorpusImportsIn`; `pathIgnoredUnder` in `Detect`; full and watch builds pass the scope; verify the scoped examples and `DetectSpec` "pathIgnoredUnder" pass
- [x] 2.2 Asset imports keep their target node everywhere; verify the two "missing asset" examples pass

## 3. Watch mode

- [x] 3.1 `createdFiles`: no retained node and a file-level node in the fresh extraction; verify "a saved file nothing extracts is never 'created'" passes
- [x] 3.2 Healing reads `Import` and `Export` nodes; verify "watch mode heals a require() once its file appears" passes

## 4. Cache, docs, verification

- [x] 4.1 Fingerprint entry `relativeImports=1`
- [x] 4.2 CHANGELOG.md Unreleased entry naming GH #393
- [x] 4.3 `cabal build all` succeeds and `cabal test graphos-test` passes in the devenv shell
