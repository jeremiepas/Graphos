## 1. Tests first (check criteria)

- [ ] 1.1 Add failing `GrammarsSpec` cases for C (`.c` module/struct/function/include), `.h` through `cpp` (namespace + class, plain C struct), Scala and Elixir per the spec scenarios; verify they fail on `main` with `devenv shell -- cabal test --test-options='-m Grammars'`
- [ ] 1.2 Add the consistency test (every tree-sitter entry of `defaultExtractors` has a binding or a built-in extractor, `nix` excepted); verify it fails today on `c`
- [ ] 1.3 Add failing include-resolution cases to `ImportsSpec` (sibling header, `include/` root, `external:stdio.h`, macro include, C++ `<vector>`) with an in-memory file list; verify they fail
- [ ] 1.4 Add failing component-block tests (Vue `lang="ts"` with line offset and `./store` import, Svelte module + instance scripts, markup-only `.vue`); verify they fail

## 2. C grammar and `.h` routing

- [ ] 2.1 Vendor `tree-sitter-c` at an ABI-11 revision under `vendor/tree-sitter-c/` with its LICENSE, add it to `graphos.cabal` `c-sources`/`extra-source-files`, record revision and ABI in `vendor/README.md`; verify `grep LANGUAGE_VERSION vendor/tree-sitter-c/src/parser.c` shows 11 or lower and `cabal build --flag dev` passes
- [ ] 2.2 Bind `tree_sitter_c` in `Extract/TreeSitter/Vendored.hs` and add `getGrammarPtr "c"`; verify the C cases of 1.1 pass
- [ ] 2.3 Change `.h` to `cpp`/`cpp` in `defaultExtractors` and in the `graphos init` template; verify the `.h` cases of 1.1 and the 1.2 test pass

## 3. Include resolution

- [ ] 3.1 Read `preproc_include` paths (`string_literal`, `system_lib_string`; skip identifiers) into import sites for the `c` and `cpp` grammars; verify a unit test lists the sites of a fixture file
- [ ] 3.2 Compute include roots from the detected file list and resolve sites per the spec order, counting unresolved quoted includes in the resolution statistics; verify all 1.3 cases pass

## 4. Scala and Elixir

- [ ] 4.1 Vendor `tree-sitter-scala` at ABI 11 (regenerating with CLI 0.16.9 if needed), bind it, map `.scala`/`.sbt` in `defaultExtractors`, `knownExtensions` and `fecCode`, map its definition node types in `Convert.hs`; verify the Scala case of 1.1 passes (if no revision builds, stop and amend the spec per design Risks)
- [ ] 4.2 Vendor `tree-sitter-elixir` the same way, bind it, map `.ex`/`.exs`, and add the call-target rules (`defmodule`, `def`/`defp`/`defmacro`, `alias`/`import`/`require`/`use`) in `Convert.hs`; verify the Elixir case of 1.1 passes

## 5. Svelte and Vue

- [ ] 5.1 Implement the pure `<script>` block locator (offset, lang, text) with unit tests for attributes, multiple blocks and no block; verify with `cabal test`
- [ ] 5.2 Route `.svelte`/`.vue` through the locator, parse each block with the typescript or tsx grammar, shift line numbers and attach symbols to the component module node; verify all 1.4 cases pass

## 6. Integration and docs

- [ ] 6.1 Bump the extraction cache fingerprint for the affected extensions; verify a cached run re-extracts a `.c` file once
- [ ] 6.2 Update `docs/reference/supported-file-types.md` (C/C++ includes resolved, `.c`/`.h`, Scala, Elixir, Svelte, Vue parsed); verify the "Grammar missing" row lists `.nix` only
- [ ] 6.3 Run the pipeline on fmt `4ed3535` and ugrep `f2cc252` and verify zero `No grammar for` lines, `.h` files with symbols, and `imports` edges between `.c`/`.h` files in `graph.json`
- [ ] 6.4 Run `devenv shell -- cabal build --flag dev && devenv shell -- cabal test` and verify both pass
