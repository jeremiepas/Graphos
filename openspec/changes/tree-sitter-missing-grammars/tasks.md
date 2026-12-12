## 1. Tests first (check criteria)

- [x] 1.1 Add failing `GrammarsSpec` cases for C (`.c` module/struct/function/include), `.h` through `cpp` (namespace + class, plain C struct), Scala and Elixir per the spec scenarios; verify they fail on `main` with `devenv shell -- cabal test --test-options='-m Grammars'`
  - Verified: on `main` `getGrammarPtr "c"`, `"scala"`, `"elixir"` are `Nothing`, so every new case fails with `no binding for …`; the Elixir case also failed after the binding until the `source` root got a `Module` kind.
- [x] 1.2 Add the consistency test (every tree-sitter entry of `defaultExtractors` has a binding or a built-in extractor, `nix` excepted); verify it fails today on `c`
  - Verified: on `main` the table routes `.c`/`.h` to the unbound `c` grammar, which the new test (no `c` exception any more) reports.
- [x] 1.3 Add failing include-resolution cases to `ImportsSpec` (sibling header, `include/` root, `external:stdio.h`, macro include, C++ `<vector>`) with an in-memory file list; verify they fail
  - The cases use `includeContext` / `resolveIncludeSite` over an in-memory file list, and parse-based cases for the edge, macro and `<vector>` scenarios; on `main` neither function exists and `cpp` emits no `imports` edge.
- [x] 1.4 Add failing component-block tests (Vue `lang="ts"` with line offset and `./store` import, Svelte module + instance scripts, markup-only `.vue`); verify they fail
  - New module `ComponentSpec` (wired into `tests/Spec.hs` and the `graphos-test` other-modules); on `main` `.vue`/`.svelte` have no extractor at all.

## 2. C grammar and `.h` routing

- [x] 2.1 Vendor `tree-sitter-c` at an ABI-11 revision under `vendor/tree-sitter-c/` with its LICENSE, add it to `graphos.cabal` `c-sources`/`extra-source-files`, record revision and ABI in `vendor/README.md`; verify `grep LANGUAGE_VERSION vendor/tree-sitter-c/src/parser.c` shows 11 or lower and `cabal build --flag dev` passes
- [x] 2.2 Bind `tree_sitter_c` in `Extract/TreeSitter/Vendored.hs` and add `getGrammarPtr "c"`; verify the C cases of 1.1 pass
- [x] 2.3 Change `.h` to `cpp`/`cpp` in `defaultExtractors` and in the `graphos init` template; verify the `.h` cases of 1.1 and the 1.2 test pass

## 3. Include resolution

- [x] 3.1 Read `preproc_include` paths (`string_literal`, `system_lib_string`; skip identifiers) into import sites for the `c` and `cpp` grammars; verify a unit test lists the sites of a fixture file
- [x] 3.2 Compute include roots from the detected file list and resolve sites per the spec order, counting unresolved quoted includes in the resolution statistics; verify all 1.3 cases pass

## 4. Scala and Elixir

- [x] 4.1 Vendor `tree-sitter-scala` at ABI 11 (regenerating with CLI 0.16.9 if needed), bind it, map `.scala`/`.sbt` in `defaultExtractors`, `knownExtensions` and `fecCode`, map its definition node types in `Convert.hs`; verify the Scala case of 1.1 passes (if no revision builds, stop and amend the spec per design Risks)
- [x] 4.2 Vendor `tree-sitter-elixir` the same way, bind it, map `.ex`/`.exs`, and add the call-target rules (`defmodule`, `def`/`defp`/`defmacro`, `alias`/`import`/`require`/`use`) in `Convert.hs`; verify the Elixir case of 1.1 passes
  - No upstream revision is below ABI 13 (elixir-lang and the older ananthakumaran grammar start at ABI 12/13), so `parser.c` was regenerated from upstream `549a016` with CLI 0.16.9 after narrowing three Unicode property classes CLI 0.16.9 rejects; see `vendor/README.md` and design D1.

## 5. Svelte and Vue

- [x] 5.1 Implement the pure `<script>` block locator (offset, lang, text) with unit tests for attributes, multiple blocks and no block; verify with `cabal test`
- [x] 5.2 Route `.svelte`/`.vue` through the locator, parse each block with the typescript or tsx grammar, shift line numbers and attach symbols to the component module node; verify all 1.4 cases pass

## 6. Integration and docs

- [x] 6.1 Bump the extraction cache fingerprint for the affected extensions; verify a cached run re-extracts a `.c` file once
  - Global token `grammars=c-99151b1,scala-211bb72,elixir-549a016;components=1`, plus a per-file include-context digest for C/C++ files. On ugrep: first run re-extracted 112 files, the second reused 112, and adding one header re-extracted the 112 C/C++ files again.
- [x] 6.2 Update `docs/reference/supported-file-types.md` (C/C++ includes resolved, `.c`/`.h`, Scala, Elixir, Svelte, Vue parsed); verify the "Grammar missing" row lists `.nix` only
- [x] 6.3 Run the pipeline on fmt `4ed3535` and ugrep `f2cc252` and verify zero `No grammar for` lines, `.h` files with symbols, and `imports` edges between `.c`/`.h` files in `graph.json`
  - fmt `4ed3535`: 0 `No grammar for` lines, 0 stubbed, 25/26 `.h` with symbols, 147 `imports` edges between C/C++ repository files (148 includes to repository files, 464 external, 24 unresolved). ugrep `f2cc252`: 0 `No grammar for` lines, 0 stubbed, 36/45 `.h` with symbols (the rest hold only prototypes/macros, the `declaration-symbol-shapes` follow-up), 160 `imports` edges between C/C++ repository files.
- [x] 6.4 Run `devenv shell -- cabal build --flag dev && devenv shell -- cabal test` and verify both pass

## 7. Review of PR #351

- [x] 7.1 Key C/C++ node ids on the full file name, bump `idScheme` to 4; verify `foo.c` + `foo.h` extracted together share no id and a `.py` id keeps its stem (`ImportsSpec`)
- [x] 7.2 Search the nearest enclosing `include/` directories first and count ambiguous includes instead of guessing; verify the two-library cases (`ImportsSpec`)
- [x] 7.3 Resolve Scala imports through the JVM resolver and Elixir `alias`/`import`/`require`/`use` to `defmodule` nodes, with `external:` fallbacks; verify on temp projects (`ImportsSpec`)
- [x] 7.4 Treat a body-less `class_specifier` like the other specifiers and add the C++ forward-declaration scenario; verify `GrammarsSpec`
- [x] 7.5 Language-qualify C/C++ (and Elixir) external ids; verify `External:c:string`
- [x] 7.6 Prune deleted headers in watch mode; test `includeAwareFingerprint`, `includeContextDigest`, the decoding of a pre-change `ImportContext` and `pruneMissingIncludes`
- [x] 7.7 Document the Elixir next-definition loss in `vendor/README.md`
- [x] 7.8 Re-run the full suite and the fmt / ugrep checks

