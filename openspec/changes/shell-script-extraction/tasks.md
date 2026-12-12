## 1. Tests first (check criteria)

- [x] 1.1 Add failing unit tests for the pure shebang rule (direct path, `env`, `env -S`, version suffixes, unknown interpreter, no shebang); verify they fail with `devenv shell -- cabal test`
- [x] 1.2 Add a failing `DetectSpec` fixture (extensionless bash and python scripts, `LICENSE`, `run.py` with a `#!/bin/sh` line) asserting the four multi-format-input scenarios
- [x] 1.3 Add failing `GrammarsSpec`/`ImportsSpec` cases for shell functions (both forms), internal and cross-file `calls`, `source`/`.` resolution, the script-directory idiom and a dynamic path

## 2. Detection

- [x] 2.1 Implement `shebangLanguage` in Domain and make 1.1 pass
- [x] 2.2 Add `.sh`, `.bash`, `.zsh` to `fecCode` and `allSupportedExtensions`; apply the shebang rule to extensionless files in `categorizeFilesWithConfig` and record their effective extension in `Detection`; verify 1.2 passes
- [x] 2.3 Introduce `effectiveExtension` and use it in `partitionByExtractor`, `commandFileGroups` and the cache fingerprint; verify an extensionless python fixture routes to tree-sitter in a unit test

## 3. Grammar and symbols

- [x] 3.1 Vendor `tree-sitter-bash` at ABI ≤ 11 with LICENSE and scanner, add to `graphos.cabal`, record it in `vendor/README.md`; verify `cabal build --flag dev` passes and `LANGUAGE_VERSION` ≤ 11
- [x] 3.2 Bind it, add `getGrammarPtr "bash"`, add `.sh`/`.bash`/`.zsh` to `defaultExtractors` and `knownExtensions`, map `function_definition` for bash in `Convert.hs`; verify the function cases of 1.3 pass

## 4. Edges

- [x] 4.1 Add the shell `ImportLang` reading `source`/`.` sites and resolving them per spec; verify the `imports` cases of 1.3 pass
- [x] 4.2 Bind command names to same-file and sourced functions through the call-graph binding table; verify the `calls` cases of 1.3 pass and that `curl` yields no edge

## 5. Integration

- [x] 5.1 Update `docs/reference/supported-file-types.md` (shell row, shebang detection); verify the page lists `.sh` `.bash` `.zsh` and extensionless scripts
- [x] 5.2 Run the pipeline on nvm-sh/nvm `5e38bc0c` and verify the #160 acceptance: module + Function nodes for `nvm.sh`, `install.sh`, `nvm-exec`, and `imports` edges from `test/fast/**` to `nvm.sh`
- [x] 5.3 Run `devenv shell -- cabal build --flag dev && devenv shell -- cabal test` and verify both pass

## 6. Review of #355

- [x] 6.1 Restrict the first-column backslash rewrite to the alias-bypass idiom; negative tests for `\"`, `` \` `` and `\$` in multi-line strings, nvm counts re-checked
- [x] 6.2 Key extensionless shebang scripts on `<name>.` so they do not collide with a same-stem sibling (python and shell tests)
- [x] 6.3 Do not write shell scripts through to the cache in watch mode; document the watch-mode limit; test `watchCacheable`
- [x] 6.4 Keep path separators (percent-encoded) in unresolved-source External ids; test
- [x] 6.5 Skip the values of `env -u/-C/-P/--unset/--chdir` in the shebang rule; test
- [x] 6.6 Document the `nvm.sh` functions lost to grammar `ERROR`s
