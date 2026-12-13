## 1. Baseline and gates (before any code)

- [x] 1.1 Create `README.md` in this change with the baseline: fetch CobolCraft `e8c420df7a901b51b10c70bc08b56af7310d00f2`, run `graphos` from `main` on it, and record the node count, the number of COBOL files in `graph.json` (expected 0) and the line-scan counts of design Context with the commands that produce them. Check: the table matches design Context, or states each difference.
- [x] 1.2 In a scratch directory, regenerate `parser.c` of `yutaro-sakamoto/tree-sitter-cobol` (newest revision that generates) with tree-sitter CLI 0.16.9. Record in `README.md`: revision, `LANGUAGE_VERSION` (must be 11 or lower), `parser.c` size, `gcc` compile time and peak memory at the optimisation level of the other vendored parsers and at `-O1`. Check: the file compiles and the ABI line is quoted. **Stop rule:** if no revision generates, stop and amend the specs (design Risks).
  - Failed: no ABI-11 table after 2 hours (README §1.2). Stopped; the person chose lexical extraction now and the grammar in `cobol-tree-sitter-grammar` on 2026-12-12; specs and design D1–D3 amended.
- [x] 1.3 Write the free-format scanner entry points in the scratch copy (design D2) and parse the 268 corpus files with the CLI. Record in `README.md` the number of files without an `ERROR` node and the share of the 631 programs, 1,611 `COPY` statements and 2,619 literal `CALL` sites present as nodes of the parse trees. Check: shares are at least 0.99, 0.99 and 0.95. **Stop rule:** below a threshold, stop and bring the options of design Risks to the person.
  - Measured: programs 1.000, `COPY` 0.343, `CALL` 0.715 (README §1.3). Stopped; the person chose the hybrid of design D1 on 2026-12-12.
- [x] 1.4 Obtain the pinned SuperBOL VSIX, record its version and SHA-256 in `README.md`, and confirm it holds a standalone Linux x64 `superbol-free`. Run `initialize` and `textDocument/documentSymbol` on three corpus files by hand; record the capabilities, the symbol kinds returned for a program, and the option that selects free format (`initializationOptions` key or `superbol.toml`). Check: the transcript excerpt is in `README.md`. **Stop rule:** if the server returns no symbol for a program, stop and amend the LSP check of `cobol-corpus-validation`.
  - Passed with `COB_CONFIG_DIR` and a `superbol.toml` (README §1.4); design D6 amended.

## 2. Tests first (check criteria)

- [x] 2.1 Add `test-corpus/cobol-sample/`: `main.cob` (free format, outer program with a nested callback, `COPY`, `CALL`, `SET … TO ENTRY`, one line past column 72), `util.cob` (two programs), `copybooks/DD-SAMPLE.cpy`, `copybooks/ASSERT.cpy`, `legacy.cbl` (fixed format, sequence numbers, a column-7 comment). List the expected programs, `COPY` pairs and call pairs at the top of the spec that uses them. Check: the list has every item the spec scenarios of `extraction`, `import-resolution` and `call-graph` need.
  - Done: README of the fixture lists the expected items; `legacy.cbl` gained a section and a paragraph.
- [x] 2.2 Add failing `GrammarsSpec` cases for COBOL (module node, programs, nested program containment, attribute-free label, copybook without program, `fine` paragraphs, same-stem ids, error tolerance) and extend the default-extractor consistency test. Check: they fail on `main` with `no binding for cobol` under `devenv shell -- cabal test graphos-test --test-options='--match Grammars'`.
  - Rescoped: `tests/Graphos/Infrastructure/Extract/CobolSpec.hs` on the fixture (no grammar to bind); the consistency test now accepts `cobol` as a built-in grammar.
- [x] 2.3 Add failing unit tests for source-format choice (the five rules, the override, the invalid value, the key on a non-COBOL grammar). Check: they fail to compile or fail on `main`.
  - Done in `tests/Graphos/Domain/CobolSpec.hs` and `ConfigSpec`.
- [x] 2.4 Add failing `ImportsSpec` cases for `COPY` (library directory, `REPLACING`, case, nearest, tied, unresolved, repeated, new copybook after a cached build) over an in-memory file list. Check: they fail on `main`.
  - Done: `CobolSpec` COPY resolution over an in-memory list; the new-copybook case is the cache-key digest of 5.3.
- [x] 2.5 Add failing `CallGraphSpec` cases for COBOL (cross-file, nested shadowing, ambiguous, external, dynamic, repeated, cached callee, `callers`). Check: they fail on `main`.
  - Done in `tests/Graphos/UseCase/CobolCallResolutionSpec.hs`.
- [x] 2.6 Add failing tests for the server map (`.cob`, `.cbl`, `.cpy` → `superbol-free lsp`, language id `cobol`) and for loading `examples/cobol/*.yaml`. Check: they fail on `main`.
  - Done in `ClientSpec` (server map) and `ConfigSpec`.

## 3. Grammar, binding and source format

- [x] 3.1 Vendor the grammar from 1.2 under `vendor/tree-sitter-cobol/` with its LICENSE and `grammar.js`, add it to `graphos.cabal` (`c-sources`, `extra-source-files`, per-file `cc-options` if 1.2 requires `-O1`), record revision, ABI, size and the regeneration steps in `vendor/README.md`. Check: `grep LANGUAGE_VERSION vendor/tree-sitter-cobol/src/parser.c` shows 11 or lower and `devenv shell -- cabal build all --flag dev` passes.
  - Withdrawn after gate 1.2 (moved to `cobol-tree-sitter-grammar`).
- [x] 3.2 Add the free-format scanner entry points and the C shim that returns the second language value (design D2); bind both in `Extract/TreeSitter/Vendored.hs`. Check: a unit test parses one free and one fixed snippet with the matching pointer and gets a tree without an `ERROR` root.
  - Withdrawn after gate 1.2 (moved to `cobol-tree-sitter-grammar`).
- [x] 3.3 Implement the pure format detection (rules 2, 3, 5) in Domain and the `source_format` extractor key with its validation. Check: the 2.3 cases for those rules pass.
  - Done.
- [x] 3.4 Register `.cob`, `.cbl`, `.cpy` (`fecCode`, `defaultExtractors`, `knownExtensions`, the `graphos init` template) and resolve `cobol` in `getGrammarPtr` from the chosen format; compute the corpus majority (rule 4) in the extract use case. Check: the remaining 2.3 cases and the consistency test of 2.2 pass.
  - Done, with `cobol` a built-in extractor grammar instead of a `getGrammarPtr` entry.

## 4. Program nodes

- [x] 4.1 Map COBOL program and function definitions to `Program` / `Function` nodes with name-field labels, nesting rebuilt from `END PROGRAM` (design D3) and line spans; key COBOL node ids on the full file name. Check: the program, nesting, label, copybook and same-stem cases of 2.2 pass.
  - Done lexically (`cobolDefinitions`, `Infrastructure/Extract/Cobol.hs`).
- [x] 4.2 Add `Section` and `Paragraph` to the `fine` type list. Check: the `fine` case of 2.2 passes and the `function` extraction of the fixture has no paragraph node.
  - Done lexically.
- [x] 4.3 Carry the per-file error-region count to the extract stage and log the INFO line. Check: the error-tolerance case of 2.2 passes and a clean run of the fixture logs no parse-error line.
  - Withdrawn: no parse tree, so no error regions; the spec requirement is now line-based tolerance.

## 5. COPY resolution

- [x] 5.1 Implement the pure lexical site scanner of design D1 (fixed and free format, comments, `>>` lines and string literals skipped) returning `COPY`, `CALL "…"` and `ENTRY "…"` sites with their lines, and attribute each site to the innermost program span. Check: a unit test lists the sites of `main.cob` (one `COPY` inside the nested program, one `COPY … REPLACING ==A== BY ==B==`, a `CALL` in a comment and one in a string that are not sites, a dynamic `CALL` that is not a site), and on CobolCraft the scanner finds 1,611 `COPY` and 2,619 `CALL` sites.
  - Done: 1,611 `COPY`, 2,619 `CALL`, 85 `ENTRY` sites on CobolCraft.
- [x] 5.2 Build the COBOL import context (base name to candidate paths) from the detected files and resolve sites per the spec order, with resolved, ambiguous and unresolved counts in the extraction report. Check: the first seven 2.4 cases pass.
  - Done.
- [x] 5.3 Fold the digest of the context (file set and corpus format majority) into the cache key of COBOL files. Check: the "new copybook" case of 2.4 passes, and a second run with no change re-extracts no COBOL file.
  - Done (`cobolAwareFingerprint`).

## 6. CALL and ENTRY resolution

- [x] 6.1 Record a pending record per lexical `CALL "…"` and `SET … TO ENTRY "…"` site of 5.1 (attributed program id, literal, relation); extend the pending-record type with the scope-resolved constructor and bump the cache schema version. Check: a unit test lists the records of `main.cob`; the dynamic call yields none; the cache round-trip spec passes.
  - Done (`pcRelation`), as an optional field rather than a constructor, so the cache schema version was **not** bumped: records cached before the change decode with `pcRelation = Nothing`, and COBOL files never read an older entry because their cache key carries `cobolResolutionVersion` and the COBOL context digest (`cobolAwareFingerprint`, task 9.3).
- [x] 6.2 Resolve the records at build time over the program index, in the scope order of the spec, with resolved, ambiguous and external counts in the build log; wire the pass into the full and the incremental pipeline. Check: all 2.5 cases pass, including the cached-callee case.
  - Done.

## 7. Language server and examples

- [x] 7.1 Add the three COBOL rows to the server map and to `languageIdFromExt`. Check: the server-map test of 2.6 passes.
  - Done.
- [x] 7.2 Write `examples/cobol/graphos.yaml`, `examples/cobol/graphos.lsp.yaml`, `examples/cobol/superbol.toml` (the CobolCraft project file of README §1.4), `examples/cobol/corpus.lock` and the SuperBOL version and checksum file. Check: the example-loading test of 2.6 passes.
  - Done.

## 8. Corpus oracle and CI

- [x] 8.1 Write `tests/Graphos/Fidelity/CobolCorpusSpec.hs`: the line-scan ground truth, the four measures with thresholds, missing and extra listings, pending without the environment variables; add it to `tests/Spec.hs` and the `graphos-test` modules. Check: `cabal test` reports it pending; with the variables set on the fixture it passes; with a graph from which one program node was removed by hand it fails and names the program.
  - Done.
- [x] 8.2 Add the Bunch check and the LSP check to the same module (report line, no lone connected COBOL file, MQ above 0, same-seed equality; capability line, symbol coverage, no `lsp` error). Check: each passes on a good graph and fails on a hand-made bad one (report naming `leiden`; a file with an `lsp` extraction error).
  - Done; the lone-file check counts every source file of a module, since a COBOL file may share one with the C++ functions it calls.
- [x] 8.3 Add `scripts/fetch-cobol-corpus.sh` (fetch by SHA from `corpus.lock`, three retries, `HEAD` verification) and `scripts/fetch-superbol.sh` (download, SHA-256 verification, unpack the binary as `superbol-free` and `gnucobol-config`, print the `COB_CONFIG_DIR` to export). Check: each exits non-zero on a wrong SHA or checksum, and `shellcheck` is clean.
  - Done.
- [x] 8.4 Add the `cobolcraft` job to `.github/workflows/haskell.yml` (design D7): products from `build`, the two scripts, the three runs, the oracle through the test executable with `--match`, the job summary, the `graphos-cobolcraft` artifact uploaded with `if: always()`. Check: `scripts/check-workflow-pinning.sh` passes and the job is green on the pull request.
  - Done; green on #365.
- [x] 8.5 Prove the gate: on a scratch commit that breaks `COPY` resolution (not merged), confirm the `cobolcraft` job fails and uploads its artifact; record the run URL in `README.md`. Check: the URL shows a red job with the precision or recall line.
  - Done: scratch PR #366, red run recorded in README §8.5.

## 9. Documentation and close-out

- [x] 9.1 Write `docs/tutorials/cobol.md` (fetch the corpus, the tree-sitter and Bunch run, the LSP run, the `source_format` override, how to read the `COPY` and call counts) and link it from `docs/README.md`. Check: the documentation link tests pass and every `examples/cobol/` path in the page exists.
  - Done.
- [x] 9.2 Update `docs/reference/supported-file-types.md`, `docs/reference/cli.md` if a flag or key is listed there, and `CHANGELOG.md`. Check: the three extensions appear as parsed, with the LSP server named.
  - Done.
- [x] 9.3 Add the COBOL grammar entry to the extraction cache token. Check: a cached run on a mixed fixture re-extracts the COBOL files once and no other file.
  - Done (`cobolResolutionVersion`).
- [x] 9.4 Run `devenv shell -- cabal build all --flag dev` and `devenv shell -- cabal test graphos-test`, then the oracle on the corpus with the release-flag binary; record the measured counts, precision, recall, MQ, module count, run times and binary size growth in `README.md`. Check: both commands pass and every threshold of `cobol-corpus-validation` is met.
  - Done locally (README §9.4).
- [x] 9.5 Run `openspec validate cobol-language-support --strict`. Check: it reports the change valid.

## 10. Review follow-ups (PR #365)

- [x] 10.1 `CALL` and `ENTRY` candidates are `Program` nodes of COBOL files only; a recursive self-call resolves to the caller (resolved, no edge). Check: `CobolCallResolutionSpec` mixed-language and self-call cases.
- [x] 10.2 Fixed format: continuation lines joined (literal and word), `D`/`d` debugging lines read as comments, an unterminated literal is no site, `PROGRAM-ID.NAME.` without a space. Check: `Graphos.Domain.CobolSpec`.
- [x] 10.3 Upper-case `.CBL`/`.COB`/`.CPY` in detection, extractor dispatch, language-server grouping, server lookup and `lsp:` entry of a session (one-file and shared), and language id (`normaliseCobolExtension`); `sourceStem` already ignored case and node ids keep the written name. Check: the watch spec's `NEWBOOK.CPY`.
- [x] 10.4 Watch mode: the COBOL context is computed over the saved corpus plus the changed files (`source_format` and the corpus majority honoured), saved back, and every COBOL file is re-extracted on a COBOL change; `cobolResolutionVersion` is 2 since the extraction output changed. Changed COBOL files take the full build's spelling (absolute watcher paths under a relative input), so none is extracted twice. Check: `CobolWatchSpec` compares the watch edges with a full build after two changes and with a relative input; `CobolLspDispatchSpec` covers a mixed-case group.
