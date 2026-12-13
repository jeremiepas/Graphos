## Context

See proposal.md for the motivation. On `main`, `.cob`, `.cbl` and `.cpy` are absent from `fecCode`
and `allSupportedExtensions`, so the files are dropped at detection; `getGrammarPtr` has no `cobol`
entry and `languageServerCommands` has no COBOL row.

Facts measured on CobolCraft `e8c420df7a901b51b10c70bc08b56af7310d00f2` (2026-12-12, line scan):

| Fact | Value |
|---|---|
| COBOL files | 268: 206 `.cob` (28 of them `codegen/templates/**/*.tpl.cob`), 62 `.cpy`; 30,329 lines |
| Source format | free (`cobc -free`); 268 of 268 files have a non-digit, non-space character in columns 1–6 within their first 50 non-blank lines; 2,975 lines in 214 files run past column 72 |
| Programs | 632 `PROGRAM-ID.` lines, one of them the template placeholder `$progid$`, so 631 programs and 590 distinct names; 183 `.cob` files declare a program (182 without the template), 97 declare more than one; 13 names are declared more than once (`Callback-Use` 13 times), all nested callbacks |
| `COPY` | 1,611 statements, 62 distinct names, 62 copybooks, no two copybooks share a base name; 1,044 statements carry `REPLACING` |
| `CALL` | 2,619 literal call sites, 541 distinct names; 2,536 sites name a program of the corpus, 2 of them a duplicated name; 83 sites use 27 names outside it (7 `CBL_*` runtime routines and 20 C++ functions of `cpp/`); 34 dynamic calls |
| `ENTRY` | 85 `SET … TO ENTRY "Name"` statements |
| Directives | `>>IF` 35, `>>ELSE` 12, `>>END-IF` 35 |

Constraints that shape the design:

- The Haskell `tree-sitter-0.9` runtime accepts grammar ABI 9–11 (`vendor/README.md`). The only
  maintained COBOL grammar, `yutaro-sakamoto/tree-sitter-cobol` (MIT, COBOL85, based on
  opensource-cobol), ships a 30.7 MB `parser.c` at ABI 14 (7,745 states, 1,215 symbols). The largest
  vendored parser today is Elixir at 11.3 MB.
- Its external scanner (`scanner.c`, 6 kB) hard-codes fixed format: columns 0–5 are consumed as a
  prefix, column 6 is the indicator, and everything from column 72 is a comment.
- Tree-sitter extraction is per file and cached per file; corpus-wide facts reach it through an
  import context whose digest is part of the cache key (`Extract/Core.hs`, as for C includes and
  Python roots). Cross-file call targets are resolved at build time from pending call records
  (`UseCase/CallResolution.hs`).
- SuperBOL (`OCamlPro/superbol-studio-oss`) is the language server for the GnuCOBOL dialect. Its
  capabilities include `documentSymbol`, `references` and `workspaceSymbol`, not `callHierarchy`.
  It is not in nixpkgs and its GitHub releases carry no binary; it is distributed as a VSIX.

## Goals / Non-Goals

**Goals:**
- `graphos <cobol repo>` gives programs, `COPY` imports and static calls with no configuration.
- Free and fixed format, chosen without user input on a typical repository.
- A CI job that fails a pull request which degrades COBOL support, in minutes, without compiling.
- One set of example files used by the documentation and by CI.

**Non-Goals:**
- A COBOL semantic model: data items, `PERFORM` flow, file control, `REPLACING` expansion.
- Cross-language edges from `CALL` to the C++ functions of `cpp/`.
- Dialect switches (IBM, Micro Focus) beyond what the grammar accepts.
- Installing SuperBOL in the devenv shell or shipping it with Graphos.
- A general "real repository" CI framework; this change adds one corpus, shaped so a second can follow.

## Decisions

### D1. Vendor tree-sitter-cobol, regenerated at ABI 11 (Infrastructure) — withdrawn after gate 1.2

**Outcome (gate 1.2, 2026-12-12, `README.md` §1.2).** Tree-sitter CLI 0.16.9 did not finish
generating the ABI-11 parse table of `tree-sitter-cobol` within two hours (7,745 states, 1,215
symbols at ABI 14), and every upstream revision is ABI 14, which the vendored runtime rejects. The
person chose **lexical extraction now, the grammar later**: every fact below marked "tree-sitter
parse tree" is read by the lexical scanner instead (see "Lexical extraction" at the end of this
decision), and the ABI-11 grammar becomes the follow-up change `cobol-tree-sitter-grammar`. The
options and the hybrid analysis are kept as the record of how the decision was reached.

| Option | Verdict |
|---|---|
| Vendor `yutaro-sakamoto/tree-sitter-cobol`, `parser.c` regenerated from `grammar.js` with tree-sitter CLI 0.16.9 | **Chosen**: the house recipe (`sql`, `elixir`, `bash`); COBOL works with no configuration |
| Runtime grammar (`grammar_path` to a `.so`, `runtime-tree-sitter-grammar`) | Rejected as default: needs a per-user build and config, and its `.scm` queries cannot express source format or program scoping. It stays available to users |
| Line scanner written in Haskell, no grammar | Rejected for program structure: the request is tree-sitter, and program spans and `fine` granularity need a parse tree. **Adopted for `COPY`, `CALL` and `ENTRY` sites** after gate 1.3 (see "Hybrid extraction" below) |
| `BloopAI/tree-sitter-cobol`, `Spantree/tree-sitter-cobol-enterprise` | Rejected: a stale fork of the same grammar, and an IBM Enterprise COBOL grammar; neither targets GnuCOBOL free format |

The parser source is about 30 MB. Task 1.2 measures the regenerated size, `gcc` compile time and
peak memory, and the growth of the stripped binary, and records them in `vendor/README.md`. The
grammar is compiled at the optimisation level the other vendored parsers use; if peak memory
endangers the GitHub runner (7 GB), `parser.c` alone is compiled at `-O1` through per-file
`cc-options`.

**Hybrid extraction (decided after gate 1.3, `README.md`).** With the free scanner the grammar
finds all 631 programs of CobolCraft, but `COPY … REPLACING ==pseudo-text==`, GnuCOBOL usages
(`FLOAT-SHORT`, `BINARY-LONG-LONG`, …), nested `LINKAGE SECTION` and template files leave 600
error regions that swallow 66 % of the `COPY` and 29 % of the `CALL` statements. The split is
therefore:

| Fact | Source |
|---|---|
| Program and function nodes, their names and line spans; sections and paragraphs at `fine` | tree-sitter parse tree |
| `COPY` sites (name, line) | lexical scanner over the file |
| `CALL "…"` and `SET … TO ENTRY "…"` sites (literal, line) | lexical scanner over the file |
| Which program a site belongs to | the innermost program span that holds the site's line |

The lexical scanner is a pure function in Domain over the file text and its chosen source format:
it drops the sequence area, the indicator column and text past column 72 in fixed format, drops
`*>` comments and whole comment lines in both formats, skips `>>` directive lines, and ignores
`COPY` and `CALL` inside string literals. It reads `COPY name` / `COPY "name"` and
`CALL "literal"` / `ENTRY "literal"` tokens, case-insensitively. A dynamic `CALL identifier`
produces no site.

| Option | Verdict |
|---|---|
| Hybrid: tree-sitter for structure, lexical sites | **Chosen** (the person, 2026-12-12): meets the thresholds independently of grammar gaps; one small pure scanner |
| Patch `grammar.js` for pseudo-text, GnuCOBOL usages and nested linkage | Rejected for now: each regeneration takes more than 20 minutes with CLI 0.16.9, and coverage after the fixes is unproven. It stays a follow-up that would improve `fine` granularity |
| Lexical scanner for everything, no grammar | Rejected at gate 1.3: program recall is already 1.00 from the grammar, and the request is tree-sitter. **Chosen at gate 1.2** (below) |

**Lexical extraction (decided after gate 1.2).** With no ABI-11 grammar, the scanner also reads
the definitions: `PROGRAM-ID.` / `FUNCTION-ID.` followed by a name or literal (a placeholder such as
`$progid$` is not one), and, inside a procedure division, a line that starts a sentence and holds
only `name SECTION [n].` or `name.` (not a statement such as `GOBACK.` or `END-IF.`; in area A in
fixed format) as a section or paragraph header. On CobolCraft it finds all 631 programs and every
`COPY` and call pair the oracle counts (README §9.4). `.cob`, `.cbl` and `.cpy` keep
`mode: tree-sitter`, `grammar: cobol` in the configuration: `cobol` joins the built-in extractor
grammars (`markdown`, `svelte`, `vue`), so the follow-up can swap the reader without a
configuration change.

| Option | Verdict |
|---|---|
| Lexical extraction now, ABI-11 grammar as a follow-up | **Chosen** (the person, 2026-12-12): every oracle threshold met today; nothing in the configuration changes when the grammar arrives |
| Regenerate overnight with no time limit | Rejected: may never finish, and blocks every measurement meanwhile |
| Rewrite the ABI-14 `parser.c` into the ABI-11 `TSLanguage` layout | Deferred to `cobol-tree-sitter-grammar`: unproven, needs its own validation against the ABI-14 trees |

### D2. Two scanners over one parse table for fixed and free format (Infrastructure) — deferred with D1

The scanner patch and its shim were written (gate 1.3 used them) and are kept in
`openspec/changes/cobol-tree-sitter-grammar/scanner/`; nothing of them ships here. The format
detection below ships: the lexical scanner needs it as much as a grammar would.

The grammar is format-neutral; only the external scanner knows columns. The vendored `scanner.c`
gains a second set of entry points that implement free format (no prefix, no indicator column, no
right margin, `*>` to end of line as a comment). A small C shim returns a second language value: a
copy of the generated language whose external-scanner callbacks point to the free entry points.
`Vendored.hs` binds both; `Wiring.getGrammarPtr` resolves `cobol` to one or the other from the
format chosen for the file.

| Option | Verdict |
|---|---|
| Second scanner, shared parse table, selected per file | **Chosen**: no duplication of the 30 MB table, no shared mutable state, source positions unchanged |
| Rewrite free-format text into fixed columns before parsing | Rejected: 2,975 CobolCraft lines pass column 72 and would have to be wrapped, which shifts every line number |
| One scanner with a thread-local "free" flag set before each parse | Rejected: extraction is concurrent and the flag is hidden state between the host and the scanner |
| Compile the whole grammar twice | Rejected: a second 30 MB parser in the binary |

Format detection (spec rules 2–5) is a pure function of the first 50 non-blank lines, placed in
Domain next to the extractor configuration. The corpus majority (rule 4) is computed once in the
extract use case from the detected file list and passed down like the include context; it is part
of the COBOL context digest (D5), so a corpus whose majority flips re-extracts.

`>>IF … >>ELSE … >>END-IF` (82 directive lines in the corpus) is conditional compilation. The free
scanner treats a line whose first token starts with `>>` as a comment line, so both branches are
parsed as ordinary text. Alternatives: evaluating the condition (rejected: needs compiler
variables such as `GCVERSION`), or dropping the `>>ELSE` branch (rejected: silently loses code).

### D3. Program nodes and ids (Infrastructure)

As shipped, the nodes are built in `Graphos.Infrastructure.Extract.Cobol` from the lexical
definitions, and a span starts at the `PROGRAM-ID` line; the rest of this decision holds.

`program_definition` (and the function equivalent) map to kinds `Program` and `Function`; the label
comes from the `program_name` of the `identification_division`, never from the declaration text.
The grammar parses a file as a flat sequence of `program_definition` nodes (`start` is a repeat),
so nesting is rebuilt: a program's span runs from its `IDENTIFICATION DIVISION` to the
`END PROGRAM <name>` that names it (or, with no such marker, to the line before the next program
at the same level), and a program is contained in the innermost other program whose span holds
its first line. Those spans are what D4 and D5 use to attribute sites. Sections and paragraphs are added to the
`fine` type list only. COBOL joins the languages whose node ids are keyed on the full file name
(`idScheme` 4, as C/C++), because `x.cob` and `x.cpy` are a normal pair.

Error tolerance (spec: "A construct the extractor does not read does not hide the rest of the
file") comes from reading line by line: an unknown clause is a line the scanner skips. (With a
grammar it would have been the traversal of `ERROR` nodes plus an INFO line with the count of
files parsed with errors; that requirement moves to `cobol-tree-sitter-grammar`.) Alternative: treating a file with any error as stubbed (rejected: one
unsupported statement would hide every program of the file).

### D4. `COPY` resolution through a COBOL import context (UseCase + Infrastructure)

| Option | Verdict |
|---|---|
| Resolve `COPY` names against the set of COBOL files of the corpus, nearest shared directory first | **Chosen**: no configuration; exact on CobolCraft, where the 62 copybook names are unique |
| Read include paths from the build (`cobc -I`, `Makefile`, `COBCPY`) | Rejected: build files are free-form; the name lookup already gives one answer when names are unique |
| A `resolve:` entry listing copybook directories | Deferred: only useful when rule 3 (tied candidates) occurs; the ambiguous count shows when it is needed |

The `COPY` sites come from the lexical scanner of D1 (name and line, `REPLACING` ignored).
`Imports.hs` gains a resolver
over a `Map` from lower-cased base name to candidate paths, built in the extract use case from the
detected files. The digest of that map is folded into the cache key of COBOL files. This is the
whole file set, not top-level names only: the review of `python-import-resolution` (#343) found
that a digest of top-level names leaves stale edges when a nested file is added.

### D5. `CALL` and `ENTRY` resolution at build time (UseCase)

COBOL has no import that binds a callee, so the import-binding path of `PendingCall` does not
apply. The call sites come from the lexical scanner of D1; extraction records, per site, the node
id of the program whose span holds the line (the file's module node when no program does), the
literal and the kind (`calls` or `references`). `UseCase/CallResolution` gains a pass that indexes the
`Program` nodes of COBOL files by name with their file and their enclosing program, and applies the
scope order of the spec. Functions, methods and classes of other languages are not in the index (a
Python `init` must neither capture `CALL "init"` nor make a COBOL `init` ambiguous), and neither is
a COBOL `FUNCTION-ID`, which `CALL` cannot name. A program that names itself (a recursive program)
resolves to itself before any scope is searched: counted as resolved, no edge.

| Option | Verdict |
|---|---|
| Pending records resolved at build time over all programs | **Chosen**: sees cached files; same stage and statistics as the existing call resolution |
| Resolve during extraction from a corpus-wide program index | Rejected: the index needs every file parsed first, and would make every COBOL file's cache key depend on every program name |
| Emit an `External` node per unresolved literal | Rejected: the 27 runtime and C++ names would become hubs; the existing rule drops unresolved callees and counts them |

The pending record type is extended, not duplicated. Implemented as an optional field rather
than a second constructor: `pcRelation = Nothing` is the import-bound record of today, and
`Just Calls` / `Just References` is a COBOL site resolved by scope. A field keeps every existing
construction and the JSON of cached records valid (an absent `relation` key decodes as `Nothing`),
where a constructor would have changed every pattern match on the type. The cache schema version is
not bumped: old cached records decode unchanged, and every COBOL file's cache key carries
`cobolResolutionVersion` and the COBOL context digest (`cobolAwareFingerprint`), so no extraction
cached before this change is read for a COBOL file.

Watch mode re-extracts every COBOL file of the corpus when any COBOL file changes, is added or is
deleted, and computes the COBOL context (file set, `source_format`, corpus majority) over the files
the last full build saved plus the changed ones, as the full build computes it; the saved context
takes the new file set. The unchanged files' `imports`, `calls` and `references` edges are then
resolved again over the new corpus, so watch gives the edges a full build gives. The extraction is
lexical, with no parser, which is why the whole COBOL corpus is re-read rather than only the files a
change could affect.

### D6. SuperBOL as the default COBOL server (Infrastructure)

| Option | Verdict |
|---|---|
| SuperBOL, `superbol-free lsp` | **Chosen**: GnuCOBOL dialect, free and fixed format, `documentSymbol` and `references` |
| Eclipse Che4z COBOL Language Support | Rejected: a JVM server for IBM Enterprise COBOL in fixed format; CobolCraft would be all diagnostics |
| No default, example `lsp:` entry only | Rejected: every other language Graphos parses has a row in the server map |

`examples/cobol/graphos.lsp.yaml` sets `mode: lsp` for the three extensions and one `lsp:` entry
with `call_hierarchy: off` (the server has none) and an explicit `timeout_seconds`. Task 1.4
found that SuperBOL takes the dialect, the source format and the copybook directories from a
`superbol.toml` at the project root, not from `initializationOptions`, and that it needs
`COB_CONFIG_DIR` pointing at the GnuCOBOL dialect files shipped in the VSIX
(`extension/gnucobol-config`); without them every program is named `_`. So
`examples/cobol/superbol.toml` holds the CobolCraft project file, the CI step copies it into the
corpus checkout and sets `COB_CONFIG_DIR`, and the tutorial does the same.

CI obtains the server from the pinned Open VSX VSIX `OCamlPro.SuperBOL@linux-x64`
`1.1.2026111914` (SHA-256 recorded next to `corpus.lock`), unpacks `extension/_dist/superbol-linux-x64`
and `extension/gnucobol-config`, and puts the binary on `PATH` as `superbol-free`, the name the
server map uses. Alternative: building from source with opam or the project's Nix files (rejected
for the job: an OCaml toolchain build of more than ten minutes). The server is AGPL; Graphos only
starts it as an external process and never ships it.

### D7. One CI job, three runs, an Hspec oracle (Infrastructure, CI)

The `cobolcraft` job mirrors `fixture`: it downloads `build-products`, locates the binary with
`ci:bin`, and compiles nothing. It fetches the corpus with plain `git` by SHA (no third-party
action), then runs:

| Run | Configuration | Check |
|---|---|---|
| tree-sitter | `examples/cobol/graphos.yaml` with `--cluster-algorithm leiden` | oracle spec (`CobolCorpusSpec`) |
| Bunch | `examples/cobol/graphos.yaml`, `--seed 1`, twice | Bunch check |
| LSP | `examples/cobol/graphos.lsp.yaml` | LSP check |

The oracle is an Hspec module beside `ImportEdgesSpec` and `GraphCoverageSpec`, driven by the same
two environment variables, and run from the test executable already in `build-products` with a
`--match` filter. The Bunch and LSP checks live in the same module, with a third variable for each
extra graph. Its ground truth is a line scan (the commands that produced the Context table),
independent of the grammar.

| Option | Verdict |
|---|---|
| Fetch the corpus by pinned SHA in CI | **Chosen**: 268 third-party files stay out of the repository; the SHA makes the run reproducible |
| Copy CobolCraft into `test-corpus/` | Rejected: bulk third-party code in the tree; MIT allows it but every update is a large diff |
| Git submodule | Rejected: every clone and every other CI job would pay for it |
| Shell and `jq` checks in the workflow | Rejected: `extraction-fidelity-harness` keeps oracles in the test suite, where they are compiled and reusable locally |
| Scheduled run only | Rejected: a regression should fail the pull request that causes it |

`cabal test` stays offline: unit and integration specs use `test-corpus/cobol-sample/`, a fixture
written for this change (two free-format programs with a nested callback, two copybooks, one
fixed-format `.cbl`), and the corpus spec is pending without its variables.

### D8. Bunch needs no change (Domain)

`.cob`, `.cbl` and `.cpy` are registered as code files, so they are MDG files. `imports` (COPY),
`calls` (CALL) and `references` (ENTRY) are in the default `clustering.bunch.relations`. 268 files
is below `--bunch-max-files-per-run` (500), so the search is unsplit. The only COBOL-specific
question is whether copybooks should be MDG files; they are, as C headers are. Alternative:
excluding copybooks from the MDG (rejected: shared data layouts are the strongest coupling signal
a COBOL system has).

## Risks / Trade-offs

- **The grammar may not regenerate at ABI 11.** CLI 0.16.9 rejects some newer `grammar.js`
  features. → Task 1.2 runs first. If no revision of the grammar generates, stop and amend the
  specs before any other work. (Happened: no ABI-11 table within two hours; lexical extraction
  chosen, see D1.)
- **Lexical labels can be wrong.** A paragraph header is recognised by its shape, not parsed: a
  lone data name ending a sentence on its own line inside a procedure division would read as a
  paragraph. Only `fine` granularity is affected; the oracle measures do not use labels.
- **The grammar may not parse CobolCraft well enough.** (Happened: gate 1.3 failed for `COPY` and
  `CALL`; the hybrid of D1 was chosen.) It targets COBOL85 as opensource-cobol
  reads it; CobolCraft uses GnuCOBOL 3 (`BINARY-LONG`, level 78, `PROGRAM-POINTER`, `>>IF`). →
  Task 1.3 measures, with the free scanner, the share of the 632 programs, 1,611 `COPY` and 2,536
  resolvable `CALL` sites found in the parse trees. The gate is the spec thresholds (0.99, 0.99,
  0.95). Below them the options are, in order: small grammar additions in the vendored
  `grammar.js`; then the line-scanner fallback of D1 for the three measures with tree-sitter kept
  for structure. Either is a spec or design amendment to be accepted by the person, not a silent
  switch.
- **A 30 MB parser.** Longer `ci:build`, a larger binary, a larger clone. → Measured in 1.2 and
  recorded; `-O1` for that file if memory requires it. The alternative that avoids the cost
  (runtime grammar) loses zero-configuration COBOL.
- **The scanner patch diverges from upstream.** → The change is additive (new entry points, the
  fixed path untouched) and documented in `vendor/README.md` with the upstream revision.
- **Format misdetection.** Fixed sources with letters in the sequence area read as free. → The
  `source_format` override, and the tutorial names it.
- **CI depends on the network and on two third parties.** GitHub may be unreachable, CobolCraft may
  be deleted or rewritten, the SuperBOL VSIX may be withdrawn. → SHA and checksum pinning make a
  change loud instead of silent; the fetch retries three times; see Open Questions for a mirror.
- **The LSP run may be slow or unstable on 268 files.** → Explicit `timeout_seconds` and
  `max_restarts` in the example; the run is a separate step, so the artifact shows which of the
  three runs failed.
- **Name-based call resolution is wrong when two unrelated programs share a name.** → Ambiguous
  names produce no edge and are counted; on the corpus that is 2 of 2,619 sites.

## Migration Plan

Additive. Existing graphs are unchanged; a COBOL repository gains nodes on its next build. The
extraction cache token gains a COBOL grammar entry, which affects only the three new extensions.
No cache schema bump: the pending-record field decodes from old entries (D5), and only COBOL cache
keys carry the COBOL version and context digest.
Rollback is reverting the change; the `cobolcraft` job goes with it.

Verification: `devenv shell -- cabal build all --flag dev` (clean under `-Werror`),
`devenv shell -- cabal test graphos-test` (offline, corpus spec pending), and
`GRAPHOS_FIDELITY_ROOT=<checkout> GRAPHOS_FIDELITY_GRAPH=<graph.json> devenv shell -- cabal test graphos-test --test-options='--match "COBOL corpus"'`
for the oracle; `openspec validate cobol-language-support --strict`.

## Open Questions

- Should `cobolcraft` become a required check in the branch protection of `main`? It is a board
  setting outside the repository; the job is written to be reliable enough for it.
- Should the corpus be mirrored under the owner's account, so a deleted or force-pushed upstream
  cannot break CI? The lock file holds the URL, so a mirror is a one-line change.
- How often is the pinned commit moved forward? CobolCraft's last push was 2026-06-28; a bump is a
  pull request that edits `corpus.lock` and the counts in the spec scenarios.
