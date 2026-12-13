## Context

`cobol-language-support` (gate 1.2, its `README.md` §1.2) measured the obstacle: upstream
`yutaro-sakamoto/tree-sitter-cobol` `550020d` ships an ABI-14 `parser.c` of 30.7 MB (7,745
states, 5,095 of them large, 1,215 symbols); tree-sitter CLI 0.16.9, the last that emits ABI 11,
was still generating after two hours at 1.1 GB. Graphos's Haskell `tree-sitter` package embeds the
ABI 9–11 runtime. Gate 1.3 of the same change measured the grammar on CobolCraft with an
ABI-14 build and a free-format scanner: program recall 1.000, `COPY` 0.343, `CALL` 0.715, which is
why sites stay lexical. The scanner patch (`scanner.c` with free entry points, `free_format.c`
copying the `TSLanguage` and swapping `external_scanner.scan`) is kept in `scanner/` of this change.

## Goals / Non-Goals

**Goals:** a linked COBOL grammar in both source formats; programs and labels from the tree; the
parse-error count and log line; the CobolCraft oracle unchanged.

**Non-Goals:** reading `COPY`, `CALL` or `ENTRY` from the tree; patching the grammar for
GnuCOBOL; upgrading the embedded tree-sitter runtime for every language.

## Decisions

### D1. Obtain the ABI-11 table: three routes, in order, each gated

| Route | Gate | Verdict |
|---|---|---|
| Rewrite the ABI-14 `parser.c` into the ABI-11 `TSLanguage` layout: drop the fields ABI 12–14 added (`primary_state_ids`, the reserved-word and supertype tables if present, the ABI-13 `alias_map` / production-id count), keep the parse, lex and small-parse tables | Every file of `test-corpus/cobol-sample` and of CobolCraft gives the same tree (S-expression) as the ABI-14 build under the python binding | **First**: hours, not days, and fully checkable |
| Regenerate with CLI 0.16.9 with no time limit on a large machine | `LANGUAGE_VERSION 11` and the same check as above | Second: may not terminate; no engineering risk otherwise |
| Link a second tree-sitter runtime of ABI 14, its symbols prefixed (`objcopy --prefix-symbols` or a `#define` prefix header), used only for COBOL through its own FFI | The two runtimes coexist in one binary; the full test suite passes | Last: two runtimes to maintain |

Rejected: a runtime `.so` grammar by default (needs a per-user build; `runtime-tree-sitter-grammar`
stays available), and upgrading the embedded runtime for all languages (out of scope; every
vendored grammar would need re-validation).

### D2. Keep the sites lexical

The hybrid of `cobol-language-support` D1: the tree gives definitions, the scanner gives sites and
`END PROGRAM` spans. Alternative: sites from the tree (rejected: gate 1.3 recall 0.343 / 0.715).

### D3. Labels from the tree, lexical fallback per file

A file whose tree has no `procedure_division` outside error regions but whose lexical reader finds
labels keeps the lexical labels, so `fine` never gets worse than today. Alternative: tree only
(rejected: a regression on the files gate 1.3 found with errors).

**Amended in task 2.2 (measured).** Per file is not enough: on CobolCraft the procedure division
of 266 of 268 files parses, but `COPY … REPLACING ==…==` turns the rest of it into an error region,
so the trees hold 91 of the 463 labels the lexical reader finds. The fallback is applied per line
instead: a lexical label is kept on every line the tree did not parse as part of a procedure
division (inside an error region, or outside every `procedure_division` read outside error
regions), next to the tree's labels. The per-file case is the special case with no such division.
Result on CobolCraft: 463 labels, none of the lexical ones lost. Programs fall back per file: the
lexical programs when the tree's program names (in order) differ from the lexical reader's, so
program node ids stay those of the lexical extractor (review of #390).

One behaviour change at `fine`: in fixed format the lexical reader takes a header only in area A
(columns 8–11); the grammar accepts a `section_header` / `paragraph_header` wherever it parses one,
so a header written in area B that the grammar reads is now a node.

## Risks / Trade-offs

- **The rewritten table may be subtly wrong.** → The tree-equality gate over 273 files, and the
  oracle in CI.
- **A 30 MB parser in the build.** Longer compile, larger binary. → Measured in task 1; compile
  `parser.c` at `-O1` through per-file `cc-options` if peak memory nears the runner's 7 GB.
- **All three routes fail.** → Stop and keep the lexical extractor; close this change with the
  measurements.

## Migration Plan

None: the configuration does not change, and the cache key of COBOL files changes with the
extractor version so cached lexical extractions are rebuilt once.

## Open Questions

None that change the specs.
