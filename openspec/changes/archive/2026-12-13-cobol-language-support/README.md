# cobol-language-support — working notes

Measurements and gate results for `tasks.md` group 1. Corpus: CobolCraft
`e8c420df7a901b51b10c70bc08b56af7310d00f2`, fetched by SHA.

## 1.1 Baseline (main at `origin/main` of 2026-12-12)

`graphos . --no-viz --no-observability` on the corpus root, binary built from this branch before any
COBOL code:

| Measure | Value |
|---|---|
| Code files detected | 3 (`cpp/cobolcraft_util.cpp`, `cpp/cobolcraft_util.h`, `renovate.json`) |
| Doc files | 2 |
| COBOL files in `graph.json` | 0 of 268 |
| Nodes / edges / communities | 77 / 81 / 74 |

Line-scan ground truth (matches design Context):

| Measure | Value | Command (run in the corpus root, `F` = `.cob` and `.cpy` files) |
|---|---|---|
| COBOL files | 268 (206 `.cob`, 62 `.cpy`) | `find . -name '*.cob' -o -name '*.cpy'` |
| `PROGRAM-ID.` lines | 632 (590 distinct names) | `grep -hiE '^\s*PROGRAM-ID\.' $F` |
| `.cob` files declaring a program | 183 (182 without the template `$progid$`) | `grep -liE '^\s*PROGRAM-ID\.' *.cob` |
| `COPY` statements | 1,611 (62 names, 1,044 with `REPLACING`) | `grep -hiE '^\s*COPY\s' $F` |
| Literal `CALL` sites | 2,619 (541 names; 2,536 to corpus programs, 83 to 27 external names) | `grep -hoiE '\bCALL\s+"[^"]+"' $F` |
| `SET … TO ENTRY` | 85 | `grep -hoiE 'TO ENTRY\s+"[^"]+"' $F` |
| Free-format evidence | 268 / 268 files | non-digit, non-space in columns 1–6 within the first 50 non-blank lines |

## 1.2 Grammar regeneration at ABI 11 — failed, decision: lexical now, grammar later

| Item | Value |
|---|---|
| Revision | `yutaro-sakamoto/tree-sitter-cobol` `550020d` (every upstream revision ships ABI 14) |
| Command | `tree-sitter generate` with CLI 0.16.9, `grammar.json` patched for the CLI (one line) |
| Result | still generating at the 2-hour limit (`timeout 7200`, exit 124), 1.1 GB resident, one core; a first try was stopped at 20 minutes |
| `parser.c` | unchanged upstream file: `LANGUAGE_VERSION 14`, 30,660,349 bytes, 7,745 states (5,095 large), 1,215 symbols |

Stop rule applied. The person chose (2026-12-12) to ship lexical extraction in this change and to
move the grammar to the follow-up change `cobol-tree-sitter-grammar` (design D1).

## 1.3 Free-format parse coverage — failed, decision: hybrid

Measured with the upstream ABI-14 `parser.c` (same `grammar.js`, so the same parse table semantics)
compiled by tree-sitter CLI 0.26.13 with the free-format scanner of design D2 as the only scanner,
over the 268 corpus files (`scratchpad/gate13.py`, line-scan ground truth with `*>` comments
stripped):

| Measure | Ground truth | In parse trees | Recall | Gate |
|---|---|---|---|---|
| Programs (`program_name` of `identification_division`) | 631 | 631 | 1.000 | 0.99 met |
| `COPY` (`copy_statement` field `book`) | 1,611 | 553 | 0.343 | 0.99 **failed** |
| `CALL "…"` (`call_statement` field `x`) | 2,619 | 1,872 | 0.715 | 0.95 **failed** |

31 of 268 files parse without an `ERROR` node; 600 error regions cover 9,007 of 30,329 lines. The
first tokens of the error regions:

| Regions | Cause |
|---|---|
| ~250 | `COPY … REPLACING` with pseudo-text (`==X== BY ==Y==`, `REPLACING LEADING ==P== BY ==Q==`) |
| ~69 | `LINKAGE SECTION` of nested programs |
| ~45 | GnuCOBOL usages absent from the COBOL85 grammar: `FLOAT-SHORT`, `FLOAT-LONG`, `BINARY-LONG-LONG`, `BINARY-CHAR UNSIGNED`, `VALUE LENGTH OF` |
| ~35 | template files with `$name$` placeholders, copybooks of bare data items or statements (not valid alone) |

An error region swallows the `COPY` and `CALL` statements inside it, hence the low recall.

**Decision (2026-12-12, by the person, option "Hybrid"):** tree-sitter gives the program nodes and
their spans; `COPY`, `CALL "…"` and `SET … TO ENTRY "…"` sites are read by a lexical scanner over
the same file and attributed to the innermost program whose span holds the line. Design D1, D4, D5
and tasks 5.1, 6.1 are amended. The specs are unchanged: they state behaviour, not the parser.

Consequence for the corpus oracle: it counts `COPY` and `CALL` with the same kind of line scan the
extractor uses, so for those two measures it checks resolution, attribution and edge emission, not
statement detection. Program recall stays an independent check of the grammar.

## 1.4 SuperBOL

| Item | Value |
|---|---|
| Source | Open VSX `OCamlPro.SuperBOL`, target `linux-x64`, version `1.1.2026111914` |
| URL | `https://open-vsx.org/api/OCamlPro/SuperBOL/linux-x64/1.1.2026111914/file/OCamlPro.SuperBOL-1.1.2026111914@linux-x64.vsix` |
| SHA-256 | `714d38a2e8db550d13862bda6db241fd9bf595f7331cfb58f4ee81ec58d72984` (matches the published `.sha256`) |
| Server binary | `extension/_dist/superbol-linux-x64`, standalone ELF; `superbol lsp` starts the server |
| Licence | AGPL; invoked as an external process in CI, never shipped with Graphos |
| Capabilities | `documentSymbol`, `references`, `workspaceSymbol`; no `callHierarchy` |

Two things are required, found by probing (`initialize`, `didOpen`, `documentSymbol`):

1. `COB_CONFIG_DIR` must point at `extension/gnucobol-config` of the VSIX. Without it the server
   finds no `default.conf`, reads every file as fixed format, and names every program `_`
   (`server.cob`: 3 symbols).
2. A `superbol.toml` at the corpus root selects the dialect, the format and the copybook
   directories. Free format is chosen here, not by an `initializationOptions` key:

   ```toml
   [cobol]
   dialect = "gnucobol"
   source-format = "Free"

   [[cobol.copybook]]
   dir = "src/_copybooks/assert"   # one entry per _copybooks directory, as the Makefile's -I list
   ```

With both, `documentSymbol` returns one kind-12 symbol per program named `PROGRAM-ID. <name>`, its
divisions as children, and data items as kind 13:

| File | Symbols | Top level |
|---|---|---|
| `src/server.cob` | 131 | `PROGRAM-ID. Server`, `PROGRAM-ID. Server-SpawnPlayer`, … |
| `src/blocks/torch.cob` | 27 | `PROGRAM-ID. RegisterBlock-Torch` with nested callbacks |
| `src/packets.cob` | 89 | `PROGRAM-ID. Packets-Register`, `PROGRAM-ID. Packets-Count`, … |
| `src/_copybooks/state/DD-CLIENTS.cpy` | 0 | (a copybook alone has no program) |

Consequence for the design: D6's fallback applies. The CI step writes `superbol.toml` into the
corpus checkout and sets `COB_CONFIG_DIR`; the tutorial does the same.

## 9.4 Results on CobolCraft (`e8c420d`)

Local runs on 2026-12-12 with the `--flag dev` build of this branch, outputs written outside the
corpus (an output directory left inside it is read as part of the project).

| Build | Time | Result |
|---|---|---|
| Default extractor, `--cluster-algorithm leiden` | 2 s | 977 nodes, 2,979 edges; `COBOL call sites: 2671 resolved to a program, 2 ambiguous, 31 external` |
| Bunch, seed 1, run 1 and run 2 | 31 s each | MQ 17.3952, modularity 0.1897, intra-edge fraction 0.2158; identical modules in both runs |
| SuperBOL LSP (`superbol-free lsp`, `call_hierarchy: off`) | 145 s | `documentSymbol=True references=True callHierarchy=False`; 4,083 nodes |

Oracle (`CobolCorpusSpec`, all 8 examples pass with `--fail-on=pending`):

| Measure | Truth | Graph | Recall | Precision | Threshold |
|---|---|---|---|---|---|
| COBOL files | 268 | 268 | 1.0000 | 1.0000 | 1.00 / 1.00 |
| Programs | 631 | 631 | 1.0000 | 1.0000 | 0.99 / 0.99 |
| `COPY` file pairs | 526 | 526 | 1.0000 | 1.0000 | 0.99 / 0.99 |
| Call file pairs | 618 | 602 | 0.9741 | 1.0000 | 0.95 / 0.99 |
| LSP symbol coverage | 182 | 182 | 1.0000 | | ≥ 0.95 |

Notes:

- **Call pairs.** The oracle pairs a call with every file that defines the called name; Graphos
  links the nearest definition only, and a name defined twice at the same distance gets no edge
  (the 2 ambiguous sites are the `codegen/templates` registrations). That is the 16-pair gap.
- **Cross-language calls.** 50 of the 83 `CALL` sites that name no COBOL program name the
  `extern "C"` functions of `cpp/cobolcraft_util.cpp` (`SocketRead`, `GzipCompress`, …). The first
  version linked them; after the review of #365 only COBOL `Program` nodes are candidates (the spec
  counts C functions as external), and the default build logs
  `COBOL call sites: 2618 resolved to a program, 2 ambiguous, 84 external`. The oracle measures are
  unchanged (call pairs 602 of 618, precision 1.0000) and Bunch MQ is 18.3808 (local run,
  2026-12-13).
- **Bunch lone-file check.** `debug-subscription.cob` shares its module only with
  `cpp/cobolcraft_util.cpp`; the check now counts every source file of a module, not only COBOL
  files.
- **Binary.** No vendored grammar ships, so the binary does not grow beyond the two Haskell modules.

## 8.5 Gate proof

Scratch draft PR #366 (closed, not merged), branch `scratch/cobol-gate-proof`:

| Commit | Break | `cobolcraft` job |
|---|---|---|
| `minimum` instead of `maximum` in `resolveCopy` (farthest copybook) | none on CobolCraft: every copybook name there is unique, so nearest and farthest coincide | [green](https://github.com/jeremiepas/Graphos/actions/runs/49032252837/job/150821792237) |
| `4ccaf251`: resolve only copybooks in the including file's directory | `COPY pairs truth=526 graph=4 recall=0.0076 (>= 0.99) FAILED` | [red](https://github.com/jeremiepas/Graphos/actions/runs/49033981305/job/150827559253), artifact `graphos-cobolcraft` uploaded |

The first commit shows a limit of the corpus rather than of the gate: nearest-copybook choice is
covered by the unit tests of `CobolSpec`, not by CobolCraft.
