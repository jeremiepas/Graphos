# COBOL: a graph of CobolCraft

This tutorial builds the graph of a real COBOL code base,
[meyfa/CobolCraft](https://github.com/meyfa/CobolCraft) (a Minecraft server
written in GnuCOBOL, MIT), three ways: with the default extractor, with Bunch
clustering, and through the SuperBOL language server. CI runs the same three builds on
every pull request (the `cobolcraft` job) with the files of
[`examples/cobol/`](../../examples/cobol/).

You need a built `graphos` (see [Getting started](getting-started.md)) and,
for the last part, `curl`, `unzip` and `sha256sum`.

## 1. Fetch the corpus

The commit is pinned in [`examples/cobol/corpus.lock`](../../examples/cobol/corpus.lock),
so your graph matches the one CI checks:

```sh
scripts/fetch-cobol-corpus.sh ~/cobolcraft
```

The script fetches that commit by SHA and stops if the checkout is anywhere
else. The corpus has 268 COBOL files (206 `.cob`, 62 `.cpy` copybooks) and 631
programs.

## 2. The default extractor

`.cob`, `.cbl` and `.cpy` are read by Graphos's built-in COBOL extractor with no
configuration (in the configuration it is the `tree-sitter` mode with grammar
`cobol`).
Graphos reads `./graphos.yaml`, so copy the example to the corpus root:

```sh
cp examples/cobol/graphos.yaml ~/cobolcraft/graphos.yaml
cd ~/cobolcraft
graphos . --cluster-algorithm leiden --no-viz
```

What the graph holds:

| COBOL | Graph |
|---|---|
| a file | a `Module` node |
| `PROGRAM-ID. Name.` | a `Program` node, contained in its file or in the program it is nested in |
| `FUNCTION-ID. Name.` | a `Function` node |
| `COPY NAME.` | an `imports` edge to the copybook named `NAME` (`.cpy`, `.cbl` or `.cob`, without case) |
| `CALL "Name"` | a `calls` edge to the program named `Name` |
| `SET p TO ENTRY "Name"` | a `references` edge to the program named `Name` |
| sections and paragraphs | `Section` / `Paragraph` nodes, at `--granularity fine` only |

The build log states how much was resolved:

```text
  COBOL call sites: 2618 resolved to a program, 2 ambiguous, 84 external
```

- **resolved**: the literal names one COBOL program, found nearest first. A
  program nested in the caller, its enclosing program or a sibling wins over
  one in the same file, and that wins over one elsewhere in the corpus. A
  recursive program that calls its own name counts as resolved, with no edge.
  Only `PROGRAM-ID`s are targets: a function of another language never is, so
  CobolCraft's `CALL "SocketRead"` to the C++ function of
  `cpp/cobolcraft_util.cpp` counts as external (50 sites).
- **ambiguous**: the nearest scope that knows the name holds two programs of
  that name. No edge is guessed.
- **external**: no COBOL program of the corpus has the name: GnuCOBOL runtime
  routines such as `CBL_OPEN_FILE`, C and C++ functions.

A `CALL` whose target is a data name (`CALL CALLBACK-PTR`) is dynamic and gets
no edge. A `COPY` that names no corpus file, or names two files equally near,
is counted on the module node (`cobol_copies`) and gets no edge.

### Source format

COBOL comes in fixed format (sequence numbers in columns 1–6, an indicator in
column 7, text ignored past column 72) and free format. Graphos chooses per file:

1. `source_format: fixed` or `free` on the extractor entry, when set;
2. a `>>SOURCE FORMAT [IS] FREE|FIXED` directive in the first 50 non-blank lines;
3. free if one of those lines has a non-digit, non-space character in
   columns 1–6; fixed if they hold only digits and spaces there, with at least
   one digit;
4. otherwise, the format most of the other files have;
5. otherwise, fixed.

CobolCraft is free format (`cobc -free`). A fixed-format file read as free, or the
reverse, loses its programs; pin it in `graphos.yaml`:

```yaml
extractors:
  ".cbl":
    mode: tree-sitter
    grammar: cobol
    language_id: cobol
    source_format: fixed
```

The extractor parses each file with a tree-sitter grammar,
[tree-sitter-cobol](https://github.com/yutaro-sakamoto/tree-sitter-cobol), in
the fixed- or free-format variant chosen for the file. At `--granularity fine`,
the `NAME SECTION.` and `NAME.` headers of the procedure division come from the
parse tree. Program names are in effect read from the lines: the tree's are
used only when they are the same names, in the same order, so a program keeps
its node id whatever the grammar makes of it. The sites are still read line by
line:
`COPY`, `CALL "…"`, `ENTRY "…"` and `END PROGRAM` (which gives each program
its extent and nesting), skipping comments, string literals and `>>` directive
lines, as is `FUNCTION-ID`, which the grammar does not parse yet. So
`COPY … REPLACING ==…==` pseudo-text and GnuCOBOL clauses
(`BINARY-LONG-LONG`, `FLOAT-SHORT`), which the grammar cannot parse, never hide
a `COPY` or a call.

Where the grammar fails, the line reader takes over: when the tree names a
file's programs differently from its lines, the file keeps the programs read
from its lines, and a section or paragraph header on a line inside an error
region (or outside any procedure division the grammar parsed) is read from the
line. In fixed format a header the grammar parses is a node even when it
starts in area B (column 12 or later); the line reader alone wants area A. The build log counts the files with parse errors:

```text
  COBOL parse errors: 237 of 268 COBOL files parsed with errors
```

and each file's `Module` node carries the number of error regions of its tree
in `cobol_parse_errors`. On CobolCraft most files have one: copybook
`REPLACING` pseudo-text, GnuCOBOL usages and copybooks that are not complete
programs.

## 3. Bunch clustering

The example config already asks for Bunch, with a fixed seed:

```yaml
clustering:
  algorithm: bunch
  seed: 1
```

```sh
graphos . --no-viz
grep 'Partition quality' graphos-out/GRAPH_REPORT.md
```

```text
Partition quality (bunch, scored over imports, calls, references, extends, implements): MQ = 17.3952, …
```

Bunch groups files by their `COPY`, `CALL` and `ENTRY` edges. Copybooks are
files like any other, so a shared data layout pulls its users together. The
same seed gives the same modules on every run.

## 4. The SuperBOL language server

[SuperBOL](https://get-superbol.com) (OCamlPro, AGPL) is the language server
Graphos maps to `.cob`, `.cbl` and `.cpy` (`superbol-free lsp`). Fetch the
version pinned in [`examples/cobol/superbol.lock`](../../examples/cobol/superbol.lock):

```sh
eval "export $(scripts/fetch-superbol.sh ~/superbol | tail -n 1)"   # sets COB_CONFIG_DIR
export PATH="$HOME/superbol/bin:$PATH"
```

SuperBOL needs two things, or it reads every file as fixed format and names
every program `_`:

- `COB_CONFIG_DIR`, pointing at the GnuCOBOL dialect files shipped with it
  (the script prints it);
- a `superbol.toml` at the project root, with the dialect, the source format and
  the copybook directories. [`examples/cobol/superbol.toml`](../../examples/cobol/superbol.toml)
  is the one for CobolCraft: one `[[cobol.copybook]]` entry per directory its
  `Makefile` passes to `cobc -I`.

```sh
cp examples/cobol/graphos.lsp.yaml ~/cobolcraft/graphos.yaml
cp examples/cobol/superbol.toml ~/cobolcraft/superbol.toml
cd ~/cobolcraft
graphos . --no-viz -o ~/cobolcraft-lsp
```

The output goes outside the corpus: Graphos skips its default `graphos-out/`,
but would read another output directory left inside the tree as part of the
project. The log shows the connection:

```text
[lsp] Server capabilities: documentSymbol=True references=True callHierarchy=False workspaceSymbol=True
```

Each program comes back as a symbol named `PROGRAM-ID. <name>`. SuperBOL has
no call hierarchy, so the example sets `call_hierarchy: "off"`. On CobolCraft
the build takes about two and a half minutes, and every one of the 182 `.cob`
files that declare a program gets a symbol.

## What CI checks

The `cobolcraft` job runs these three builds and compares them with counts
taken from the files (`tests/Graphos/Fidelity/CobolCorpusSpec.hs`):

| Measure | Threshold |
|---|---|
| every COBOL file in the graph, none that declares a program left as a stub | all |
| programs (`PROGRAM-ID` lines) | recall and precision ≥ 0.99 |
| `COPY` file pairs | recall and precision ≥ 0.99 |
| `CALL` file pairs | recall ≥ 0.95, precision ≥ 0.99 |
| Bunch | ran (no fallback), MQ > 0, no connected file alone, same modules for the same seed |
| LSP | `documentSymbol` supported, ≥ 95 % of the `.cob` files with a program have a symbol, no `lsp` extraction error |

To run the same check locally after the three builds:

```sh
GRAPHOS_FIDELITY_ROOT=~/cobolcraft \
GRAPHOS_FIDELITY_GRAPH=~/cobolcraft/graphos-out/graph.json \
devenv shell -- cabal test graphos-test --test-options='--match "COBOL corpus oracle"'
```
