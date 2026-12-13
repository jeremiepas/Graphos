## Why

COBOL files never enter the graph: `.cob`, `.cbl` and `.cpy` are in no extension list, no COBOL
grammar is linked, and the LSP server map has no COBOL entry. On
[meyfa/CobolCraft](https://github.com/meyfa/CobolCraft) at `e8c420d` (a Minecraft server in
free-format GnuCOBOL, MIT) the extension lists let Graphos detect 2 of the 270 code files, the C++
helper and its header (task 1.1 records the measured baseline).
The 206 `.cob` and 62 `.cpy` files hold 631 programs, 1,611 `COPY` statements and 2,619 static
`CALL` statements, none of which become nodes or edges, so no clustering algorithm has anything to
work on. The custom-extractors change (AVI-1766) named COBOL as a language users must plug in
themselves; nobody did, and no example shows how.

Graphos also has no real-repository gate in CI. Every "run the pipeline on project X" check of the
last grammar changes (`tree-sitter-missing-grammars` 6.3, `python-import-resolution`) was run by
hand once and recorded in `tasks.md`; nothing re-runs it. COBOL is a good first case because the
corpus is small (30,329 lines) and its ground truth is lexical: `PROGRAM-ID.`, `COPY` and
`CALL "…"` can be counted from disk without a parser.

## What Changes

- **COBOL extractor.** `.cob`, `.cbl` and `.cpy` are code extensions routed by default to
  grammar `cobol`, served by a built-in line-based extractor. (Amended after gate 1.2: the planned
  vendored `tree-sitter-cobol` does not regenerate at ABI 11; it moves to the follow-up change
  `cobol-tree-sitter-grammar`, design D1.)
- **Fixed and free source format.** COBOL has a fixed format (sequence area, indicator column,
  column 72) and a free one. Graphos reads both: the format is detected per file, with a
  per-extension override. CobolCraft is free format (2,975 lines run past column 72).
- **Programs as nodes.** Each `PROGRAM-ID` becomes a `Program` node (each `FUNCTION-ID` a
  `Function` node), nested programs contained in their parent; a copybook is a module node.
  Sections and paragraphs appear at `fine` granularity.
- **`COPY` resolution.** `COPY NAME` gets an `imports` edge from the including file to the
  copybook of the corpus with that name.
- **`CALL` and `ENTRY` resolution.** `CALL "Name"` gets a `calls` edge from the calling program to
  the program named `Name`; `SET p TO ENTRY "Name"` gets a `references` edge. Resolution is by
  program name over the corpus, nearest scope first. Dynamic calls (`CALL identifier`) get no edge.
- **COBOL language server.** `.cob`, `.cbl` and `.cpy` map to SuperBOL (`superbol-free lsp`) in the
  LSP server map, so `mode: lsp` works for COBOL without a hand-written `lsp:` entry.
- **Executable example.** `examples/cobol/` holds two configurations (tree-sitter with Bunch, and
  LSP) and `docs/tutorials/cobol.md` walks through them on CobolCraft. CI runs the same files.
- **CI gate on CobolCraft.** A new job fetches CobolCraft at a pinned commit, runs the built binary
  three ways (tree-sitter, `--cluster-algorithm bunch`, LSP), and checks the graphs against
  ground truth counted from disk. It reuses the `build` job's products and uploads the graphs.

## Capabilities

### New Capabilities

- `cobol-corpus-validation`: the pinned CobolCraft corpus, the ground-truth oracle for programs,
  `COPY` and `CALL` edges, the Bunch and LSP checks on that corpus, the CI job that runs them, and
  the example configurations they share with the documentation.

### Modified Capabilities

- `extraction`: COBOL grammar binding and default extractors, source-format handling, program,
  function, section and paragraph nodes.
- `import-resolution`: `COPY` statements resolve to copybook files of the corpus.
- `call-graph`: static `CALL` and `ENTRY` targets resolve to program nodes by name.
- `lsp-extraction`: a default language-server mapping for COBOL extensions.

`bunch-clustering` is not modified: Bunch already folds `imports`, `calls` and `references` between
code files, so COBOL needs no rule of its own. Its behaviour on COBOL is checked in
`cobol-corpus-validation`.

## Impact

- Code: `Domain/Cobol.hs` and `Infrastructure/Extract/Cobol.hs` (new), `Infrastructure/Wiring.hs`,
  `Domain/Config/Extraction.hs`, `Domain/Config/Validation.hs`, `Extract/TreeSitter/Grammar.hs`,
  `UseCase/CallResolution.hs`, `UseCase/Extract/Core.hs`, `Domain/Types/Graph.hs`
  (`PendingCall`), `Infrastructure/LSP/ServerMap.hs`, the `graphos init` template. No vendored
  grammar (amended after gate 1.2).
- Tests: `test-corpus/cobol-sample/` (a small fixture written for this change),
  `tests/Graphos/Fidelity/CobolCorpusSpec.hs`.
- CI: one job added to `.github/workflows/haskell.yml`; it needs network access to GitHub for the
  corpus and for a pinned SuperBOL binary. Build time and binary size grow by one large parser.
- Docs: `docs/tutorials/cobol.md`, `docs/reference/supported-file-types.md`, `docs/README.md`,
  `vendor/README.md`, `CHANGELOG.md`.
- Graphs of COBOL repositories gain nodes and edges. The extraction cache fingerprint changes for
  the COBOL extensions only. No existing graph changes.
- Out of scope: data items (`01` levels) as nodes, `COPY … REPLACING` expansion, embedded SQL and
  CICS, resolving a `CALL` to a C or C++ function, IBM-only dialect extensions, building or running
  CobolCraft itself.
