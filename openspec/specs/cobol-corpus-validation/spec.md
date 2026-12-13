# cobol-corpus-validation Specification

## Purpose
Prove COBOL support on a real repository at every change: CI fetches CobolCraft at a pinned commit,
builds its graph with tree-sitter, with Bunch clustering and through the COBOL language server, and
compares the results with ground truth counted from the files on disk. The configurations it runs
are the ones the documentation shows.

## Requirements

### Requirement: Pinned reference corpus

The repository SHALL record the reference corpus in `examples/cobol/corpus.lock`: the repository
URL `https://github.com/meyfa/CobolCraft` and one full commit SHA. Every check of this capability
SHALL run on a checkout of exactly that commit, fetched by SHA. The corpus SHALL NOT be copied into
the Graphos repository. A checkout whose `HEAD` differs from the recorded SHA SHALL fail the check
before any graph is built.

#### Scenario: Corpus is fetched at the recorded commit
- **WHEN** `corpus.lock` records `e8c420df7a901b51b10c70bc08b56af7310d00f2` and the corpus step runs
- **THEN** the working copy's `HEAD` is that commit and it holds 206 `.cob` and 62 `.cpy` files

#### Scenario: Wrong commit stops the check
- **WHEN** the corpus directory is at another commit than the recorded one
- **THEN** the check fails with a message that names both SHAs, and no graph is built

### Requirement: Ground-truth oracle for COBOL extraction

`tests/Graphos/Fidelity/CobolCorpusSpec.hs` SHALL read the COBOL files of a corpus from disk,
count the ground truth with a line scan of its own, independent of the extractor, and compare it
with a `graph.json` built from the same corpus:

| Measure | Ground truth (line scan) | Graph | Threshold |
|---|---|---|---|
| COBOL files | files ending in `.cob`, `.cbl`, `.cpy` | module nodes of those files with at least one structural node or no program on disk | all present, none stubbed |
| Programs | `(file, name)` of each `PROGRAM-ID.` line whose name is a COBOL word (letters, digits, `-`, `_`; a template placeholder such as `$progid$` is not a program) | `(file, label)` of each `Program` node | recall ≥ 0.99, precision ≥ 0.99 |
| `COPY` pairs | `(file, copybook file)` for each `COPY` name that names one corpus file | `imports` edges between COBOL files | recall ≥ 0.99, precision ≥ 0.99 |
| Call pairs | `(file, file of the program)` for each `CALL "Name"` whose name is declared once in the corpus, self pairs dropped | `calls` edges between `Program` nodes, folded to file pairs, self pairs dropped | recall ≥ 0.95, precision ≥ 0.99 |

The spec SHALL print each ground-truth count, graph count, precision and recall, and list the
missing and extra items of a measure that fails. It SHALL take the corpus and the graph from
`GRAPHOS_FIDELITY_ROOT` and `GRAPHOS_FIDELITY_GRAPH` and SHALL be pending, not failed, when they
are unset, so `cabal test` stays offline.

#### Scenario: Reference corpus passes
- **WHEN** the spec runs on CobolCraft at the pinned commit and the graph built from it by tree-sitter
- **THEN** it reports 268 COBOL files and 631 ground-truth programs, every measure meets its threshold, and the spec passes

#### Scenario: Lost programs fail the gate
- **WHEN** the graph holds `Program` nodes for 600 of 631 ground-truth programs
- **THEN** the spec reports recall 0.951 for programs, lists the 31 missing `(file, name)` pairs, and fails

#### Scenario: An edge to the wrong copybook fails the gate
- **WHEN** 30 of 1,000 `imports` edges between COBOL files have no ground-truth `COPY` pair
- **THEN** the spec reports precision 0.97 for `COPY` pairs, lists the 30 extra pairs, and fails

#### Scenario: A stubbed COBOL file fails the gate
- **WHEN** one `.cob` file that declares a program has only a stub node in the graph
- **THEN** the spec names the file and fails

#### Scenario: No corpus, no failure
- **WHEN** `cabal test` runs with neither environment variable set
- **THEN** the spec is reported pending with a message that names the two variables

### Requirement: Bunch check on the reference corpus

The validation SHALL build the reference corpus with `--cluster-algorithm bunch` and a fixed seed
and SHALL check that:

- the report names `bunch` as the clustering algorithm that ran, with no fallback to another one;
- every COBOL file that has at least one `imports`, `calls` or `references` edge to another COBOL file is in a community that holds at least one other file;
- the modularization quality in the report is greater than 0;
- a second build with the same seed assigns every file to the same community.

#### Scenario: COBOL files cluster by dependency
- **WHEN** the reference corpus is built with `--cluster-algorithm bunch --seed 1`
- **THEN** the report names `bunch`, a modularization quality above 0, and no connected COBOL file is alone in its community

#### Scenario: Same seed, same modules
- **WHEN** the corpus is built twice with `--cluster-algorithm bunch --seed 1`
- **THEN** the two graphs give every file the same community id

#### Scenario: Fallback is a failure
- **WHEN** the report names `leiden` for a build that asked for `bunch`
- **THEN** the check fails with a message that quotes the report line

### Requirement: LSP example check on the reference corpus

The validation SHALL build the reference corpus with the LSP example configuration and a SuperBOL
binary of a pinned version whose checksum is verified before use, and SHALL check that:

- the connect-time capability line is logged with `documentSymbol` supported;
- at least 0.95 of the `.cob` files that declare a program on disk have, in the graph, one node or more besides their file node;
- no file carries an extraction error whose source is `lsp`.

A language server that cannot be obtained, fails its checksum or does not start SHALL fail the
check; the check SHALL NOT be skipped.

#### Scenario: Server extracts symbols
- **WHEN** the corpus is built with `examples/cobol/graphos.lsp.yaml` and the pinned server
- **THEN** the capability line shows `documentSymbol`, at least 173 of the 182 `.cob` files that declare a program have a symbol node, and no file has an `lsp` extraction error

#### Scenario: Checksum mismatch
- **WHEN** the downloaded server archive does not match the recorded checksum
- **THEN** the check fails before the server is run

#### Scenario: Server dies during the build
- **WHEN** the server exits and the restarts allowed by the example configuration are used up
- **THEN** the files not extracted carry an `lsp` extraction error and the check fails

### Requirement: Example configurations are shared with the documentation

`examples/cobol/` SHALL hold `graphos.yaml` (tree-sitter extraction of the COBOL extensions with
`clustering.algorithm: bunch`) and `graphos.lsp.yaml` (LSP extraction of the COBOL extensions with
the session options the server needs). The validation SHALL run with these two files and no other
COBOL configuration. `docs/tutorials/cobol.md` SHALL show how to fetch the corpus at the recorded
commit and how to run each configuration, SHALL be linked from `docs/README.md`, and every
`examples/cobol/` file it names SHALL exist. Both configurations SHALL load without a validation
error.

#### Scenario: Examples load
- **WHEN** the test suite loads `examples/cobol/graphos.yaml` and `examples/cobol/graphos.lsp.yaml`
- **THEN** both pass configuration validation, the first selects `bunch`, and the second sets `mode: lsp` for `.cob`, `.cbl` and `.cpy`

#### Scenario: Tutorial names real files
- **WHEN** the documentation link check runs
- **THEN** every `examples/cobol/…` path written in `docs/tutorials/cobol.md` exists, and `docs/README.md` links the tutorial

### Requirement: CI job on the reference corpus

`.github/workflows/haskell.yml` SHALL have a job `cobolcraft` that runs after `build` on the same
events as the `fixture` job. The job SHALL use the binary and the test executable of the `build`
job's products and SHALL NOT compile Graphos. It SHALL fetch the corpus as recorded in
`corpus.lock`, run the three builds (tree-sitter, Bunch, LSP), run the oracle and the Bunch and LSP
checks, and fail when any of them fails. It SHALL write the measured counts, precision and recall
to the job summary and SHALL upload the three `graph.json` files and reports as the artifact
`graphos-cobolcraft`, also when a check fails. Every remote action it uses SHALL be pinned to a
commit SHA and the workflow SHALL keep `contents: read` as its only permission.

#### Scenario: Green run
- **WHEN** a pull request passes `build` and COBOL support meets every threshold
- **THEN** the `cobolcraft` job succeeds, its summary shows the four measures of the oracle, and the artifact `graphos-cobolcraft` holds three graphs

#### Scenario: Regression is caught on the pull request
- **WHEN** a change makes `COPY` resolution lose 5 % of its pairs
- **THEN** the `cobolcraft` job fails on that pull request, and the artifact is still uploaded

#### Scenario: Pinning policy holds
- **WHEN** `scripts/check-workflow-pinning.sh` runs on the workflow with the new job
- **THEN** it reports no unpinned action and no missing `permissions` block
