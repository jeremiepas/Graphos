## ADDED Requirements

### Requirement: Compiled COBOL grammar

The system SHALL link a tree-sitter language for the `cobol` grammar that the embedded runtime
accepts (ABI 9–11, or a separately linked runtime that cannot clash with the embedded one), in a
fixed-format and a free-format variant sharing one parse table. An extractor entry whose grammar
is `cobol` SHALL parse the file with the variant of the source format chosen for it, and
`cobol` SHALL no longer be listed among the built-in extractor grammars.

#### Scenario: Free-format file parses without an error root
- **WHEN** the free-format fixture `test-corpus/cobol-sample/util.cob` is parsed with the free variant
- **THEN** the root of the tree is not an `ERROR` node and it holds two `program_definition` nodes

#### Scenario: Fixed-format file parses without an error root
- **WHEN** `test-corpus/cobol-sample/legacy.cbl` is parsed with the fixed variant
- **THEN** the root of the tree is not an `ERROR` node

### Requirement: COBOL definitions from the parse tree

COBOL `Program` and `Function` nodes, and at `fine` granularity `Section` and `Paragraph` nodes,
SHALL come from the parse tree; `COPY`, `CALL "…"` and `SET … TO ENTRY "…"` sites SHALL stay
lexical. On the pinned CobolCraft corpus, the `cobolcraft` CI oracle SHALL pass with the same
thresholds as before this change.

#### Scenario: Oracle unchanged on CobolCraft
- **WHEN** the `cobolcraft` CI job runs on the pinned commit with the grammar linked
- **THEN** programs, `COPY` pairs and call pairs meet their thresholds and the Bunch and LSP checks pass

#### Scenario: Paragraph inside an error region
- **WHEN** a paragraph header lies inside a region the grammar cannot parse
- **THEN** the program that holds it still has its node, and the paragraph may be missing at `fine` granularity

### Requirement: COBOL parse errors are reported

The module node of a COBOL file SHALL carry the number of parse-error regions of its tree
(`extra.cobol_parse_errors`). When at least one COBOL file of a run has a parse error, the extract
stage SHALL log one INFO line naming the number of COBOL files parsed with errors and the number
of COBOL files parsed.

#### Scenario: One file with an error
- **WHEN** a run extracts ten COBOL files and one holds a statement the grammar cannot parse
- **THEN** that file's module node carries `cobol_parse_errors` ≥ 1, it is not counted as stubbed, and one INFO line reports 1 of 10 COBOL files parsed with errors

#### Scenario: Clean run logs nothing
- **WHEN** every COBOL file of a run parses without an error region
- **THEN** no COBOL parse-error line is logged
