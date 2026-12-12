## ADDED Requirements

### Requirement: Tree-sitter grammar binding for COBOL

The system SHALL provide a tree-sitter language binding for the `cobol` grammar, compiled at ABI
9–11, so that a COBOL file is parsed in default tree-sitter mode. The file extension configuration
SHALL list `.cob`, `.cbl` and `.cpy` as code, and the default extractors SHALL route the three
extensions to grammar `cobol` with language id `cobol`. The `graphos init` template SHALL list the
three extensions with tree-sitter as the active mode and LSP as the commented alternative. Every
tree-sitter entry of the default extractors SHALL still resolve to a linked grammar.

#### Scenario: COBOL file gets a module node
- **WHEN** the pipeline runs on a tree holding `src/server.cob` and no `extractors` section is configured
- **THEN** `graph.json` holds a module node whose `source_file` is `src/server.cob`, and no missing-grammar warning is logged

#### Scenario: Copybook is a code file
- **WHEN** the pipeline runs on a tree holding `src/_copybooks/DD-CLIENTS.cpy`
- **THEN** `graph.json` holds a module node for that file with file type `code`

#### Scenario: Init template lists COBOL
- **WHEN** `graphos init` is run
- **THEN** the generated YAML holds an entry for `.cob` with `mode: tree-sitter`, `grammar: cobol`, `language_id: cobol` and a commented `# mode: lsp` line

### Requirement: COBOL source format

A COBOL file SHALL be parsed in one of two source formats. In `fixed` format, columns 1–6 are the
sequence area, column 7 is the indicator area (`*` or `/` makes the line a comment) and text from
column 73 is ignored. In `free` format, statements start in any column, there is no column limit,
and `*>` starts a comment that runs to the end of the line. `*>` SHALL start a comment in fixed
format too.

The format of a file SHALL be chosen in this order:

1. the `source_format` key of the extractor entry for the file's extension, when it is `fixed` or `free`;
2. a `>>SOURCE FORMAT [IS] FREE` or `>>SOURCE FORMAT [IS] FIXED` directive among the first 50 non-blank lines of the file;
3. `free`, when one of the first 50 non-blank lines of the file has, in columns 1–6, a character that is neither a digit nor a space; `fixed`, when every one of those lines has only digits and spaces in columns 1–6 and at least one of them has a digit there (sequence numbers);
4. the format chosen by rules 2–3 for the majority of the corpus's COBOL files that those rules decide;
5. `fixed`.

`source_format` SHALL accept `auto` (the default), `fixed` and `free`; any other value SHALL be a
configuration validation error that names the extension and the key. The key SHALL be rejected on
an extractor entry whose grammar is not `cobol`.

#### Scenario: Free-format file is detected
- **WHEN** `server.cob` starts with `*> --- Server ---` in column 1 followed by `IDENTIFICATION DIVISION.` and `PROGRAM-ID. Server.` in column 1, and no `source_format` is configured
- **THEN** the file is parsed as free format and holds a `Program` node labelled `Server`

#### Scenario: A long free-format line is not cut at column 72
- **WHEN** a free-format file holds `CALL "Registries-LookupRegistry" USING "minecraft:block" BLOCK-REGISTRY` on a line where the program name starts in column 80
- **THEN** the call is extracted with callee `Registries-LookupRegistry`

#### Scenario: Fixed-format file is detected
- **WHEN** every non-blank line of `legacy.cbl` has digits or spaces in columns 1–6, `000100 IDENTIFICATION DIVISION.` and `000200 PROGRAM-ID. LEGACY.` among them, and one line has `*` in column 7
- **THEN** the file is parsed as fixed format, holds a `Program` node labelled `LEGACY`, and the line with `*` in column 7 produces no node and no edge

#### Scenario: Sequence numbers decide fixed format in a free-format corpus
- **WHEN** `legacy.cbl` has sequence numbers in columns 1–6 of every line and sits in a corpus where rule 3 decides `free` for 12 files
- **THEN** `legacy.cbl` is parsed as fixed format, and its line with `*` in column 7 produces no edge

#### Scenario: An undecided file takes the corpus majority
- **WHEN** a copybook whose lines are all indented by eight spaces sits in a corpus where rules 2–3 decide `free` for 12 files and `fixed` for none
- **THEN** the copybook is parsed as free format

#### Scenario: Configuration overrides detection
- **WHEN** `graphos.yaml` sets `extractors: { ".cbl": { mode: tree-sitter, grammar: cobol, language_id: cobol, source_format: fixed } }` and a `.cbl` file has letters in columns 1–6
- **THEN** the file is parsed as fixed format

#### Scenario: Invalid source format is rejected
- **WHEN** `graphos.yaml` sets `source_format: variable` on the `.cob` extractor entry
- **THEN** configuration validation fails with a message that names `.cob` and `source_format`

### Requirement: COBOL programs become symbol nodes

Tree-sitter extraction of a COBOL file SHALL emit, at `function` granularity, one node per program
and per user-defined function, labelled with the name written after `PROGRAM-ID.` or
`FUNCTION-ID.` in the case the source uses:

| Source | Kind | Contained in |
|---|---|---|
| `PROGRAM-ID. Name.` at the outer level of the file | `Program` | the file's module node |
| `PROGRAM-ID. Name.` nested inside another program | `Program` | the node of the enclosing program |
| `FUNCTION-ID. Name.` | `Function` | the file's module node |

Clauses after the name (`IS RECURSIVE`, `IS COMMON`, `IS INITIAL`, `AS "…"`) SHALL NOT be part of
the label. Each node SHALL carry the line span from its `IDENTIFICATION DIVISION` (or `PROGRAM-ID`
paragraph when the division header is absent) to its `END PROGRAM` / `END FUNCTION`, or to the
line before the next program at the same level when no end marker is written. A file with no
program — a copybook, or a template fragment — SHALL emit its module node only. Data items SHALL
NOT become nodes.

At `fine` granularity the extraction SHALL additionally emit one `Section` node per procedure
division section and one `Paragraph` node per procedure division paragraph, contained in their
program. Node ids of COBOL files SHALL be keyed on the full file name, so `blocks.cob` and
`blocks.cpy` extracted together share no id.

#### Scenario: Several programs in one file
- **WHEN** `torch.cob` declares `PROGRAM-ID. RegisterBlock-Torch.` and, after its procedure division, a nested `PROGRAM-ID. Callback-Destroy.` closed by `END PROGRAM Callback-Destroy.`
- **THEN** the extraction holds a `Program` node `RegisterBlock-Torch` contained in the module node of `torch.cob` and a `Program` node `Callback-Destroy` contained in `RegisterBlock-Torch`

#### Scenario: Program attributes are not part of the name
- **WHEN** a file declares `PROGRAM-ID. CG-BlocksLootTable-Condition IS RECURSIVE.`
- **THEN** the `Program` node is labelled `CG-BlocksLootTable-Condition`

#### Scenario: Copybook has no program
- **WHEN** `DD-CLIENTS.cpy` holds only data description entries
- **THEN** the extraction holds the module node of `DD-CLIENTS.cpy` and no `Program` node

#### Scenario: Paragraphs only at fine granularity
- **WHEN** a program's procedure division holds the paragraph `MAIN-LOOP.` and the file is extracted at `function` and at `fine` granularity
- **THEN** the `fine` extraction holds a `Paragraph` node `MAIN-LOOP` contained in the program, and the `function` extraction holds no node for it

#### Scenario: Same stem, different extension
- **WHEN** `src/blocks.cob` and `src/blocks.cpy` are extracted into one graph
- **THEN** their module nodes have different ids

### Requirement: A COBOL parse error does not hide the rest of the file

When the grammar reports a syntax error inside a COBOL file, the extraction SHALL still emit the
file's module node and every program, `COPY` statement and static `CALL` that the parse tree holds
outside the erroneous region. Such a file SHALL NOT count as stubbed. When at least one COBOL file
of a run has a syntax error, the extract stage SHALL log one INFO line that names the number of
COBOL files parsed with errors and the number of COBOL files parsed.

#### Scenario: Error in one program keeps the others
- **WHEN** a file holds three programs and the second one contains a statement the grammar cannot parse
- **THEN** the extraction holds `Program` nodes for the first and the third program, the file is not counted as stubbed, and an INFO line reports 1 COBOL file parsed with errors

#### Scenario: Clean corpus logs nothing
- **WHEN** every COBOL file of a run parses without a syntax error
- **THEN** no parse-error line is logged
