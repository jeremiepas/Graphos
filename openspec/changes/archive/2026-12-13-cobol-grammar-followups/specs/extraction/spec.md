## ADDED Requirements

### Requirement: A COBOL parse past its time limit ends and releases its memory

A COBOL parse with the compiled grammar SHALL end when it reaches its time limit or is cancelled,
release every buffer the parser allocated for it, and leave the file to the lexical reading, so the
file still has its module node and the program nodes the lexical reader finds. A cancelled parse
SHALL NOT be counted as a file parsed with errors.

#### Scenario: Cancelled parse falls back to the lexical reading
- **WHEN** the parse of a COBOL file is cancelled before it starts
- **THEN** no tree is returned, the extraction of the file holds its module node and its programs, and its module node carries no `cobol_parse_errors`

#### Scenario: A hanging scanner fails its test
- **WHEN** a scanner regression input is parsed in a child process with a wall-clock limit
- **THEN** a parse that does not finish within the limit is reported as a failed example and the rest of the suite still runs
