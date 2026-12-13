## ADDED Requirements

### Requirement: COBOL COPY statements resolve to copybooks of the corpus

A `COPY` statement of a COBOL file SHALL produce an `imports` edge from the module node of the file
that holds it to the module node of the copybook it names. The copybook name is the word or the
quoted literal after `COPY`; a `REPLACING` phrase and an `OF` / `IN` library name SHALL be ignored
for resolution. A `COPY` statement SHALL be read wherever it stands: in any division, inside a
nested program, and inside a copybook.

The candidates for a name SHALL be the corpus files with a COBOL extension (`.cpy`, `.cbl`,
`.cob`, compared without case) whose file name without extension equals the name without case; a
quoted literal that already carries an extension SHALL match the full file name. Resolution SHALL
then be:

1. one candidate: that file;
2. several candidates: the one that shares the longest leading directory path with the including file, when exactly one does;
3. several candidates tied under rule 2: no edge, and the statement is counted as ambiguous;
4. no candidate: no edge, and the statement is counted as unresolved.

Repeated `COPY` statements of one copybook in one file SHALL produce one edge. A file SHALL NOT get
an `imports` edge to itself. The extraction report SHALL state the number of resolved, ambiguous
and unresolved `COPY` statements. Adding, removing or renaming a COBOL file of the corpus SHALL
invalidate the cached extraction of every COBOL file, so an unchanged file does not keep an edge
to a copybook that moved.

In watch mode, a change to a COBOL file (edited, added or deleted) SHALL re-extract every COBOL file
of the corpus: the files the last full build saw that still exist, plus the changed ones. The
source format of each SHALL be chosen as a full build chooses it (rules 1–5 of "COBOL source
format", the majority taken over that whole corpus), and the corpus the next change resolves
against SHALL include the files added by this one. A changed file SHALL be taken under the path
spelling the full build gave it (an absolute path reported by the file watcher for a build run
with a relative input is the same file), so no COBOL file is extracted twice. The `imports`, `calls` and `references` edges of
the COBOL files SHALL then be the ones a full build over the same tree gives.

#### Scenario: Copybook in a library directory
- **WHEN** `src/server.cob` holds `COPY DD-CLIENTS.` and the corpus holds `src/_copybooks/dd/DD-CLIENTS.cpy` and no other file named `DD-CLIENTS`
- **THEN** an `imports` edge goes from the module node of `src/server.cob` to the module node of `src/_copybooks/dd/DD-CLIENTS.cpy`

#### Scenario: REPLACING does not change the target
- **WHEN** a procedure division holds `COPY ASSERT REPLACING COND BY ==ERRNO = 0==, MSG BY =="failed"==.` and the corpus holds `src/_copybooks/assert/ASSERT.cpy`
- **THEN** one `imports` edge goes to the module node of `ASSERT.cpy`

#### Scenario: Name is matched without case
- **WHEN** a file holds `copy dd-clients.` and the corpus holds `DD-CLIENTS.CPY`
- **THEN** the `imports` edge goes to `DD-CLIENTS.CPY`

#### Scenario: Nearest copybook wins
- **WHEN** `tests/region.test.cob` holds `COPY TEST-UNIT.` and the corpus holds `tests/_copybooks/TEST-UNIT.cpy` and `vendor/other/TEST-UNIT.cpy`
- **THEN** the `imports` edge goes to `tests/_copybooks/TEST-UNIT.cpy`

#### Scenario: Tied candidates are not guessed
- **WHEN** `main.cob` at the corpus root holds `COPY COMMON.` and the corpus holds `a/COMMON.cpy` and `b/COMMON.cpy`
- **THEN** no `imports` edge is emitted for the statement and the report counts 1 ambiguous `COPY`

#### Scenario: Copybook outside the corpus
- **WHEN** a file holds `COPY SQLCA.` and no corpus file is named `SQLCA`
- **THEN** no `imports` edge is emitted and the report counts 1 unresolved `COPY`

#### Scenario: Repeated COPY is one edge
- **WHEN** a test file holds `COPY TEST-ASSERT REPLACING …` forty times
- **THEN** exactly one `imports` edge goes from that file to `TEST-ASSERT.cpy`

#### Scenario: Watch mode re-resolves every COBOL file
- **WHEN** a full build of a free-format corpus has `src/a.cob` holding `COPY NEWBOOK.` and `CALL "Helper"` with one `Helper` program in `lib/b.cob`, and watch mode then sees `lib2/c.cob` (a second `Helper`), `copy/NEWBOOK.CPY` and `copy/neutral.cpy` (columns 1–6 blank, `COPY NEWBOOK.` from column 7) added while `src/a.cob` is unchanged
- **THEN** the watch graph holds the `imports` edges from `src/a.cob` and from `copy/neutral.cpy` to `NEWBOOK.CPY`, no `calls` edge from `A` (the call is now ambiguous), and the same COBOL edges as a full build of the new tree

#### Scenario: A new copybook re-resolves unchanged files
- **WHEN** a cached build counted `COPY NEW-ITEM.` of `a.cob` as unresolved, `NEW-ITEM.cpy` is then added, and `a.cob` is unchanged
- **THEN** the next build has an `imports` edge from `a.cob` to `NEW-ITEM.cpy`
