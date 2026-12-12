## ADDED Requirements

### Requirement: COBOL static calls resolve to programs by name

For a COBOL file, a `CALL` statement whose target is a literal (`CALL "Name" …`) SHALL produce a
`calls` edge from the node of the program that holds the statement to the `Program` node of a
COBOL file named by the literal. Only `Program` nodes of COBOL files (`.cob`, `.cbl`, `.cpy`,
compared without case) SHALL be candidates: a function, method or class of another language, and a
COBOL `FUNCTION-ID`, SHALL never be a target and SHALL never make a name ambiguous. A `SET … TO ENTRY "Name"` statement SHALL produce a `references` edge
in the same way. A `CALL` whose target is a data name (`CALL WS-PROGRAM-NAME`) SHALL produce no
edge.

The target SHALL be looked up by name over the built corpus, nearest scope first:

1. a program nested in the calling program, or the program that encloses it, or a program nested in that same enclosing program;
2. a program declared in the same file;
3. the one program of the corpus with that name.

At each step the comparison SHALL be exact first and without case second, and a step that finds
more than one program SHALL end the lookup with no edge: the call is counted as ambiguous. A
literal that names no program of the corpus (a runtime routine such as `CBL_OPEN_FILE`, a C
function, a generated program) SHALL produce no edge and SHALL be counted as external. A program whose
own name the literal names, compared without case (a recursive program calling itself), SHALL
resolve to itself before any scope is searched: no edge is emitted, the call is counted as
resolved, and a program of the same name in another file SHALL NOT be its target. A call from
a statement outside any program (a template fragment) SHALL have the file's module node as its
source. Repeated calls from one program to one target SHALL produce one edge. Resolution SHALL
happen when the graph is built, so it sees programs of files extracted from cache. The build log
SHALL state the number of resolved, ambiguous and external COBOL call sites.

`graphos callers` and `graphos callees` SHALL answer on a `Program` node as they do on any other
definition node.

#### Scenario: Call into another file
- **WHEN** `src/server.cob` declares `PROGRAM-ID. Server.` holding `CALL "Region-Init"`, and `src/region.cob` declares `PROGRAM-ID. Region-Init.`, and no other program is named `Region-Init`
- **THEN** the graph holds a `calls` edge from the node of `Server` to the node of `Region-Init`

#### Scenario: Nested program shadows a same-named program elsewhere
- **WHEN** `torch.cob` and `door.cob` each declare a nested `PROGRAM-ID. Callback-Destroy.`, and the outer program of `torch.cob` holds `SET DESTROY-PTR TO ENTRY "Callback-Destroy"`
- **THEN** the graph holds a `references` edge from the outer program of `torch.cob` to the `Callback-Destroy` node of `torch.cob`, and none to the one of `door.cob`

#### Scenario: Duplicate name with no nearer scope is not guessed
- **WHEN** `a.cob` and `b.cob` each declare a program `Helper` and a program of `c.cob` holds `CALL "Helper"`
- **THEN** no `calls` edge is emitted for the statement and the build log counts 1 ambiguous call site

#### Scenario: Runtime routine is external
- **WHEN** a program holds `CALL "CBL_OPEN_FILE" USING …` and no program of the corpus has that name
- **THEN** no `calls` edge is emitted and the build log counts 1 external call site

#### Scenario: A function of another language is not a candidate
- **WHEN** a COBOL program holds `CALL "init"` and `CALL "Helper"`, the corpus holds a Python function `init` and a Python function `Helper` in `util.py`, and `helper.cob` declares `PROGRAM-ID. Helper.`
- **THEN** the graph holds a `calls` edge to the COBOL `Helper` only, `CALL "init"` is counted as external, and no call site is counted as ambiguous

#### Scenario: Recursive self-call
- **WHEN** `fact.cob` declares `PROGRAM-ID. FACT IS RECURSIVE.` holding `CALL "FACT"`, and `other.cob` also declares `PROGRAM-ID. FACT.`
- **THEN** no `calls` edge is emitted for the statement, none goes to the `FACT` node of `other.cob`, and the build log counts it as resolved

#### Scenario: Dynamic call is ignored
- **WHEN** a program holds `CALL CALLBACK-PTR USING …`
- **THEN** no edge is emitted and the statement is counted in none of the three totals

#### Scenario: Repeated calls are one edge
- **WHEN** a program holds `CALL "Registries-Create"` twelve times
- **THEN** exactly one `calls` edge goes from that program to `Registries-Create`

#### Scenario: Callee extracted from cache
- **WHEN** `region.cob` is unchanged and read from the extraction cache, and `server.cob` is changed to add `CALL "Region-Init"`
- **THEN** the built graph holds the `calls` edge from `Server` to `Region-Init`

#### Scenario: Callers of a program
- **WHEN** `graphos callers Region-Init` is run on a graph where two programs call `Region-Init`
- **THEN** the result lists those two programs
