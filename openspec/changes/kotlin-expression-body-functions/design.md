## Context

See proposal.md - Why. Kotlin has no tree-sitter grammar at the ABI the project links (`Wiring.getGrammarPtr "kotlin"` returns the Java grammar), so a Kotlin file reaches the Infrastructure layer's tree conversion (`Infrastructure/Extract/TreeSitter/Convert`) as a Java parse riddled with ERROR nodes. Domain and UseCase are untouched apart from the extraction fingerprint (`UseCase/Extract/Core`).

Shapes observed in the Java parse of Kotlin (dumped from the linked grammar):

| Kotlin | Java parse | Emitted before |
|---|---|---|
| member `fun run(): Int = 1` | `field_declaration` type `fun`, ERROR(`run`, params, `:`), declarator `Int = 1` | `Field:Int`, `Variable:Int` |
| member `fun a() = g()` | `field_declaration` type `fun`, declarator `a` with ERROR(params) and value | `Field:a` / nothing |
| member `override fun f(): T = x` | `field_declaration` type `override`, ERROR(`fun`, `f`, params, `:`) | `Field:T` |
| member with block body | `method_declaration` | `Method` (correct) |
| top-level `fun f(…)…` (either body) | `local_variable_declaration_statement` `fun f`, then ERROR(params …), then the body expression | `Variable:f` |
| `fun f(…)` inside a class with a primary constructor | inside an ERROR: `local_variable_declaration` `fun f`, sibling params, `:`/`=`, expression | `Variable:f` |
| `fun a() = w * h` then `fun b(…)` | `w * h fun b(…)` read as one expression | both lost |

## Goals / Non-Goals

**Goals:**
- Function / Method nodes for the shapes above, with name, parameters and body, so ids, signatures and calls follow the existing generic rules.
- No change for Java or any other language.

**Non-Goals:**
- A real Kotlin grammar (vendoring tree-sitter-kotlin at a compatible ABI is a separate, larger change).
- Shapes the Java grammar's error recovery scatters across unrelated nodes: generic functions (`fun <T> f`), extension receivers beyond the simple case, a declaration that follows a one-line block body `{ return 1 }`, a top-level `fun g() = run { helper() }` (the lambda's `}` is misread; the same body in a class member does give its call edge), lambdas' local `val`s.

## Decisions

| Decision | Choice | Alternatives considered |
|---|---|---|
| Where the fix lives | Infrastructure only: `Wiring` applies the parse-input pass and the Kotlin tree pass when a Kotlin file goes through the built-in Java alias; a user-supplied runtime kotlin grammar parses Kotlin itself and gets neither | Post-process the extraction (rename `Variable` nodes) — loses parameters, body and calls; a lexical Kotlin extractor like COBOL's — a second extraction path for one language |
| Representation | Rebuild the declaration as the grammar's own `function_declaration` (top level) / `method_declaration` (class body) with `name`, `parameters`, `body` fields | New node types plus new kind mapping — duplicates the generic naming, signature and call rules |
| Member kind | `Method` in a class body, like the block-bodied sibling the grammar already reads as a `method_declaration`; `Function` at the top level and inside a class the grammar reads as an error (no class node to own a method) | `Function` everywhere — would give a class's two members different kinds by body form |
| Statement ends | Insert `;` only at the end of the last line of an expression-bodied function followed by a declaration or `}` (line numbers and columns unchanged), reading the lines through a lexer that blanks string literals and comments, so nothing inside them counts and no `;` is written into them; a raw string, which Java cannot lex, is handed over as `""` padded to its length | `;` at every statement end before a declaration — measured on a 432-file Kotlin corpus it lost 9 classes and grew `Variable` noise by 70 %; no insertion — consecutive expression-bodied functions merge and are lost |
| Module node | Read an ERROR root of a Kotlin file as `program` | Leave it — 179 of 432 files of the measured corpus had no module node on main, so no `imports` edges |
| Cache | New fingerprint entry `kotlinFunctions=1`, following the convention of `callEdges=` / `declShapes=` (one named entry per output change, so the fingerprint says what changed) | Bump `idScheme` — same cache effect (the fingerprint is one string for every file, so any change to it re-extracts every language once), but the id scheme itself did not change |

## Risks / Trade-offs

- [The `;` insertion misjudges a continued expression] → Only lines whose next code line opens a declaration (keyword, modifier, annotation) or closes a block, and that do not end with an operator, bracket or comma, are touched; the tests pin the untouched cases.
- [More recovered structure surfaces more Java-grammar noise] → Measured on the 432-file corpus: Function+Method 102 → 437, `calls` 102 → 304, Class 68 → 82, Module 253 → 432; `Variable` 3445 → 4113 (lambda locals that now parse as declarations).
- [Node ids of Kotlin functions change] → Expected: they were `Variable:<name>`; the fingerprint bump re-extracts cached files once.

## Verification

- `devenv shell -- cabal build all`
- `devenv shell -- cabal test graphos-test` (full suite); the new examples run with `--match kotlin`.
