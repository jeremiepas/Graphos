## 1. Kotlin tree pass

- [x] 1.1 Rebuild member functions read as `field_declaration` into `method_declaration` (name, parameters, body); verify `GrammarsSpec` "a member with an expression body is a Method …" passes
- [x] 1.2 Rebuild top-level functions read as a `local_variable_declaration_statement` plus ERROR into `function_declaration`, and functions inside an ERROR class body; verify "a top-level function is a Function …" and "functions of a class the Java grammar cannot read …" pass
- [x] 1.3 Read an ERROR root of a Kotlin file as `program`; verify "a file the Java grammar reads only as an error still has its module node" passes
- [x] 1.4 Apply the pass in the conversion for `.kt` / `.kts` paths only; verify the existing Java and Kotlin import examples still pass (`--match Java --match Kotlin`)

## 2. Parse input

- [x] 2.1 End an expression body followed by a declaration with `;` before parsing a Kotlin file, keeping line numbers; verify "the end of an expression body before a declaration is a statement end …" passes

## 3. Cache and docs

- [x] 3.1 Add `kotlinFunctions=1` to the extraction fingerprint; verify `CacheSoundnessSpec` "carries the Kotlin function version …" passes
- [x] 3.2 CHANGELOG.md Unreleased entry naming GH #384

## 4. Verification

- [x] 4.1 `cabal build all` succeeds and `cabal test graphos-test` passes in the devenv shell
- [x] 4.2 Reproduction: `graphos` on a directory holding the issue's `fun run(): Int = 1` emits a `Method:run` / `Function:run` node, no `Variable:run`
