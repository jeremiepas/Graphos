## ADDED Requirements

### Requirement: Kotlin function declarations are function nodes

Kotlin files are parsed with the Java grammar. Extraction of a `.kt` or `.kts` file SHALL emit a Kotlin function declaration as a `Function` node when it stands at the top level of the file and as a `Method` node when it stands in a class body the grammar reads, whether the function has an expression body (`fun f(): Int = 1`, `fun f() = g()`, a body continued on the next line) or a block body, with or without a return type, parameters or modifiers (`private`, `override`). The node id SHALL have the shape of any other definition of the file (`<dir-hash>_<stem>_Function:<name>`, `<dir-hash>_<stem>_Method:<name>`), and no `Variable` or `Field` node SHALL be emitted for the function or for its return type. The node's signature SHALL stop before the body (`fun f(): Int`), and a call in the body SHALL be a `calls` edge from the function node. An expression body followed by another declaration SHALL NOT absorb that declaration. Every Kotlin file SHALL have its module node, including a file the grammar reads only as an error. Other languages parsed with the Java grammar SHALL be unaffected.

#### Scenario: Member with an expression body
- **WHEN** `App.kt` declares `class App { fun run(): Int = 1  fun block(): Int { return 1 } }` (one member per line)
- **THEN** the extraction has the nodes `…_App_Method:run` and `…_App_Method:block`, both of kind `Method`, and no `Variable` or `Field` node named `Int`

#### Scenario: Top-level functions with either body
- **WHEN** `App.kt` declares, one per line, `fun top(): Int = helper()`, `fun area(w: Int, h: Int) = w * h`, `fun twiceTop(x: Int): Int =` continued by `x * 2`, and `fun helper(): Int {` … `}`
- **THEN** `top`, `area`, `twiceTop` and `helper` are each a `Function` node (`…_App_Function:top`, …), and there is a `calls` edge from `top` to `helper`

#### Scenario: Signature of an expression-bodied function
- **WHEN** a class member is declared `private fun twice(x: Int): Int = x * 2`
- **THEN** the `Method` node `twice` has the signature `private fun twice(x: Int): Int`

#### Scenario: Class the grammar cannot read
- **WHEN** `Svc.kt` declares `class Service(private val repo: Repo) {` with the members `fun total(): Int = repo.count() + 1` and `private fun helper(x: Int): Int = x * 2`
- **THEN** `total` and `helper` are `Function` nodes and no node is labelled `Int`

#### Scenario: File read only as an error
- **WHEN** a Kotlin file's parse has an error node as its root
- **THEN** the extraction still has the file's `Module` node

#### Scenario: Cached Kotlin extractions are re-extracted
- **WHEN** the extraction fingerprint is computed
- **THEN** it contains `kotlinFunctions=1`, so an extraction cached before this change is not reused
