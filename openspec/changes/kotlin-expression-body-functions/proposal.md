## Why

Kotlin is parsed with the Java grammar (no Kotlin grammar is available at the tree-sitter ABI the project uses). A function with an expression body (`fun run(): Int = 1`) is not Java, so it comes out as a `Variable` (top level) or as a `Field`/`Variable` named after its return type (member), or not at all (GH #384). Top-level functions with a block body are `Variable`s too. Those functions get no `calls` edges and are missing from function-granularity views. A file the Java grammar reads only as an error also loses its module node, and with it its `contains` and `imports` edges.

## What Changes

- A Kotlin function SHALL be a `Function` node at the top level of a file and a `Method` node in a class body, whether its body is an expression or a block, with the id shape of any other function of the file (`<dir>_<stem>_Function:<name>`, `…_Method:<name>`).
- Its signature stops before the body (`fun run(): Int`); calls in an expression body are `calls` edges from the function.
- The end of an expression body that is followed by a declaration is a statement end for the parser, so consecutive expression-bodied functions no longer merge into one misparsed expression.
- Every Kotlin file has its module node, even when the parser reads the whole file as an error.
- The extraction fingerprint gains `kotlinFunctions=1`, so cached Kotlin extractions are re-extracted once.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `extraction`: adds a requirement on the node kinds of Kotlin function declarations and on the module node of a Kotlin file (next to "Tree-sitter grammar bindings for Kotlin").

## Impact

- `src/Graphos/Infrastructure/Extract/TreeSitter/` (new `Kotlin` module; `Convert` applies it to `.kt` / `.kts` files), `src/Graphos/Infrastructure/Wiring.hs` (parse input of a Kotlin file), `src/Graphos/UseCase/Extract/Core.hs` (fingerprint).
- Graph output for Kotlin corpora: `Variable`/`Field` nodes of misread functions become `Function`/`Method` nodes, with new `calls` and `contains` edges; files that had no module node get one. Node ids of these functions change accordingly (`Variable:run` → `Function:run`).
- Java and every other language are unchanged.
