# haskell-call-graph Specification

## Purpose
Emit `calls` edges for Haskell sources, from each top-level binding to the definitions it calls, so Haskell code bases get the same function-level call graph as the other tree-sitter languages.

## Requirements

### Requirement: Same-file call edges between Haskell functions

For every Haskell function declaration that carries a line range, the extractor SHALL
emit one `calls` edge from that declaration's node to the node of each other function
declared at top level in the same file whose name appears as an identifier in the
declaration's body. The body SHALL be the declaration's lines after its type signature.
At most one edge SHALL be emitted per caller and callee pair, and no edge SHALL go from a
declaration to itself.

#### Scenario: Call inside the same file

- **WHEN** a file declares `helper x = x * 2` and `verdict x = helper x + 42`
- **THEN** the extraction SHALL contain a `calls` edge from the node of `verdict` to the node of `helper`, and none from `helper` to `verdict`

#### Scenario: Repeated calls give one edge

- **WHEN** the body of `run` names `step` on three lines
- **THEN** exactly one `calls` edge SHALL go from `run` to `step`

#### Scenario: Recursion gives no self edge

- **WHEN** the body of `loop` names `loop`
- **THEN** no `calls` edge SHALL go from `loop` to `loop`

### Requirement: What is not a call

A name SHALL NOT produce a `calls` edge when it occurs only in the declaration's type
signature, in a line or block comment, or inside a string or character literal, or when
it names a type, a class, an instance or a data constructor rather than a function.

#### Scenario: Name in a comment or a string

- **WHEN** the body of `report` contains `-- see helper` and `"helper"` and no other occurrence of `helper`
- **THEN** no `calls` edge SHALL go from `report` to `helper`

#### Scenario: Type in the signature

- **WHEN** `size :: Mode -> Int` is followed by `size _ = 3` and `Mode` is a declared type
- **THEN** no `calls` edge SHALL leave `size`

### Requirement: Cross-file calls through imports

When a name in a function body is not declared in the caller's file, it SHALL become a
`calls` edge to the function of that name declared in another file of the corpus only
when the caller's file imports that file's module. An unqualified name SHALL be looked
up in the unqualified imports; a qualified name `A.name` SHALL be looked up only in the
module imported as `A`. When more than one imported module defines the name, or none
of the imported modules of the corpus does, no edge SHALL be emitted. A name declared
in the caller's own file SHALL always resolve to that file.

#### Scenario: Unqualified imported function

- **WHEN** `App.hs` imports `Config` and its function `main` names `loadConfig`, declared in `Config.hs`
- **THEN** the built graph SHALL contain a `calls` edge from `main` to the node of `loadConfig` whose source file is `Config.hs`

#### Scenario: Qualified use through an alias

- **WHEN** `App.hs` has `import qualified Store as S` and `import Cache`, both modules declare `get`, and `main` names `S.get`
- **THEN** the edge from `main` SHALL end on the `get` of `Store.hs`, and none on the `get` of `Cache.hs`

#### Scenario: Ambiguous unqualified name

- **WHEN** `App.hs` imports `Store` and `Cache` without qualification, both declare `get`, and `main` names `get` unqualified
- **THEN** no `calls` edge from `main` to either `get` SHALL be emitted

#### Scenario: Name of a module outside the corpus

- **WHEN** `main` names `when`, imported from `Control.Monad`, which no file of the corpus declares
- **THEN** no `calls` edge SHALL be emitted for `when`

### Requirement: Call edges leave nodes unchanged

Adding call edges SHALL NOT add a node, remove a node, or change any node id, label or
field. Rebuilding a Haskell corpus SHALL give the same node set as before this change.

#### Scenario: Same nodes after the change

- **WHEN** a Haskell corpus is built before and after this change at the same granularity
- **THEN** the two node sets SHALL be identical, and every edge of the earlier graph SHALL still be present
