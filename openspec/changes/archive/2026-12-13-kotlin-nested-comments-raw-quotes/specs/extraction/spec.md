## ADDED Requirements

### Requirement: Kotlin comments and raw strings do not leak into the parse

When a Kotlin file is parsed with the built-in Java grammar alias, a declaration written inside a block comment, including a nested one (`/* a /* b */ fun f() = 1 */`), or inside a raw string, including one whose content ends with quotes (`"""x""""`), SHALL produce no node and no edge, and the declarations after the comment or string SHALL be extracted as they would be without it. Every line SHALL keep its number and length in the bytes handed to the grammar.

#### Scenario: Nested block comment
- **WHEN** a Kotlin file holds `/* outer /* inner */ fun fake() = 1 */`, then `fun after() = helper()` and `fun helper(): Int { return 1 }` (block body over three lines)
- **THEN** no node is labelled `fake`, `after` and `helper` are `Function` nodes, and the only `calls` edge is from `after` to `helper`

#### Scenario: Raw string ending in a quote
- **WHEN** a Kotlin file holds `fun r() = """x""""`, then `fun after() = helper()` and `fun helper()` with a block body
- **THEN** `r`, `after` and `helper` are `Function` nodes, and the only `calls` edge is from `after` to `helper`

#### Scenario: Cached Kotlin extractions are re-extracted
- **WHEN** the extraction fingerprint is computed
- **THEN** it contains `kotlinFunctions=2`
