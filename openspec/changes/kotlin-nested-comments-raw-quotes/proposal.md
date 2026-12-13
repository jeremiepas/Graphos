## Why

Kotlin files are parsed with the Java grammar after a Kotlin pre-pass (`kotlin-expression-body-functions`, PR #388). Two valid Kotlin inputs still leak into the parse (GH #392):

- a nested block comment `/* outer /* inner */ fun fake() = 1 */`: Kotlin nests comments, Java closes the comment at the first `*/`, so `fake` becomes a phantom `Method`, the next function is lost and a false `calls fake -> helper` edge appears;
- a raw string ending in a quote, `"""x""""` (content `x"`): the pre-pass closed it on the first `"""` and read the last quote as an opening `"…"` string, losing the next function and inventing a call edge.

## What Changes

- The inner delimiters of a nested block comment are blanked in the bytes handed to the Java grammar, so Java closes the comment where Kotlin does.
- A raw string closes on the last three quotes of a run of quotes; the quotes before them are content.
- The extraction fingerprint's `kotlinFunctions` entry goes to `2`, so cached Kotlin extractions are re-extracted once.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `extraction`: adds a requirement that Kotlin comments and raw strings never leak into the parse (next to the Kotlin function requirement of `kotlin-expression-body-functions`, not archived yet, hence an ADDED delta).

## Impact

- `src/Graphos/Infrastructure/Extract/TreeSitter/Kotlin.hs` (the pre-pass lexer), `src/Graphos/UseCase/Extract/Core.hs` (fingerprint).
- Kotlin graphs only; other languages unchanged. Calls inside string templates (`"${helper()}"`) still get no edge, as before.
