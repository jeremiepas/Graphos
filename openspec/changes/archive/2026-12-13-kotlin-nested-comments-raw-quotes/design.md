## Context

See proposal.md - Why. The Kotlin pre-pass (`Infrastructure/Extract/TreeSitter/Kotlin.kotlinLines`) lexes each line into a code view (used to decide where a `;` goes) and the bytes handed to the Java grammar. It already tracked nested comment depth and raw strings, but only in the code view for comments, and with a first-`"""` close for raw strings. Domain and UseCase are untouched apart from the fingerprint (`UseCase/Extract/Core`).

## Goals / Non-Goals

**Goals:** Java sees a comment exactly where Kotlin has one, and a raw string exactly as long as Kotlin's.

**Non-Goals:** calls inside string templates (`"${helper()}"`), which get no edge, as before.

## Decisions

| Decision | Choice | Alternatives considered |
|---|---|---|
| Nested comments | Blank the inner `/*` and `*/` in the grammar bytes (two spaces each); the outermost delimiters stay | Blank the whole comment — loses nothing useful but changes comment nodes' text for no gain; rewrite to `//` comments — changes lengths |
| Raw-string close | On a run of `n ≥ 3` quotes, the last three close the string and the first `n - 3` are content (Kotlin's rule) | Close on the first three — the current bug |
| Cache | `kotlinFunctions=2` | No bump — cached Kotlin extractions would keep the phantom nodes |

## Risks / Trade-offs

- [A quote run inside a raw string's content that is not at its end, e.g. `"""a""""b"""`] → Kotlin itself closes on the first run's last three quotes; the lexer follows the same rule, so the remaining `b"""` reads as code then a new raw string, as in Kotlin.

## Verification

- `devenv shell -- cabal build all`
- `devenv shell -- cabal test graphos-test` (full suite); new examples with `--match kotlin`.
