## 1. Pre-pass lexer

- [x] 1.1 Blank the inner delimiters of a nested block comment in the grammar bytes; verify `GrammarsSpec` "a nested block comment hides its declarations from the Java grammar too" passes
- [x] 1.2 Close a raw string on the last three quotes of a run; verify "a raw string ending in quotes closes on the last three of the run" passes

## 2. Cache and docs

- [x] 2.1 Bump `kotlinFunctions` to `2`; verify `CacheSoundnessSpec` "carries the Kotlin function version" passes
- [x] 2.2 CHANGELOG.md Unreleased entry naming GH #392

## 3. Verification

- [x] 3.1 `cabal build all` succeeds and `cabal test graphos-test` passes in the devenv shell
