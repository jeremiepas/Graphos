## Context

See proposal.md for the motivation. On `main`:

- The pipeline builds its extension map from `gcFileExtensions` (`fecCode`, …) and
  `categorizeFilesWithConfig` keeps a file in a category only if `takeExtension f` is listed, so a
  file with no extension never reaches extraction.
- `categorizeFilesWithConfig` already reads each file's first `dcLeadingLines` lines into a
  `FileMeta` for the vendored/generated/minified classification: the shebang is available without a
  second read.
- Dispatch (`partitionByExtractor`, `commandFileGroups`, `extractorForExt`) keys every decision on
  `takeExtension fp`; an extensionless file would map to `""` and stub.
- A second hardcoded list, `UseCase/Detect.hs` `allSupportedExtensions`, is used by `detectFiles`;
  `office-and-xml-extraction` consolidates it, this change only adds the shell extensions to it.
- `function-call-graph` (#303) emits cross-file `calls` edges through imports for languages with a
  grammar; shell plugs into the same resolution once `source` produces import bindings.

## Goals / Non-Goals

**Goals:**
- Shell files and shebang scripts in the graph with functions, `source` imports and internal calls.
- One shebang table, reusable for other interpreters.

**Non-Goals:**
- Fish, PowerShell, Windows batch.
- Resolving `source` paths built from variables other than the script-directory idioms.
- Executable-bit detection (the shebang alone decides, so a non-executable sourced library with a
  shebang is still detected).
- Treating `$PATH` commands that are repository scripts (`./scripts/x.sh` invocations) as edges;
  that is a later "invokes" relation.

## Decisions

### D1. Shebang detection inside detection, as a pure rule (UseCase + Domain)

| Option | Verdict |
|---|---|
| Pure `shebangLanguage :: Text -> Maybe Language` in Domain, applied in `categorizeFilesWithConfig` to the already-read first line of extensionless files | **Chosen**: no extra IO, testable without files |
| Read every extensionless file again in the extract stage | Rejected: second read; detection counts would stay wrong |
| `file`/libmagic | Rejected: external dependency, overkill for one line |

Detection records an *effective extension* for each shebang-detected file (`.sh`, `.py`, `.js`,
`.rb`, `.pl`) in the `Detection` result. Reading extensionless files is limited to those that pass
the ignore rules, and binary content fails the line read harmlessly (`readLeadingLines` already
catches `IOException`).

### D2. Dispatch by effective extension (UseCase)

`partitionByExtractor`, `commandFileGroups` and the cache fingerprint call one helper,
`effectiveExtension detection fp`, which returns the real extension or the recorded shebang one.

| Option | Verdict |
|---|---|
| Effective-extension helper threaded from `Detection` | **Chosen**: one seam, user `extractors` overrides for `.sh` apply to shebang scripts too |
| Rename/copy files to a temporary `.sh` path | Rejected: node ids would carry the wrong path |
| A new `extractors` key syntax for shebangs | Rejected: config surface for no gain |

### D3. Vendor tree-sitter-bash at ABI 11 (Infrastructure)

Same recipe as `vendor/README.md` (cpp, perl): an upstream revision whose `parser.c` reports
`LANGUAGE_VERSION` ≤ 11, with its external scanner. Alternatives: runtime `.so` (#119) — rejected
as a default because shell is ubiquitous; a hand-written line parser — rejected, heredocs and nested
quoting defeat it. `.zsh` uses the bash grammar: zsh-only syntax yields `ERROR` subtrees, which
`Convert.hs` tolerates; functions still parse.

Outcome: the last upstream revision at ABI 11 (`8ece09c`, 2020-05-29) recovered 36 of the 149
functions of nvm's `nvm.sh` (an `elif case … esac` and a `done <<EOF` turned the rest into
`ERROR`), so `parser.c` is regenerated with CLI 0.16.9 from the unmodified `grammar.js` of
`v0.25.1` (`a06c2e4`), its C scanner copied as-is: 135 of 149. Both this grammar and the old one
glue a first-column `\.` onto a previous command with arguments; `Shell.shellParseInput` blanks
that backslash before parsing (vendor/README.md, Shell note), only when a dot, an ASCII letter or
`_` follows (the alias-bypass idiom), so escapes inside multi-line strings are kept.

Review of #355: an extensionless script's node ids are keyed on its name followed by a dot (the
empty extension), so `bin/pyt` (python shebang) and `bin/pyt.py` do not collide (`idScheme=5`);
unresolved-source placeholder ids percent-encode `/` (`a/b.sh` and `ab.sh` stay apart); the shebang
rule skips the values of `env -u/-C/-P/--unset/--chdir`; watch mode does not write shell scripts
through to the cache, since their key needs the corpus file list. The 14 `nvm.sh` functions still
lost (`nvm`, `nvm_version`, …) sit in grammar `ERROR` regions starting at the case pattern
`--only=*' '*)`.

### D4. `source` as an import site, calls through the existing call graph (Infrastructure)

A new `ImportLang` case in `Imports.hs` reads `command` nodes whose name is `source` or `.`, takes
the first argument when it is a `word`/`string` without expansion (or one of the three
script-directory idioms of the spec), and resolves it against the script directory then the
repository root. Calls: a `command` node's name is matched against the file's own
`function_definition` names and the functions of resolved sourced files, reusing the
`function-call-graph` binding table.

| Option | Verdict |
|---|---|
| Calls only to known function names | **Chosen**: no false edges to `grep`, `echo`, … |
| Every command as a `calls` edge to an External node | Rejected: thousands of edges to coreutils, noise for clustering |

## Risks / Trade-offs

- [Large extensionless test trees (nvm: 444 files) inflate the graph] → they are real code; users
  already exclude test trees through `.graphosignore`.
- [A data file with a shebang-like first line (`#!` in a text fixture)] → only listed interpreters
  match; anything else stays undetected.
- [No ABI-11 revision of tree-sitter-bash builds] → regenerate `parser.c` with CLI 0.16.9 as done for
  sql; if that fails the task stops and the change falls back to the runtime-grammar route (#119)
  with a spec amendment.
- [Sourced file defines a function with the same name as one in the caller] → the caller's own
  definition wins (shell semantics at call time are dynamic; the static choice is documented).

## Migration Plan

Additive. The cache fingerprint changes (new extensions and effective-extension dispatch), so the
first run after upgrade re-extracts shell files only. Rollback: revert; no format change.

## Verification

`devenv shell -- cabal build --flag dev` and `devenv shell -- cabal test` (new shebang rule spec,
GrammarsSpec bash case, ImportsSpec shell cases, DetectSpec extensionless fixture). End to end on
nvm-sh/nvm `5e38bc0c`: `nvm.sh`, `install.sh` and `nvm-exec` have module nodes with Function
children, and the `test/fast/**` scripts have `imports` edges to `nvm.sh` (issue #160 acceptance).
