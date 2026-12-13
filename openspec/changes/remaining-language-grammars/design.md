## Context

See proposal.md for the motivation. The embedded runtime (Haskell `tree-sitter-0.9.0.3`) accepts
grammar ABI 9–11 only. Hackage has no `tree-sitter-*` package for any of the eight languages (the
cabal index lists c-sharp, go, haskell, java, json, ocaml, php, python, ql, ruby, rust, tsx and
typescript only), so each grammar is vendored under `vendor/` like cpp, c, scala, elixir, bash and
hcl. Every current upstream repository commits its `parser.c` at ABI 13–15; the last ABI-11
revisions that exist (Lua 2020, Julia 2020, Dart 2021, Nix 2019 at ABI 9) are years behind.

Conversion (`Convert.hs`) is a whitelist walk keyed on node types: a node type in the API-surface
table is emitted, its kind comes from `tsTypeToKind`, its name from a `name` field (or the first
identifier child), and function-boundary types make bodies opaque at function granularity. The
Elixir grammar already needed a reshaping pass (`normalizeTree`) because its definitions are all
`call` nodes.

## Goals / Non-Goals

**Goals:**
- Each of `.nix`, `.lua`, `.zig`, `.jl`, `.swift`, `.dart`, `.m`, `.mm`, `.ps1` (and `.psm1`)
  resolves to a linked grammar producing definitions, with imports where the specifier is a
  literal (spec: one requirement per grammar).
- No extension left as an undeclared stub.

**Non-Goals:**
- Repository-aware import resolution for these languages (Lua `package.path`, Julia `LOAD_PATH`,
  Swift modules, Dart `package:` roots, Zig build packages). A relative path resolves to the file;
  everything else is `external:<specifier>`. Objective-C is the exception, since it reuses the C
  include resolver as is.
- Call edges beyond what the shared call walker already finds.
- Upgrading the embedded runtime to ABI 14/15 (it would unlock upstream `parser.c` files as is, but
  it is a separate, risky dependency change).

## Decisions

### D1. Regenerate the current upstream grammar at ABI 11 (all eight)

For each language the newest upstream `grammar.js` was run through tree-sitter CLI **0.16.9**
(the newest CLI that writes ABI 11). All eight generate, some after mechanical edits that keep the
grammar's language: CLI 0.16.9 has no Unicode property classes, rejects visible supertypes and does
not read ES-module grammars.

| Language | Upstream @ revision | Edits for CLI 0.16.9 | `parser.c` |
| --- | --- | --- | --- |
| Nix | nix-community/tree-sitter-nix `fa13efe` | none | 0.6 MB |
| Lua | tree-sitter-grammars/tree-sitter-lua `10fe005` | `export default` → `module.exports`; `\p{Control}` → `\x00-\x1f\x7f`; supertypes `statement`/`expression`/`declaration`/`variable` hidden by an `_` prefix (the tree shape is unchanged: newer CLIs hide supertypes implicitly) | 0.3 MB |
| Zig | maxxnino/tree-sitter-zig `a80a6e9` | none | 4.9 MB |
| Julia | tree-sitter/tree-sitter-julia `e0f9dcd` | identifier start class `[_\p{XID_Start}…&&[^0-9#*]]` → `[_a-zA-Z\u00C0-\u024F\u0370-\u03FF…]` (Latin, Greek and the math symbols upstream lists) | 44 MB |
| Swift | alex-pinkus/tree-sitter-swift `722a65a` | emoji identifiers off; `[^a-z\P{XID_Start}]` → `[A-Z\u00C0-\u024F]`, `[^a-z\P{XID_Continue}]` → `[A-Z0-9_\u00C0-\u024F]`; the element of `enum_type_parameters` moved to a hidden rule `_enum_type_parameter` (same tree), because as written the grammar needs 257 production ids and ABI 11 stores a production id in 8 bits (`gcc -Woverflow`: id 256 wrapped to 0, losing that production's fields) | 22 MB |
| Dart | UserNobody14/tree-sitter-dart `0038280` | none | 7.1 MB |
| Objective-C | tree-sitter-grammars/tree-sitter-objc `181a81b` + tree-sitter-c `v0.23.4` | `require('tree-sitter-c/grammar')` → vendored `c-grammar.js`; identifier `\p{XID_*}` narrowed as for Elixir; supertypes `expression`/`statement`/`type_specifier`/`specifier_qualifier` hidden | 23 MB |
| PowerShell | airbus-cert/tree-sitter-powershell `65ea691` | `export default` → `module.exports` | 4.6 MB |

Rejected alternatives, per language:

- **Last ABI-11 upstream revision, copied as is** (the C and Scala route). Measured on real files
  with the same runtime: Julia `6a0863f` (2020) leaves 272 `ERROR` nodes on Julia's own
  `base/abstractarray.jl` where the regenerated current grammar leaves 1, and 76 against 0 on
  `base/dict.jl`. Lua (`Azganoth` `dd457f5`, 2020) and Dart (`7d7fa53`, 2021) exist at ABI 11 too,
  but the current grammars generate without a semantic edit, so the older ones buy nothing. Swift,
  Zig, Objective-C and PowerShell have no ABI-11 revision at all.
- **tree-sitter-grammars/tree-sitter-zig** (the newer Zig grammar with readable node names): after
  hiding its supertypes CLI 0.16.9 reports an unresolved conflict between `container_field` and
  `_type_expression`; resolving it would mean editing the grammar's precedences. maxxnino's grammar
  generates unmodified and parses `std/array_list.zig` with 1 `ERROR` and `Build/Step/Run.zig` with
  none. Its node names (`Decl`, `FnProto`, `VarDecl`) are handled in the reshaping pass (D2).
- **Runtime `.so` grammars (#119)** as the default for these languages: every user would have to
  build eight shared libraries; a compiled-in grammar is the established route.
- **Keeping any of them a declared stub**: not needed, every one generates and links.

Measured cost with `gcc -O2`: the largest, Julia's 44 MB
`parser.c`, compiles in 4.3 s at 461 MB peak resident memory; Objective-C 1.9 s / 234 MB; Swift
2.9 s / 328 MB; the others under 1.3 s / 190 MB. The objects add 17 MB to the library. No global
symbol of the new scanners collides with an existing one (`nm -g` over all vendored scanners).

### D2. A per-grammar reshaping pass, keyed on the grammar name

`Reshape.reshapeFor grammar` runs after the parse and before both the conversion and the import
resolution (`Wiring.parseWithConfiguredGrammar`), and maps each grammar's definitions onto a small
set of synthetic node types (`def_function`, `def_struct`, `def_import`, …) that the `Convert`
tables list once, with their kinds and boundaries. A definition gets a leading `name`-field child
holding the defined name (the Elixir technique); an import gets a leading `string` child holding
the specifier, so the existing quoted-specifier path builds its label and `imports` edge.

Alternatives rejected:

- **Extending `normalizeTree` in `Convert`**: it sees only the tree, not the grammar, and these
  grammars share root types with others (`source_file` is Go, Rust, Zig, Julia and Swift;
  `translation_unit` is C, C++ and Objective-C; `program` is TypeScript, Dart and PowerShell).
  Guessing the language from node shapes is fragile; the grammar name is known at the call site.
- **Adding each grammar's own node types to the `Convert` tables**: names clash across grammars
  (`function_definition` is anonymous in Lua and named in Python; `struct_declaration` is a C#
  struct but an Objective-C property type; `class_declaration` covers Swift structs and enums), and
  several names are reached through paths the shared identifier lookup does not follow (a Julia
  signature's callee, a Zig `FnProto` field, a Dart signature whose body is a sibling).
- **Keying on the file extension** (`SourceFile`): a user mapping `.psd1` to `powershell` in
  `extractors` would get the grammar without its rules.

### D3. Objective-C through the C family

`.m` and `.mm` join `cFamilyExtensions`: `#import` / `#include` are `preproc_include` nodes in the
Objective-C grammar (it extends tree-sitter-c), so `importLangForGrammar "objc" = LangC` reuses the
C include resolver, the C declaration shapes and the include-scoped call resolution unchanged, and
node ids are keyed on the full file name so `Greeter.h` / `Greeter.m` never collide. `.mm` uses the
same grammar: an Objective-C++ file is mostly Objective-C; its C++ constructs parse to `ERROR`
subtrees (alternative: the cpp grammar, which loses every `@interface` / `@implementation`).

`.m` is also MATLAB and Mercury. A cheap content sniff (no Objective-C marker, first significant
line `function`, `classdef`, `%` or `:- module`) sends such a file to file level (its module node
only) instead of producing spurious symbols; a full MATLAB grammar is out of scope, and the
`extractors` override stays available (rejected: dropping `.m` from the defaults, which would lose
every Objective-C implementation file).

### D4. Declared stubs

The "declared stub" is the existing `fileLevelExtensions` mechanism (`.xml`): one file node, never
counted as a stub, no warning. The new requirement makes the invariant explicit and tested: every
default code extension has a resolving extractor or is file-level. After this change the only
file-level code extension is `.xml`.

### D5. Cache

The extraction fingerprint gains `moreGrammars=<grammar>-<rev>,…;reshape=N` (`reshape=2` since the
review fixes of #391), so cached stubs of
these files are not reused; a later change to a reshaping rule bumps `reshape`. `.m` / `.mm` also
get the C include-context key through `cFamilyExtensions`.

## Risks / Trade-offs

- [44 MB Julia `parser.c` in the repository] → measured compile cost is small (D1); the file is
  generated and never edited, and `vendor/README.md` records how to regenerate it.
- [Narrowed identifier classes: Julia, Swift and Objective-C identifiers outside Latin-1 / Latin
  Extended-A (Julia also Greek) parse as `ERROR`] → documented per grammar in `vendor/README.md`;
  error recovery keeps the rest of the file, the same trade-off Elixir and HCL already carry.
- [maxDepth 256 of the tree reader] → deeply nested Zig / PowerShell expressions are cut at depth
  256; definitions sit far above that depth.
- [Imports resolve only relative paths] → recorded as a non-goal; package imports are
  `external:<specifier>` nodes, visible and countable.
- [Merge conflicts with the COBOL grammar branch] → only `graphos.cabal`, `Vendored.hs`,
  `Wiring.getGrammarPtr` and `vendor/README.md` are shared, each by appending lines.

## Migration Plan

None: a rebuild re-extracts these files (new fingerprint) and replaces their stub nodes by module
nodes and symbols. A configuration that routed one of these extensions to `lsp` or a runtime
grammar keeps that route.
