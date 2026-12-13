# Vendored tree-sitter grammars

Graphos links the Haskell `tree-sitter-0.9` runtime, which accepts only
grammar **ABI versions 9–11** (COBOL alone is read by a second, ABI-14 runtime;
see the COBOL note). Hackage has no `tree-sitter-*` package for the
languages below, and current upstream grammars are generated at ABI 14/15, so
their sources are vendored here at an ABI-11-compatible revision and compiled
into the `graphos` library (`c-sources` / `cxx-sources` in `graphos.cabal`).
FFI symbols are bound in `Graphos.Infrastructure.Extract.TreeSitter.Vendored`.

| Grammar | Upstream | Revision | ABI | License | Notes |
| ------- | -------- | -------- | --- | ------- | ----- |
| `tree-sitter-cpp` | <https://github.com/tree-sitter/tree-sitter-cpp> | `fb8250e` (2020-11-02) | 11 | MIT | upstream `src/` copied as-is |
| `tree-sitter-yaml` | <https://github.com/ikatyang/tree-sitter-yaml> | `v0.3.1` | 11 | MIT | upstream `src/` copied as-is |
| `tree-sitter-sql` | <https://github.com/m-novikov/tree-sitter-sql> | `148b442` (2022-06-19) | 11 | MIT | `parser.c` regenerated from `grammar.js` with tree-sitter CLI **0.16.9** |
| `tree-sitter-c-sharp` | <https://github.com/tree-sitter/tree-sitter-c-sharp> | vendored 2026-10-31 (AVI-1716) | 11 | MIT | revision predates C# 9 records; `record_declaration` is not a node at this ABI |
| `tree-sitter-perl` | <https://github.com/tree-sitter/tree-sitter-perl> | vendored 2026-10-31 (AVI-1716) | 11 | MIT | see the Perl node-type note below |
| `tree-sitter-tsx` | <https://github.com/tree-sitter/tree-sitter-typescript> (`tsx/`, `common/`) | `aa950f5` (2020-01-27) | 11 | MIT | the revision whose `typescript/src/parser.c` is byte-identical to Hackage `tree-sitter-typescript 0.5.0.3`, so `.ts` and `.tsx` share node types; `#include <tree_sitter/parser.h>` in `tsx/src/parser.c` and `common/scanner.h` patched to a relative include of the grammar's own (older) header |
| `tree-sitter-c` | <https://github.com/tree-sitter/tree-sitter-c> | `99151b1` (2020-05-14) | 11 | MIT | last upstream revision at ABI 11; upstream `src/` copied as-is |
| `tree-sitter-scala` | <https://github.com/tree-sitter/tree-sitter-scala> | `211bb72` (2020-07-13) | 11 | MIT | last upstream revision at ABI 11; Scala 2 syntax (no Scala 3 indentation); upstream `src/` copied as-is |
| `tree-sitter-elixir` | <https://github.com/elixir-lang/tree-sitter-elixir> | `549a016` (2026-11-27) | 11 | Apache-2.0 | no upstream revision is below ABI 13: `parser.c` regenerated from `grammar.js` with tree-sitter CLI **0.16.9**, after narrowing the Unicode property classes CLI 0.16.9 rejects (see the Elixir note below); `scanner.c` copied as-is |
| `tree-sitter-bash` | <https://github.com/tree-sitter/tree-sitter-bash> | `v0.25.1` (`a06c2e4`, 2025-12-02) | 11 | MIT | the last ABI-11 upstream revision (`8ece09c`, 2020) parses modern scripts poorly (on nvm's `nvm.sh`, an `elif case … esac` and a `done <<EOF` turn the rest of the file into `ERROR`: 36 of 149 functions): `parser.c` regenerated from the unmodified `grammar.js` (kept next to `src/`) with tree-sitter CLI **0.16.9**; `scanner.c` and its `tree_sitter/array.h` / `alloc.h` copied as-is (see the Shell note below) |
| `tree-sitter-hcl` | <https://github.com/tree-sitter-grammars/tree-sitter-hcl> | `64ad627` (2025-08-20, after `v1.2.0`) | 11 | Apache-2.0 | no upstream revision is below ABI 13 (`v0.1.0-alpha`, 2021, is 13; `v1.2.0` is 15): `parser.c` regenerated with tree-sitter CLI **0.16.9** from `grammar.js` + `make_grammar.js` (kept next to `src/`), after narrowing the two Unicode property classes of `identifier` (see the HCL note below); `scanner.c` copied as-is |
| `tree-sitter-nix` | <https://github.com/nix-community/tree-sitter-nix> | `fa13efe` (2026-12-13, after `v0.3.0`) | 11 | MIT | `parser.c` regenerated with tree-sitter CLI **0.16.9** from the unmodified `grammar.js` (kept next to `src/`); `scanner.c` copied as-is |
| `tree-sitter-lua` | <https://github.com/tree-sitter-grammars/tree-sitter-lua> | `10fe005` (`v0.5.0`, 2026-02-26) | 11 | MIT | `parser.c` regenerated with CLI **0.16.9** after three edits (see the Lua note); `scanner.c` and `tree_sitter/alloc.h` copied as-is |
| `tree-sitter-zig` | <https://github.com/maxxnino/tree-sitter-zig> | `a80a6e9` (2024-10-13) | 11 | MIT | `parser.c` regenerated with CLI **0.16.9** from the unmodified `grammar.js`; no external scanner |
| `tree-sitter-julia` | <https://github.com/tree-sitter/tree-sitter-julia> | `e0f9dcd` (`v0.25.0`, 2025-11-08) | 11 | MIT | `parser.c` (44 MB) regenerated with CLI **0.16.9** after narrowing the identifier start class (see the Julia note); `scanner.c` copied as-is |
| `tree-sitter-swift` | <https://github.com/alex-pinkus/tree-sitter-swift> | `722a65a` (2026-12-12, after `0.7.4`) | 11 | MIT | `parser.c` (22 MB) regenerated with CLI **0.16.9** after narrowing the identifier classes and splitting one rule (see the Swift note); `scanner.c` copied as-is |
| `tree-sitter-dart` | <https://github.com/UserNobody14/tree-sitter-dart> | `0038280` (2026-10-17) | 11 | MIT | `parser.c` regenerated with CLI **0.16.9** from the unmodified `grammar.js`; `scanner.c` copied as-is |
| `tree-sitter-objc` | <https://github.com/tree-sitter-grammars/tree-sitter-objc> over <https://github.com/tree-sitter/tree-sitter-c> | `181a81b` (2025-01-31, after `v3.0.2`) over tree-sitter-c `v0.23.4` | 11 | MIT | `parser.c` (23 MB) regenerated with CLI **0.16.9** from `grammar.js` + `c-grammar.js` (see the Objective-C note); no external scanner |
| `tree-sitter-powershell` | <https://github.com/airbus-cert/tree-sitter-powershell> | `65ea691` (`v0.26.6`, 2026-10-28) | 11 | MIT | `parser.c` regenerated with CLI **0.16.9** after `export default grammar(` → `module.exports = grammar(`; `scanner.c` copied as-is |
| `tree-sitter-cobol` | <https://github.com/yutaro-sakamoto/tree-sitter-cobol> | `550020d` | **14** | MIT | the one grammar not at ABI 11: no upstream revision is below 14, CLI 0.16.9 does not regenerate it in 2 h, and the ABI-14 table cannot be rewritten to ABI 11 (558 production ids, 8-bit at ABI 11); read by the second runtime `tree-sitter-abi14` (see the COBOL note below). `src/` copied as-is except `scanner.c` (free-format entry point, quoted `parser.h` include, end-of-file stop of the sequence-area loop and `eof` tests in its other loops, no read past a keyword's NUL) and the added `free_format.c` |
| `tree-sitter-abi14` | <https://github.com/tree-sitter/tree-sitter> (`lib/`) | `v0.24.7` (`5e8760b`) | 13–14 | MIT | the tree-sitter **runtime**, not a grammar: `lib/include` and `lib/src` (without `wasm/`) copied as-is, compiled only through `cbits/cobol_grammar.c` with every symbol renamed `graphos_ts14_*` (see the COBOL note below) |

`getGrammarPtr "tsx"` and `"javascript"` (`.tsx`, `.js`, `.jsx`, `.mjs`, `.cjs`) use `tree-sitter-tsx`: with the plain TypeScript grammar, JSX parsed to an `ERROR` root and the file had no module node. Hackage `tree-sitter-tsx 0.1.0.0` requires `tree-sitter < 0.3` and does not build here.

`tree-sitter-php` is **not** vendored: it is provided by `tree-sitter-php >= 0.5` on Hackage (ABI 11, `LANGUAGE_VERSION 11` verified in vendor `src/parser.c`).

## PHP node-type note

`tree-sitter-php 0.5.0.2` (vendor `src/parser.c`) exposes imports as
`include_expression`, `require_expression`, `include_once_expression`,
`require_once_expression` — not `include_statement` / `require_statement`.
`Convert.hs` maps the `*_expression` names (plus `namespace_use_declaration` for
`use Foo\Bar;`). The include/require forms are *expressions* nested in an
`expression_statement`, so they are whitelisted in `apiSurfaceTypes` in their
own right — the enclosing statement is implementation detail and is not
emitted at `GranularityFunction`.

## C# node-type note

The file root is `compilation_unit` (not `program` / `source_file`), so it is
listed in `structureTypes` and `moduleTypes`; without it a `.cs` file gets no
module node and its `using` edges have no source. `using System;` is a
`using_directive` whose specifier is unquoted — `Convert.bareSpecifier` reads
it, including the alias form `using A = B.C;` (a `name_equals` child).

## Perl node-type note

Verified by parsing with the vendored `src/parser.c` (AVI-1765) — the names
differ from what the grammar's symbol table suggests:

| Source | Node type |
| ------ | --------- |
| `sub total { 1 }` | `function_definition` (**not** `subroutine`, which is the anonymous `sub { }`) |
| `package Shop::Cart;` | `package_statement` |
| `use Foo;` / `no Foo;` | `use_no_statement` |
| `use constant PI => 3;` | `use_constant_statement` |
| `use parent 'Base';` | `use_parent_statement` |
| `require Foo::Bar;` | `require_statement` |
| `require 'other.pl';` | **does not parse** — yields an `ERROR` node |

Only the bareword `require` form is claimed; the quoted form is unsupported at
this ABI.

## C, C++ and `.h` note

`.c` files use `tree-sitter-c`; `.h` files use `tree-sitter-cpp`, which reads
C declarations too and is the only one of the two that parses the templates,
namespaces and classes of header-only C++ libraries. Both grammars name a
type reference (`struct item *p`) and a definition with the same
`struct_specifier` / `union_specifier` / `enum_specifier` / `class_specifier`
node; only the form with a `body` field becomes a node
(`Convert.normalizeTree`), so a forward declaration is no node either. Node
ids of C/C++ files are keyed on the full file name (`foo.c` / `foo.h` do not
collide, `Core.sourceStem`).

## Scala note

Root `compilation_unit`; `object_definition` (kind `Object`),
`class_definition`, `trait_definition`, `function_definition`,
`import_declaration` (`import a.b.C`, label `a.b.C`), resolved like a Java
import against `.scala` then `.java` files (`Imports.hs`, `LangScala`). The revision predates
Scala 3: its indentation-based bodies and `enum` are not part of this grammar
revision, so such code parses partially (`ERROR` subtrees).

## Elixir note

The grammar (`grammar.js` kept next to `src/`) is upstream `549a016` with
three regular expressions narrowed for CLI 0.16.9, which has no Unicode
property classes: `\p{ID_Start}` → `a-zA-Z\u00C0-\u024F`, `\p{ID_Continue}`
→ `a-zA-Z0-9_\u00C0-\u024F`, and the lower-case class of `identifier`
(`\p{Ll}\p{Lm}\p{Lo}\p{Nl}…`) → `a-z\u00DF-\u00FF`. Identifiers and atoms
outside Latin-1/Latin Extended-A therefore parse as `ERROR`, and the error
recovery can swallow more than the token: in `def b, do: %{clé: 1}` followed
by `def c, do: 2`, the `def b` call is lost (no `Function` node `b`), not only
the `é`.

The root is `source`. Every definition is a `call` whose `target` field is the
macro name, so `Convert.normalizeTree` renames the calls to `defmodule` /
`defprotocol` / `defimpl` (kind `Module`, named after the module alias),
`def` / `defp` / `defmacro` / `defmacrop` / `defguard` / `defguardp` /
`defdelegate` (kind `Function`) and `alias` / `import` / `require` / `use`
(kind `Import`). The `Import` nodes get `imports` edges in `Imports.hs`: a
module name resolves to the `defmodule` node of `lib/<underscored path>.ex`
under the nearest `mix.exs`, else to `external:<module>`.

## Shell note

Serves `.sh`, `.bash`, `.zsh` and the extensionless scripts detected by a
shell shebang (`Graphos.Domain.Shebang`). Root `program`;
`function_definition` (both `f() { … }` and `function f { … }`, field `name`,
kind `Function`); a `command` has a `name` field (`command_name`) and
`argument` fields. `source` / `.` commands are read in
`Extract/TreeSitter/Shell.hs` and resolved in `Imports.hs` (`LangShell`).
zsh-only syntax parses to `ERROR` subtrees. The regenerated parser still
leaves some constructs of very large scripts as `ERROR` (on `nvm.sh`, 135 of
149 functions are recovered).

The grammar glues a line that starts with a backslash in the first column
(`\. ../nvm.sh`, the alias-bypass idiom) onto the previous command when that
command has arguments, losing the `source`; `Shell.shellParseInput` replaces
that backslash by a space before parsing (same length, so every offset is
kept), only when a dot, an ASCII letter or `_` follows, so `\"`, `` \` `` or
`\$` at the start of a line inside a string are left alone. Among the
functions still lost on `nvm.sh` are `nvm` and `nvm_version`; the first
`ERROR` starts at the case pattern `--only=*' '*)`.

The vendored `src/tree_sitter/parser.h` is the one CLI 0.16.9 writes,
byte-identical to the other grammars'.

## HCL note

Serves `.tf`, `.tfvars` and `.hcl` (`getGrammarPtr "hcl"`). Upstream's
`grammar.js` is a one-line call of `make_grammar.js` (shared with its
`terraform` dialect, which differs only by name); the vendored
`make_grammar.js` is upstream `64ad627` with the `identifier` token narrowed
for CLI 0.16.9, which has no Unicode property classes:
`\p{ID_Start}` → `[a-zA-Z\u00C0-\u024F]`, `\p{ID_Continue}` →
`[a-zA-Z0-9_\u00C0-\u024F]` (the Elixir narrowing). An identifier outside
Latin-1 / Latin Extended-A therefore parses as `ERROR`, and the error recovery
glues the broken block onto the next one (`locals { 名前 = "x" }` then
`resource "aws_vpc" "b" {}` is one `block` whose header is `locals`, an
`ERROR`, `"x"`, an `ERROR` ending in `resource`, `"aws_vpc"`, `"b"`).
`Terraform.repairBlock` keeps the trailing block in that shape and drops any
other block with an error in its header; the module node counts the `ERROR`
nodes (`extra.hcl_parse_errors`). Terraform names are ASCII in practice. The generated grammar is named `hcl` (`tree_sitter_hcl`).

The root is `config_file` → `body` → `attribute` / `block`. A `block` is a
type `identifier`, labels (`string_lit` or `identifier`), `block_start`, an
optional `body` and `block_end`; there are no fields, so
`Extract/TreeSitter/Terraform.hs` reads the children positionally and
`Convert.tsNodesToExtraction` hands every `config_file` tree to it. In an
expression the hidden `_expr_term` is flattened, so `aws_vpc.this.id` is a
`variable_expr` followed by sibling `get_attr` nodes (then `index` /
`splat`). `scanner.c` (quoted templates, heredocs, template directives)
includes only `tree_sitter/parser.h`; it calls `lexer->eof`, which the
runtime of the Haskell `tree-sitter-0.9` package provides. The vendored
`src/tree_sitter/parser.h` is the one CLI 0.16.9 writes, byte-identical to the
other grammars'.

On terraform-aws-modules/terraform-aws-vpc `b3abd6df` the extraction finds
every top-level block a line scan finds (92 `resource`, 27 `data`, 293
`variable`, 1,298 `output`, 47 `module`, 13 `provider`, 19 other blocks).

## Nix, Lua, Zig, Julia, Swift, Dart, Objective-C and PowerShell notes

These eight (remaining-language-grammars, #158) are the current upstream
grammars regenerated at ABI 11; for every one of them the last upstream
revision committed at ABI 11 is either missing (Zig, Swift, Objective-C,
PowerShell) or years older and measurably worse (Julia `6a0863f`, 2020:
272 `ERROR` nodes on Julia's `base/abstractarray.jl` against 1). Their
definitions are mapped to node kinds by
`Graphos.Infrastructure.Extract.TreeSitter.Reshape` (one rule set per
grammar name). The edits CLI 0.16.9 needed, all in the vendored `grammar.js`:

- **Lua**: `export default grammar(` → `module.exports = grammar(` (and
  `"type": "module"` dropped from the generation copy of `package.json`,
  not vendored); `\p{Control}` → `\x00-\x1f\x7f` in `identifier`; the
  supertypes `statement`, `expression`, `declaration` and `variable` renamed
  `_statement` … (CLI 0.16.9 requires a supertype to be hidden; newer CLIs
  hide supertypes implicitly, so the tree has the same shape).
- **Julia**: the identifier start class
  `[_\p{XID_Start}<math symbols>&&[^0-9#*]]` → `[_a-zA-Z\u00C0-\u024F\u0370-\u03FF<math symbols>]`
  (no Unicode classes, no class intersection in CLI 0.16.9): identifiers
  must start with a Latin or Greek letter, `_`, or one of the math symbols
  upstream lists.
- **Swift**: `tree_sitter_version_supports_emoji()` → `false`;
  `[^a-z\P{XID_Start}]` → `[A-Z\u00C0-\u024F]` and
  `[^a-z\P{XID_Continue}]` → `[A-Z0-9_\u00C0-\u024F]`; the element of
  `enum_type_parameters` moved into a hidden rule `_enum_type_parameter`.
  The last edit keeps the tree identical (verified on upstream test files)
  but brings the production count from 257 to 255: ABI 11 stores a
  production id in 8 bits, and as written `REDUCE(…, .production_id = 256)`
  wrapped to 0 (`gcc -Woverflow`), dropping that production's fields.
- **Objective-C**: `require('tree-sitter-c/grammar')` → `require('./c-grammar.js')`,
  `c-grammar.js` being tree-sitter-c `v0.23.4`'s `grammar.js`; in both
  files `\p{XID_Start}` → `[a-zA-Z\u00C0-\u024F]` and `\p{XID_Continue}`
  → `[a-zA-Z0-9_\u00C0-\u024F]` (the `/u` flag dropped), and the supertypes
  `expression`, `statement`, `type_specifier` and `specifier_qualifier`
  renamed with a leading `_`. tree-sitter-c's license is
  `LICENSE.tree-sitter-c` next to `c-grammar.js`. `.m` and `.mm` are both
  read with it; the C++ of an `.mm` file parses to `ERROR` subtrees, and a
  `.m` file recognised as MATLAB or Mercury gets its module node only.
- **PowerShell**: `export default grammar(` → `module.exports = grammar(`.
- **Nix, Zig, Dart**: none.

Not chosen: `tree-sitter-grammars/tree-sitter-zig` (readable node names, but
after hiding its supertypes CLI 0.16.9 reports an unresolved
`container_field` / `_type_expression` conflict). The maxxnino grammar names
its nodes after the Zig spec (`Decl`, `FnProto`, `VarDecl`,
`ContainerDecl`), which the reshaping rules read.

Generated sizes and cost with `gcc -O2`: Julia 44 MB (4.3 s, 461 MB peak
resident memory), Objective-C 23 MB (1.9 s, 234 MB), Swift 22 MB (2.9 s,
328 MB), the others under 8 MB (under 1.3 s, 190 MB).

## COBOL note

`tree-sitter-cobol` is generated at ABI 14 and stays there
(cobol-tree-sitter-grammar, `openspec/changes/cobol-tree-sitter-grammar/README.md`
has the measurements). Rewriting its `parser.c` into the ABI-11 layout fails on
the parse actions: an ABI-11 reduce action holds an 8-bit production id, the
table uses ids 0–557, and 341 of its field maps conflict pairwise, so no
renumbering fits 255 ids. CLI 0.16.9 would hit the same limit.

So the grammar is read by a second tree-sitter runtime, `tree-sitter-abi14`
(v0.24.7). `cbits/cobol_grammar.c` compiles that runtime as one unity build
(`lib/src/lib.c`) after `cbits/ts_abi14_prefix.h`, which renames each of its
252 global symbols `graphos_ts14_*`, so it links beside the ABI 9–11 runtime of
the Haskell `tree-sitter` package. The same file exposes
`graphos_cobol_parse`, which returns the tree as a flat pre-order array;
`Graphos.Infrastructure.Extract.TreeSitter.CobolGrammar` turns it into the
usual `TSNodeInfo` tree. No tree-sitter value crosses between the runtimes.

- `cbits/cobol_grammar.c` includes the ABI-14 `api.h` by relative path before
  the runtime sources, so their `#include "tree_sitter/api.h"` hits the include
  guard instead of the ABI-11 header of the Haskell package (an `#error`
  guards it). `vendor/tree-sitter-abi14/lib/src` is in `include-dirs` for the
  runtime's `unicode/*.h`.
- After updating the runtime, run `scripts/gen-ts-abi14-prefix.sh`;
  `scripts/check-ts-abi14-symbols.sh` (a CI step) checks that `nm` of
  `cobol_grammar.o` defines no global symbol outside `graphos_ts14_*` /
  `graphos_cobol_*` and references no `ts_*` symbol. Compiling the file
  outside cabal needs `-Ivendor/tree-sitter-abi14/lib/include` (never on the
  package's include path: `cbits/runtime_grammar.c` must see the ABI-11
  `api.h`).
- `graphos_cobol_parse` returns every visible node, the named ones, or only
  those the extractor reads (`GRAPHOS_COBOL_EXTRACTOR_NODES`, what Graphos
  uses).
- `free_format.c` copies the generated `TSLanguage` and points
  `external_scanner.scan` at the free-format entry point of `scanner.c` (no
  sequence area, indicator column or right margin; `*>` comments, `>>`
  directive lines skipped), so both source formats share one parse table.
- `parser.c` is 30.7 MB and carries `#pragma GCC optimize ("O0")`: it
  compiles in about 4 s at 0.45 GB peak.
- The start rule has no `function_definition` (upstream `//todo`), so
  `FUNCTION-ID` stays lexical. `PROGRAM-ID. X IS RECURSIVE.` parses with the
  name `X` inside an `ERROR` node and `RECURSIVE` as a second `program_name`:
  the extractor takes the first `program_name` of the
  `identification_division`.

## Kotlin note

No `tree-sitter-kotlin` package exists at ABI 9–11. `getGrammarPtr "kotlin"` is
an intentional alias for `tree-sitter-java` (see `Wiring.hs:335`) and is
documented as Java-alias-only.

Every vendored grammar ships a byte-identical `src/tree_sitter/parser.h` (the one CLI 0.16.9 writes), so a single
`include-dirs` entry serves all grammars (tsx excepted, see its row).

## Upgrading

Do not drop in a newer `parser.c` without checking its first lines:
`#define LANGUAGE_VERSION` must be `<= 11` (COBOL excepted, see its note), or `ts_parser_set_language` will
reject the grammar at runtime and every file of that language becomes a stub.
Also check that no `.production_id =` in the generated `parser.c` exceeds
255 (ABI 11 keeps it in 8 bits; `gcc -Woverflow` warns when one does, and
the production silently loses its fields): split a rule into a hidden helper
rule to bring the count down, as for Swift.

To regenerate a grammar at ABI 11:

```sh
curl -sL https://github.com/tree-sitter/tree-sitter/releases/download/0.16.9/tree-sitter-linux-x64.gz \
  | gunzip > tree-sitter && chmod +x tree-sitter
./tree-sitter generate   # inside the grammar checkout; writes src/parser.c
```

CLI 0.16.9 predates named precedences (`precedences:`) and reserved words, so
newer `grammar.js` files (for example DerekStride/tree-sitter-sql) do not
generate with it.
