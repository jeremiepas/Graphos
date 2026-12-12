## Context

See proposal.md for the motivation. **Prerequisite:** `tree-sitter-missing-grammars` must be
applied first — it links the C grammar and routes `.h` to C++; without it `cmd-*.c` files are bare
nodes and nothing here applies to C.

On `main`, `Convert.hs` decides what becomes a node from a whitelist of node types. Module-level
constants are already emitted for TS/JS (`lexical_declaration`/`variable_declaration`, transparent,
their `variable_declarator`s emitted, kind `Variable`), Go (`var_declaration` → `Variable`,
`const_declaration` → `Constant`) and Rust (`const_item`, `static_item` → `Constant`). The C/C++
node type `declaration` is not whitelisted, so a top-level `const struct cmd_entry x = { … };` is
dropped; `function_definition`, `struct_specifier` and `preproc_include` are kept. Nodes may already
carry an `extra` object (exported flag, doc body for documents).

## Goals / Non-Goals

**Goals:**
- C/C++ table entries as symbols; a shared shape vocabulary on module-level constants of the five
  language families with a grammar and module-level constants.

**Non-Goals:**
- Detecting symbol families inside Graphos (a consumer groups nodes; the spec scenario shows the
  query).
- Python module-level assignments (no node today; a separate decision about noise).
- Field values of initialisers (`.name = "attach-session"`), expression evaluation.
- Java/C#/Kotlin static fields (they are `Field` nodes of classes, not module-level).

## Decisions

### D1. Emit C/C++ `declaration` only with an `init_declarator` (Infrastructure, `Convert.hs`)

> **As implemented (after `tree-sitter-missing-grammars`, #351).** `declaration` was never
> whitelisted, so the walker already looks through it. `normalizeTree` renames each
> `init_declarator` of a `declaration` that stands at file scope to a synthetic
> `c_constant_declarator` / `c_variable_declarator` (whitelisted, kind `Constant` / `Variable`), next
> to #351's renaming of body-less specifiers. "File scope" is the `translation_unit` and the bodies it
> reaches through preprocessor conditionals (include guards), `namespace_definition`,
> `linkage_specification` (`extern "C" { … }`) and `template_declaration` (C++14 variable
> templates); function and class bodies are never entered, so locals are excluded at `fine`
> granularity too. The declaration's `type` specifier is copied, childless, onto each renamed
> declarator under the `type` field, so `declared_type` is read like the other families'. Node ids
> keep #351's `idScheme=4` layout (`<file name>_Constant:<name>`).
>
> **Review of #353 (`declShapes=2`).** The name is resolved through the declarator chain only
> (`cDeclaratorName`): `declarator` fields, and for the field-less `reference_declarator` /
> `parenthesized_declarator` their first named name-or-declarator child, never the `value`; it is
> attached to the renamed declarator as its `name` field. A qualified name (`Query::mode_`) is named
> by its last segment, like an out-of-class member function. A declaration with an `ERROR` node
> outside its initialisers, or whose name is a C/C++ keyword, is a macro the parser misread
> (`FMT_END_NAMESPACE static_assert(…)`) and is skipped; an `ERROR` inside the initialiser (tmux's
> `"…" CMD_TARGET_SESSION_USAGE`) is not. `Constant` also covers a `*const` pointer nearest the name;
> `const char *p` stays `Constant` (the spec reads the declaration's qualifiers). A specifier with a
> body gives its header as `declared_type` (`struct pt`, `struct <anonymous>`). TS/JS bindings get a
> shape only outside blocks (top of the program, `export`, `declare`, namespace bodies). On fmt this
> removes 40 misparsed nodes (all 32 typed by a macro such as `FMT_END_NAMESPACE`, plus the
> reflection-syntax enums of `enum-test.cc`) and renames `format-test.cc:2933` to
> `external_instance`; on tmux it drops 6 declarations whose type is a macro call (`TAILQ_HEAD(…)`,
> `RB_HEAD(…)`), which tree-sitter cannot read.

`declaration` becomes transparent (like JS declaration lists) and each `init_declarator` child at
file or namespace scope is emitted with the declarator's innermost identifier (pointer and array
declarators unwrapped). The `const`/`constexpr` qualifier of the parent decides `Constant` vs
`Variable`.

| Option | Verdict |
|---|---|
| Only declarations with an initialiser | **Chosen**: the issue's signal is definitions with initialisers; prototypes would duplicate function definitions and `extern` would duplicate the definition in another file |
| Every top-level declaration | Rejected: headers would emit one node per prototype, doubling C graph size with no new information |
| Only `const` declarations | Rejected: many tables are `static` non-const (`struct option long_opts[] = {…}`) |

### D2. One initialiser classifier, per-grammar node-type table (Infrastructure)

A pure function maps the initialiser's tree-sitter node type to the vocabulary through a table per
grammar family, e.g.:

| Kind | C/C++ | TS/JS | Go | Rust |
|---|---|---|---|---|
| `aggregate` | `initializer_list` | `object` | `composite_literal` | `struct_expression` |
| `array` | — (brace lists are `aggregate`) | `array` | — | `array_expression` |
| `string` | `string_literal`, `concatenated_string` | `string`, `template_string` | `interpreted_string_literal`, `raw_string_literal` | `string_literal` |
| `function` | `lambda_expression` | `arrow_function`, `function` | `func_literal` | `closure_expression` |
| `call` | `call_expression` | `call_expression`, `new_expression` | `call_expression` | `call_expression` |
| `reference` | `identifier`, `field_expression` | `identifier`, `member_expression` | `identifier`, `selector_expression` | `identifier`, `scoped_identifier` |

Exact names are verified against each vendored/Hackage grammar's `node-types` in the first task;
unknown types map to `other`.

> **As implemented.** The final table is the module header of
> `Infrastructure/Extract/TreeSitter/Shape.hs`, pinned row by row in `ShapeSpec`. Additions to the
> table above: C/C++ `compound_literal_expression` (aggregate), `raw_string_literal`, `number_literal`,
> `true`/`false`, `new_expression` and `argument_list` (`Foo x(1, 2);`, call),
> `qualified_identifier`/`scoped_identifier`/`pointer_expression` (reference); TS/JS
> `function_expression`, `generator_function`; Go numeric literals, `type_conversion_expression`
> (call); Rust `tuple_expression` (aggregate), `raw_string_literal`. Parentheses, TS `as`/non-null,
> Rust `&expr`, Go `&T{…}` and a signed number are looked through; TS `satisfies` is not parsed by the
> pinned grammars and is not looked through. Character literals,
> `nil`, operator expressions and macro invocations are `other`. The family is told by the binding's
> node type, so one name (`call_expression`) is read per family.
>
> **Go.** On `main` a Go `var_declaration` / `const_declaration` is one node for the whole
> declaration (its identifier is `anonymous`, its label the declaration text); its `var_spec`s are not
> nodes. The shape is that of its single spec when it declares exactly one name; a grouped or
> multi-name declaration gets no shape. Emitting one node per Go spec would change Go node ids and is
> left out of this change.

| Option | Verdict |
|---|---|
| Small cross-language vocabulary | **Chosen**: consumers compare shapes across files without knowing grammars |
| Raw tree-sitter node type in `extra` | Rejected: grammar-specific, breaks when a grammar is upgraded |
| A new node kind per shape (`Table`, `Handler`) | Rejected: kinds are declaration forms; shape is orthogonal metadata |

### D3. Metadata in `extra`, not new Node fields (Domain unchanged)

`declared_type` and `initializer_kind` are merged into the node's existing `extra` object. The
`Node` type has a canonical 13-field set (`node-schema`); a new field would change that contract
and the cache format. `declared_type` is the type text normalised like signatures
(`extraction-quality` truncation budget applies).

## Risks / Trade-offs

- [C graphs grow: large static tables in generated sources] → one node per declarator, not per
  element; generated files are already classified out by detection.
- [Macros hide declarations (`CMD_ENTRY(attach)` expanding to a definition)] → not visible to
  tree-sitter; documented limitation, tmux writes its entries literally.
- [Grammar node names differ from the table] → first task verifies them and the tests pin them.

## Migration Plan

Additive. Cache fingerprint bumps once for the five language families so cached extractions gain the
new keys: `declShapes=2` in `extractionConfigFingerprint` (`declarationShapesVersion`; `1` was the first push of #353, pinned in
`CacheSoundnessSpec`). Node ids are unchanged, so `idScheme` stays 4. Rollback: revert; consumers that ignore unknown `extra` keys are unaffected either way.

## Verification

`devenv shell -- cabal build --flag dev` and `devenv shell -- cabal test` (GrammarsSpec cases per
spec scenario, a pure classifier spec). End to end on tmux: `jq` over `graph.json` finds one
`Constant` with `declared_type = "struct cmd_entry"` in each `cmd-*.c` file, including
`cmd-attach-session.c`, `cmd-bind-key.c` and `cmd-list-commands.c` (the files #164 names).
