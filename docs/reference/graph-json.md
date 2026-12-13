# graph.json — the JGF contract

`graphos-out/graph.json` is the canonical output. It is a
[JSON Graph Format (JGF)](https://jsongraphformat.info) document
(`application/vnd.jgf+json`), not a Graphos-specific blob: any JGF reader can
open it, and Graphos-specific data lives under `graph.metadata.graphos`.

## Envelope

```json
{
  "graph": {
    "directed": true,
    "type": "graphos.code-knowledge-graph",
    "metadata": {
      "graphos": {
        "schemaVersion": "1.0",
        "graph_hash": "…",
        "communities": [ … ],
        "cohesion": { … },
        "god_nodes": [ … ],
        "community_labels": { … },
        "community_aggregates": { … },
        "compositions": [ … ],
        "community_hierarchy": { … },
        "embeddings_path": "embeddings.json",
        "null_model": { … },
        "input_source": "…"
      }
    },
    "nodes": {
      "<node-id>": { "id": "…", "label": "…", "metadata": { … } }
    },
    "edges": [
      { "source": "…", "relation": "imports", "target": "…", "directed": true, "metadata": { … } }
    ]
  }
}
```

- **Nodes** — `id` and `label` stay top-level; `file_type`, `source_file`,
  `community_id`, `line_start`, `line_end`, `signature`, `kind`, `degree`,
  `is_bridge`, and `extra` live under node `metadata`. Absent optional fields
  are omitted.
- **Edges** — `source`, `relation`, `target`, and the `directed` override stay
  top-level; `id`, `weight`, `confidence`, and `extra` live under edge
  `metadata`.
- **Graph** — `directed` and `type` are fixed directives. The optional JGF
  `graph.label` field is unused. `schemaVersion` is `major.minor`; readers
  reject unknown major versions and accept additive minor bumps.

- **`community_hierarchy`** (optional) — written only when a Bunch build kept
  more than one level (`--cluster-algorithm bunch --bunch-levels N|auto`).
  `community_level` is the level whose clusters are the node communities;
  `levels` lists the levels lowest first, each with its `level`, its number of
  `clusters` (ids `0..clusters-1`, numbered by smallest member file), its `mq`
  (level 1: on the file graph; above: on the cluster graph it was searched on)
  and `parents`, the id of every cluster's cluster at the next level (absent on
  the last level). A file node with community `c` at `community_level` 1 is in
  cluster `levels[0].parents["c"]` at level 2, and so on up. Readers that do not
  know the section ignore it. From a `--bunch-levels 3` build of the LangGraph
  `libs/` tree (497 files), parents abridged:

  ```json
  "community_hierarchy": {
    "community_level": 1,
    "levels": [
      { "level": 1, "clusters": 158, "mq": 41.66…, "parents": { "0": 0, "1": 1, "10": 4, … } },
      { "level": 2, "clusters": 63, "mq": 12.72…, "parents": { "0": 0, … } },
      { "level": 3, "clusters": 30, "mq": 5.27… }
    ]
  }
  ```

### Terraform nodes and edges

`.tf`, `.tfvars` and `.hcl` files add the node kinds `Resource`,
`DataSource`, `Variable`, `Output`, `Local`, `ModuleCall`, `Provider`,
`VariableValue` and `Block`, labelled with the Terraform address
(`aws_vpc.this`, `var.cidr`, see
[supported file types](supported-file-types.md#terraform-and-hcl)). Two
`metadata.extra` keys come with them:

| Key | On | Value |
|---|---|---|
| `tf_references` | a block, `local.N` or `var.N` (`.tfvars`) node | The addresses its expressions name, in order of appearance, repeats removed. The `references` edges are derived from them; an address with no declaration in the directory stays listed without an edge. |
| `hcl_parse_errors` | a `.tf` / `.tfvars` / `.hcl` module node whose parse holds errors | The number of `ERROR` nodes; blocks inside them may be missing. |
| `terraform_modules` | a `.tf` module node with `module` blocks | `{ "repository": r, "external": e, "unresolved": u }`: how many module sources resolved to a repository directory, are remote, or are local paths naming no module directory. |

A module-source `imports` edge carries `extra.lang = "terraform"`,
`extra.via = "module"`, `extra.specifier` (the `source` string), `extra.sites`
and, for a repository directory, `extra.module_files` (its weight is
`1 / module_files`). An external target's id is language-qualified
(`…External:terraform:<source>` with `/` percent-encoded); its label and
`source_file` stay `<source>` / `external:<source>`. An unresolved local source
is keyed on the directory it names instead (`…External:terraform:local:<dir>`),
so the same relative source from two directories gives two nodes.

### Declaration shapes in node `extra`

A `Constant` or `Variable` node declared at module or namespace level in C,
C++, TypeScript, JavaScript, Go or Rust carries two keys in its
`metadata.extra` object, next to the keys it already has (`exported`,
`annotations`):

| Key | Value |
|---|---|
| `declared_type` | The type the declaration writes, whitespace-normalised: `struct cmd_entry`, `Record<string, Handler>`, `[u8; 4]`. Absent when no type is written (`const x = f()`, Go `var x = T{}`). In C/C++ it is the type specifier; pointer and array parts belong to the declarator (`static const char *usage` gives `char`), and a specifier with a body is written up to its body (`struct pt { int x; } origin` gives `struct pt`, an anonymous `struct { … } t` gives `struct <anonymous>`). |
| `initializer_kind` | The kind of the initialiser, from the table below. Absent when there is no initialiser. |

| `initializer_kind` | Initialiser |
|---|---|
| `aggregate` | C/C++ brace list or compound literal, TS/JS object literal, Go composite literal, Rust struct or tuple expression |
| `array` | TS/JS array literal, Rust array expression (a C/C++ brace list is `aggregate`) |
| `string` | string literal, template string, raw string |
| `number` | numeric literal, also signed (`-1`) |
| `boolean` | `true` / `false` |
| `function` | function or arrow function, C++ lambda, Go func literal, Rust closure |
| `call` | call or `new` expression, C++ constructor call (`Foo x(1, 2)`), Go conversion |
| `reference` | a bare identifier or member path (`a.b`, `ns::x`, `&x`) |
| `other` | anything else (character literal, `nil`, an operator expression, a macro invocation) |

Parentheses, TS `as` / `!`, Rust `&` and Go `&` are looked through:
`{ … } as const` and Go `&Config{}` are `aggregate`. TS `satisfies` is not:
the pinned TypeScript grammars predate it and do not parse it as one
expression, so `{ … } satisfies T` is not an `aggregate`. A TS/JS binding is
module-level at the top of the file, under `export` / `declare`, or in a
namespace body; one in a block (`if (c) { const x = 1 }`, a bare `{ … }`)
carries no shape. A Go node is the whole `var` / `const` declaration, so a
grouped or multi-name one (`var ( a = 1; b = 2 )`) carries no shape. The keys
never change a node's id, label or kind.

In C and C++, a declaration with an initialiser at file scope, inside a
namespace, an `extern "C"` block, a template or a preprocessor conditional
(include guards) is a node: one per initialised declarator, named by its own
identifier (`int &ref = x` gives `ref`, `void (*cb)(int) = 0` gives `cb`,
`int Query::mode_ = 0` gives `mode_`). It is a `Constant` when the
declaration's specifiers are `const` or `constexpr` — this includes a pointer
to const, `const char *p`, although `p` itself can be reassigned — or when the
pointer nearest the name is `*const` (`char *const q`); otherwise it is a
`Variable`. Prototypes, `extern` declarations and tentative definitions
(`int n;`) are nodes too (see [C and C++ declarations](#c-and-c-declarations));
locals and class members are not. A declaration produced by
a macro (`CMD_ENTRY(x)`) is not visible to the parser, and one the parser
misreads around a macro (a parse error in its specifiers or declarators, such
as `FMT_END_NAMESPACE struct x {};` or `static TAILQ_HEAD(, w) l = …`, or a
"declarator" named by a keyword such as `static_assert`) is left out; a parse
error inside the initialiser does not count.

Grouping a symbol family is a query over `graph.json`. tmux defines one command
per `cmd-*.c` file as a `const struct cmd_entry cmd_<name>_entry = { … }`; every
command file is listed with:

```bash
jq -r '.graph.nodes[]
       | select(.metadata.kind == "Constant"
                and .metadata.extra.declared_type == "struct cmd_entry"
                and (.label | test("^cmd_.*_entry$"))
                and (.metadata.extra.declaration | not))
       | .metadata.source_file' graphos-out/graph.json | sort | uniq -c
```

On tmux 264e749 this lists the 61 command files with their 92 entries (a file
such as `cmd-select-window.c` defines four commands). The label test leaves out
the `cmd_table` array of `cmd.c`, also a `const struct cmd_entry`, and the
`declaration` test leaves out the `extern const struct cmd_entry …;` lines of
`cmd.c`, which declare the same names.

### C and C++ declarations

At function and fine granularity every declarator of a C/C++ declaration at
file scope or in a namespace is a node, with or without initialiser
(openspec change `c-declaration-prototypes`):

- a function prototype (`int f(void);`, `char *xstrdup(const char *);`) is a
  `Function` node whose signature is the prototype without its `;`;
- an object declarator is a `Constant` / `Variable` node as above, including
  an `extern` declaration and a tentative definition (`struct options
  *global_options;`, which keeps `declared_type` and has no
  `initializer_kind`); a function pointer (`void (*cb)(int);`) is an object.

Two keys of `metadata.extra` tell them apart:

| Key | Value |
|---|---|
| `declaration` | `true` on a prototype and on an `extern` object without initialiser (also `extern "C" int x;`): the node declares a name defined elsewhere. Absent on definitions, tentative definitions included. |
| `linkage` | `"internal"` on a node whose declaration or function definition is `static`, or that stands in an anonymous namespace. Absent otherwise. |
| `parameters` | Outside `.c` files, on a prototype or function definition with parameters: the parameter list without names and whitespace (`int,constchar*`). Two prototypes that differ are two overloads, and a definition only implements a prototype with the same list. |
| `scope` | On a declaration or function definition inside a namespace or named by a qualified name: the namespaces, then the qualifier, joined by `::` (`a::b`; `A` for `void A::f() {}`; `(anonymous)`). Absent at file scope. |

A file holds one node per name, kind family, scope and parameter list: a
prototype of a function the file defines (a forward declaration, also on the
same line), a repeated prototype, and a tentative definition of a name the file
also initialises (`static const T tbl[];` ahead of `static const T tbl[] = { …
};`) are not emitted; C++ overloads (`int f(int); int f(double);`) are two
nodes. When a declaration and a definition share an id, the definition keeps
the plain id, so no node id of a definition changes. A prototype the parser misreads around a macro (a parse
error, a token the parser had to insert, or a qualified name such as
`T A::f(…);`, which no namespace-scope prototype has) is left out, like the
misread declarations above.

**Declaration links.** The build links each declaration to its definition with
an `implements` edge from the definition to the declaration, when the corpus
holds exactly one candidate: a node of a C/C++ file (`.inl`, `.ipp`, `.tpp`
included) with the same label and `scope`, in the same kind family (`Function`;
`Variable` / `Constant`), neither a declaration nor `linkage: "internal"`. A
`static` declaration is never linked. Linking is by name, corpus-wide (the linker's one
namespace for external names), never by parameter types. A library API (no
definition) or a name defined twice (overloads, platform alternatives such as
tmux's `osdep-*.c`, two programs of one repository) stays unlinked; the build
log counts linked, unlinked and ambiguous declarations. Two prototypes of one
name both link to the same definition.

**Calls through includes.** A C/C++ call to a plain name the file neither
defines nor otherwise binds ends on a node reachable through the file's
`#include`s: the files of the transitive closure of `imports` edges from the
file's module node to module nodes of corpus C/C++ files (headers outside the
corpus, `external:<path>`, are not followed). Among the `Function`, `Variable`
and `Constant` nodes of those files labelled with the callee, a linked declaration counts as its
definition; exactly one survivor gets a `calls` edge with confidence 0.8, none
or several give no edge (counted as unresolved or ambiguous). So a call from
`cmd-attach-session.c` to `cmd_find_target`, declared in `tmux.h`, ends on its
definition in `cmd-find.c`, a call to a library function declared in a corpus
header (`strlcpy` in `compat.h`) ends on the declaration, and `printf` from
`<stdio.h>` gets no edge. `obj.f()`, `p->f()` and `ns::f()` are never resolved
this way. A call that ends on a prototype in the caller's own file moves to the
linked definition, keeping its confidence. Both kinds of edge say how they were
made in `metadata.extra`: `resolution: "includes"` with `callee`, or
`resolution: "declaration"` with `declaration` (the prototype's id), which an
incremental build uses to resolve them again.

The declarations of a corpus that no definition implements:

```bash
jq -r '[.graph.edges[] | select(.relation == "implements") | .target] as $linked
       | .graph.nodes[]
       | select(.metadata.extra.declaration == true and (.id | IN($linked[]) | not))
       | "\(.metadata.source_file)\t\(.label)"' graphos-out/graph.json
```

On tmux 264e749 this lists 27 of the 1,578 declarations: the platform
alternatives (`forkpty`, `osdep_get_name`, …), the `BSDgetopt` family of
`compat.h`, and the `cmd_parse_*` functions defined in `cmd-parse.y`.

The full normative contract is
[`openspec/specs/graph-json-contract/spec.md`](../../openspec/specs/graph-json-contract/spec.md).

## Migrating a legacy graph

Pre-JGF `graph.json` files keep loading during the deprecation window. Upgrade
one in place (or to a new path):

```bash
graphos migrate-graph graphos-out/graph.json
graphos migrate-graph old.json --output new.json
```

## Related

- [CLI reference](cli.md) — `migrate-graph` and the pipeline flags that write
  `graph.json`.
- [Workflow 01 — full pipeline](../workflows/01-full-pipeline.md) — when the
  file is produced.
