# Notes — anonymous-and-module-level-callers

## 5.2 Fixtures of design M1 / M2

Built with the binary of this change (`after`) and with the same tree before the
change (`before`), at `function` and `fine` granularity; `graphos callers verdict`:

| Fixture | before | after (function and fine) |
|---|---|---|
| M1, one file `a.ts` | "No call edges" (exit 1) | `a.ts` (Module), `h1` (Variable), `handler` (Variable) |
| M2, `b.ts` importing `verdict` | `b.ts` (Module) | `b.ts` (Module), `h1` (Variable), `handler` (Variable) |

The `a.ts → verdict` row of M1 comes from the `contains` edge, which keeps its
relation and carries `extra.also_relations = ["calls"]`.

## 5.3 Real TypeScript corpus

The design names solario-core at `9f45bb2f5`; measured on its `src/` tree at
`e5f8d16b1` instead (2,392 `.ts` files, `git archive` copy), `function` granularity,
`--no-cluster --no-semantic-edges`.

| | before | after |
|---|---|---|
| nodes | 69,712 | 69,712 (equal) |
| edges | 107,525 | 107,656 |
| `calls` edges | 28,757 | 28,888 |
| `calls` from a `Variable` binding | 0 | 231 (58 distinct bindings) |
| `calls` from a `Module` node | 654 | 528 |
| `calls` from a `Function` node | 26,824 | 26,822 |
| `calls` from a `Method` node | 1,279 | 1,307 |
| `calls` from a nameless `Function:anonymous` node | 0 | 0 |
| edges carrying `also_relations: ["calls"]` | 0 | 715 (642 `contains`, 73 `imports`) |
| collapsed duplicate (source, target) keys | 758 | 715 |

Module-level callers visible to `callers` go from 654 to 1,243 (528 `calls` edges
plus 715 absorbed ones). The two `Function` sources that disappeared are arrow
functions whose single unparenthesised parameter was taken for their name
(`y => f(y)` was the node `Function:y`); they are nameless and their calls now go to
the caller around them.

## Upgrading an existing graph

The new call-edge cache version (3) invalidates cached per-file extractions on
the next full build. A running `--watch` (or `--update`) re-extracts only changed
files: unchanged files keep the call attributions of the old graph (module
sources, no `also_relations`) until a full rebuild.

## Review of #347

- A call's source is resolved per instance (`(base id, start row)` through
  `remap2`), not by base id: at `fine`, two `const cb = () => …` locals in two
  functions used to merge into the last one, so the first function lost its call.
  The same fix separates same-named methods of one file (two classes each with a
  `run`): on solario-core `src/`, `calls` from `Method` nodes go from 1,279 to
  1,307 (first commit of #347: 1,279; 28 more `calls` edges), the other source
  kinds are unchanged.
- Class fields and object properties emit no node, so `class C { run = () => f() }`
  still attributes `f` to the enclosing caller (the module at top level).
