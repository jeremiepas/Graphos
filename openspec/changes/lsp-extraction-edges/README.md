# lsp-extraction-edges: field check

Repro: `test-corpus/lsp-port-calls` (copied to a scratch directory with
`node_modules` holding typescript 5.9.3 and typescript-language-server
6.1.0), `call_hierarchy_max_symbols: 0`, run on 2026-12-16 with
`PATH="$PWD/node_modules/.bin:$PATH" graphos . -o <out> --no-viz --fresh --ignore node_modules`.

| Build | Edges dropped, unknown endpoints | `contains` | `calls` | `references` | `Module` nodes |
|---|---|---|---|---|---|
| graphos 0.3.5 + graphos-lsp-extract 079531d | 162 | 2 | 60 | 0 | 0 |
| this change (graphos-lsp-extract b9a3ee2) | **0** | 92 | 60 | 20 | 3 |

After the change the log reads `[lsp] references: 40 edges from 40
locations, 0 outside the build`; 20 of those `references` edges share their
(source, target) pair with a `calls` edge and are collapsed by the build
(`20 collapsed duplicate (source,target) keys`), so 20 remain in
`graph.json`. `contains`: 3 module edges to the top-level symbols of
`ports.ts` and `thing-repository.ts`, 30 to the functions of `service.ts`,
30 from `ThingRepository` and 30 from `createThingRepository` (the object
literal's members are nested in the function's span).

Cache (task 2.4): a build with the 0.3.5 binary followed by a build with
the new one, both without `--fresh`, on one output directory: both extract
the 3 LSP files (`[lsp] Extracting:` three times each), and the second
reports 0 drops. LSP extractions do not enter the extraction cache.

solario-core was not rebuilt (task 3.1 left open for the reporter).
