# lsp-port-calls

A TypeScript port with 30 methods, built in LSP mode. It is the repro of the
LSP field feedback of 2026-12-16, shared by the OpenSpec changes
`lsp-extraction-edges` and `lsp-call-hierarchy-coverage`.

- `src/contracts/ports.ts`: the interface `ThingRepository`, with methods
  `findThingNumber01` to `findThingNumber30`.
- `src/db/thing-repository.ts`: `createThingRepository`, an object literal
  that implements the 30 methods.
- `src/services/service.ts`: functions `use01` to `use30`; `useNN` calls
  `findThingNumberNN`.

The files are generated and kept as they are: the expected counts of
`tests/Graphos/UseCase/LSPExtractionEdgesSpec.hs` depend on them.

## Running it

`node_modules` is not committed. Install the server next to the corpus (or
anywhere) and put its `bin` directory on `PATH`:

```sh
npm install --no-save typescript@5.9.3 typescript-language-server@6.1.0
PATH="$PWD/node_modules/.bin:$PATH" graphos . -o /tmp/lsp-port-out --no-viz --fresh --ignore node_modules
```

`graphos.yaml` extracts `.ts` through `typescript-language-server` with
`call_hierarchy_max_symbols: 0`. Expected: no edge dropped for unknown
endpoints, 3 `Module` nodes, 30 `contains` edges from `ThingRepository`, and
a `references` edge from `use07` to `findThingNumber07`.

The LSP fidelity test is pending when `typescript-language-server` is not on
`PATH`.

## Call hierarchy coverage

Without `call_hierarchy_max_symbols` (the default, 0) the build gives 60
`calls` edges from 30 callers and logs an INFO coverage line
(`92 symbols asked, 0 files cut, 0 symbols not asked, 0 requests timed out`).
With `call_hierarchy_max_symbols: 5` it gives 10 `calls` edges and a WARN
line reporting 3 files cut and 77 symbols not asked, naming the option and
`.ts` (OpenSpec change `lsp-call-hierarchy-coverage`).
