# lsp-call-hierarchy-coverage — implementation notes

Implementation notes and deviations from `design.md`, `tasks.md` and the specs.

## Library version: 0.2.1.0, not 0.1.2

The proposal names `graphos-lsp-extract` 0.1.2. This change is stacked on
`lsp-extraction-edges`, which already moved the library to 0.2.0.0 (not
released yet). The change ships as **0.2.1.0**: a new module
(`Graphos.LSP.Coverage`), new exports and a new `LSPClient` field. Graphos
requires `graphos-lsp-extract >= 0.2.1 && < 0.3`.

## Coverage line signature

`tasks.md` 1.3 names `callHierarchyCoverageLine :: CoverageCounts -> (Severity, String)`.
The spec asks the WARN line to name the `lsp:` extension that set the cap,
which the library does not know (a session is opened from a command and its
options). The function is:

```haskell
callHierarchyCoverageLine :: String   -- server command
                          -> String   -- lsp: extension whose options the session used
                          -> CoverageCounts -> (CoverageSeverity, String)
```

## Where the line is printed (D2)

The counters live in the library, in the `LSPClient` (`lspCoverage`, read with
`callHierarchyCoverage`), as D2 says. The line is built by the library
(`callHierarchyCoverageLine`) but printed by Graphos, in
`doExtractWithSharedLSP` (`UseCase/Extract/LSP.hs`), after the group's last
session is disconnected: Graphos knows the extension and logs through its
logging port (INFO or WARN). A session retired by a restart adds its counts
first, so the line covers every session of the server command in the build.
Graphos reads the counts through a new port function,
`epCallHierarchyCoverage`.

## Expected counts of the capped scenario

The spec scenario "Capped session warns" said 2 files cut and 50 symbols not
asked; the delta spec now says 3 and 77, the measured counts. With a cap of 5 the three files of the repro are all cut, because the
cap applies to every file, the callers' file included. The three files (`src/contracts/ports.ts`, `src/db/thing-repository.ts`,
`src/services/service.ts`) give 92 symbols between them, each file more than
5: with the cap, 15 are asked and 77 are not.

The fidelity test asserts the measured counts (3 files cut, 77 symbols not
asked), and the `calls` count of the scenario
(10) holds.

## Timeouts

`readLSPMessage` catches every exception, the one `System.Timeout.timeout`
throws included, and returns `Left "Read error: <<timeout>>"`. A request
that runs into the 5 s timeout therefore usually comes back as that `Left`,
not as `Nothing`. Both forms are counted as a timed-out request.

## Docs

There is no separate LSP how-to in `docs/`; the LSP section of
`docs/explanation/architecture.md` is the LSP documentation and carries the
default, the cost, how to cap and the coverage line.

## Measured on the repro (typescript-language-server 6.1.0, TypeScript 5.9.3)

From `LSPExtractionEdgesSpec` (2026-12-16):

```
INFO [lsp] typescript-language-server call hierarchy coverage: 92 symbols asked, 0 files cut, 0 symbols not asked, 0 requests timed out
WARN [lsp] typescript-language-server call hierarchy coverage: 15 symbols asked, 3 files cut, 77 symbols not asked, 0 requests timed out; incoming calls are missing for the symbols not asked: raise or remove call_hierarchy_max_symbols for ".ts" in graphos.yaml (0 = no cap)
```

The first run (no `call_hierarchy_max_symbols` key) gives 60 `calls` edges
from 30 callers, the second (cap 5) gives 10.

## Pending

- 1.4: release and tag of `graphos-lsp-extract` 0.2.1.0 (tag pending owner).
  Graphos pins the library by commit.
- 3.1: field check on solario-core with the reporter (needs a person).
