## Context

`CobolGrammar.parseCobol` calls `graphos_cobol_parse` (`cbits/cobol_grammar.c`) through an
`interruptible` foreign import under `System.Timeout.timeout`. A foreign call cannot be stopped from
Haskell: the RTS can only abandon the waiting Haskell thread, while the C call runs on and later
returns a node array nobody frees (#395 item 2). The tree-sitter runtime already bounds the parse
(`ts_parser_set_timeout_micros`, 5 s), and v0.24.7 also reads a cancellation flag
(`ts_parser_set_cancellation_flag`) between parse steps. Neither reaches a loop inside an external
scanner, which is the hang #390's review found; the regression tests wrap their parses in the same
`timeout`, so a reintroduced loop would hang `cabal test` (item 1).

## Goals / Non-Goals

**Goals:** C owns cancellation and always frees; no Haskell-side abandonment of a running parse; a
scanner loop fails a test; the symbol check reads the object of the current build; accurate docs.

**Non-Goals:** stopping a loop inside an external scanner at run time (the scanner is fixed and
fuzzed; a watchdog cannot stop it without killing the process); changing what is extracted.

## Decisions

### D1. C owns cancellation: the runtime's limit and a flag set by a watchdog

`graphos_cobol_parse` takes a `const size_t *cancel`. It passes it to the parser
(`ts_parser_set_cancellation_flag`), checks it between the nodes of the walk and after the parse,
and on a set flag frees the tree and any node array and returns NULL; the runtime's own time limit
(`ts_parser_set_timeout_micros`) ends the parse the same way. Haskell allocates the flag, forks a
watchdog that sets it one second after the time limit, and makes the call `safe` (not
`interruptible`) inside `bracket`'s masked acquire: the call always returns to Haskell, and the
release frees the array. The watchdog is killed after the call. An asynchronous exception to the
parsing thread is acted on when the call returns, at most the time limit later.

The watchdog only runs in the threaded RTS (the `graphos` executable): in the non-threaded RTS of
the test suite no Haskell thread runs during a `safe` call. The runtime's limit needs no other thread,
so it is the bound tested; the flag is tested set before the call. Alternative: free on late return
from a detached thread (rejected: the parse keeps running after the caller gave up).

### D2. Regression parses in a forked child

Each scanner regression input is parsed by `System.Posix.Process.forkProcess`; the child parses and
exits 0, the parent waits up to 10 s (`getProcessStatus` polling) and kills the child on expiry, and
the example fails naming the input. `forkProcess` copies only the calling thread, which is all the
parse needs. Alternative: a cancellation flag (rejected: it does not reach the scanner loop that is
the regression).

### D3. Newest object for the symbol check

`find … -printf '%T@ %p'`, highest mtime first. The build plan path is not stable across cabal
versions; the newest object is the one the last build wrote.

## Risks / Trade-offs

- `forkProcess` in the threaded RTS → only the forking thread exists in the child; it does no
  Haskell I/O beyond the parse and `exitImmediately`.
- A `safe` call defers exceptions for at most the runtime's 5 s parse limit → same bound as today.

## Migration Plan

None.

## Open Questions

None.
