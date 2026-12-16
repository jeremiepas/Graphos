# 20 — TypeScript in LSP mode

> Install `typescript-language-server` with a `typescript` package at 5.x or 6.x, check it with
> `graphos lservers`, then set `.ts` to `mode: lsp`.

TypeScript is extracted with tree-sitter by default. LSP mode asks
`typescript-language-server` for the symbols, references and calls of each file instead. This
guide sets it up and shows what Graphos does when the server cannot serve symbols (openspec
change `lsp-unusable-server`).

## 1. Install the server and tsserver

`typescript-language-server` is a front end to `tsserver`, which ships in the `typescript`
package. It needs `typescript` at **5.x or 6.x**, in the project or installed globally:

```bash
npm install -g typescript-language-server typescript@5
# or, per project:
npm install --save-dev typescript@5
```

TypeScript 7 (the native `tsgo` compiler) has no `tsserver`. With only TypeScript 7 installed,
`typescript-language-server` starts but answers `initialize` with no capability at all. The
native server (`tsgo --lsp`) is a different command; it can be set as the `lsp:` command once it
advertises `documentSymbol`.

## 2. Check the server

```bash
graphos lservers
```

Each server found on `PATH` is started once in the current directory. Run the command from the
project root, so the server finds the project's `typescript` package. A working setup reads:

```
    typescript-language-server (/usr/local/bin/typescript-language-server) [".ts",".tsx",…] - usable (documentSymbol, references, callHierarchy, workspaceSymbol) [typescript-language-server 4.3.3]
```

A server that cannot serve symbols reads `unusable (no documentSymbol)`. For
`typescript-language-server`, that means it found no `typescript` 5.x or 6.x: install one (step 1).

## 3. Turn LSP mode on

In `graphos.yaml`:

```yaml
extractors:
  ".ts":
    mode: lsp
    language_id: typescript
lsp:
  ".ts":
    command: typescript-language-server
    args: ["--stdio"]
    language_id: typescript
```

Then build as usual (`graphos .`). The log shows the capabilities the server advertised at
connect time, and one call hierarchy coverage line per server at the end of its pass.

## 4. When the server is unusable

When the server advertises no `documentSymbol`, Graphos shuts the session down before opening
any file and logs a WARN naming the command, the server's name and version when it sent them,
the extensions of the session and the missing capability:

```
[lsp] typescript-language-server (typescript-language-server 4.3.3) advertises no documentSymbol: session refused, its files (.ts) fall back to tree-sitter or stub
```

The files are then extracted as if no server were configured: with the built-in TypeScript
grammar, each one carrying an `lsp` extraction error (listed in `GRAPH_REPORT.md`). The same
fallback applies to a server that is not found, does not answer `initialize`, or dies with no
restart left. At the end of the LSP pass one line counts the files that fell back, by reason:

```
[lsp] 3 files fell back from LSP to tree-sitter or stub (no documentSymbol: 3)
```

When other code files were extracted (Python by tree-sitter, say), that line is an INFO and the
run exits 0. When every code file fell back, it is a WARN and the run exits with code **3**
after writing its outputs, so a CI job that asked for LSP and got none fails visibly. Pass
`--allow-lsp-fallback` to accept the fallback and exit 0. See
[Exit codes](../reference/cli.md#exit-codes).
