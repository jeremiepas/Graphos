## MODIFIED Requirements

### Requirement: One resolution contract for node arguments

`Graphos.UseCase.Query.resolveNodeArg :: Text -> Graph -> GraphIndex -> NodeResolution` SHALL be
the only way `symbols`, `explain`, `path` and `neighbors` turn a CLI argument into a node (PRD
§13, workflows 04–06). Resolution order: (1) exact node id, (2) exact identifier, (3)
case-insensitive identifier. Exactly one match yields `ResolvedSingle`; more than one yields
`Ambiguous` with every candidate (id, label, kind, source file, line); none yields `NotFound`.
When there is more than one match and every match but one is a C/C++ declaration node
(`extra.declaration = true`) linked to the remaining match by an `implements` edge from it, the
result SHALL be `ResolvedSingle` with the remaining match, the definition. Resolution SHALL NOT
tokenize the argument, score candidates, or traverse the graph; fuzzy matching remains the
behaviour of `query` only.

#### Scenario: Exact identifier wins without fuzzy search
- **WHEN** `resolveNodeArg "executeSharedRunCommand"` is evaluated on a graph with one node
  labelled `executeSharedRunCommand`
- **THEN** the result is `ResolvedSingle` with that node's id, verifiable by `cabal test`

#### Scenario: Same identifier in two files is ambiguous
- **WHEN** two files each declare a function named `main`
- **THEN** `resolveNodeArg "main"` returns `Ambiguous` with both candidates and their source
  files, and never silently picks one

#### Scenario: Unknown name is not found
- **WHEN** `resolveNodeArg "doesNotExist"` is evaluated
- **THEN** the result is `NotFound`, not a best-effort fuzzy node

#### Scenario: A C function and its linked prototype
- **WHEN** `tmux.h` declares `struct window *window_find_by_id(u_int);`, `window.c` defines it and
  the built graph links the declaration to the definition
- **THEN** `resolveNodeArg "window_find_by_id"` returns `ResolvedSingle` with the node of
  `window.c`, so `graphos callers window_find_by_id` lists its callers

#### Scenario: An unlinked declaration keeps the name ambiguous
- **WHEN** a header declares `int main_loop(void);` and two source files each define a non-static
  `main_loop`, so the declaration is linked to neither
- **THEN** `resolveNodeArg "main_loop"` returns `Ambiguous` with the three nodes
