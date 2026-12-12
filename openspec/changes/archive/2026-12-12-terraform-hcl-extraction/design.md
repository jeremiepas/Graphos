## Context

See proposal.md for the motivation. On `main`, `.tf`/`.tfvars`/`.hcl` appear in neither `fecCode`
nor `allSupportedExtensions`, so they are dropped at detection before any extractor or stub.
`getGrammarPtr` has no `hcl` entry. Tree-sitter extraction is per file; the only per-directory
resolution today is Go's (`Imports.hs`: a package import fans out to the package's non-test files
with weight `1/n`), which is the model for Terraform module sources. Node ids derive from path, kind
and identifier (`extraction-quality`), so a reference to a block declared in a sibling file needs the
sibling's extraction to compute the target id.

## Goals / Non-Goals

**Goals:**
- Resources, data sources, variables, outputs, locals, module calls and providers as nodes.
- Module-to-module `imports` edges via local sources; block-to-block `references` inside a module.

**Non-Goals:**
- Evaluating expressions, `count`/`for_each` expansion, workspaces, state.
- Downloading registry or Git modules; resolving remote sources into files.
- Terragrunt `include`/`dependency` semantics (follow-up if asked).
- HCL in other ecosystems (Nomad, Packer) beyond generic `Block` nodes.

## Decisions

### D1. Vendor tree-sitter-hcl (Infrastructure)

| Option | Verdict |
|---|---|
| Vendor `tree-sitter-grammars/tree-sitter-hcl` at an ABI-11 revision (or regenerate `parser.c` with CLI 0.16.9) | **Chosen**: same recipe as cpp/sql/perl; covers Terraform |
| Runtime `.so` grammar (#119) | Rejected as default: Terraform repos are common enough to deserve a compiled grammar |
| Hand-written HCL parser in Haskell | Rejected: heredocs, templates and nested expressions; a grammar exists |

#158 warns some HCL revisions use `precedences:`/reserved words that CLI 0.16.9 cannot generate; the
first task picks the newest revision that builds and records it in `vendor/README.md`.

### D2. Block labels in `Convert.hs` (Infrastructure)

HCL has one generic `block` node type with an identifier and string labels. A small HCL-specific
labeller in `Convert.hs` builds `T.N`, `data.T.N`, `var.N`, … from the block type and its labels and
assigns the kind (spec table). `locals` is the only block whose *attributes* become nodes.

| Option | Verdict |
|---|---|
| Terraform address as label (`aws_vpc.this`, `var.cidr`) | **Chosen**: it is the name users grep for and the form references use, so resolution is a string match |
| Raw block text as label | Rejected: violates "Labels are identifiers" (`extraction-quality`) |

### D3. Module sources as import sites (Infrastructure, `Imports.hs`)

A new `ImportLang` case reads `module` blocks' `source` attribute. Local paths resolve to a
directory and fan out to its `.tf` files with Go's `1/n` weighting; anything else is an external
placeholder.

| Option | Verdict |
|---|---|
| Fan out to every `.tf` file of the target directory | **Chosen**: a module *is* its directory; mirrors Go packages already in the graph |
| Edge to a synthetic directory node | Rejected: introduces a node kind no other language has; clustering would treat it as a hub |
| Edge to `main.tf` only | Rejected: `main.tf` is a convention, not a rule |

### D4. Intra-directory references as a UseCase pass over extractions

References are collected per file during conversion as `(enclosing address, referenced address)`
pairs kept in the extraction's per-file data; a pure UseCase pass groups the `.tf`/`.tfvars`
extractions by directory, builds an address → node id map per directory, and emits `references`
edges for pairs whose target is declared there.

| Option | Verdict |
|---|---|
| Pure grouping pass after extraction (UseCase) | **Chosen**: no IO, testable with in-memory extractions, respects the layer rule |
| Re-read sibling files inside the Infrastructure extractor | Rejected: per-file extraction would do IO on other files and break caching per file |
| Leave references unresolved (`external:` targets) | Rejected: references are the structure of a Terraform module (#161 Expected 4) |

### Outcome

- **Grammar.** No upstream revision is below ABI 13 (`v0.1.0-alpha`, 2021-06, is 13; `v1.2.0` is
  15). `parser.c` is regenerated with CLI 0.16.9 from `64ad627` (2025-08-20, after `v1.2.0`):
  `grammar.js` delegates to `make_grammar.js`, whose `identifier` token uses `\p{ID_Start}` /
  `\p{ID_Continue}`, which CLI 0.16.9 rejects; both are narrowed to Latin-1 / Latin Extended-A as
  for Elixir. No `precedences:` or reserved words are involved; `scanner.c` is copied as-is.
- **D2.** The labeller lives in `Extract/TreeSitter/Terraform.hs`; `Convert.tsNodesToExtraction`
  hands it every tree whose root is `config_file` (`makeNodeId` moved to `Core` to avoid a cycle).
  The flavour (`.tf` blocks, `.tfvars` assignments, generic `.hcl` blocks) follows the extension.
  Ids of `.tf`/`.tfvars`/`.hcl` files are keyed on the full file name (`idScheme=6`): a
  `terraform` block of `main.tf` and of a Terragrunt `main.hcl` would otherwise share an id.
- **D3.** Module edges leave the declaring file's module node (as the spec says), not the
  `ModuleCall` node; no `Import` node is emitted, so none is left without an edge. A local source
  resolving outside the corpus bounds is unresolved like a missing directory. Paths keep the form
  of the declaring file (`./` kept or not), so targets are the ids the extraction emits. The
  resolution reads the directory listing, so a `.tf` file's cache key carries the corpus digest
  (`tfModules=1`) and watch mode does not write `.tf` files to the cache (the shell rule).
- **D4.** The addresses are kept on the node as `extra.tf_references` (in `graph.json` too), so
  the incremental pipeline, which rebuilds its corpus from the retained graph, re-resolves the
  references of unchanged files. The pass (`UseCase/TerraformReferences.hs`) runs in
  `resolveCorpus`. An address declared twice in a directory resolves to the declaration outside
  override files (`override.tf`, `*_override.tf`); two declarations outside them give no edge.
- **Review of #357.** (1) The pass replaces instead of adding: the `references` edges leaving
  `.tf`/`.tfvars` nodes are dropped before the fresh ones are added, since the incremental corpus
  keeps the retained graph's edges (override promotion and a second declaration gave a stale
  edge in watch mode). (2) A non-Latin identifier made the recovery glue the next block onto the
  broken one (`Block:locals.x.aws_vpc.b`): `repairBlock` keeps the trailing block when the header's
  last `ERROR` ends, on a new line, with a block type followed by clean labels, and otherwise
  drops the block; module nodes count `ERROR` nodes (`hcl_parse_errors`) and the build warns.
  Also: aliased providers are `provider.P.A`; unresolved local sources are keyed on the resolved
  directory; `.terraform` is a default ignored directory (`.terraform.lock.hcl` stays detected,
  like `package-lock.json`); the build logs the reference-edge count. The `idScheme=6` and
  `hclGrammar` tokens are unchanged: they are not on `main` yet, so no cache holds the earlier
  output of this branch outside development runs.
- **Measured** on terraform-aws-modules/terraform-aws-vpc `b3abd6df`: 77 `.tf` files, 1,986
  Terraform nodes (block counts equal to a line scan of top-level blocks), 90 `imports` edges (43
  local sources, 4 external), 2,412 `references` edges, no dangling edge.

## Risks / Trade-offs

- [No ABI-11 HCL revision builds] → stop and record; fall back to the runtime-grammar route (#119)
  with a spec amendment.
- [Incremental runs: a changed `main.tf` changes edge targets from an unchanged `outputs.tf`] → the
  pass runs on all extractions (cached or fresh) every build; it is linear in the number of blocks.
- [Address collisions between a resource type and a module name] → Terraform forbids them within a
  module; across directories they never meet because resolution is per directory.

## Migration Plan

Additive. No cached extraction exists for these extensions, so nothing is invalidated. Rollback:
revert.

## Verification

`devenv shell -- cabal build --flag dev` and `devenv shell -- cabal test` (GrammarsSpec HCL cases,
ImportsSpec module sources, a pure spec for the reference pass). End to end on
terraform-aws-modules/terraform-aws-vpc `b3abd6df`: root `main.tf` holds `aws_vpc.this`, and every
`examples/*/main.tf` has `imports` edges to the root `.tf` files (#161 acceptance).
