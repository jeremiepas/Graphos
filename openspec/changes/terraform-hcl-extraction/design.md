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
