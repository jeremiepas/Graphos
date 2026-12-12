## Why

GitHub issue #161 (split from #158, tier C): Terraform and HCL files never enter the graph — no node,
no warning. On terraform-aws-modules/terraform-aws-vpc `b3abd6df` the 77 `.tf` files are absent; of
the 791 nodes, 790 come from markdown. Not one resource, variable, output or module call is visible,
so Graphos is useless on infrastructure repositories, and a standalone script outside Graphos already
exists to work around it. `.tf`, `.tfvars` and `.hcl` are in no extension list and no HCL grammar is
linked.

## What Changes

- **Detection and grammar.** `.tf`, `.tfvars` and `.hcl` are code extensions; `tree-sitter-hcl` is
  vendored at ABI 11, linked as `hcl`, and the three extensions route to it.
- **Blocks as nodes.** `resource "t" "n"` → node `t.n`; `data "t" "n"` → `data.t.n`;
  `variable "n"` → `var.n`; `output "n"` → `output.n`; each `locals` attribute → `local.n`;
  `module "n"` → `module.n`; `provider "p"` → `provider.p`. Each carries a kind
  (`Resource`, `DataSource`, `Variable`, `Output`, `Local`, `ModuleCall`, `Provider`).
- **Module directory as the unit.** A Terraform module is a directory, not a file: references
  between blocks resolve across the `.tf` files of the same directory.
- **Edges.** A `module` block with a local `source` (`"./modules/x"`, `"../../"`) gets an `imports`
  edge to each `.tf` file of that directory. Expressions referencing `aws_vpc.this`, `var.x`,
  `local.y`, `module.m`, `data.t.n` get `references` edges from the enclosing block to the
  referenced block in the same module directory.
- **`.tfvars`** files produce `var.n` assignment nodes that reference the variable they set.
- **Terragrunt `.hcl`** files get a module node and their blocks as generic `Block` nodes; Terragrunt
  semantics are out of scope.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `extraction`: HCL grammar binding, default extractors for `.tf`/`.tfvars`/`.hcl`, Terraform block
  nodes, intra-module `references` edges.
- `import-resolution`: local `module` sources resolve to the files of the module directory.

## Impact

- Code: `vendor/tree-sitter-hcl`, `graphos.cabal`, `Extract/TreeSitter/Vendored.hs`,
  `Infrastructure/Wiring.hs` (`getGrammarPtr`), `Domain/Config/Extraction.hs` (`fecCode`,
  `defaultExtractors`), `Extract/TreeSitter/Grammar.hs`, `Extract/TreeSitter/Convert.hs` (block
  labels), `Extract/TreeSitter/Imports.hs` (module sources), a post-extraction pass for
  intra-directory references.
- New node kinds appear in `graph.json`; consumers that enumerate kinds see them.
- No new Hackage dependency. Related: #158, #119 (runtime grammars, the alternative to vendoring).
