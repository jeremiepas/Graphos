## ADDED Requirements

### Requirement: Tree-sitter grammar binding for HCL

The system SHALL provide a tree-sitter language binding for the `hcl` grammar, compiled at ABI
9–11, so that `getGrammarPtr "hcl"` returns a valid language pointer. The file extension
configuration SHALL list `.tf`, `.tfvars` and `.hcl` as code, and the default extractors SHALL
route `.tf` and `.tfvars` to grammar `hcl` with language id `terraform`, and `.hcl` to grammar `hcl`
with language id `hcl`.

#### Scenario: Terraform file gets a module node
- **WHEN** the pipeline runs on a tree holding `main.tf` and no `extractors` section is configured
- **THEN** `graph.json` holds a module node whose `source_file` is `main.tf`, and no missing-grammar warning is logged

### Requirement: Terraform blocks become symbol nodes

Tree-sitter extraction of a `.tf` file SHALL emit one node per top-level block, contained in the
file's module node, labelled and kinded as follows:

| Block | Label | Kind |
|---|---|---|
| `resource "T" "N"` | `T.N` | `Resource` |
| `data "T" "N"` | `data.T.N` | `DataSource` |
| `variable "N"` | `var.N` | `Variable` |
| `output "N"` | `output.N` | `Output` |
| each attribute `N` of a `locals` block | `local.N` | `Local` |
| `module "N"` | `module.N` | `ModuleCall` |
| `provider "P"` | `provider.P` | `Provider` |
| `terraform`, any other block | block type and labels joined by `.` | `Block` |

Nested blocks (`lifecycle`, `ingress`, `dynamic`) SHALL NOT become nodes at function granularity.
A `.tfvars` file SHALL emit one `var.N` node of kind `VariableValue` per top-level attribute. A
`.hcl` file SHALL emit its top-level blocks with kind `Block`.

#### Scenario: Root module resources
- **WHEN** `main.tf` contains `resource "aws_vpc" "this" { … }`, `locals { len = 3 }` and `module "sub" { source = "./modules/sub" }`
- **THEN** the extraction holds a `Resource` node `aws_vpc.this`, a `Local` node `local.len` and a `ModuleCall` node `module.sub`, each contained in the module node of `main.tf`

#### Scenario: Variables and outputs
- **WHEN** `variables.tf` declares `variable "cidr" {}` and `outputs.tf` declares `output "vpc_id" { value = aws_vpc.this.id }`
- **THEN** the extraction holds a `Variable` node `var.cidr` and an `Output` node `output.vpc_id`

### Requirement: References resolve within the module directory

An expression inside a Terraform block that references another block — a traversal starting with a
resource type and name (`aws_vpc.this…`), `data.T.N`, `var.N`, `local.N` or `module.N` — SHALL
produce one `references` edge from the enclosing block's node to the referenced block's node when
the referenced block is declared in any `.tf` file of the same directory. A reference with no
matching declaration in the directory, or to `each`, `count`, `path`, `self` or `terraform`, SHALL
produce no edge. Repeated references between the same two blocks SHALL produce one edge. A
`.tfvars` assignment SHALL reference the `var.N` declared in a `.tf` file of the same directory.

#### Scenario: Cross-file reference in one module
- **WHEN** `outputs.tf` declares `output "vpc_id" { value = aws_vpc.this.id }` and `main.tf` in the same directory declares `resource "aws_vpc" "this"`
- **THEN** a `references` edge goes from `output.vpc_id` to `aws_vpc.this`

#### Scenario: Reference outside the directory is not resolved
- **WHEN** `examples/simple/main.tf` references `var.cidr` and only the root module declares `variable "cidr"`
- **THEN** no `references` edge is emitted for it

#### Scenario: Meta-arguments are ignored
- **WHEN** a block uses `count.index` and `each.key`
- **THEN** no edge is emitted for them
