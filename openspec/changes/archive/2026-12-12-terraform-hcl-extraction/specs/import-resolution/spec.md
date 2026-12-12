## ADDED Requirements

### Requirement: Terraform local module sources

A Terraform `module` block whose `source` attribute is a string literal starting with `./` or
`../` SHALL resolve that path against the directory of the declaring file. When the resolved
directory holds `.tf` files, the declaring file's module node SHALL get one `imports` edge to the
module node of each of them, each with weight `1 / n` where `n` is the number of `.tf` files in that
directory and `extra.module_files = n`, as for Go packages. A local source naming a directory with
no `.tf` file, or a directory outside the repository, SHALL target `external:<source>` and be
counted as unresolved; its placeholder SHALL be keyed on the resolved directory, so the same
relative source written in two directories yields two placeholders. A registry, Git, HTTP
or S3 source SHALL target `external:<source>` with any `?ref=` query and `//subdir` suffix kept
verbatim.

#### Scenario: Example module calls the root module
- **WHEN** `examples/simple/main.tf` contains `module "vpc" { source = "../../" }` and the repository root holds `main.tf`, `variables.tf`, `outputs.tf`, `versions.tf` and `vpc-flow-logs.tf`
- **THEN** `examples/simple/main.tf` has five `imports` edges, one to each root `.tf` file, each with weight 0.2 and `extra.module_files = 5`

#### Scenario: Registry source
- **WHEN** a file contains `module "vpc" { source = "terraform-aws-modules/vpc/aws" }`
- **THEN** it has one `imports` edge to a placeholder whose `source_file` is `external:terraform-aws-modules/vpc/aws`
