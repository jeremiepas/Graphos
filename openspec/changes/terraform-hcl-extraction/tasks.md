## 1. Tests first (check criteria)

- [x] 1.1 Add failing `GrammarsSpec` cases for the block table (resource, data, variable, output, locals attributes, module, provider, other block, nested block ignored, `.tfvars` values); verify they fail with `devenv shell -- cabal test` (red run with the labeller stubbed: every block-table case failed)
- [x] 1.2 Add failing `ImportsSpec` cases for local module sources (`../../` fan-out with weights, missing directory) and a registry source (red run with the edges stubbed: the five resolution cases failed)
- [x] 1.3 Add failing pure tests for the reference pass (cross-file in one directory, unresolved outside the directory, meta-arguments, duplicate references collapsed, `.tfvars` → `var.N`) (`TerraformReferencesSpec`; red run with the pass stubbed)

## 2. Grammar and detection

- [x] 2.1 Vendor `tree-sitter-hcl` at ABI ≤ 11 (regenerating with CLI 0.16.9 if needed) with LICENSE and scanner, add to `graphos.cabal`, record revision in `vendor/README.md`; verify `cabal build --flag dev` passes and `LANGUAGE_VERSION` ≤ 11 (`64ad627` regenerated with CLI 0.16.9, `LANGUAGE_VERSION 11`)
- [x] 2.2 Bind it, add `getGrammarPtr "hcl"`, add `.tf`/`.tfvars`/`.hcl` to `fecCode`, `allSupportedExtensions`, `defaultExtractors` and `knownExtensions`; verify a `.tf` fixture gets a module node and no warning

## 3. Nodes and edges

- [x] 3.1 Implement the HCL block labeller and kinds in `Convert.hs`; verify 1.1 passes
- [x] 3.2 Add the Terraform `ImportLang` for `module` sources with directory fan-out; verify 1.2 passes
- [x] 3.3 Record `(enclosing, referenced)` address pairs during conversion and implement the per-directory UseCase pass emitting `references` edges; verify 1.3 passes

## 4. Integration

- [x] 4.1 Document the Terraform row and the new node kinds in `docs/reference/supported-file-types.md` and `docs/reference/graph-json.md`; verify both pages list `.tf`/`.tfvars`/`.hcl`
- [x] 4.2 Run the pipeline on terraform-aws-modules/terraform-aws-vpc `b3abd6df` and verify the #161 acceptance (`aws_vpc.this` node; `examples/*/main.tf` → root `.tf` `imports` edges) (`aws_vpc.this` in `./main.tf`; each of the 13 `examples/*/main.tf` has 5 edges to the root `.tf` files at weight 0.2)
- [x] 4.3 Run `devenv shell -- cabal build --flag dev && devenv shell -- cabal test` and verify both pass (`cabal build all` with the dev flag; graphos-test: 3319 examples, 0 failures, 10 pending)

## 5. Review of #357

- [x] 5.1 `resolveTerraformReferences` replaces the `references` edges of `.tf`/`.tfvars` nodes; verify incremental == full for override promotion, a second non-override declaration and a removed declaration (`TerraformReferencesSpec`)
- [x] 5.2 Repair or drop a block whose header holds an `ERROR` / missing node; count `ERROR` nodes on the module node and warn; verify `locals { 名前 = "x" }` + `resource "aws_vpc" "b" {}` keeps `Resource aws_vpc.b` (`GrammarsSpec`)
- [x] 5.3 Lows: `provider.P.A` for aliased providers, unresolved local sources keyed on the resolved directory, `.terraform` ignored, reference-edge count logged
