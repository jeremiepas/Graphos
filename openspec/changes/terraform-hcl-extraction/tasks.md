## 1. Tests first (check criteria)

- [ ] 1.1 Add failing `GrammarsSpec` cases for the block table (resource, data, variable, output, locals attributes, module, provider, other block, nested block ignored, `.tfvars` values); verify they fail with `devenv shell -- cabal test`
- [ ] 1.2 Add failing `ImportsSpec` cases for local module sources (`../../` fan-out with weights, missing directory) and a registry source
- [ ] 1.3 Add failing pure tests for the reference pass (cross-file in one directory, unresolved outside the directory, meta-arguments, duplicate references collapsed, `.tfvars` → `var.N`)

## 2. Grammar and detection

- [ ] 2.1 Vendor `tree-sitter-hcl` at ABI ≤ 11 (regenerating with CLI 0.16.9 if needed) with LICENSE and scanner, add to `graphos.cabal`, record revision in `vendor/README.md`; verify `cabal build --flag dev` passes and `LANGUAGE_VERSION` ≤ 11
- [ ] 2.2 Bind it, add `getGrammarPtr "hcl"`, add `.tf`/`.tfvars`/`.hcl` to `fecCode`, `allSupportedExtensions`, `defaultExtractors` and `knownExtensions`; verify a `.tf` fixture gets a module node and no warning

## 3. Nodes and edges

- [ ] 3.1 Implement the HCL block labeller and kinds in `Convert.hs`; verify 1.1 passes
- [ ] 3.2 Add the Terraform `ImportLang` for `module` sources with directory fan-out; verify 1.2 passes
- [ ] 3.3 Record `(enclosing, referenced)` address pairs during conversion and implement the per-directory UseCase pass emitting `references` edges; verify 1.3 passes

## 4. Integration

- [ ] 4.1 Document the Terraform row and the new node kinds in `docs/reference/supported-file-types.md` and `docs/reference/graph-json.md`; verify both pages list `.tf`/`.tfvars`/`.hcl`
- [ ] 4.2 Run the pipeline on terraform-aws-modules/terraform-aws-vpc `b3abd6df` and verify the #161 acceptance (`aws_vpc.this` node; `examples/*/main.tf` → root `.tf` `imports` edges)
- [ ] 4.3 Run `devenv shell -- cabal build --flag dev && devenv shell -- cabal test` and verify both pass
