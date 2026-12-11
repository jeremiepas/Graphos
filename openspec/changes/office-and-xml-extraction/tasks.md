## 1. Tests first (check criteria)

- [ ] 1.1 Add a failing office extraction spec that builds the minimal `.docx` of issue #163 in a temp dir and asserts a `File` node whose `doc_body` contains `hello`, plus heading, pptx-slide and invalid-ZIP cases; verify it fails with `devenv shell -- cabal test`
- [ ] 1.2 Add failing tests: the detection fallback map equals the default configuration's categories, and every default-extractor extension is in a category
- [ ] 1.3 Add failing tests for `.xml`: one `File` node per file, counted as detected, not counted as stubbed (300 `.xml` + 100 structural files → no warning)

## 2. Office

- [ ] 2.1 Extract the pure `extractDocText` from `extractDocFile` and make `extractDocFile` delegate to it; verify the existing markdown tests still pass
- [ ] 2.2 Call `extractDocText officePath md` in `extractOfficeFile` on successful conversion, keeping the stub for errors and empty markdown; verify 1.1 passes
- [ ] 2.3 Bump the extraction cache fingerprint for office extensions; verify a cached office stub is re-extracted on the next run

## 3. Extension lists and XML

- [ ] 3.1 Check whether pipeline runs detect `.json` on `main` today and record the finding in the PR description
- [ ] 3.2 Derive `allSupportedExtensions` from `defaultFileExtensions` and add `.json` to `fecCode`; verify 1.2 passes
- [ ] 3.3 Add `.xml` to `fecCode`, add the Domain set of file-level formats, build the `File` node for them in the extract stage and exclude them from `stubCoverage`; verify 1.3 passes

## 4. Integration

- [ ] 4.1 Update `docs/reference/supported-file-types.md` (office row no longer "best-effort stub", `.xml` row, `.json` row); verify the page matches the new behaviour
- [ ] 4.2 Run both #163 repros and verify: the docx graph holds content from `hello`, and `GRAPH_REPORT.md` for the pom repo reports `Files detected: 2`
- [ ] 4.3 Run `devenv shell -- cabal build --flag dev && devenv shell -- cabal test` and verify both pass
