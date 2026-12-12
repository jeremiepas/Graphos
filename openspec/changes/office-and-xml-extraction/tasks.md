## 1. Tests first (check criteria)

- [x] 1.1 Add a failing office extraction spec that builds the minimal `.docx` of issue #163 in a temp dir and asserts a `File` node whose `doc_body` contains `hello`, plus heading, pptx-slide and invalid-ZIP cases; verify it fails with `devenv shell -- cabal test`
- [x] 1.2 Add failing tests: the detection fallback map equals the default configuration's categories, and every default-extractor extension is in a category
- [x] 1.3 Add failing tests for `.xml`: one `File` node per file, counted as detected, not counted as stubbed (300 `.xml` + 100 structural files → no warning)

## 2. Office

- [x] 2.1 Extract the pure `extractDocText` from `extractDocFile` and make `extractDocFile` delegate to it; verify the existing markdown tests still pass
- [x] 2.2 Call `extractDocText officePath md` in `extractOfficeFile` on successful conversion, keeping the stub for errors and empty markdown; verify 1.1 passes
- [x] 2.3 Bump the extraction cache fingerprint for office extensions; verify a cached office stub is re-extracted on the next run

## 3. Extension lists and XML

- [x] 3.1 Check whether pipeline runs detect `.json` on `main` today and record the finding in the PR description
- [x] 3.2 Derive `allSupportedExtensions` from `defaultFileExtensions` and add `.json` to `fecCode`; verify 1.2 passes
- [x] 3.3 Add `.xml` to `fecCode`, add the Domain set of file-level formats, build the `File` node for them in the extract stage and exclude them from `stubCoverage`; verify 1.3 passes

## 4. Integration

- [x] 4.1 Update `docs/reference/supported-file-types.md` (office row no longer "best-effort stub", `.xml` row, `.json` row); verify the page matches the new behaviour
- [x] 4.2 Run both #163 repros and verify: the docx graph holds content from `hello`, and `GRAPH_REPORT.md` for the pom repo reports `Files detected: 2`
- [x] 4.3 Run `devenv shell -- cabal build --flag dev && devenv shell -- cabal test` and verify both pass

## Implementation notes

- 1.1: the fixtures are built in the test (`tests/Graphos/Infrastructure/Extract/OfficeSpec.hs`, zip-archive). The cases failed first, and the failures exposed two more bugs in `OfficeConvert`, upstream of the discarded markdown: `C.content` was applied to the `w:t`/`a:t`/`v` elements instead of their text children (every conversion was empty), and `w:pStyle` was looked up as a direct child of `w:p` instead of under `w:pPr` (no heading was ever recognised). Both are fixed; the markdown format is unchanged.
- 2.3: no bump needed. Office files never go through the extraction cache: only the tree-sitter and command routes consult it (`UseCase/Extract/Core.hs`), and the office route always re-extracts. Verified by reading the dispatch and by the docx repro, which gives the content on the first run after the fix.
- 3.1: on `main`, pipeline runs did not detect `.json`: a graph of this repository had 0 nodes from `.json` files (25 tracked). After the change it has 21 (the other 4 are `vendor/` grammar files, excluded by the vendored-path rule), +21 nodes (25,729 to 25,750) and +51 edges.
- 3.2: the equivalence test also found `.pyw` (a default extractor) missing from `fecCode`; it is added. The derived fallback list now also includes `.pl`/`.pm`/`.psgi`, already in `fecCode`.
- 3.3: the file-level node is built by `makeFileLevelNode` (Domain) on the stub route (`stubRouteExtraction`); its id carries the extension (`<dirhash>_file_pom.xml`). `StubCoverage` gains `scFileLevel`, and the report prints `File-level only: N` only when N > 0.
- 4.2: `repro/docs-only/spec.docx` gives one `File` node with `doc_body` `hello\n` (before: a kind-less `code` stub); `repro/repo` (pom.xml + src/App.java) reports `Files detected: 2`, `Stubbed: 0`, `File-level only: 1`.

- Review of PR #345:
  - The stub-dominance share now divides by detected files minus file-level files, so XML does not dilute the warning. A mixed test (50 `.xml`, 40 stubbed, 10 structural) fails on the old denominator.
  - `.xlsx` text cells are resolved from `xl/sharedStrings.xml` (`t="s"`, rich-text runs joined) and from inline strings (`t="inlineStr"`).
  - Slides and sheets are ordered by their number, so `slide10` comes after `slide9`.
  - Each archive entry is capped at `maxOfficeEntryBytes` (50 MiB), checked on both the declared size and the bytes actually inflated. Above the cap, conversion fails and the file falls back to the office stub with a warning.
  - `.json` files above `maxDataFileBytes` (10 MiB) are not parsed; they get a stub node and an INFO line, and the stub is not cached.
  - The 16-bit directory-hash collision risk of file-level ids is documented.
