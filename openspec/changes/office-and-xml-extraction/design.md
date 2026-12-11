## Context

See proposal.md for the motivation. On `main` (re-verified):

- `extractOfficeFile` (`Infrastructure/Extract/Office.hs`) matches `Right _md -> extractDocFile env
  filePath`. `extractDocFile` (`Infrastructure/Extract/Markdown.hs`) reads `filePath` with
  `hGetContents'`; on a ZIP the decode throws, the handler returns `makeStubNode`, and because that
  list is non-empty the office fallback does not even apply — the result is the generic read-error
  stub. The parsing itself (`docNodes`, `docEdges`) is already pure over `(FilePath, Text)`.
- Detection in the pipeline (`UseCase/Pipeline/Core.hs`) builds its extension map from
  `gcFileExtensions`; directory-only detection (`detectFiles`, `findAllFiles`) uses the hardcoded
  `allSupportedExtensions` in `UseCase/Detect.hs`. The second list has `.json`; `fecCode` does not,
  although `defaultExtractors` has a `.json` entry. Neither has `.xml`.
- Stub coverage (`stubCoverage`, `stubCoverageWarning` in `UseCase/Extract/Core.hs`) counts every
  code file routed to `ExtractStub`.

## Goals / Non-Goals

**Goals:**
- Office documents produce the nodes the `office-extraction` spec already describes.
- `.xml` files visible at file level, without polluting the stub signal.
- One extension list.

**Non-Goals:**
- XML element structure, `tree-sitter-xml`, Maven/Gradle/Android dependency edges from XML (later,
  separate change).
- Legacy `.doc`/`.ppt` conversion quality (unchanged behaviour).
- Changing the converted-markdown format of `OfficeConvert`.

## Decisions

### D1. Extract office markdown in memory (Infrastructure)

| Option | Verdict |
|---|---|
| Expose a pure `extractDocText :: FilePath -> Text -> Extraction` from `Markdown.hs`; `extractDocFile` reads then delegates; `extractOfficeFile` calls it with `(officePath, md)` | **Chosen**: no temp file, node ids keyed on the office path, one parser |
| Write `_md` to a temporary `.md` and extract that | Rejected: ids and `source_file` would carry the temp path and need rewriting; extra IO and cleanup |
| Separate office-specific node builder | Rejected: duplicates the markdown parser the spec says to reuse |

The office path keeps its existing stub (`officeStubNode`, kind `File`, file type `OfficeFile`) for
conversion errors and empty markdown. Nodes produced from markdown keep the document file type, as
the spec does not ask otherwise.

### D2. `.xml` as a declared file-level format (Domain config + UseCase)

| Option | Verdict |
|---|---|
| `.xml` in `fecCode`, extracted as one `File` node, listed in a Domain set of file-level formats that the stub count excludes | **Chosen**: visible in the graph and the report, no false "under-represented corpus" alarm on Android repos with hundreds of layouts |
| `.xml` in `fecDoc` (markdown parser) | Rejected: `#ffffff` colour values in Android XML would become tag nodes |
| Plain stub (kind null) counted as stubbed | Rejected: trips the dominated-extraction flag on every Android/Maven repo |
| Vendor `tree-sitter-xml` now | Rejected: issue scope is detection; structure is a separate enhancement |
| New `fecData` category | Rejected: widens `FileCategory`/`FileExtensionConfig` and the YAML schema for one extension |

The file-level node is built in the UseCase from the path (no IO), like the stub node, but with
kind `File`.

### D3. One extension list (UseCase/Domain)

`allSupportedExtensions` becomes a function of `defaultFileExtensions` (same category mapping the
pipeline uses). The union of the two current lists becomes the default: `.json` is added to
`fecCode`. Implementation first re-checks whether pipeline runs currently detect `.json` through
another path (the issue says `.json` "already works"); if they do not, the release notes say that
JSON files now appear at file granularity, which is what their default extractor was written for.

| Option | Verdict |
|---|---|
| Derive the fallback map from the config defaults | **Chosen**: the config is user-overridable and already authoritative for the pipeline |
| Derive the config defaults from the Detect list | Rejected: UseCase would own a Domain default |
| Keep two lists plus a sync test | Rejected: a test catches drift after the fact; one list removes it |

## Risks / Trade-offs

- [Office documents now add many header nodes, changing clusters on doc-heavy corpora] → this is the
  specified behaviour; noted in release notes.
- [Large office files make `doc_body` large] → same budget as markdown documents; no new limit.
- [Detecting `.json` adds lock files to graphs] → lock files are already ignored by detection rules
  for generated files, and JSON is extracted at file granularity (one node per file).
- [Projects with thousands of XML files] → one node each, no edges; users can drop `.xml` through
  `file_extensions`.

## Migration Plan

Cached office extractions hold the read-error stub: the extraction cache fingerprint is bumped for
office extensions so they are re-extracted once. No format change; rollback is a revert.

## Verification

`devenv shell -- cabal build --flag dev` and `devenv shell -- cabal test` (an office extraction spec
with the minimal `.docx` built in the test, the extension-equivalence test, a coverage test with
`.xml`). End to end: the two repros of issue #163 (`docs-only/spec.docx`, `repo/pom.xml`).
