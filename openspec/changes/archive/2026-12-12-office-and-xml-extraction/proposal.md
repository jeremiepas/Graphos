## Why

GitHub issue #163 reports two independent gaps, both re-verified on `main`:

1. **Office extraction discards its own conversion.** `extractOfficeFile`
   (`Infrastructure/Extract/Office.hs`) converts `.docx`/`.pptx`/`.xlsx` to markdown, binds the
   result to `_md`, and then calls `extractDocFile env filePath`, which reads the *original zipped
   binary* as text. The read fails and every office document becomes one stub node with no content
   (`[office] … -> stub (read error)`). The `office-extraction` spec already says the converted
   markdown "SHALL be fed through the existing `extractDocFile` pipeline"; the code does not.
2. **`.xml` is detected nowhere.** It is in neither `defaultFileExtensions` nor the second hardcoded
   list `allSupportedExtensions` (`UseCase/Detect.hs`), so `pom.xml`, `AndroidManifest.xml`,
   `web.config`-style and layout files are not even counted in the coverage report. The two lists
   have already drifted apart (`.json` is in `allSupportedExtensions`, not in `fecCode`), which is
   how such gaps go unnoticed.

## What Changes

- **Office uses the converted markdown.** The markdown text produced by the conversion is extracted
  in memory with the existing document parser; node ids and `source_file` keep the office file's
  path; the original binary is never read as text.
- **`.xml` detected, one file node per file.** `.xml` joins the code extensions and each XML file
  produces one file-level node (kind `File`), declared as a file-level format so the stub-coverage
  warning does not treat it as a failed extraction. Element-level XML structure is out of scope.
- **One extension list.** `allSupportedExtensions` is derived from `defaultFileExtensions` instead
  of being a second hand-maintained copy; a test pins the equivalence, and another checks that
  every extension with a default extractor is detectable. The drifted `.json` entry moves into
  `fecCode`, matching its existing default extractor (file granularity).

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `office-extraction`: office documents are extracted from their converted markdown, with a
  regression scenario for the read-error stub.
- `multi-format-input`: `.xml` detection and file-level representation; a single source of truth for
  detected extensions.

## Impact

- Code: `Infrastructure/Extract/Office.hs`, `Infrastructure/Extract/Markdown.hs` (expose
  extraction from text), `Domain/Config/Extraction.hs` (`fecCode`, a file-level entry for `.xml`),
  `UseCase/Detect.hs` (`allSupportedExtensions` derived), `UseCase/Extract/Core.hs` (file-level
  formats excluded from the stub count).
- Graphs of corpora with office documents gain header/slide/sheet nodes; graphs of JVM/Android/.NET
  repositories gain one node per XML file, and pipeline runs detect `.json` files if they did not
  already (see design D3).
- No new dependency. Distinct from #158 (missing grammars); real XML structure (`tree-sitter-xml`) is
  a possible follow-up.
