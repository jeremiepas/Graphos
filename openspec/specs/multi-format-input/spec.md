# multi-format-input Specification

## Purpose
TBD - created by archiving change graphos-product. Update Purpose after archive.

## Requirements

### Requirement: UseCase.Detect — file detection and categorization
Module `Graphos.UseCase.Detect` SHALL export `detectFiles :: FilePath -> GraphosConfig -> IO Detection` where `Detection` contains files grouped by extension and category (CodeFile, DocFile, PaperFile, ImageFile, VideoFile, AudioFile). SHALL respect `.gitignore` patterns via `Infrastructure.FileSystem.Ignore`. Module `Graphos.UseCase.Detect.Paper` SHALL handle `.pdf` file detection specifically. (PRD §3.2 Detect stage)

#### Scenario: Detect files by category
- **WHEN** `detectFiles` scans a directory containing `.hs`, `.md`, `.pdf`, `.png` files
- **THEN** files SHALL be categorized as CodeFile, DocFile, PaperFile, ImageFile respectively

#### Scenario: Respect .gitignore
- **WHEN** a `.gitignore` excludes `dist/` directory
- **THEN** `detectFiles` SHALL NOT include files from `dist/`

### Requirement: UseCase.Ingest — single file/URL ingestion
Module `Graphos.UseCase.Ingest` SHALL export `ingestFile :: FilePath -> GraphosConfig -> IO Extraction`. For code files: route to LSP/tree-sitter/stub extraction. For docs: route to LLM extraction via `Infrastructure.LLM.OpenAI`. For images: route to LLM vision extraction. For papers (.pdf): citation mining + concept extraction. For video/audio: Whisper transcription → LLM extraction. Module `Graphos.UseCase.IngestIndex` SHALL handle embedding generation via `Infrastructure.LLM.Embedding`. (PRD §11.1, workflow 10)

#### Scenario: Ingest a PDF paper
- **WHEN** `ingestFile` is called on a `.pdf` file
- **THEN** it SHALL extract citations and concepts as nodes with `Cites`/`RelatesTo` edges

#### Scenario: Ingest a URL
- **WHEN** `ingestFile` is called on a `https://` URL
- **THEN** it SHALL fetch the content via HTTP, then extract based on content type

### Requirement: Infrastructure.FileSystem.Cache — SHA256 cache
Module `Graphos.Infrastructure.FileSystem.Cache` SHALL export: `computeHash :: FilePath -> IO Text`, `loadCached :: FilePath -> IO (Maybe (Map FilePath Text))`, `saveCached :: FilePath -> Map FilePath Text -> IO ()`, `checkSemanticCache :: FilePath -> Text -> IO (Maybe Extraction)`, `saveSemanticCache :: FilePath -> Text -> Extraction -> IO ()`. Cache files SHALL be stored in `graphos-out/cache/*.sha256`. On re-runs with `--update`, only files with changed hashes SHALL be re-extracted. (PRD §3.4, §11.2)

#### Scenario: Skip unchanged files on incremental run
- **WHEN** 95 of 100 files have unchanged SHA256 hashes
- **THEN** the system SHALL re-extract only 5 changed files and reuse cached results for the other 95

#### Scenario: Cache persists across runs
- **WHEN** a run saves SHA256 cache, then a second `--update` run starts
- **THEN** the second run SHALL load the saved cache and compare hashes

### Requirement: Infrastructure.FileSystem.Watcher — watch mode
Module `Graphos.Infrastructure.FileSystem.Watcher` SHALL export `watchDirectory :: GraphosWatchConfig -> FilePath -> (Event -> IO ()) -> IO ()`. Uses `fsnotify` for recursive directory watching. `data GraphosWatchConfig = GraphosWatchConfig { watchDebounce :: NominalDiffTime }` (default 0.5s debounce). On file change, trigger an incremental pipeline run. (PRD §3.4, workflow 03)

#### Scenario: Watch detects modification
- **WHEN** a source file is modified during watch mode
- **THEN** the watcher SHALL detect the change within debounce interval and trigger incremental pipeline

#### Scenario: Debounce rapid changes
- **WHEN** 10 files change within 0.5 seconds
- **THEN** the watcher SHALL coalesce changes and trigger a single incremental run

### Requirement: Infrastructure.FileSystem.OfficeConvert — .docx/.xlsx → markdown
Module `Graphos.Infrastructure.FileSystem.OfficeConvert` SHALL export `convertOffice :: FilePath -> IO (Either Text Text)` that converts `.docx` and `.xlsx` files to markdown text for subsequent LLM extraction. (PRD §11.1)

#### Scenario: Convert docx to markdown
- **WHEN** `convertOffice` is called on a `.docx` file
- **THEN** it SHALL return `Right markdownText` containing the document content

### Requirement: UseCase.Merge — combine two knowledge graphs
Module `Graphos.UseCase.Merge` SHALL export `mergeGraphs :: LabeledGraph -> LabeledGraph -> LabeledGraph`. SHALL merge nodes/edges from both graphs, deduplicate by `NodeId`, and re-cluster the combined graph using Leiden. Triggered via `graphos merge <a> <b> -o <dir>`. (PRD §13, workflow 09)

#### Scenario: Merge two codebase graphs
- **WHEN** `mergeGraphs` combines two graphs with overlapping node IDs
- **THEN** duplicate node IDs SHALL be merged (richer metadata wins), edges SHALL be unioned, and the result SHALL be a valid `LabeledGraph`

### Requirement: XML files are detected and represented by a file node

The default file extension configuration SHALL list `.xml` as a code extension, and each detected
`.xml` file SHALL produce exactly one node: kind `File`, labelled with the file name, `source_file`
set to the file path, and no child nodes. `.xml` SHALL be declared a file-level format: such files
SHALL count as detected files in the extraction coverage report but SHALL NOT count as stubbed code
files, so they never trigger the stub warning or the dominated-extraction flag. A user
`file_extensions` override that omits `.xml` SHALL disable its detection, as for any extension.

#### Scenario: pom.xml appears in the graph
- **WHEN** the pipeline runs on a tree holding `pom.xml` and `src/App.java` (the repro of issue #163)
- **THEN** `graph.json` holds a node with kind `File` and `source_file` `pom.xml`, and the coverage report counts 2 detected files

#### Scenario: Many XML files do not raise the stub warning
- **WHEN** a tree holds 300 layout `.xml` files and 100 `.kt` files that all produce structure
- **THEN** no stub-coverage warning is logged

### Requirement: Detected extensions have a single source of truth

Every code path that decides whether a file is detected, and in which category, SHALL derive its
extension lists from the effective file extension configuration (`file_extensions` in `graphos.yaml`,
or its defaults). No second hardcoded extension list SHALL exist; the default fallback map used by
directory-only detection SHALL be computed from the default configuration.

#### Scenario: Fallback map equals the default configuration
- **WHEN** the test suite compares the detection fallback map with the categories of the default file extension configuration
- **THEN** they hold the same extensions per category

#### Scenario: Every default extractor extension is detectable
- **WHEN** the test suite enumerates the extensions of the default extractors (including `.json`, `.yaml`, `.yml`, `.sql`)
- **THEN** each one is listed in a category of the default file extension configuration

#### Scenario: An extension added to the configuration is detected everywhere
- **WHEN** an extension is added to the default code extensions
- **THEN** both the pipeline detection and directory-only detection classify a file with that extension as code

### Requirement: Extensionless scripts are detected by shebang

Detection SHALL classify a file that has no extension as a code file when its first line is a
shebang (`#!`) naming a known interpreter, either directly (`#!/bin/bash`) or through `env`
(`#!/usr/bin/env bash`, `#!/usr/bin/env -S bash -e`). The interpreter's base name, with any trailing
version digits removed, SHALL select the language:

| Interpreter | Language |
|---|---|
| `sh`, `bash`, `zsh`, `dash`, `ksh` | shell (`bash` grammar) |
| `python`, `python2`, `python3` | python |
| `node`, `nodejs` | javascript |
| `ruby` | ruby |
| `perl` | perl |

An extensionless file with no shebang, an unknown interpreter, or unreadable content SHALL stay
undetected, as today. The shebang SHALL take effect only for files with no extension; a file's
extension, when present, always decides. Ignore rules and provenance classification (vendored,
generated, minified) SHALL apply to shebang-detected files as to any other.

#### Scenario: Bash script without extension
- **WHEN** the tree holds `nvm-exec` whose first line is `#!/usr/bin/env bash`
- **THEN** detection lists `nvm-exec` among the code files with language shell

#### Scenario: Python script without extension
- **WHEN** the tree holds `bin/tool` whose first line is `#!/usr/bin/python3`
- **THEN** `bin/tool` is detected as a code file with language python

#### Scenario: Extensionless file without shebang
- **WHEN** the tree holds `LICENSE` and `Makefile`, neither starting with `#!`
- **THEN** neither file is detected

#### Scenario: Extension wins over shebang
- **WHEN** `run.py` starts with `#!/bin/sh`
- **THEN** it is extracted as python
