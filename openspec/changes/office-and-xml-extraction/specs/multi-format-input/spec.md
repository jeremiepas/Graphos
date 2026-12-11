## ADDED Requirements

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
