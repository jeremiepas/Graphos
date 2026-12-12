## ADDED Requirements

### Requirement: Office documents are extracted from their converted markdown

When the conversion of a `.docx`, `.pptx` or `.xlsx` file to markdown succeeds, the system SHALL
extract graph nodes from that converted markdown text, held in memory, with the same document parser
used for `.md` files. The system SHALL NOT read the original office file as text. Every produced
node SHALL carry the office file's path as `source_file` and in its id, so that node identity does
not depend on any temporary file. The file node's `doc_body` SHALL be the converted markdown. A
conversion that returns an error, or a document whose converted markdown is empty, SHALL still
produce the single office stub node and a warning, as today.

#### Scenario: Minimal docx yields its text, not a read-error stub
- **WHEN** a `.docx` whose only paragraph is `hello` (the repro of issue #163) is extracted
- **THEN** the extraction holds a file node with kind `File` whose `doc_body` contains `hello`, and no `stub (read error)` line is logged

#### Scenario: Headings of a docx become header nodes
- **WHEN** a `.docx` has paragraphs styled `Heading 1` "Install" and `Heading 2` "Linux"
- **THEN** the extraction holds `Header` nodes `Install` and `Linux` contained in the file node, each with `source_file` equal to the `.docx` path

#### Scenario: Slides of a pptx
- **WHEN** a `.pptx` with two slides is extracted
- **THEN** the extraction holds header nodes `Slide 1` and `Slide 2`

#### Scenario: Conversion failure still stubs
- **WHEN** a `.docx` is not a valid ZIP archive
- **THEN** the extraction holds exactly one stub node for the file and a warning is logged
