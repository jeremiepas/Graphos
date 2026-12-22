## ADDED Requirements

### Requirement: Build reports the edges it drops

When Stage 3 Build drops edges whose source or target is not a node of the merged extraction, the
pipeline SHALL record for each one: edge id, relation, source id, target id, the missing end
(`source`, `target` or `both`) and the source file of the extraction that emitted it. After the
existing `Build drops:` INFO line, the pipeline SHALL log a breakdown of the dropped edges grouped
by relation and missing end, largest group first, at most 10 groups, each with its count and one
example edge id. With `--verbose`, each dropped edge SHALL be logged at DEBUG on its own line. The
pipeline SHALL write the records as JSON lines to `<output>/cache/build-drops.jsonl`, replacing any
previous file, and SHALL remove that file when nothing is dropped. The summary SHALL be a WARN when
more than half of the edges handed to Build were dropped.

#### Scenario: Breakdown names relation and missing end
- **GIVEN** an extraction with 92 `contains` edges whose source is not a node and 70 `references` edges whose target is not a node
- **WHEN** Build runs
- **THEN** the breakdown SHALL list `contains / source missing: 92` before `references / target missing: 70`, each with an example edge id

#### Scenario: Verbose lists every dropped edge
- **GIVEN** the same extraction and `--verbose`
- **WHEN** Build runs
- **THEN** 162 DEBUG lines SHALL each name one dropped edge's id, relation, source, target and source file

#### Scenario: JSONL file follows the last build
- **GIVEN** a build that dropped 162 edges wrote `cache/build-drops.jsonl`
- **WHEN** the next build into the same output drops none
- **THEN** `cache/build-drops.jsonl` SHALL not exist

#### Scenario: Majority drop warns
- **GIVEN** 154 edges handed to Build of which 142 have an unknown endpoint
- **WHEN** Build runs
- **THEN** the drop summary SHALL be logged at WARN
