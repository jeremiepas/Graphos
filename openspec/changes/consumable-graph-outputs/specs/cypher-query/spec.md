# cypher-query (delta)

Structured output for `graphos cypher`. Today `--json` parses (it rides
`commonQueryOptsP`) and `renderCypherResultJSON` exists with unit tests — but the CLI
success path never calls it: the flag is silently ignored and output is always TSV. All
existing requirements of this capability (pattern subset, property mapping, read-only
enforcement, bounded results) are unchanged.

## ADDED Requirements

### Requirement: Structured result output

The `cypher` command SHALL honor `--json` by emitting the result as a single JSON
document on stdout (the existing `renderCypherResultJSON` shape: columns, rows,
truncation flag), and SHALL support `--format text|json|csv|tsv` as the general form
(`--json` ≡ `--format json`; the default remains the existing human text table, `text`,
for backward compatibility). In every format the result SHALL be the only stdout content —
errors and progress go to stderr. CSV SHALL quote fields containing separators per
RFC 4180; TSV SHALL be a header line plus one line per row of tab-joined plain values, with
no summary line and no truncation, tabs/newlines/backslashes in values escaped. Conflicting `--json` and
`--format` values SHALL be rejected with a clear error.

- **Plan**: The renderer exists and is tested; this wires it to the flag users can
  finally discover once `cypher --help` works (`cli-subcommand-help`).
- **Do**: Dispatch on the format in the cypher success path; add the csv renderer next to
  the existing text/JSON renderers in `UseCase/Query/Render.hs`.
- **Check**: Scenarios below.
- **Act**: If scripts need streaming for very large results, add `--format jsonl` later —
  the dispatch point is the same.

#### Scenario: JSON output is one parseable document

- **WHEN** `graphos cypher "MATCH (n) RETURN n.name" --json` runs against a graph
- **THEN** stdout parses as a single JSON document containing the column names, the rows,
  and the truncation flag — with no interleaved log lines

#### Scenario: Default stays the text table

- **WHEN** `graphos cypher "MATCH (n) RETURN n.name"` runs with no format flag
- **THEN** the output is the existing text-table rendering, unchanged

#### Scenario: TSV is plain tab-separated values

- **WHEN** a returned label contains a tab and `--format tsv` is used
- **THEN** stdout is a header line and one line per row, fields joined by tabs, the tab in
  the value escaped as `\t`, and no summary line

#### Scenario: CSV quotes separators

- **WHEN** a returned label contains a comma and `--format csv` is used
- **THEN** that field is quoted per RFC 4180 and a standard CSV parser reads the row
  correctly

#### Scenario: Errors never pollute stdout

- **WHEN** a cypher parse error occurs under `--json`
- **THEN** stdout is empty, the error is on stderr, and the exit code is non-zero
