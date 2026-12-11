# LLM Labeling

## Purpose

Label graph nodes using LLM API with configurable provider, model, and authentication.

## Requirements

### Requirement: Default labeling provider is Ollama

The system SHALL default `LabelingConfig` to `provider: "ollama"`, `model: "llama3.2"`, `apiKey: ""`, `baseUrl: "http://localhost:11434/v1"`, `batchSize: 20`. When no labeling section is provided in graphos.yaml, these defaults SHALL be used. These defaults SHALL apply to both the full pipeline (`graphos <path> --label`) and the single-file ingest pipeline (`graphos ingest <file> --label`).

#### Scenario: No labeling config in graphos.yaml

- **WHEN** no `labeling` section exists in graphos.yaml
- **THEN** `LabelingConfig` defaults to `{provider: "ollama", model: "llama3.2", apiKey: "", baseUrl: "http://localhost:11434/v1", batchSize: 20, headers: Map.empty}`

#### Scenario: Explicit OpenAI config still works

- **WHEN** graphos.yaml contains `labeling: {provider: openai, model: gpt-4o-mini, apiKey: "${OPENAI_API_KEY}", baseUrl: "https://api.openai.com/v1"}`
- **THEN** the system uses OpenAI for labeling with Bearer token auth for both the full pipeline and `graphos ingest --label`

### Requirement: LabelingConfig headers field

The system SHALL add `labelingHeaders :: Map String String` to `LabelingConfig` with default value `Map.empty`. The `FromJSON` instance SHALL parse a `headers` key from YAML as a string-to-string mapping, defaulting to empty map when absent.

#### Scenario: Labeling with custom headers in YAML
- **WHEN** graphos.yaml contains `labeling: {provider: litellm, baseUrl: "http://proxy:4000/v1", headers: {X-API-Key: "${LITELLM_KEY}"}}`
- **THEN** `callLLM` includes `-H "X-API-Key: <resolved>"` in the curl request

### Requirement: `graphos ingest --label` triggers LLM community labeling

The `graphos ingest` command SHALL accept a `--label` flag (mirroring the existing `--label` on the full pipeline, PRD §13.2). When set, the single-file ingest pipeline SHALL invoke `labelCommunities` after clustering (using the `gcLabeling` config from `graphos.yaml`, per the `llm-labeling` spec defaults) and SHALL pass the resulting `Map CommunityId Text` to `epExportAll` so both `graph.json` (`community_labels` key) and `graph.html` carry the labels. When `--label` is absent, the ingest pipeline SHALL NOT call the LLM and SHALL pass `Nothing` (preserving current behavior).

- Plan: give `graphos ingest` the same labeling capability as the full pipeline so ingested files get human-readable community labels in the frontend.
- Do: add `--label` to `ingestOpts`; thread the flag into `cfgLabel` in the `IngestCmd` handler; in `runSingleFilePipeline`, call `labelCommunities` when `cfgLabel` is set and pass the result to `epExportAll`.
- Check: the scenarios below verify the flag is wired and the labels reach both export formats.
- Act: if the LLM endpoint is unavailable, the pipeline SHALL log a warning and fall back to `Nothing` (no crash); document this in the spec.

#### Scenario: `--label` flag present on ingest

- **WHEN** `graphos ingest <file> --label` is run with a working LLM endpoint configured in `graphos.yaml`
- **THEN** the ingest pipeline calls `labelCommunities` and the resulting `graph.json` contains a non-empty `community_labels` map, and `graph.html`'s embedded `_communityAggregatesData` entries have `label` values from that map (not `"Community <id>"`)

#### Scenario: `--label` flag absent on ingest preserves current behavior

- **WHEN** `graphos ingest <file>` is run without `--label`
- **THEN** the ingest pipeline does NOT call the LLM, `graph.json` has no `community_labels` key, and `graph.html`'s community aggregates use the `"Community <id>"` fallback for `label`

#### Scenario: LLM endpoint unavailable during ingest --label

- **WHEN** `graphos ingest <file> --label` is run but the LLM endpoint is unreachable
- **THEN** the pipeline logs a labeling warning, continues the export with `Nothing` for labels, and exits successfully (non-zero exit only if extraction itself failed)

### Requirement: Composition-aware labeling prompt

The `labelPrompt` function SHALL tag each top node with its corpus kind (`(code)` or `(doc)`)
based on `nodeFileType` and SHALL include a composition summary line in the prompt. The prompt
preamble SHALL frame the task as mixed code-and-knowledge analysis and SHALL instruct the LLM
to name the concept that unifies the community rather than the most frequent word. When
compositions are absent (legacy graph without `compositions`), `labelPrompt` SHALL fall back
to today's flat list format (no tags, no split, no composition line) — graceful degradation.
Doc-like nodes (`DocFile`, `PaperFile`, `OfficeFile`) are tagged `(doc)`; media nodes
(`ImageFile`, `VideoFile`, `AudioFile`), which are neither code nor doc, SHALL be listed on a
separate `"Top other nodes:"` line tagged `(other)`, omitted when empty. A community with no
entry in a non-empty composition map SHALL be rendered in the flat format.

#### Scenario: Mixed cluster prompt
- **WHEN** `labelPrompt` is called for a community with 12 `CodeFile` + 4 `DocFile` members
  and compositions are available
- **THEN** the prompt contains a composition line like
  `"Community 483 (cohesion: 0.72, size: 16, composition: 12 code + 4 docs, 3 code↔doc links):"`
  and the top nodes are split into `"Top code nodes:"` and `"Top doc nodes:"` lines

#### Scenario: Pure-code cluster prompt
- **WHEN** `labelPrompt` is called for a community with only `CodeFile` nodes and
  compositions are available
- **THEN** the prompt shows `"Top code nodes:"` and no `"Top doc nodes:"` line; the
  composition line reads `"composition: 10 code + 0 docs"`

#### Scenario: Preamble names the unifying concept
- **WHEN** the prompt is rendered for any community with compositions available
- **THEN** the preamble contains the word "concept" or "unifies" (instructing the LLM to name
  the shared concept, not the most frequent token)

#### Scenario: Legacy graph falls back to flat prompt
- **WHEN** `labelPrompt` is called and compositions are absent (`Nothing` / empty)
- **THEN** the prompt uses today's flat list format (single "Top nodes:" line, no tags, no
  composition line) and the existing preamble — no error
