# cluster-composition Specification

## Purpose
Record what each community is made of (members by file type, dominant kind, mixed ratio, code-to-doc links), persist it in graph.json and the community aggregates, and give it to the labeling prompt so mixed clusters are named after their shared concept.

## Requirements

### Requirement: CommunityComposition record

The system SHALL define a `CommunityComposition` record with fields:
`ccCodeCount :: Int`, `ccDocCount :: Int`, `ccOtherCount :: Int`,
`ccDominantKind :: Maybe Text`, `ccMixedRatio :: Double`, `ccCodeDocEdges :: Int`.
`ccMixedRatio` SHALL be `min(code,doc) / max(code,doc)` (0 when max is 0, 1 when balanced).
`ccDocCount` SHALL count `DocFile`, `PaperFile`, and `OfficeFile` nodes together (doc-like
corpora). `ccOtherCount` SHALL count `ImageFile`, `VideoFile`, `AudioFile`. The record SHALL
have `ToJSON` and `FromJSON` instances.

#### Scenario: Pure-code community
- **WHEN** a community has 10 `CodeFile` nodes and 0 doc-like nodes
- **THEN** `ccCodeCount = 10`, `ccDocCount = 0`, `ccOtherCount = 0`, `ccMixedRatio = 0.0`

#### Scenario: Balanced mixed community
- **WHEN** a community has 8 `CodeFile` nodes and 8 `DocFile` nodes
- **THEN** `ccMixedRatio = 1.0`

#### Scenario: Paper counted as doc
- **WHEN** a community has 6 `CodeFile` nodes and 3 `PaperFile` nodes
- **THEN** `ccDocCount = 3` (paper counts as doc-like), `ccMixedRatio = 0.5`

### Requirement: Compositions computed post-clustering

The pipeline SHALL compute `Map CommunityId CommunityComposition` for every community after
Leiden runs, counting members by `FileType`, deriving `ccDominantKind` from the most frequent
`nodeKind` among members (ignoring `Nothing` kinds), and counting `References` edges inside
the community that cross `CodeFile`↔doc-like (`DocFile`/`PaperFile`/`OfficeFile`). The result
SHALL be persisted to `graph.json` under a `compositions` key.

#### Scenario: Composition counts match membership
- **WHEN** community 483 has 12 code + 4 doc + 0 other members and 3 `References` edges
  crossing code↔doc inside the community
- **THEN** the persisted composition for 483 is
  `{ "code": 12, "doc": 4, "other": 0, "dominant_kind": "function", "mixed_ratio": 0.33, "code_doc_edges": 3 }`

#### Scenario: Cross-type edge count excludes non-references edges
- **WHEN** community 483 has 3 `References` edges crossing code↔doc and 5 `contains` edges
  crossing code↔doc
- **THEN** `ccCodeDocEdges = 3` (only `References` edges counted)

#### Scenario: Dominant kind ignores Nothing
- **WHEN** a community has 5 nodes with `nodeKind = Just "function"`, 3 with
  `nodeKind = Nothing`, and 2 with `nodeKind = Just "module"`
- **THEN** `ccDominantKind = Just "function"` (most frequent non-Nothing kind)

#### Scenario: Legacy graph loads without compositions
- **WHEN** `graph.json` has no `compositions` key
- **THEN** the loader returns an empty compositions map and queries succeed without error

### Requirement: Composition data available to the viewer

The graph viewer is owned by the separate `graphos-studio` frontend (the in-repo viewer was
removed by split-graphos-studio, #282); graphos SHALL supply the data the viewer needs to render
a composition badge (code count, doc count, cross-type edge count, e.g. `🔧 12 / 📄 4 / 🌉 3`)
on community dots and drill-down headers, and SHALL NOT ship viewer rendering code. The
`compositions` key of `graph.json` SHALL carry one record per community, and every community
aggregate of the HTML document payload SHALL carry a `composition` field holding that
community's record. When compositions are absent (legacy graph), the payload `composition`
field SHALL be `null` so the viewer omits the badge (no error, no placeholder).

#### Scenario: Payload carries the composition record
- **WHEN** the HTML payload is built for a graph whose compositions include community 483
- **THEN** the aggregate for 483 has a `composition` field equal to the persisted
  composition record (`code`, `doc`, `other`, `dominant_kind`, `mixed_ratio`, `code_doc_edges`)

#### Scenario: Canonical aggregate reflects the composition
- **WHEN** community aggregates are computed for a graph with compositions
- **THEN** each aggregate's `dominant_kind`, `mixed_ratio` and `code_doc_edges` equal the
  community's composition, instead of placeholder values

#### Scenario: Legacy graph yields a null composition
- **WHEN** the HTML payload is built for a graph without compositions
- **THEN** each aggregate's `composition` field is `null` and the payload builds without error
