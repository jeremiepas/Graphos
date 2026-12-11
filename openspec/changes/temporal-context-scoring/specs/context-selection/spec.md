## ADDED Requirements

### Requirement: Recency weighting of dated nodes
Context selection SHALL multiply the relevance score of every node that carries a capture timestamp by a recency boost `max(minBoost, maxBoost * exp(-ln(2) * ageHours / (halfLifeDays * 24)))`, where `ageHours` is the time between the timestamp and the selection's reference time, floored at 0. Nodes without a timestamp, or with one that cannot be parsed, SHALL use a factor of exactly `1.0`. Timestamps SHALL be accepted in ISO 8601 UTC form (`2026-04-17T18:00:00Z`) and in the compact form `2026-04-17T180000Z`. `halfLifeDays`, `maxBoost` and `minBoost` SHALL be read from the `temporal` section of `graphos.yaml`, defaulting to `7`, `2.0` and `0.1`. The reference time SHALL be an explicit input of the selection, so the same inputs always give the same result.

#### Scenario: Decay values at the defaults
- **WHEN** the boost is computed with the default configuration for ages of 0 hours, 24 hours, 7 days, 30 days and 60 days
- **THEN** the results SHALL be 2.0, approximately 1.81, 1.0, approximately 0.103 and 0.1 respectively (tolerance 0.005)

#### Scenario: Boost never increases with age
- **WHEN** the boost is computed for any two ages `a1 < a2` with any valid configuration
- **THEN** the boost at `a1` SHALL be greater than or equal to the boost at `a2`

#### Scenario: Recent conversation ranks above an old one
- **WHEN** `select_context` runs with `include_history=true` on a graph holding two conversations that match the query equally, captured 1 day and 60 days before the reference time
- **THEN** the 1-day-old conversation SHALL rank above the 60-day-old one

#### Scenario: Code-only selection unchanged
- **WHEN** `select_context` runs with `include_history=false` on a graph whose code nodes carry no timestamps
- **THEN** the selected nodes and their order SHALL be identical to the selection computed without recency weighting

#### Scenario: Future timestamp
- **WHEN** a node's timestamp is later than the reference time
- **THEN** its boost SHALL equal `maxBoost`
