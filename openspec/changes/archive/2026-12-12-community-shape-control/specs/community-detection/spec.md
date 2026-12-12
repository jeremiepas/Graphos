## MODIFIED Requirements

### Requirement: Domain.Community — Resolution data type and defaults
The module SHALL export `data Resolution = Resolution { resGamma :: !Double, resMinSize :: !Int, resMergeInto :: !MergeStrategy, resMaxIterations :: !Int }` with `defaultResolution = Resolution { resGamma = 1.0, resMinSize = 3, resMergeInto = MergeToNeighbor, resMaxIterations = 50 }`. The build SHALL auto-tune the Leiden parameters by graph size `N`: `<1k` → gamma=1.0/minSize=3/maxIter=50; `1k–10k` → 0.8/5/30; `10k–100k` → 0.5/10/20; `100k+` → 0.4/15/12, the 100k+ row pinned to these values. Each of `--resolution`, `--min-comm-size` and `--max-leiden-iterations` SHALL override its own auto-tuned value; an absent flag SHALL leave the auto-tuned value in place. The community-count target `K(N)` of the community-shape post-pass is not part of `Resolution` (see `community-shape-control`). (PRD §5.2, §5.3)

#### Scenario: Auto-tune resolution for 50k-node graph
- **WHEN** a build clusters a graph with 50,000 nodes without resolution flags
- **THEN** the system SHALL apply `resGamma = 0.5, resMinSize = 10, resMaxIterations = 20`

#### Scenario: 100k+ row is pinned
- **WHEN** a build clusters a graph with 130,000 nodes without resolution flags
- **THEN** the system SHALL apply `resGamma = 0.4, resMinSize = 15, resMaxIterations = 12`

#### Scenario: small graphs keep the historical defaults
- **WHEN** a build clusters a graph with fewer than 1,000 nodes without resolution flags
- **THEN** the system SHALL apply `defaultResolution`

#### Scenario: CLI override of resolution
- **WHEN** user passes `--resolution 0.8 --min-comm-size 5` on a 50,000-node graph
- **THEN** the system SHALL apply `resGamma = 0.8, resMinSize = 5` and the auto-tuned `resMaxIterations = 20`
