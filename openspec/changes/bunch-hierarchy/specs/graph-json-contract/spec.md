## ADDED Requirements

### Requirement: community_hierarchy top-level section

`graph.json` SHALL carry an optional top-level section `community_hierarchy` when a Bunch hierarchy
with more than one level was built. It SHALL hold the level whose clusters are the communities
(`community_level`) and a list `levels`, lowest first, where each entry has its number (`level`),
its number of clusters (`clusters`), its MQ (`mq`), and `parents`: for every cluster id of the
level, the id of the cluster that contains it at the next level (absent on the last level). The
section SHALL be absent when one level was built. A reader SHALL treat an absent section as "no
hierarchy" and SHALL load a graph that has the section without needing it; the reader and the
writer SHALL agree on its keys (requirement "Reader and writer key sets are symmetric").

#### Scenario: A graph with three levels

- **WHEN** a build keeps three levels with 45, 14 and 5 clusters and uses level 1 for the
  communities
- **THEN** `community_hierarchy.community_level` is 1, `levels` has three entries with those cluster
  counts, the first has 45 entries in `parents` with values below 14, the second 14 with values
  below 5, and the third has no `parents`

#### Scenario: A graph with one level

- **WHEN** a build uses Bunch with the default options
- **THEN** `graph.json` has no `community_hierarchy` key

#### Scenario: An older reader and a newer graph

- **WHEN** a graph that has the section is loaded by `graphos query`
- **THEN** the load succeeds and the query answers as it does without the section

#### Scenario: The cluster of a file at any level

- **WHEN** a file node has community 12 in a graph whose `community_level` is 1
- **THEN** its cluster at level 2 is `levels[0].parents["12"]`, and at level 3 the parent of that
