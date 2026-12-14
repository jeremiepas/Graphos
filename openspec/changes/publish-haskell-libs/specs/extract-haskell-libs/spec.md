## ADDED Requirements

### Requirement: Hackage publication

Each of the six extracted packages SHALL be published to Hackage by the owner
with a manual `cabal upload --publish`, in dependency order (`graphos-types`
first). No repository SHALL keep an Actions secret or a workflow that uploads
to Hackage.

#### Scenario: a package installs from Hackage
- **WHEN** `cabal install --lib graphos-leiden` is run in a clean shell with
  no Graphos checkout and no `source-repository-package` stanza
- **THEN** it resolves `graphos-leiden` and `graphos-types` from Hackage
- **AND** it does not build the `graphos` package

#### Scenario: Hackage renders the documentation
- **WHEN** a package version is published
- **THEN** its Hackage page shows the built Haddock documentation

#### Scenario: no publishing secret remains
- **WHEN** the Actions secrets and workflows of the six repositories are
  listed
- **THEN** none holds a Hackage token or uploads to Hackage

### Requirement: Graphos resolves the libraries from Hackage

Once all six packages are on Hackage, Graphos' `cabal.project` SHALL NOT
contain `source-repository-package` stanzas for them, and `graphos.cabal`
SHALL keep bounds that admit the published versions.

#### Scenario: Graphos builds without git pins
- **WHEN** `cabal build all --flag dev` runs in Graphos after the stanzas are
  removed
- **THEN** the six packages come from Hackage
- **AND** `cabal test graphos-test` passes with the same example count as
  before
