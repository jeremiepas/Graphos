## Why

`extract-haskell-libs` split six libraries out of Graphos into public GitHub
repositories, and Graphos consumes them through `source-repository-package`
stanzas pinned to commits (PR #410). The work that needs the owner was split
off on 2026-12-14 so that change could be archived: nothing is on Hackage yet,
the homelab template and runners were descoped, and `graphos-types` still
carries a Hackage secret and a publish workflow from before the extraction.
Until the packages are published, every Graphos build fetches six git
repositories, and other projects cannot depend on the libraries from Hackage.

## What Changes

- Publish `graphos-types`, `graphos-leiden`, `graphos-cypher`,
  `graphos-context`, `graphos-lsp-extract` and `graphos-graph-export` to
  Hackage, in dependency order, from the tags already on GitHub.
- Drop the `source-repository-package` stanzas from Graphos' `cabal.project`
  once each package resolves from Hackage, keeping the version bounds in
  `graphos.cabal`.
- Remove the pre-existing Hackage publishing from `graphos-types`: the
  `HACKAGE_API_KEY` Actions secret, the stale `main` branch with
  `publish.yml`, the older branches with `hackage.yml`, and open PR #3.
- Optionally, if the owner wants it: a homelab `haskell-lib-template`, a
  `create-haskell-lib.sh` script and self-hosted runners for the six
  repositories.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `extract-haskell-libs`: adds the Hackage publication requirement and the
  switch of Graphos from git pins to Hackage versions.

## Impact

- Hackage: six new packages under the owner's account (manual `cabal upload`,
  as each README documents; no upload workflow and no stored secret).
- Graphos: `cabal.project` loses six stanzas; builds no longer clone git
  repositories.
- `graphos-types` repository: one secret and several branches removed, PR #3
  closed.
- Homelab (optional): template, script and runner deployments.
