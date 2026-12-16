## Context

`extract-haskell-libs` (archived 2026-12-14) delivered six public repositories,
each tagged and green on GitHub-hosted CI, and Graphos builds against them
through commit pins. Its owner-only tasks moved here. The owner ruled out
publishing from automation in that change: no secret, no upload workflow, no
homelab changes.

## Goals / Non-Goals

**Goals:** the six packages on Hackage; Graphos free of git pins; no Hackage
token left in any repository.

**Non-Goals:** changing package contents or APIs; adding an upload workflow.

## Decisions

- **D1 — Manual upload by the owner.** `cabal sdist` then
  `cabal upload --publish` from each tagged checkout. Rejected: a tag-triggered
  workflow with a stored token, because the owner chose not to store secrets.
- **D2 — Dependency order.** `graphos-types` first; then `graphos-leiden`
  and `graphos-lsp-extract`; then `graphos-cypher`, `graphos-context` and
  `graphos-graph-export`. Hackage resolves each package's dependencies against
  what is already published.
- **D3 — Version to publish.** The GitHub tags: `graphos-types` 0.2.0.0,
  `graphos-lsp-extract` 0.1.1.0, the others 0.1.0.0. The never-published
  `graphos-types` `v0.1.0.0` tag stays as it is. Rejected: renumbering to
  0.1.0.0, which would move a tag.
- **D4 — Remove the pins in one Graphos PR** after all six are published, so
  `cabal.project` never mixes git and Hackage sources for the same graph.
- **D5 — Homelab is optional.** The template, script and runners stay
  unticked until the owner wants them; library CI already runs on
  GitHub-hosted runners.

## Risks / Trade-offs

- A Hackage name could be taken before upload → check with
  `cabal list --simple` first, and rename in a new release if needed.
- Hackage builds docs asynchronously → upload docs with
  `cabal upload --documentation` if the build report fails.

## Migration Plan

Publish in D2 order, verify each install, then open the Graphos PR that drops
the pins (D4). Rollback: restore the stanzas; published versions stay.

## Open Questions

None.
