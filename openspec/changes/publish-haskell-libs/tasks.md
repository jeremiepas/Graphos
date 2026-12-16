## 1. graphos-types cleanup (owner)

- [ ] 1.1 Delete the `HACKAGE_API_KEY` Actions secret of jeremiepas/graphos-types; verify `gh secret list -R jeremiepas/graphos-types` is empty
- [ ] 1.2 Delete the stale branches `main`, `feature/AVI-603`, `AVI-1855`, `AVI-1863` and `AVI-1865` of graphos-types, and close PR #3; verify `git ls-remote --heads` lists only `master`

## 2. Hackage publication (owner, order of design D2)

- [ ] 2.1 Publish `graphos-types` 0.2.0.0 from tag `v0.2.0.0`; `cabal install --lib graphos-types` succeeds in a clean shell
- [ ] 2.2 Publish `graphos-leiden` 0.1.0.0 and `graphos-lsp-extract` 0.1.1.0
- [ ] 2.3 Publish `graphos-cypher`, `graphos-context` and `graphos-graph-export` 0.1.0.0
- [ ] 2.4 In a clean shell with no Graphos checkout: `cabal install --lib graphos-leiden graphos-cypher graphos-context graphos-lsp-extract graphos-graph-export` succeeds without building `graphos`
- [ ] 2.5 Each Hackage page shows built documentation (upload with `cabal upload --documentation` if the build report fails)

## 3. Graphos switches to Hackage

- [ ] 3.1 Remove the six `source-repository-package` stanzas from `cabal.project`; keep the `graphos.cabal` bounds
- [ ] 3.2 `cabal build all --flag dev` and `cabal test graphos-test` pass with the example count unchanged; open the PR

## 4. Homelab (optional, owner's decision)

- [ ] 4.1 `templates/haskell-lib-template/` and `scripts/create-haskell-lib.sh` in homelab, verified by scaffolding and deleting a throwaway repository
- [ ] 4.2 Self-hosted runner deployments for the six repositories in `worker-github/`, all pods `Running`
