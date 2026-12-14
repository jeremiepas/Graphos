## 1. Scaffold the graphos-studio repository

- [x] 1.1 Create the `graphos-studio` repository (empty, with `main` branch) and set up `devenv` with the Elm toolchain (`elm`, `elm-test`, `elm-format`, `elm-review`) plus the Elm 0.19.2 pin used by `studio.yml` — `jeremiepas/graphos-studio` (public, default branch `main`); its root commit `3e323a1` adds `devenv.nix` (`elm`, `elm-test`, `elm-format`, `elm-review`, with an `enterShell` guard that fails off Elm 0.19.2) and `devenv.yaml` pinning nixpkgs `319e4cebef10cbb636c6ea392137b52ad105336a`, the same revision the monorepo's `studio.yml` used
- [x] 1.2 Extract `studio/` and `assets/viewer/` into `graphos-studio` via a history-preserving `git filter-repo` subtree split on a scratch clone; verify commit count and file provenance match the originals — **superseded, history not preserved.** `graphos-studio`'s root commit `3e323a1` is a plain copy of `graphos@1202894f` (its message says so) and no filter-repo split followed; `graphos-studio`'s `main` has since grown to 35 commits, so a history-preserving split now requires rewriting and force-pushing it, which is ruled out. Provenance instead: the `3e323a1` tree is byte-identical to `1202894f:studio/` and `1202894f:assets/viewer/` (a recursive diff shows only `README.md` differing, rewritten for the new repo), and the 13 commits that touched those paths remain in this repository's history (`git log a2ea1d44^ -- studio assets/viewer`). The check of section 1 holds: a fresh clone of `graphos-studio@facf13d` with no Haskell repo builds and tests (see 1.3)
- [x] 1.3 Move `studio.yml` CI into `graphos-studio`, retargeting `paths` and the `if: github.actor` guard; confirm `elm make --optimize`, `elm-test`, `elm-review`, the fixture-drift check, and the token lint all pass in the new repo — `graphos-studio/.github/workflows/studio.yml` added in `3e323a1` with no `studio/` prefix and no `github.actor` guard; the monorepo copy was deleted in `a2ea1d44` (#282). A fresh `git clone` of `graphos-studio@facf13d` with a fresh `ELM_HOME`, on the pinned nixpkgs: `elm` 0.19.2, `elm make --optimize` of both entries, `elm-test` 632 passed, `elm-review` no errors, `.scripts/fixture-drift-check.sh`, `.scripts/mnemo-entry-check.sh` and `.scripts/studio-tweak-check.sh` all OK; its `build-and-test` job (token lint included) is green on `main`
  - Check: a fresh clone of `graphos-studio` builds and tests the studio with no Haskell repo present (D1/D5)

## 2. Extract openspec-view and keep the Haskell build green

- [x] 2.1 Create a standalone `openspec-view.cabal` (its own `base`-only package) from the `openspec-view/` sources and its test suite, preserving the module list and dependencies
- [x] 2.2 Re-wire `Graphos.CLI.Parser`'s `view` subcommand to depend on the extracted package (source-repository-package or published index) instead of the in-repo sub-library
- [x] 2.3 Remove the `openspec-view` sub-library and its test suite from `graphos.cabal`; confirm `cabal build` and `cabal test` are green
  - Check: `cabal build`/`cabal test` pass; `graphos view` still lists/renders OpenSpec artifacts (D3)

## 3. Serve the viewer at runtime

- [x] 3.1 Add a `--frontend-dir` flag to `serve` (and the static server path) in `Graphos.Infrastructure.Server.Static` so it can serve the frontend bundle (`studio/public/` + viewer assets)
- [x] 3.2 Remove `embedFile` calls and the `file-embed` viewer usage from `Graphos.Infrastructure.Export.HTML`; keep only document assembly and payload projection (no viewer CSS/JS literals)
- [x] 3.3 Remove the viewer entries from `extra-source-files` and drop the now-unused `file-embed` dependency if nothing else uses it
- [x] 3.4 Verify `graphos serve --frontend-dir <graphos-studio>/public` renders the Studio and viewer with zero CDN references and no viewer code compiled into the binary
  - Check: `cabal build` green; served document has no external `http(s)` origin; grep confirms no JS/CSS literals remain in the exporter (D2, `html-viewer-assets`)

## 4. Clean up the Haskell repository

- [x] 4.1 Remove `studio/`, `assets/viewer/`, and `openspec-view/` from the Haskell repo (after their extraction PRs land) — `studio/`, `assets/viewer/` and the in-repo `Studio CI` workflow are gone; `openspec-view/` went too once the extracted package became fetchable: `cabal.project` pulls it from `graphos-studio` as a `source-repository-package` (`67b9818b`, #280; removal in `a2ea1d44`, #282)
- [x] 4.2 Remove `elm`, `elm-test`, `elm-format`, `elm-review` from `devenv.nix` and any `studio`-related devenv/task entries
- [x] 4.3 Update `README.md` and the dev docs to point frontend setup at `graphos-studio` — new `Frontend` section in `README.md`, `Frontend (graphos-studio)` section in `CONTRIBUTING.md`
  - Check: `cabal build`/`cabal test` green; repo contains no `studio/`, `assets/viewer/`, or Elm toolchain (D5, `frontend-repository`)

## 5. Split CI and establish the contract boundary

- [x] 5.1 Remove the in-repo `studio-contract` job from `.github/workflows/haskell.yml`; keep a fixture-emission step that produces the shared `graph.json` — the job (added in `d278851f`, #49) was dropped in `84e2f0fa` and `a2ea1d44` (#282); the `fixture` job still uploads the `graphos-fixture` artifact on every run (e.g. run 49135380678 on `main@de249570`, artifact 16685657847). Its corpus now also covers the `ts-sample` and `haskell-calls` directories, so the fixture carries edges and a synthetic `External` node
- [x] 5.2 In `graphos-studio`, add a contract job that consumes the Haskell fixture through the studio decoders (reuse `generate-contract-fixtures.sh` + `elm-test`) — `graphos-studio/.github/workflows/contract.yml` (`4f7ff5a`, `e2ba4ff`) existed but only decoded a real fixture on a `repository_dispatch` or with a `GRAPHOS_CONTRACT_TOKEN` secret, neither of which existed, so every run decoded the empty placeholder. graphos-studio#39 makes every run download the newest `graphos-fixture` artifact from Graphos `main` with the run's own `GITHUB_TOKEN` (Graphos is public), drops the placeholder fallback, and relaxes one assertion the spec does not make (`source_file` on `External` nodes); its own `contract` run decoded `Graphos@de249570`'s fixture
- [x] 5.3 Wire the two repos so a `graph-json-contract` change triggers the contract check on both sides — no secret and no cross-repo dispatch: a Graphos change runs the `fixture` job, which now checks out `graphos-studio@main` and runs `elm-test tests/ContractTest.elm` over the fixtures it has just produced (a break fails Graphos CI); a `graphos-studio` change to `src/Studio/Data/**`, `tests/**` or `elm.json` runs `contract.yml` against the newest Graphos `main` fixture, and so does a daily schedule, which catches a Graphos change merged while the frontend was quiet (see D4)
  - Check: a Haskell-produced fixture decodes through the frontend decoders in `graphos-studio` CI; a contract drift fails one of the repos (D4)
