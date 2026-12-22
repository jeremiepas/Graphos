# mnemo in Graphos

The project's memory lives in the **`graphos`** space of the mnemo memory graph
(`http://localhost:7477`), shared with every other space and told apart by the
`space` property. The configuration is `~/.config/mnemo/graphos.yaml`; the
wrapper is `mnemo-graphos` (console on `127.0.0.1:7481`).

```bash
mnemo-graphos status
mnemo-graphos doctor
mnemo-graphos web
```

## `openspec-release`

`workflows/openspec-release.yaml` is the proposal-to-release workflow of this
repository. It registers an OpenSpec change (or reuses a complete one), has a
person accept the proposal, creates the worktree in `.worktrees/<change>` on
`openspec/<change>`, opens the draft pull request with the proposal, develops
and commits it atomically, reviews it on GitHub, gates on the review and green
CI, archives the change, squash-merges into `main`, bumps the `version:` line of
`graphos.cabal`, tags `v<version>` and lets `.github/workflows/release.yml`
publish the GitHub release, then removes the worktree and the branch.

Run it from this checkout, inside `devenv shell`, with the space configuration:

```bash
export MNEMO_CONFIG=$HOME/.config/mnemo/graphos.yaml
mnemo workflow import .mnemo/workflows/openspec-release.yaml
mnemo run openspec-release --param change=my-change --param idea='what to build'
```

The run stops at `accept-proposal` and at `approve-merge` (exit 3); approve each
with `mnemo approve RUN STEP --by NAME` and resume with `mnemo run --resume RUN`.
To start from an existing proposal, pass a change whose `openspec status` is
`4/4`; the proposal step leaves it untouched and you approve the gate once.

The mechanical work is in `scripts/mnemo/openspec-release.sh`; the delegate
target `opencode-deepseek` runs `scripts/mnemo/agent.sh`, which enters the
worktree recorded by the workflow and then runs `opencode run`. The model is the
one `~/.config/mnemo/graphos.yaml` names (`litellm/montech/Ornith-1.5-9B-Q8_0`
by default; override with `MNEMO_GRAPHOS_MODEL`).

### Conventions of this port

- **Worktree and branch.** `.worktrees/<change>` on `openspec/<change>`. The
  branch naming rule of `AGENTS.md` (`<type>/AVI-<issue>-<slug>`) applies to
  issue-scoped work; one OpenSpec change can cover several issues (for example
  `lsp-project-session` covers #293, #294 and #295), so the workflow names its
  branch after the change. No force-push, ever.
- **Checks.** `check` and `gate` run what CI runs for Haskell:
  `cabal build --flag dev`, `cabal test`, and
  `openspec validate <change> --strict`. The GitHub checks are the ones of
  `.github/workflows/haskell.yml`.
- **Release.** The version is the `version:` line of `graphos.cabal`, bumped on
  the patch component (`0.3.0.0` → tag `v0.3.0`); the tag is `v<version>`. The
  workflow pushes the tag and `verify-release` waits for
  `.github/workflows/release.yml` to publish the release.
- **Merge.** The workflow's GitHub account authors the pull request, and GitHub
  refuses a self-approval, so the squash merge falls back to `--admin` when
  branch protection asks for a review. The human gate at `approve-merge` is the
  review of record; the automated `review` step still posts its status comment,
  which `review-gate` requires.
- **Identity.** `prepare` sets a repository-local `git user.name` (taken from the
  last commit) when the checkout has none, so the commits of the run do not
  fail.

## Issue workflows: from a GitHub issue to a merged change

Four workflows take an issue a collaborator labelled **`mnemo`** to an answer, or to an OpenSpec
change implemented and merged, in the same shape as the `hlib-plan` / `hlib-build-<change>`
workflows of the Haskell libraries. All the steps live in `scripts/mnemo/issue.sh`; the agents run
through `scripts/mnemo/issue-agent.sh`.

```
issue-watch            (a timer, every 10 minutes)
  └─ an issue labelled `mnemo` waits for us → queue issue-intake
issue-intake ISSUE     read → intake → propose → publish
  ├─ questions  comment on the issue, label mnemo:waiting; the next round starts when a collaborator replies
  ├─ answer     comment on the issue, label mnemo:answered
  └─ proposal   OpenSpec change on openspec/<change>, draft pull request "Closes #ISSUE" → queue issue-plan
issue-plan CHANGE ISSUE
  tree → baseline → task-graph → check-plan → request-approval → accept-proposal (gate) → generate
issue-build-CHANGE     (generated from tasks.graph.json, never edited)
  prepare → one step per task → verify → archive → review-loop → merge-gate → merge → finish
```

- **Questions wait without holding a run.** When the intake or the proposal agent needs an answer,
  it is asked on the issue and the run ends. `issue-watch` queues the next round when a
  collaborator writes after our last comment.
- **Approval before any code.** `request-approval` comments on the pull request with links to
  proposal.md, design.md, tasks.md, the specs, tasks.graph.json and plan-check.md at the head. A
  collaborator comments `/approve` on the pull request (or approves it), and `issue-watch` approves
  `accept-proposal` for them; or approve it in the console / with
  `mnemo-graphos approve RUN accept-proposal --by NAME`.
- **Review loop with no round limit.** `review-loop` reviews the head (with the GitHub checks),
  posts the review on the pull request, and on `CHANGES` has the fix agent correct it, then
  reviews again, until a review says `CAN MERGE` or `IMPROVEMENT`. A fixer that changes nothing
  three rounds in a row fails the step: retry it with a note (`mnemo-graphos retry RUN review-loop
  --note ...`), the note reaches the agents.
- **Merge only on an allowing review.** `merge-gate` requires that the last review says `CAN MERGE`
  or `IMPROVEMENT` for the exact head, green checks and no conflict; then `merge` squash-merges.

**Trust.** The repository is public. Only an issue a collaborator labelled `mnemo` is read, and only
the comments of collaborators (OWNER, MEMBER, COLLABORATOR) reach an agent or count as an answer or
an approval; the issue body of a non-collaborator is given to the agents as data. Label an issue
`mnemo` only when you accept that its text reaches an agent with a shell.

**Models.** `GRAPHOS_MODEL` (default Ternary Bonsai 2.5 27B), per role `GRAPHOS_MODEL_INTAKE`,
`_PROPOSE`, `_PLAN`, `_CHECK`, `_TASK`, `_REVIEW`, `_FIX`, and `GRAPHOS_MODEL_FALLBACK` (for example
`claude/sonnet`) for one more try when an attempt fails. `claude/<model>` runs Claude Code.

**State.** `.git/mnemo/issues/<issue>/` (thread, decision, run keys, pull request) and
`.git/mnemo/changes/<change>/` (review rounds, CI log); the generated workflows are written to
`.git/mnemo/workflows/`.

```bash
mnemo-graphos workflow import .mnemo/workflows/issue-watch.yaml
mnemo-graphos workflow import .mnemo/workflows/issue-intake.yaml
mnemo-graphos workflow import .mnemo/workflows/issue-plan.yaml
mnemo-graphos run issue-watch           # what the timer runs
```
