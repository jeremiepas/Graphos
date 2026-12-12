## Context

See proposal.md for the motivation. On `main`, `add_conversation` takes
`question`, `answer_summary` and `source_nodes`; an empty summary becomes
`(no summary)`. `callLLM :: LabelingConfig -> Text -> IO (Either Text Text)`
posts to `<base>/chat/completions` through curl with a fixed system prompt
("code architecture analyst ... valid JSON"), `max_tokens = 2000` and a 60 s
timeout. The `LLMPort` record exposes `lpCallLLM` for labelling.

Agent memory is also handled by the separate mnemo tool; summarising here stays
in Graphos' MCP server because the summary is stored on the conversation node
that links to code nodes, and `add_conversation` is the only point where the
answer text is available.

## Goals / Non-Goals

**Goals:**

- A useful summary for every stored conversation, never a placeholder.
- No hard dependency on an LLM: `provider: none` is the default and is fully
  functional.
- A bounded worst-case latency for `add_conversation`.

**Non-Goals:**

- Re-summarising conversations already on disk.
- Summarising without the answer text (the question alone carries nothing to
  summarise; it is used verbatim instead).
- Streaming or asynchronous summarisation.

## Decisions

### D1 — Accept `answer` instead of summarising the question

| Option | Verdict |
| --- | --- |
| New optional `answer` argument; summarise question plus answer | **Chosen**: the only input from which a summary of "what was learned" can be produced |
| Summarise the question when the summary is empty (the issue's literal reading) | Rejected: produces a paraphrase of the question, no information gain |
| Require the calling agent to always pass a summary | Rejected: the agent often skips it, which is the observed problem |

### D2 — Dedicated chat call in Infrastructure, pure prompt in UseCase

The prompt (instructions plus question and answer, truncated to a fixed
character budget) and the fallback order are pure functions in
`UseCase.Conversation`. `Infrastructure.LLM.OpenAI` gains a chat call taking
system prompt, `max_tokens` and timeout; `callLLM` becomes that call with
today's constants, so labelling is unchanged. `LLMPort` gains
`lpSummarize :: SummarizationConfig -> Text -> IO (Either Text Text)`.
Alternative: reuse `callLLM` as is — rejected, its system prompt demands JSON
and its 60 s timeout is too long for an interactive tool call.

### D3 — Separate `summarization` config section (Domain)

A `SummarizationConfig` mirrors the connection fields of `LabelingConfig`
(provider, model, base URL, API key with `${VAR}` expansion, headers) plus
`max_tokens` and `timeout_seconds`. Alternative: reuse the `labeling` section —
rejected because labelling usually runs a larger batch model, and coupling them
would silently turn on per-call LLM traffic for anyone who configured labelling.

### D4 — Synchronous call with a short timeout

The summary is produced before the file is written, under a 10 s default
timeout. Alternative: write first and update the summary asynchronously —
rejected for now: it needs a second write path and the in-memory state would
briefly disagree with disk.

### D5 — Implementation notes (code merged after this design)

Written after `mcp-mutable-graph-state` (#346), `mcp-conversation-persistence`
(#349), `conversation-reverse-index` (#354) and `semantic-node-search` (#356)
merged; where this design predated them the code was followed:

- Summaries already survive a restart: since #349 conversations are restored
  from their `format: 2` files, not rebuilt from graph nodes, so the
  `nodeToConversation` concern of the proposal no longer applies. The summary
  is chosen before the single atomic write, so no stored file is ever
  rewritten, and `addConversationLive` keeps the overlay, reverse index,
  chat community and prepared selection contexts consistent as before.
- `add_conversation` runs without a request deadline (an interrupted write
  could leave a partial memory directory). The provider call therefore runs
  first, outside the write lock (other writers are not blocked by a slow
  model), under `System.Timeout.timeout` of the shorter of
  `timeout_seconds` and the call's request timeout (`mcp.requestTimeout`,
  lowered by `requestTimeoutMs`); curl's `--max-time` is set to
  `timeout_seconds` as a second bound.
- Provider errors follow the `catchProviderErrors` pattern of #356: a
  synchronous exception from the port is a provider error, an asynchronous
  one (the timeout, a cancellation) is re-thrown. `chatCompletion` does the
  same, so `callLLM` (labelling) now lets a caller's timeout through; its
  request is otherwise unchanged.
- The response also carries `summary` and, when the provider was asked but
  not used, `summary_fallback_reason` (`provider_error`, `timeout`,
  `empty_reply`). A blank provider reply falls through like an error.
- Config keys are snake_case (`base_url`, `api_key`, `max_tokens`,
  `timeout_seconds`) like `semantic_search:`; an unknown provider, or
  `max_tokens` / `timeout_seconds` below 1, fails the load.
- Prompt budget: question 1,000 characters, answer 6,000; the excerpt is
  taken after trimming the answer's surrounding whitespace. The provided
  summary and the question are stored verbatim.
- Review fixes (PR #359): a project `summarization:` section wins over the
  global one by presence, not by differing from the defaults, so a project
  `provider: none` is never replaced by a global provider. The same applies
  to the other sections that decide whether data leaves the machine
  (`embedding`, `labeling`, `vision`, `semantic_search`;
  `mergeGraphosConfigPresent`), where a project opt-out equal to the defaults
  was ignored before. Provider replies lose a leading `<think>` block and
  wrapping quotes or backticks before whitespace is collapsed; an unused
  provider call logs one stderr line (reason and error text); `Show
  ChatRequest` masks the API key and header values.
- The MCP server gets the provider through a `SummarizationSetup` (config
  plus optional `LLMPort`), set with `withSummarization`; `graphos --mcp`
  passes `gcSummarization` and the production port.

## Risks / Trade-offs

- [Answer text may contain secrets sent to a remote provider] → default
  `provider: none`; documentation states the answer is sent only when a provider
  is configured; local Ollama is the documented example.
- [Slow local model blocks the request] → `timeout_seconds` plus the
  excerpt fallback.
- [LLM returns a long or chatty summary] → trimmed and capped at `max_tokens`
  (estimated at four characters per token, as `Domain.Embedding` does).

## Verification

`devenv shell -- cabal build all` (`cabal.project.local` sets `flags: +dev`,
`-Werror`); `devenv shell -- cabal test graphos-test` with a stub `LLMPort`
returning fixed text, an error, an exception, a blank reply and a delay past
the timeout, covering each scenario of `specs/mcp-server/spec.md` through
`newSessionServer`/`openMcpServerFromFile` and `callTool`, including across a
restart.
