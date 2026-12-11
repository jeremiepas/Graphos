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

## Risks / Trade-offs

- [Answer text may contain secrets sent to a remote provider] → default
  `provider: none`; documentation states the answer is sent only when a provider
  is configured; local Ollama is the documented example.
- [Slow local model blocks the request] → `timeout_seconds` plus the
  excerpt fallback.
- [LLM returns a long or chatty summary] → trimmed and capped at `max_tokens`
  (estimated at four characters per token, as `Domain.Embedding` does).

## Verification

`devenv shell -- cabal build --flag dev`; `devenv shell -- cabal test
graphos-test` with a stub `LLMPort` returning fixed text, an error, and a delay
past the timeout, covering each scenario of `specs/mcp-server/spec.md`.
