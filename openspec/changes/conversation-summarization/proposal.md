## Why

Issue #8: a conversation stored without `answer_summary` keeps the placeholder
`(no summary)` (`handleAddConversation` on `main`), so `conversation_history`
and history-aware `select_context` show only the question and nothing of what
was learned. The OpenAI-compatible chat client exists
(`Infrastructure.LLM.OpenAI.callLLM`, used for community labelling) but is not
wired to conversations. The tool also has nothing to summarise: it accepts the
question and an optional summary, never the answer.

Part of the issue is already handled or moves elsewhere: summaries *are*
persisted in the `memory/` front matter today; they are lost only when a
conversation is rebuilt from a graph node (`nodeToConversation` sets `""`),
and `mcp-mutable-graph-state` replaces that path by keeping whole conversation
records in the live state. This change covers only generating the summary.

## What Changes

- `add_conversation` accepts an optional `answer` (the full answer text).
- When `answer_summary` is empty and `answer` is present, and a summarisation
  provider is configured, the server asks the LLM for a short summary of the
  question and answer and stores it.
- Fallbacks: with no provider, a failed or timed-out call, or no `answer`, the
  summary is the first 200 characters of `answer` when given, otherwise the
  question text. The `(no summary)` placeholder disappears.
- The response states how the summary was produced (`provided`, `llm`,
  `answer_excerpt`, `question`).
- New `summarization` section in `graphos.yaml`: `provider` (`none` default,
  `ollama`, `openai`, `litellm`), `model`, `base_url`, `api_key`, `headers`,
  `max_tokens` (default 100), `timeout_seconds` (default 10).

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `mcp-server`: adds the conversation-summary requirement for
  `add_conversation`.

## Impact

- `src/Graphos/Domain/Config*`: `SummarizationConfig` and YAML parsing.
- `src/Graphos/Infrastructure/LLM/OpenAI.hs`: a chat call with caller-chosen
  system prompt, `max_tokens` and timeout (today's `callLLM` hard-codes a JSON
  analyst prompt, 2000 tokens and 60 s); `callLLM` becomes a wrapper.
- `src/Graphos/UseCase/Port/LLMPort.hs`: a summarisation port function.
- `src/Graphos/UseCase/Conversation.hs`: pure prompt building and fallback.
- `src/Graphos/Infrastructure/Server/MCP.hs`: `answer` argument and wiring.
- Builds on `mcp-mutable-graph-state` for summary retention in memory; can be
  implemented independently of it.
