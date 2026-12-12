## 1. Configuration (Domain)

- [x] 1.1 Add `SummarizationConfig` with defaults (`provider: none`, `max_tokens: 100`, `timeout_seconds: 10`) and parse the `summarization` section; check: config tests for absent, `none` and fully specified sections, including `${VAR}` in `api_key`

## 2. Pure logic (UseCase)

- [x] 2.1 Write failing tests for the fallback order (provided, llm, answer_excerpt, question) as a pure function over the inputs and the provider result
- [x] 2.2 Implement the summary-choice function and the prompt builder (question plus answer truncated to a fixed budget, result capped at `max_tokens`); check: tests from 2.1 pass and a prompt snapshot test

## 3. LLM call (Infrastructure)

- [x] 3.1 Add a chat-completion call taking system prompt, `max_tokens` and timeout, and re-express `callLLM` through it with today's constants; check: existing labelling tests pass unchanged
- [x] 3.2 Add `lpSummarize` to `LLMPort` and to the production port; check: `cabal build --flag dev` passes

## 4. MCP wiring

- [x] 4.1 Accept `answer` in `add_conversation`, apply the summary choice, return `summary_source`, and update the tool description; check: MCP tests for all five scenarios of `specs/mcp-server/spec.md` with a stub port
- [x] 4.2 Run `devenv shell -- cabal test graphos-test` and `openspec validate conversation-summarization --strict`; check: both pass
