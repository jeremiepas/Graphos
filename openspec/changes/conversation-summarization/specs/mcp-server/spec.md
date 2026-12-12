## ADDED Requirements

### Requirement: Conversation summary generation
Tool `add_conversation` SHALL accept an optional `answer :: String` in addition to `question`, `answer_summary` and `source_nodes`. The stored summary SHALL be chosen in this order: (1) `answer_summary` when non-empty (`summary_source = "provided"`); (2) when `answer` is non-empty and a summarisation provider is configured, the summary returned by that provider for the question and answer, trimmed and capped at the configured `max_tokens` (`summary_source = "llm"`); (3) when `answer` is non-empty, its first 200 characters (`summary_source = "answer_excerpt"`); (4) otherwise the question text (`summary_source = "question"`). A provider failure or a call exceeding `timeout_seconds` SHALL fall through to the next rule and SHALL NOT fail the tool call. The response SHALL include `summary_source` and the chosen `summary`, plus `summary_fallback_reason` (`provider_error`, `timeout` or `empty_reply`) when the provider was asked but its reply was not used, and the stored conversation file SHALL hold the chosen summary. The provider call SHALL be bounded by the shorter of `timeout_seconds` and the call's request timeout. The summarisation provider SHALL be configured under `summarization` in `graphos.yaml`, with `provider: none` as the default; with `provider: none` no question or answer text SHALL be sent.

#### Scenario: Provided summary wins
- **WHEN** client calls `add_conversation` with a non-empty `answer_summary` and a non-empty `answer` while a provider is configured
- **THEN** the stored summary SHALL equal `answer_summary`, no provider call SHALL be made, and `summary_source` SHALL be `"provided"`

#### Scenario: LLM summary
- **WHEN** client calls `add_conversation` with an empty `answer_summary` and an `answer`, and the configured provider returns `Auth goes through LoginService.`
- **THEN** the stored summary SHALL be `Auth goes through LoginService.` and `summary_source` SHALL be `"llm"`

#### Scenario: No provider configured
- **WHEN** `summarization.provider` is `none` and client calls `add_conversation` with an empty `answer_summary` and an `answer` of 500 characters
- **THEN** the stored summary SHALL be the first 200 characters of the answer and `summary_source` SHALL be `"answer_excerpt"`

#### Scenario: Provider failure
- **WHEN** the configured provider returns an error or exceeds `timeout_seconds` for a call with an empty `answer_summary` and an `answer`
- **THEN** the tool SHALL still succeed, with `summary_source = "answer_excerpt"`

#### Scenario: Question-only conversation
- **WHEN** client calls `add_conversation` with only `question`
- **THEN** the stored summary SHALL equal the question and `summary_source` SHALL be `"question"`
