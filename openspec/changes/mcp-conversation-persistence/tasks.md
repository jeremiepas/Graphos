## 1. Conversation files (Infrastructure)

- [ ] 1.1 Write front-matter values as JSON strings and parse them back with Aeson, still accepting today's unescaped files; check: round-trip QuickCheck property over arbitrary `Text` fields plus a fixture of a current-format file
- [ ] 1.2 Switch `saveConversationToFile` to `writeTextFileAtomic`; check: test that the target path never exists in a partial state (write to a read-only directory fails without leaving a file)
- [ ] 1.3 Make `loadConversationsFromDir` return parsed conversations plus the names of rejected files; check: test with one valid and one invalid file

## 2. Startup restore (UseCase/Infrastructure)

- [ ] 2.1 Add a pure restore function that folds conversations into the #5 overlay and drops edges to unknown node ids, returning the dropped count; check: unit test for the "Dangling reference after re-extraction" scenario
- [ ] 2.2 Call it in `startMCPServerFromFileIn`, replacing `enrichWithChatHistory`, and report restored, dropped and rejected counts on stderr; check: MCP test for "Corrupt conversation file"
- [ ] 2.3 Store the memory directory in the server state and remove every use of `defaultMCPMemoryDir` from the request path; check: grep shows `defaultMCPMemoryDir` only in the fallback entry point
- [ ] 2.4 Make `app/Main.hs` pass `<effective output dir>/memory`; check: test for "Configured output directory"

## 3. Tool behaviour

- [ ] 3.1 Generate unique conversation ids under the write lock; check: test for "Two conversations in one second"
- [ ] 3.2 Make `conversation_history` answer from the live state only and return `from_disk` as an empty list; update the tool description; check: test that history results do not change when a file is deleted from disk mid-session
- [ ] 3.3 Add a restart test (session 1 adds, session 2 selects with history); check: scenario "Conversation from a previous session is selectable" passes

## 4. Verification

- [ ] 4.1 Run `devenv shell -- cabal test graphos-test` and `openspec validate mcp-conversation-persistence --strict`; check: both pass
