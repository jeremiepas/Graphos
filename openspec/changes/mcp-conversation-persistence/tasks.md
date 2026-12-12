## 1. Conversation files (Infrastructure)

- [x] 1.1 Write front-matter values as JSON strings and parse them back with Aeson, still accepting today's unescaped files; check: round-trip QuickCheck property over arbitrary `Text` fields plus a fixture of a current-format file
- [x] 1.2 Switch `saveConversationToFile` to `writeTextFileAtomic`; check: test that the target path never exists in a partial state (write to a read-only directory fails without leaving a file)
- [x] 1.3 Make `loadConversationsFromDir` return parsed conversations plus the names of rejected files (`LoadedConversations`; it also tested the directory with `doesFileExist` and so never loaded anything — fixed); check: test with one valid and one invalid file

## 2. Startup restore (UseCase/Infrastructure)

- [x] 2.1 Add a pure restore function (`UseCase.LiveGraph.restoreConversations`, batched via `addConversationsToState`) that folds conversations into the #5 overlay (`lgOverlay`) keeping every reference and letting `historyView` leave out edges to unknown node ids, returning their count; check: unit test for the "Dangling reference after re-extraction" scenario
- [x] 2.2 Call it at startup (`openMcpServerFromFile`, used by every file entry point), replacing `enrichWithChatHistory`, and report restored, dropped and rejected counts on stderr; check: MCP test for "Corrupt conversation file"
- [x] 2.3 Store the memory directory in the server state (`msMemDir`, present since #346) and remove every use of `defaultMCPMemoryDir` from the request path; check: grep shows `defaultMCPMemoryDir` only in the fallback entry points (`startMCPServerFromFile`, `startMCPServerFromFileOn`, `startMCPServer`)
- [x] 2.4 Make `app/Main.hs` pass `<effective output dir>/memory` (`mcpMemoryDir outputDir` to `startMCPServerFromFileWith`); check: test for "Configured output directory"

## 3. Tool behaviour

- [x] 3.1 Generate unique conversation ids under the write lock (#346's `_2`, `_3` suffixes, now also skipping ids whose file exists; design D5); check: test for "Two conversations in one second"
- [x] 3.2 Make `conversation_history` answer from the live state only and return `from_disk` as an empty list; update the tool description; check: test that history results do not change when a file is deleted from disk mid-session
- [x] 3.3 Add a restart test (session 1 adds, session 2 selects with history); check: scenario "Conversation from a previous session is selectable" passes

## 4. Verification

- [x] 4.1 Run `devenv shell -- cabal test graphos-test` and `openspec validate mcp-conversation-persistence --strict`; check: both pass

## 5. Review follow-ups (PR #349)

- [x] 5.1 Decide the file format once per file: the writer emits `format: 2`, only marked files are JSON-decoded, unmarked files use the legacy rules for every field; check: legacy-writer QuickCheck round-trip and backslash fixture
- [x] 5.2 Restore multi-line legacy values (a `---` line in a summary included) and reject a front matter without `timestamp`/`relevant_nodes`; check: fixtures produced by the pre-#349 writer, startup test with a half front matter
- [x] 5.3 Claim new conversation files with an exclusive create (hard link from the temp file, next suffix on EEXIST); check: pre-created target test and 16 racing writers
- [x] 5.4 Pass `limit` through `queryConversationsFromCommunity`; check: limit 12 and 50 over 15 conversations, default 10
- [x] 5.5 Keep `convRelevantNodes` on restore, count dangling references only; check: re-created node regains its edge, node list unchanged across a restart
- [x] 5.6 Ignore a leading UTF-8 BOM; check: both formats, from disk
- [x] 5.7 Remove the caller-less `startMCPServer`
- [x] 5.8 `app/Main.hs` resolves the output directory with `resolveOutputDir`; check: `-o` wins over `output:` for the memory directory
