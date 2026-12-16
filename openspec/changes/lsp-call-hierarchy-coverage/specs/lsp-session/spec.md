## MODIFIED Requirements

### Requirement: Per-server session options in graphos.yaml

Each entry of the `lsp:` section of `graphos.yaml` SHALL accept these optional keys in
addition to `command`, `args` and `language_id`:

| Key | Type | Default | Effect |
|---|---|---|---|
| `initialization_options` | object | absent | sent verbatim as `initializationOptions` in `initialize` |
| `timeout_seconds` | integer > 0 | 300 | initialize timeout for this server |
| `call_hierarchy` | `auto`, `on`, `off` | `auto` | see the `lsp-edge-extraction` capability |
| `call_hierarchy_max_symbols` | integer >= 0 | 0 | symbols per file asked for incoming calls; 0 means no cap |
| `max_restarts` | integer >= 0 | 1 | restarts allowed for this server in one build |

An entry without these keys SHALL behave as if each default were written. An unknown
`call_hierarchy` value, a non-positive `timeout_seconds` or a negative integer SHALL be
a configuration validation error that names the extension and the key. When several
extensions share one server command, the options of the first extension in the file
group SHALL apply to the session.

#### Scenario: Options are parsed from YAML

- **WHEN** `graphos.yaml` sets `lsp: { ".ts": { command: typescript-language-server, args: ["--stdio"], language_id: typescript, call_hierarchy: on, call_hierarchy_max_symbols: 0, timeout_seconds: 60, initialization_options: { tsserver: { maxTsServerMemory: 6144 } } } }`
- **THEN** the parsed entry SHALL have `call_hierarchy = on`, no symbol cap, a 60 second timeout, and the initialize request for that server SHALL contain `initializationOptions.tsserver.maxTsServerMemory = 6144`

#### Scenario: Omitted options keep the defaults

- **WHEN** an `lsp:` entry has only `command`, `args` and `language_id`
- **THEN** the session SHALL use `call_hierarchy = auto`, no symbol cap, a 300 second timeout, one restart, and no `initializationOptions` key in `initialize`

#### Scenario: An explicit cap is kept

- **WHEN** an `lsp:` entry sets `call_hierarchy_max_symbols: 5`
- **THEN** the session SHALL ask incoming calls for at most 5 symbols per file

#### Scenario: Invalid value is rejected at validation

- **WHEN** `graphos.yaml` sets `call_hierarchy: always` for `.ts`
- **THEN** configuration validation SHALL fail with a message that names `.ts` and `call_hierarchy`
