## ADDED Requirements

### Requirement: Tree-sitter grammar binding for shell scripts

The system SHALL provide a tree-sitter language binding for the `bash` grammar, compiled at ABI
9–11, so that `getGrammarPtr "bash"` returns a valid language pointer. The file extension
configuration SHALL list `.sh`, `.bash` and `.zsh` as code, and the default extractors SHALL route
them, and every extensionless file detected as shell by its shebang, to tree-sitter with grammar
`bash` and language id `shellscript`. Extensionless files detected as another language SHALL use the
default extractor of that language's primary extension (`.py`, `.js`, `.rb`, `.pl`).

#### Scenario: Shell file gets a module node
- **WHEN** the pipeline runs on a tree holding `install.sh` and no `extractors` section is configured
- **THEN** `graph.json` holds a module node whose `source_file` is `install.sh`

#### Scenario: Extensionless python script uses the python extractor
- **WHEN** `bin/tool` is detected as python by its shebang
- **THEN** it is extracted with the python grammar and its `def` functions become Function nodes

### Requirement: Shell functions and calls

Tree-sitter extraction of a shell script SHALL emit a Function node for each `function_definition`,
in both the `name() { … }` and `function name { … }` forms, contained in the file's module node. It
SHALL emit a `calls` edge from the enclosing function (or the module node, for top-level commands)
to a Function node when a command's name is exactly the name of a function defined in the same file
or in a file it sources (see `import-resolution`, "Shell source resolution"). Commands naming
anything else (builtins, external programs, variables) SHALL produce no edge.

#### Scenario: Functions and an internal call
- **WHEN** `nvm.sh` defines `nvm_echo() { … }` and `function nvm_install { nvm_echo "x"; }`
- **THEN** the extraction holds Function nodes `nvm_echo` and `nvm_install` and a `calls` edge from `nvm_install` to `nvm_echo`

#### Scenario: External command yields no edge
- **WHEN** a function body runs `curl -fsSL "$url"` and no function named `curl` is defined
- **THEN** no `calls` edge is emitted for that command

#### Scenario: Call into a sourced file
- **WHEN** `test/fast/a.sh` sources `../../nvm.sh` and runs `nvm_echo hi` at top level
- **THEN** a `calls` edge goes from the module node of `test/fast/a.sh` to the `nvm_echo` node of `nvm.sh`
