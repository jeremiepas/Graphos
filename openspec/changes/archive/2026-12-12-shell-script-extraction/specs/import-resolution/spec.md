## ADDED Requirements

### Requirement: Shell source resolution

A shell `source PATH` or `. PATH` command whose path is a literal word or a quoted string without
expansion SHALL produce one `imports` edge from the script's module node. The path SHALL resolve,
in order, against the sourcing script's directory and the repository root; when it names an existing
repository file, the edge targets that file's module node. A literal path that resolves to no
repository file SHALL target `external:<path>` and be counted as unresolved. A path containing a
parameter expansion, command substitution or glob SHALL produce no edge, except the prefixes
`"$(dirname "$0")/"`, `"${BASH_SOURCE%/*}/"` and `"$(dirname "${BASH_SOURCE[0]}")/"`, which SHALL be
read as the script's own directory.

#### Scenario: Relative source from a test
- **WHEN** `test/fast/Unit tests/nvm_echo` contains `\. ../../../nvm.sh` and `nvm.sh` is at the repository root
- **THEN** the test script's module node has an `imports` edge to the module node of `nvm.sh`

#### Scenario: Script-directory idiom
- **WHEN** `scripts/release.sh` contains `source "$(dirname "$0")/lib.sh"` and `scripts/lib.sh` exists
- **THEN** the edge targets the module node of `scripts/lib.sh`

#### Scenario: Dynamic path
- **WHEN** a script contains `. "$NVM_DIR/nvm.sh"`
- **THEN** no `imports` edge is emitted for that command
