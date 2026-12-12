## ADDED Requirements

### Requirement: Extensionless scripts are detected by shebang

Detection SHALL classify a file that has no extension as a code file when its first line is a
shebang (`#!`) naming a known interpreter, either directly (`#!/bin/bash`) or through `env`
(`#!/usr/bin/env bash`, `#!/usr/bin/env -S bash -e`). The interpreter's base name, with any trailing
version digits removed, SHALL select the language:

| Interpreter | Language |
|---|---|
| `sh`, `bash`, `zsh`, `dash`, `ksh` | shell (`bash` grammar) |
| `python`, `python2`, `python3` | python |
| `node`, `nodejs` | javascript |
| `ruby` | ruby |
| `perl` | perl |

An extensionless file with no shebang, an unknown interpreter, or unreadable content SHALL stay
undetected, as today. The shebang SHALL take effect only for files with no extension; a file's
extension, when present, always decides. Ignore rules and provenance classification (vendored,
generated, minified) SHALL apply to shebang-detected files as to any other.

#### Scenario: Bash script without extension
- **WHEN** the tree holds `nvm-exec` whose first line is `#!/usr/bin/env bash`
- **THEN** detection lists `nvm-exec` among the code files with language shell

#### Scenario: Python script without extension
- **WHEN** the tree holds `bin/tool` whose first line is `#!/usr/bin/python3`
- **THEN** `bin/tool` is detected as a code file with language python

#### Scenario: Extensionless file without shebang
- **WHEN** the tree holds `LICENSE` and `Makefile`, neither starting with `#!`
- **THEN** neither file is detected

#### Scenario: Extension wins over shebang
- **WHEN** `run.py` starts with `#!/bin/sh`
- **THEN** it is extracted as python
