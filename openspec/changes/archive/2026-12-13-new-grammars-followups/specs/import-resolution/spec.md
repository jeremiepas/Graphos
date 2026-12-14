## ADDED Requirements

### Requirement: Nix directory imports resolve against the corpus

A Nix `import <path>` / `callPackage <path>` SHALL produce an `Import` node labelled with the
written path, without redundant `.` segments (`import ././lib.nix` → `./lib.nix`, `import ./.` →
`.`); a path without a leading `./`, `../`, `/` or `~` (`lib/x.nix`) SHALL be taken as relative.
The corpus import pass SHALL resolve the import to the corpus file at that path, else to
`<path>/default.nix` when the corpus holds that file; an extension-less path that is neither SHALL
NOT be rewritten to `<path>/default.nix`.

#### Scenario: Directory import
- **WHEN** `hosts/a.nix` holds `import ./hardware` and `import ./.`, and the corpus holds `hosts/hardware/default.nix` and `hosts/default.nix`
- **THEN** the `imports` edges of `hosts/a.nix` target the module nodes of `hosts/hardware/default.nix` and `hosts/default.nix`

#### Scenario: Extension-less file path
- **WHEN** `hosts/a.nix` holds `import ../etc/passwd` and the corpus holds no `etc/passwd/default.nix`
- **THEN** no `imports` edge of `hosts/a.nix` targets `etc/passwd/default.nix`

### Requirement: Path imports of the new grammars follow the unresolved-import rule

A relative path import from a Nix, Zig, Dart, PowerShell, Julia or Lua file that names no file of
the corpus (for Nix, neither the path nor `<path>/default.nix`) SHALL be unresolved under the
TS/JS rule: when its path lies in the scanned tree, is not ignored by the scan and names no asset,
its `imports` edge and its placeholder module node SHALL be removed and the import counted as
unresolved. A path that climbs above the scan root SHALL keep its `..` and a placeholder of its own,
distinct from any file of the tree, whether the build's input path is relative or absolute.

#### Scenario: Missing in-tree target
- **WHEN** `src/a.zig` holds `@import("missing.zig")` and the corpus has no `src/missing.zig`
- **THEN** the extraction holds no node whose source file is `src/missing.zig` and no `imports` edge to it

#### Scenario: Above-root target
- **WHEN** `src/a.dart` holds `import '../../up.dart';` in a build of `.`
- **THEN** its `imports` edge targets a placeholder whose source file is `../up.dart`

#### Scenario: Existing target
- **WHEN** `src/a.ps1` dot-sources `./b.ps1` and the corpus holds `src/b.ps1`
- **THEN** its `imports` edge targets the module node of `src/b.ps1`
