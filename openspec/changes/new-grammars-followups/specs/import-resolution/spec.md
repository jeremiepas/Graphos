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
