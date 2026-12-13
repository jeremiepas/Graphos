## Why

Issue #394 collects review findings on the grammars added for #158 (PR #391), all in the
full-pipeline extraction and import stages (`docs/workflows/01-full-pipeline`):

- **`.m` detection.** The check that recognises a MATLAB or Mercury `.m` file misses three cases:
  a file starting with a UTF-8 byte-order mark, an Octave file starting with a `#` comment, and a
  MATLAB file whose comment mentions `#include`, which is taken for an Objective-C marker. Such
  files are parsed as Objective-C and get spurious symbols.
- **Nix directory imports.** Every extension-less Nix import is treated as a directory and given
  `/default.nix`, so `import ../../etc/passwd` targets `…/passwd/default.nix`. Labels keep
  redundant segments (`././default.nix`).
- **Phantom modules.** In the new languages, a relative import of a file that does not exist
  leaves a placeholder module node. TS/JS stopped doing this in #389.
- **Imports above the scan root.** Such a target lands in different places depending on whether
  the input path was relative or absolute.

## What Changes

- `.m` detection strips a leading byte-order mark and recognises Octave `#` / `##` / `#!` comment
  first lines. It counts Objective-C markers only at the start of a line.
- A Nix import keeps its written path, with redundant `.` segments removed. The corpus import pass
  reads `<path>/default.nix` only when that file is in the corpus.
- The new languages (Nix, Zig, Dart, PowerShell, Lua, Julia) follow the TS/JS rule for relative
  imports that name no file of the corpus, and the same handling of paths above the scan root.
  This reuses the import-resolution code of #397, so it lands once #397 is merged.

## Capabilities

### New Capabilities

(none)

### Modified Capabilities

- `extraction`: `.m` recognition of MATLAB, Octave and Mercury files (an added requirement, since
  the `.m` requirement of `remaining-language-grammars` is not archived yet).
- `import-resolution`: Nix directory imports resolve against the corpus; unresolved and above-root
  relative imports of the new languages.

## Impact

- `Extract/TreeSitter/Reshape.hs` (`isForeignDotM`, `nixPath`) and
  `Extract/ImportResolution.hs` (Nix targets, the shared unresolved-import rule).
- The extraction fingerprint `reshape=` version.
- `docs/reference/supported-file-types.md` and `CHANGELOG.md`.
