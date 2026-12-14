## 1. `.m` detection (#394 item 1)

- [x] 1.1 `isForeignDotM`: strip a leading BOM, recognise Octave `#` comment first lines, and count Objective-C markers only at line start. Verify that the `(#394)` sniff examples pass (BOM, Octave, marker in a `%` comment, Objective-C with a leading `//` comment).

## 2. Nix directory imports (#394 item 2)

- [x] 2.1 `nixPath` keeps the written path without redundant `.` segments. Verify that the label example passes (`././lib.nix` → `./lib.nix`, `./.` → `.`, `lib/x.nix` → `./lib/x.nix`).
- [x] 2.2 `ImportResolution.nixTarget` reads `<path>/default.nix` only when the corpus holds it. Verify that the corpus example passes (hardware, `./.` and `../etc/passwd`).
- [x] 2.3 Fingerprint `reshape=3`, docs and CHANGELOG. Verify that `CacheSoundnessSpec` passes.

## 3. Unresolved and above-root imports (#394 items 3-4, after #397)

- [x] 3.1 Merge origin/main with #397. Apply its unresolved-import rule to Nix, Zig, Dart, PowerShell, Lua and Julia importers (Lua has no relative path import today; the rule covers it should one appear). Verify a test where a missing `./x.zig` / `./x.dart` / `./x.ps1` / `./x.nix` / `include("x.jl")` leaves no placeholder.
- [x] 3.2 Give above-root imports of these languages the same distinct handling as #397. Verify a test where `../../x.zig` from a file at the scan root keeps a distinct target that is not in the tree.

## 4. Verification

- [x] 4.1 `devenv shell -- bash -c 'cabal build all && cabal test graphos-test'` passes, and `openspec validate new-grammars-followups --strict` passes.
