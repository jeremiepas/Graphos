## Context

See proposal.md. `Reshape.isForeignDotM` decides, from the file content, whether a `.m` file is
read as Objective-C or at file level. `Reshape.nixPath` used to append `/default.nix` to every
extension-less Nix path, without knowing which files exist. The corpus import pass
(`Extract/ImportResolution.hs`) is the one place that sees every file of the build. It already
resolves TS/JS placeholders and drops TS/JS relative imports that name no corpus file (#389).
PR #397 extends that rule with the scan root and ignore rules, and keeps `..` above the start of a
path (`resolveDots`).

## Goals / Non-Goals

**Goals:** the three `.m` misses of #394; Nix directory imports decided by the corpus; the
new-grammar languages following the same unresolved / above-root rule as TS/JS.

**Non-Goals:** reading MATLAB statement-first scripts as MATLAB (still documented as
Objective-C); repository lookup of package imports (Lua `package.path`, Julia `LOAD_PATH`).

## Decisions

### D1. `.m` markers at line start

A marker counts only at the start of a stripped line. This is what a preprocessor directive or an
Objective-C `@` keyword looks like. A `%` or `//` comment mentioning `#include` no longer
decides. A UTF-8 BOM (U+FEFF, which the lenient decoder keeps) is dropped before the first-line
test. An Octave comment is `#` followed by a space, `#` or `!`, or `#` alone; `#import` / `#define`
are not.

Rejected: parsing the file with the Objective-C grammar and counting `ERROR` nodes. That is
costlier, and MATLAB code often parses without error.

### D2. Nix directories in the corpus pass

`nixPath` now only normalises the written path. `ImportResolution.nixTarget` tries the path, then
`<path>/default.nix`, against the corpus targets.

Rejected: checking the file system in `Reshape` / `Imports.hs`. A per-file extraction cannot see
the corpus, and the result would differ between full and watch builds.

### D3. Unresolved and above-root imports (items 3-4, after #397)

The new languages reuse #397's `droppable` predicate (scan root, ignore rules, assets) and its
above-root placeholders, rather than a second copy.

## Risks / Trade-offs

- [A Nix directory import whose `default.nix` is ignored by the scan] → stays a placeholder for
  the path as written, which is accurate about what the build saw.
