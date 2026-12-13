## ADDED Requirements

### Requirement: MATLAB, Octave and Mercury `.m` files are not read as Objective-C

A `.m` file SHALL be extracted at file level (its module node only) when no line of it starts,
after leading whitespace, with `@interface`, `@implementation`, `@protocol`, `#import` or
`#include`, and its first non-blank line, after an optional UTF-8 byte-order mark, starts with
`function`, `classdef`, a `%` comment, an Octave comment (`#` alone or followed by a space, `#` or
`!`) or `:- module`. A marker that appears elsewhere in a line (inside a comment) SHALL NOT make the
file Objective-C. Any other `.m` file SHALL be extracted with the Objective-C grammar.

#### Scenario: MATLAB function after a byte-order mark
- **WHEN** a `.m` file starts with U+FEFF followed by `function y = f(x)`
- **THEN** it produces exactly one node, its `Module` node

#### Scenario: Octave comment first line
- **WHEN** a `.m` file starts with `# Octave script` or `## -*- texinfo -*-`
- **THEN** it produces exactly one node, its `Module` node

#### Scenario: Marker inside a comment
- **WHEN** a `.m` file starts with `% uses #include <stdio.h> semantics` followed by `function f()`
- **THEN** it is extracted at file level, not as Objective-C

#### Scenario: Objective-C file with a leading comment
- **WHEN** a `.m` file starts with `// header` followed by a line `#include <stdio.h>`
- **THEN** it is extracted with the Objective-C grammar
