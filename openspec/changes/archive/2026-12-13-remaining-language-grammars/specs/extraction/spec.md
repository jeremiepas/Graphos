## ADDED Requirements

### Requirement: Tree-sitter grammar binding for Nix

The system SHALL provide a tree-sitter language binding for the `nix` grammar, compiled at ABI
9–11, so that `getGrammarPtr "nix"` returns a valid language pointer and `.nix` files, routed to
`nix` (language id `nix`), are parsed rather than stubbed. A Nix file SHALL produce a module node;
each binding of its top-level attribute set or top-level `let` block (reached through the file's
function header, `let … in`, `with …;` and parentheses) SHALL be a `Variable` node, or a `Function`
node when its value is a function, labelled with its attribute path; `import <path>` and
`callPackage <path>` SHALL be `Import` nodes whose `imports` edge targets the repository file of a
relative path (`<path>/default.nix` when the path names a directory) and `external:<name>` for a
search path `<name>`; an absolute path SHALL target `external:<path>`. Bindings of nested attribute
sets SHALL NOT be nodes.

#### Scenario: Nix file parsed with tree-sitter
- **WHEN** a `devenv.nix` file `{ pkgs ? import <nixpkgs> {} }: let helper = x: x + 1; lib = import ./lib.nix; in { greet = name: "hi ${name}"; packages = [ pkgs.git ]; }` is extracted with no `extractors` configured
- **THEN** the extraction holds a module node for `devenv.nix`, `Function` nodes `helper` and `greet`, `Variable` nodes `lib` and `packages`, and `Import` nodes `./lib.nix` and `nixpkgs`, and no `No grammar for nix` warning is logged

#### Scenario: Nix directory and absolute imports
- **WHEN** `hosts/a.nix` holds `import ./hardware` and `import /etc/nixos/extra.nix`
- **THEN** the first `imports` edge targets `hosts/hardware/default.nix` and the second `external:/etc/nixos/extra.nix`

### Requirement: Tree-sitter grammar binding for Lua

The system SHALL provide a tree-sitter language binding for the `lua` grammar, compiled at ABI
9–11, and the default extractors SHALL route `.lua` to it (language id `lua`). A Lua file SHALL
produce a module node; `function f()`, `local function f()`, `function M.f()` and `function M:f()`
SHALL be `Function` nodes labelled with the written name (`M.f`, `M:f`), as SHALL an assignment of
one function expression (`M.add = function() end`) and a table field holding one (`{ f =
function() end }`); `require "m"` and `require("m")` SHALL be `Import` nodes for `m`. A function
expression SHALL NOT be a node of its own at any granularity (a callback passed to a call is no
definition).

#### Scenario: Lua module parsed with tree-sitter
- **WHEN** a `.lua` file holding `local json = require("dkjson")`, `local M = {}`, `function M.greet(n) end`, `local function helper() end` and `M.add = function(a, b) return a + b end` is extracted
- **THEN** the extraction holds a module node, `Function` nodes `M.greet`, `helper` and `M.add`, and an `Import` node `dkjson` with an `imports` edge to `external:dkjson`

#### Scenario: Lua function expressions at fine granularity
- **WHEN** a `.lua` file holding `M.add = function(a, b) return a + b end` and `pcall(function() return 1 end)` is extracted at `fine` granularity
- **THEN** its only `Function` node is `M.add`

### Requirement: Tree-sitter grammar binding for Zig

The system SHALL provide a tree-sitter language binding for the `zig` grammar, compiled at ABI
9–11, and the default extractors SHALL route `.zig` to it (language id `zig`). A Zig file SHALL
produce a module node; a function declaration (`fn`, `pub fn`, `extern fn`) SHALL be a `Function`
node; a declaration whose value is a `struct`, `enum`, `union` or `opaque` container SHALL be a
`Struct`, `Enum`, `Union` or `Type` node, and one whose value is an error set a `Type` node, named
by the declared identifier, with the functions of the container contained in it; any other
container-level `const` SHALL be a `Constant` node and `var` a `Variable` node; a `test "name"`
block SHALL be a `Function` node; `@import("x")` SHALL be an `Import` node, relative to the file
when `x` ends in `.zig` or `.zon` and `external:x` otherwise. A declaration whose name is missing
(a parse error such as `const = struct {};` or `pub fn (x: i32) void {}`) SHALL be no node.

#### Scenario: Zig file parsed with tree-sitter
- **WHEN** a `.zig` file holds `const std = @import("std");`, `const Point = struct { x: i32, pub fn len(self: Point) i32 { return self.x; } };`, `const Color = enum { red, green };` and `pub fn main() void {}`
- **THEN** the extraction holds a module node, a `Struct` node `Point` containing a `Function` node `len`, an `Enum` node `Color`, a `Function` node `main` and an `Import` node `std`

#### Scenario: Zig declaration without a name
- **WHEN** a `.zig` file holds `const = struct {};`, `pub fn (x: i32) void {}` and `pub fn ok() void {}`
- **THEN** its only nodes are the module node and the `Function` node `ok`: no node has an empty label or the source text as label

### Requirement: Tree-sitter grammar binding for Julia

The system SHALL provide a tree-sitter language binding for the `julia` grammar, compiled at ABI
9–11, and the default extractors SHALL route `.jl` to it (language id `julia`). A Julia file SHALL
produce a module node; `module M … end` SHALL be a `Module` node `M` containing its definitions;
`function f(…) … end` and the short form `f(…) = …` SHALL be `Function` nodes named by the callee
of their signature (`Base.show` for `Base.show(io, x) = …`, through `where` clauses and return-type
annotations); `macro m(…)` SHALL be a `Macro` node; `struct` / `mutable struct` SHALL be a `Struct`
node and `abstract type` / `primitive type` a `Type` node, named without their type parameters and
supertype; `const` SHALL be a `Constant` node; every module of `using` / `import` SHALL be an
`Import` node (leading dots of a relative module dropped), and `include("file.jl")` an `Import`
node whose edge targets `file.jl` next to the including file.

#### Scenario: Julia package file parsed with tree-sitter
- **WHEN** a `.jl` file holds `module Shapes`, `using LinearAlgebra`, `import Base: show`, `include("util.jl")`, `abstract type Shape end`, `struct Circle <: Shape r::Float64 end`, `function area(c::Circle) … end`, `perimeter(c::Circle) = 2pi * c.r` and `macro twice(ex) … end`
- **THEN** the extraction holds a `Module` node `Shapes`, a `Type` node `Shape`, a `Struct` node `Circle`, `Function` nodes `area` and `perimeter`, a `Macro` node `twice`, `Import` nodes `LinearAlgebra` and `Base`, and an `Import` node whose `imports` edge targets `util.jl` in the same directory

### Requirement: Tree-sitter grammar binding for Swift

The system SHALL provide a tree-sitter language binding for the `swift` grammar, compiled at ABI
9–11, and the default extractors SHALL route `.swift` to it (language id `swift`). A Swift file
SHALL produce a module node; `class` and `actor` SHALL be `Class` nodes, `struct` a `Struct` node,
`enum` an `Enum` node, `extension T` an `Impl` node `T`, `protocol` an `Interface` node and
`typealias` a `Type` node; `func` SHALL be a `Function` node and `init` a `Constructor` node, each
contained in its type; a stored property SHALL be a `Property` node; `import M` SHALL be an
`Import` node for `M`. Identifiers outside Latin-1 / Latin Extended-A and emoji identifiers are not
part of the vendored grammar's lexical rules.

#### Scenario: Swift file parsed with tree-sitter
- **WHEN** a `.swift` file holds `import Foundation`, `protocol Drawable { func draw() }`, `struct Point { var x: Int }`, `class View: Drawable { init() {} func draw() {} }`, `enum Color { case red }` and `extension View { func extra() {} }`
- **THEN** the extraction holds an `Import` node `Foundation`, an `Interface` node `Drawable`, a `Struct` node `Point`, a `Class` node `View` containing a `Constructor` node `init` and a `Function` node `draw`, an `Enum` node `Color` and an `Impl` node `View` containing a `Function` node `extra`

### Requirement: Tree-sitter grammar binding for Dart

The system SHALL provide a tree-sitter language binding for the `dart` grammar, compiled at ABI
9–11, and the default extractors SHALL route `.dart` to it (language id `dart`). A Dart file SHALL
produce a module node; `class` SHALL be a `Class` node, `mixin` a `Mixin` node, `enum` an `Enum`
node, `extension E on T` an `Impl` node and `typedef` a `Type` node; a top-level function, a
method, a getter and a setter SHALL be `Function` nodes whose body is part of the node (so nothing
inside the body is a node at function granularity), and a constructor (`A()`, `A.named()`,
`factory A.f()`) a `Constructor` node labelled `A` / `A.named` / `A.f`; a top-level `const`
variable SHALL be a `Constant` node and any other top-level variable a `Variable` node; `import`,
`export` and `part` SHALL be `Import` nodes, a URI without a scheme resolving relative to the file
and a `package:` / `dart:` URI to `external:<uri>`.

#### Scenario: Dart file parsed with tree-sitter
- **WHEN** a `.dart` file holds `import 'package:flutter/material.dart';`, `import 'utils.dart';`, `abstract class Shape { double area(); }`, `class Circle extends Shape { Circle(this.r); double area() => 3.14 * r * r; }`, `mixin Loud {}`, `const limit = 3;` and `void main() { print(1); }`
- **THEN** the extraction holds `Class` nodes `Shape` and `Circle`, a `Constructor` node `Circle`, `Function` nodes `area` (twice, one per class) and `main`, a `Mixin` node `Loud`, a `Constant` node `limit`, an `Import` node with an `imports` edge to `external:package:flutter/material.dart` and one with an `imports` edge to `utils.dart` in the same directory

### Requirement: Tree-sitter grammar binding for Objective-C

The system SHALL provide a tree-sitter language binding for the `objc` grammar, compiled at ABI
9–11, and the default extractors SHALL route `.m` (language id `objective-c`) and `.mm` (language id
`objective-cpp`) to it. An Objective-C file SHALL produce a module node and every node a C file
produces for its C declarations; `@interface` SHALL be a `Class` node, `@implementation` an `Impl`
node and `@protocol` an `Interface` node, a category being named `Class(Category)`; a method
declaration or definition SHALL be a `Method` node named by its full selector (`greet:with:`),
contained in its class; `@property` SHALL be a `Property` node named by its declarator;
`#import` and `#include` SHALL be resolved to repository headers like C includes, and `@import M;`
SHALL be an `Import` node for `M`. Node ids of `.m` / `.mm` files SHALL be keyed on the full file
name, so `Greeter.h` and `Greeter.m` share no id. C++ constructs of an `.mm` file are not part of
the grammar and parse to error subtrees without hiding the rest of the file. A `.m` file that holds
none of `@interface`, `@implementation`, `@protocol`, `#import` or `#include` and whose first
significant line starts with `function`, `classdef`, a `%` comment or `:- module` is MATLAB or
Mercury source: it SHALL produce its module node only.

#### Scenario: Objective-C implementation file parsed with tree-sitter
- **WHEN** `Greeter.m` holds `#import "Greeter.h"`, `@interface Greeter : NSObject - (void)greet:(NSString *)name with:(int)n; @end`, `@implementation Greeter - (void)greet:(NSString *)name with:(int)n {} @end` and `int helper(int x) { return x; }`, and `Greeter.h` is in the same directory
- **THEN** the extraction holds a `Class` node `Greeter`, an `Impl` node `Greeter` containing a `Method` node `greet:with:`, a `Function` node `helper`, and an `imports` edge to the module node of `Greeter.h`

#### Scenario: MATLAB and Mercury `.m` files
- **WHEN** a MATLAB function file, a MATLAB `classdef` file, a MATLAB script starting with a `%` comment and a Mercury module (`:- module hello.`) are extracted with the default `.m` extractor
- **THEN** each produces exactly one node, its `Module` node

### Requirement: Tree-sitter grammar binding for PowerShell

The system SHALL provide a tree-sitter language binding for the `powershell` grammar, compiled at
ABI 9–11, the file extension configuration SHALL list `.ps1` and `.psm1` as code, and the default
extractors SHALL route both to it (language id `powershell`). A PowerShell file SHALL produce a
module node; `function` and `filter` SHALL be `Function` nodes; `class` SHALL be a `Class` node
containing its methods (`Method` nodes) and properties (`Property` nodes named without `$`); `enum`
SHALL be an `Enum` node; `Import-Module m`, `using module m` and dot-sourcing (`. ./lib.ps1`,
`. "$PSScriptRoot\lib.ps1"`) SHALL be `Import` nodes, a relative path resolving relative to the
script, an absolute or drive-letter path (`C:\Scripts\x.ps1`) to `external:<path>` and a module
name to `external:<name>`.

#### Scenario: PowerShell script parsed with tree-sitter
- **WHEN** a `.ps1` file holds `Import-Module Pester`, `. "$PSScriptRoot\helpers.ps1"`, `function Get-Greeting { param([string]$Name) "hi $Name" }` and `class Point { [int]$X; [int] Len() { return $this.X } }`
- **THEN** the extraction holds a `Function` node `Get-Greeting`, a `Class` node `Point` containing a `Property` node `X` and a `Method` node `Len`, an `Import` node with an edge to `external:Pester` and an `Import` node whose `imports` edge targets `helpers.ps1` in the same directory

### Requirement: A code extension without an extractor is a declared stub

Every extension the file extension configuration lists as code SHALL either have a default
extractor whose grammar resolves (a linked grammar or a built-in extractor) or be listed as a
declared file-level extension, which produces one file node and logs no per-file warning and no
missing-grammar warning. No code extension SHALL be both detected as code and left to fail at
extraction with a `No grammar for` warning per file.

#### Scenario: Default configuration has no undeclared stub
- **WHEN** the test suite enumerates the default code extensions
- **THEN** each one has a default extractor whose grammar `getGrammarPtr` binds or a built-in extractor handles, or is a declared file-level extension (`.xml`)

#### Scenario: A repository of the formerly stubbed languages logs no grammar warning
- **WHEN** the pipeline runs with default configuration on a tree holding one `.nix`, `.lua`, `.zig`, `.jl`, `.swift`, `.dart`, `.m`, `.mm`, `.ps1` and `.psm1` file
- **THEN** the log holds no `No grammar for` warning and no missing-grammar startup warning, and every file produces a module node of kind `Module`

## MODIFIED Requirements

### Requirement: Tree-Sitter Grammar FFI Bindings for Configured Languages

`Infrastructure.Wiring.getGrammarPtr` SHALL return a valid `Ptr Language` for every grammar name that appears in the default `graphos.yaml` extractors configuration. Specifically, the following bindings SHALL be present when the corresponding Haskell package is available:

- `"ruby"` → `TSRuby.tree_sitter_ruby`
- `"java"` → `TSJava.tree_sitter_java`
- `"cpp"` → `TSCpp.tree_sitter_cpp`
- `"nix"` → `TSNix.tree_sitter_nix`
- `"markdown"` → `TSMarkdown.tree_sitter_markdown` (or the appropriate module name from the `tree-sitter-markdown` package)

The corresponding Haskell packages SHALL be added to `graphos.cabal` build-depends; a grammar with
no compatible Haskell package SHALL be vendored at ABI 9–11 and compiled into the library instead
(`vendor/`), as `cpp` and `nix` are.

#### Known Limitation: cpp and nix bindings unavailable

Resolved: `getGrammarPtr "cpp"` and `getGrammarPtr "nix"` return vendored grammars compiled at ABI
11 (see `vendor/README.md`), so `.cpp` / `.hpp` / `.c` and `.nix` files are parsed and no startup
warning names them. The one binding still absent is markdown: `getGrammarPtr "markdown"` returns `Nothing`; however, `.md`, `.rst`, and `.adoc` files are handled by the existing native markdown extractor and therefore do produce file/header/tag/wikilink nodes, not stubs.

#### Scenario: Ruby file parsed with tree-sitter
- **WHEN** a `.rb` file is processed and `grammar: ruby` is configured
- **THEN** `getGrammarPtr "ruby"` returns `Just` with a valid language pointer, and the file produces function/class/method nodes (not a stub)

#### Scenario: Nix file parsed with tree-sitter
- **WHEN** `devenv.nix` is processed and `grammar: nix` is configured
- **THEN** `getGrammarPtr "nix"` returns `Just`, no missing-grammar warning names nix, and the file produces a module node and nodes for its top-level bindings (not a stub)

#### Scenario: Java file parsed with tree-sitter
- **WHEN** a `.java` file is processed and `grammar: java` is configured
- **THEN** `getGrammarPtr "java"` returns `Just` and the file produces class/method/field nodes

#### Scenario: C++ header parsed with tree-sitter
- **WHEN** a `.hpp` file is processed and `grammar: cpp` is configured
- **THEN** `getGrammarPtr "cpp"` returns `Just` and the file produces namespace/class/function nodes (not a stub)

#### Scenario: Markdown file parsed with tree-sitter
- **WHEN** a `.md` file is processed and `grammar: markdown` is configured
- **THEN** the native markdown extractor handles the file and produces file/header/tag/wikilink nodes

### Requirement: Every default extractor resolves to a linked grammar

Every extension that `defaultExtractors` routes to tree-sitter SHALL name a grammar for which
`getGrammarPtr` returns a language pointer, or a grammar handled by a built-in extractor (markdown,
single-file components, COBOL). Extensions with no grammar SHALL be absent from
`defaultExtractors`; there is no exception.

#### Scenario: Default table is consistent with the linked grammars
- **WHEN** the test suite enumerates `defaultExtractors`
- **THEN** every tree-sitter entry has a grammar with a binding or a built-in extractor, `nix` included

#### Scenario: No per-file warning storm on a C repository
- **WHEN** the pipeline runs on a tree of 25 `.c` and 47 `.h` files with default configuration
- **THEN** no `No grammar for` warning is logged and every file produces at least one non-stub node
