## 1. Shared plumbing

- [x] 1.1 Add `Reshape.hs` (`reshapeFor`, synthetic types, kinds, boundaries), list the synthetic types and the Nix / Lua roots in the `Convert` tables, and call `reshapeFor grammar` in `Wiring.parseWithConfiguredGrammar` before the import resolution and the conversion; verify `cabal build lib:graphos` succeeds with `-Werror`
- [x] 1.2 Bump the extraction fingerprint (`moreGrammars=…;reshape=1`); verify the new `CacheSoundnessSpec` case (the fingerprint names every new grammar revision and `reshape=1`) passes
- [x] 1.3 Replace the `nix` exception of the "binds every tree-sitter grammar named in defaultExtractors" test by the full check and add the declared-stub invariant test (every default code extension has a resolving extractor or is file-level); verify both pass

## 2. Nix (gate: the Nix scenario of the spec passes)

- [x] 2.1 Vendor `tree-sitter-nix` `fa13efe` regenerated at ABI 11 (`parser.c`, `scanner.c`, `grammar.js`, `LICENSE`, `node-types.json`), add it to `graphos.cabal` and bind `getGrammarPtr "nix"`; verify `LANGUAGE_VERSION 11` in `parser.c` and the binding test passes
- [x] 2.2 Nix rules (top-level bindings, `import` / `callPackage` of a path); verify the `MoreGrammarsSpec` Nix examples pass

## 3. Lua (gate: the Lua scenario passes)

- [x] 3.1 Vendor `tree-sitter-lua` `10fe005` regenerated at ABI 11 (CommonJS export, `\p{Control}` narrowed, supertypes hidden), route `.lua`; verify the binding and routing tests pass
- [x] 3.2 Lua rules (assigned and table-field functions, `require`); verify the `MoreGrammarsSpec` Lua examples pass

## 4. Zig (gate: the Zig scenario passes)

- [x] 4.1 Vendor `tree-sitter-zig` (maxxnino) `a80a6e9` regenerated at ABI 11, route `.zig`; verify the binding and routing tests pass
- [x] 4.2 Zig rules (`FnProto`, containers by keyword, error sets, `@import`, constants / variables, `test` blocks); verify the `MoreGrammarsSpec` Zig examples pass

## 5. Julia (gate: the Julia scenario passes)

- [x] 5.1 Vendor `tree-sitter-julia` `e0f9dcd` regenerated at ABI 11 (identifier start class narrowed), route `.jl`; verify the binding and routing tests pass and the `parser.c` compile stays under 1 GB peak memory
- [x] 5.2 Julia rules (module, function and short-form function names through `where` / return types, macro, struct / abstract / primitive types, const, `using` / `import`, `include`); verify the `MoreGrammarsSpec` Julia examples pass

## 6. Swift (gate: the Swift scenario passes)

- [x] 6.1 Vendor `tree-sitter-swift` `722a65a` regenerated at ABI 11 (emoji off, identifier classes narrowed), route `.swift`; verify the binding and routing tests pass
- [x] 6.2 Swift rules (`class_declaration` by keyword, protocol, typealias, init, import); verify the `MoreGrammarsSpec` Swift examples pass

## 7. Dart (gate: the Dart scenario passes)

- [x] 7.1 Vendor `tree-sitter-dart` `0038280` regenerated at ABI 11, route `.dart`; verify the binding and routing tests pass
- [x] 7.2 Dart rules (signature + body merged, constructors, mixin, extension, top-level variables, `import` / `export` / `part`); verify the `MoreGrammarsSpec` Dart examples pass

## 8. Objective-C (gate: the Objective-C scenario passes)

- [x] 8.1 Vendor `tree-sitter-objc` `181a81b` over tree-sitter-c `v0.23.4` regenerated at ABI 11 (local `c-grammar.js`, identifier classes narrowed, supertypes hidden), route `.m` / `.mm`, add both to `cFamilyExtensions` and resolve `objc` includes with the C resolver; verify the binding and routing tests pass
- [x] 8.2 Objective-C rules (interface / implementation / protocol, categories, selectors, properties, `@import`); verify the `MoreGrammarsSpec` Objective-C examples, including the `#import` edge to the sibling header, pass

## 9. PowerShell (gate: the PowerShell scenario passes)

- [x] 9.1 Vendor `tree-sitter-powershell` `65ea691` regenerated at ABI 11 (CommonJS export), route `.ps1` / `.psm1` and list `.psm1` as code; verify the binding and routing tests pass
- [x] 9.2 PowerShell rules (function / filter, class, methods, properties, enum, `Import-Module`, `using module`, dot-sourcing); verify the `MoreGrammarsSpec` PowerShell examples pass

## 10. Review fixes (#391)

- [x] 10.0a A definition whose name is missing or blank is no node (Zig `const = struct {};`, `pub fn (x: i32) void {}`); verify the `review fixes (#391)` Zig example passes
- [x] 10.0b Lua function expressions renamed `lua_function_body`, so no anonymous `Function` at any granularity; verify the fine-granularity Lua example passes
- [x] 10.0c `.m` files recognised as MATLAB or Mercury get their module node only (content sniff); verify the MATLAB function / classdef / script and Mercury examples pass and the Objective-C one still yields its method
- [x] 10.0d Absolute and drive-letter import paths go to `external:<path>`; Nix `import ./dir` targets `dir/default.nix`; tree-sitter-c's license vendored as `LICENSE.tree-sitter-c`; the no-warning scenario asserts on captured logs; fingerprint `reshape=2`; verify the corresponding examples pass

## 11. Docs and verification

- [x] 11.1 `vendor/README.md` rows and notes per grammar (revision, edits, known limits), `docs/reference/supported-file-types.md`, `CHANGELOG.md` Unreleased; verify the docs tests (`DocsSpec`) pass
- [x] 11.2 Pipeline run on a tree holding one file per new extension logs no `No grammar for` and no missing-grammar warning, and every file has a `Module` node (spec: declared-stub requirement, second scenario)
- [x] 11.3 `devenv shell -- bash -c 'cabal build all && cabal test graphos-test'` passes; `openspec validate remaining-language-grammars --strict` passes
