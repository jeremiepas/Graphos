-- | FFI bindings for tree-sitter grammars vendored under @vendor/@.
--
-- These languages have no Hackage @tree-sitter-*@ package, so their C/C++
-- sources are compiled directly into the library (see the @c-sources@ /
-- @cxx-sources@ stanzas in @graphos.cabal@). The bundled tree-sitter runtime
-- (Haskell @tree-sitter-0.9@) only accepts language ABI 9–11, so each vendored
-- @parser.c@ is pinned to (or regenerated at) ABI 11 — see @vendor/README.md@.
module Graphos.Infrastructure.Extract.TreeSitter.Vendored
  ( tree_sitter_cpp
  , tree_sitter_yaml
  , tree_sitter_sql
  , tree_sitter_perl
  , tree_sitter_c_sharp
  , tree_sitter_tsx
  , tree_sitter_c
  , tree_sitter_scala
  , tree_sitter_elixir
  , tree_sitter_bash
  , tree_sitter_hcl
  , tree_sitter_nix
  , tree_sitter_lua
  , tree_sitter_zig
  , tree_sitter_julia
  , tree_sitter_swift
  , tree_sitter_dart
  , tree_sitter_objc
  , tree_sitter_powershell
  ) where

import Foreign.Ptr (Ptr)
import TreeSitter.Language (Language)

foreign import ccall unsafe "vendor/tree-sitter-cpp/src/parser.c tree_sitter_cpp"
  tree_sitter_cpp :: Ptr Language

foreign import ccall unsafe "vendor/tree-sitter-yaml/src/parser.c tree_sitter_yaml"
  tree_sitter_yaml :: Ptr Language

foreign import ccall unsafe "vendor/tree-sitter-sql/src/parser.c tree_sitter_sql"
  tree_sitter_sql :: Ptr Language

foreign import ccall unsafe "vendor/tree-sitter-perl/src/parser.c tree_sitter_perl"
  tree_sitter_perl :: Ptr Language

foreign import ccall unsafe "vendor/tree-sitter-c-sharp/src/parser.c tree_sitter_c_sharp"
  tree_sitter_c_sharp :: Ptr Language

-- | TypeScript + JSX, from the same upstream revision as the Hackage
-- @tree-sitter-typescript 0.5.0.3@ grammar, so node types match.
foreign import ccall unsafe "vendor/tree-sitter-tsx/tsx/src/parser.c tree_sitter_tsx"
  tree_sitter_tsx :: Ptr Language

-- | C, at upstream revision @99151b1@ (2020-05-14, ABI 11).
foreign import ccall unsafe "vendor/tree-sitter-c/src/parser.c tree_sitter_c"
  tree_sitter_c :: Ptr Language

-- | Scala 2, at upstream revision @211bb72@ (2020-07-13, ABI 11).
foreign import ccall unsafe "vendor/tree-sitter-scala/src/parser.c tree_sitter_scala"
  tree_sitter_scala :: Ptr Language

-- | Elixir, @parser.c@ regenerated at ABI 11 with tree-sitter CLI 0.16.9 from
-- upstream @549a016@ (Unicode property classes narrowed, see vendor/README.md).
foreign import ccall unsafe "vendor/tree-sitter-elixir/src/parser.c tree_sitter_elixir"
  tree_sitter_elixir :: Ptr Language

-- | Bash (also serving @.sh@, @.zsh@ and shebang-detected shell scripts),
-- @parser.c@ regenerated at ABI 11 with tree-sitter CLI 0.16.9 from upstream
-- @v0.25.1@ (@a06c2e4@); @grammar.js@ and @scanner.c@ unmodified.
foreign import ccall unsafe "vendor/tree-sitter-bash/src/parser.c tree_sitter_bash"
  tree_sitter_bash :: Ptr Language

-- | HCL (serving @.tf@, @.tfvars@ and @.hcl@), @parser.c@ regenerated at ABI
-- 11 with tree-sitter CLI 0.16.9 from upstream @64ad627@ (identifier
-- Unicode property classes narrowed, see vendor/README.md); @scanner.c@
-- unmodified.
foreign import ccall unsafe "vendor/tree-sitter-hcl/src/parser.c tree_sitter_hcl"
  tree_sitter_hcl :: Ptr Language

-- The grammars below (remaining-language-grammars) have every @parser.c@
-- regenerated at ABI 11 with tree-sitter CLI 0.16.9 from the pinned upstream
-- @grammar.js@ kept next to @src/@; the edits a grammar needed to generate
-- with that CLI are listed in vendor/README.md.

-- | Nix, from upstream @fa13efe@ (nix-community/tree-sitter-nix).
foreign import ccall unsafe "vendor/tree-sitter-nix/src/parser.c tree_sitter_nix"
  tree_sitter_nix :: Ptr Language

-- | Lua 5.1–5.4, from upstream @10fe005@ (tree-sitter-grammars/tree-sitter-lua).
foreign import ccall unsafe "vendor/tree-sitter-lua/src/parser.c tree_sitter_lua"
  tree_sitter_lua :: Ptr Language

-- | Zig, from upstream @a80a6e9@ (maxxnino/tree-sitter-zig).
foreign import ccall unsafe "vendor/tree-sitter-zig/src/parser.c tree_sitter_zig"
  tree_sitter_zig :: Ptr Language

-- | Julia, from upstream @e0f9dcd@ (tree-sitter/tree-sitter-julia).
foreign import ccall unsafe "vendor/tree-sitter-julia/src/parser.c tree_sitter_julia"
  tree_sitter_julia :: Ptr Language

-- | Swift, from upstream @722a65a@ (alex-pinkus/tree-sitter-swift).
foreign import ccall unsafe "vendor/tree-sitter-swift/src/parser.c tree_sitter_swift"
  tree_sitter_swift :: Ptr Language

-- | Dart, from upstream @0038280@ (UserNobody14/tree-sitter-dart).
foreign import ccall unsafe "vendor/tree-sitter-dart/src/parser.c tree_sitter_dart"
  tree_sitter_dart :: Ptr Language

-- | Objective-C (serving @.m@ and @.mm@), from upstream @181a81b@
-- (tree-sitter-grammars/tree-sitter-objc) over tree-sitter-c @v0.23.4@.
foreign import ccall unsafe "vendor/tree-sitter-objc/src/parser.c tree_sitter_objc"
  tree_sitter_objc :: Ptr Language

-- | PowerShell (serving @.ps1@ and @.psm1@), from upstream @65ea691@
-- (airbus-cert/tree-sitter-powershell).
foreign import ccall unsafe "vendor/tree-sitter-powershell/src/parser.c tree_sitter_powershell"
  tree_sitter_powershell :: Ptr Language
