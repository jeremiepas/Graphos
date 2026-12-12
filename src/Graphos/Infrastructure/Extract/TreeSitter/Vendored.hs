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
  , tree_sitter_COBOL
  , tree_sitter_COBOL_free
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

-- | COBOL (cobol-language-support), fixed source format: @parser.c@
-- regenerated at ABI 11 with tree-sitter CLI 0.16.9 from upstream
-- @yutaro-sakamoto/tree-sitter-cobol@ (see @vendor/README.md@).
foreign import ccall unsafe "vendor/tree-sitter-cobol/src/parser.c tree_sitter_COBOL"
  tree_sitter_COBOL :: Ptr Language

-- | COBOL, free source format: the same parse table with the free-format
-- external scanner (@vendor/tree-sitter-cobol/src/free_format.c@, design D2).
foreign import ccall unsafe "vendor/tree-sitter-cobol/src/free_format.c tree_sitter_COBOL_free"
  tree_sitter_COBOL_free :: Ptr Language
