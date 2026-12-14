-- | Runner for the @graphos-lean-parity@ suite (AVI-1677). Built only with
-- the @lean-critique@ Cabal flag; see scripts/lean-critique/test.sh.
module Main (main) where

import Test.Hspec (hspec)

import qualified Graphos.Infrastructure.Critique.LeanParitySpec

main :: IO ()
main = hspec Graphos.Infrastructure.Critique.LeanParitySpec.spec
