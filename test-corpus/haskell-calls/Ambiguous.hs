module Ambiguous (run) where

import Kv.Store
import Cache

-- | get is declared by both Kv.Store and Cache: no edge.
run :: Int
run = get 1
