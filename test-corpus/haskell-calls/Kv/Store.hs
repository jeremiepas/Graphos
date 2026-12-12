module Kv.Store (get, put) where

get :: Int -> Int
get k = k + 1

put :: Int -> Int
put k = get k
