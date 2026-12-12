module App (main) where

import Control.Monad (when)
import Config
import qualified Kv.Store as S
import Cache

-- | Calls loadConfig (Config), S.get (Kv.Store) and when (outside the corpus).
main :: IO ()
main = do
  cfg <- loadConfig "app.cfg"
  when (null cfg) (pure ())
  print (S.get 1)
