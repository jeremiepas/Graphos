module Config (loadConfig) where

loadConfig :: FilePath -> IO String
loadConfig = readFile
