module Main (main) where

import System.Environment (getArgs)

-- Writes the module Generated to the directory given as the first argument,
-- and prints its name.
main :: IO ()
main = do
  tgt : _ <- getArgs
  writeFile (tgt ++ "/Generated.hs") $ unlines
    [ "module Generated where"
    , "generated :: String"
    , "generated = \"generated\""
    ]
  putStrLn "Generated"
