{-# LANGUAGE TemplateHaskell #-}

module Main where

import DataDirVars
import Language.Haskell.TH (runIO, stringE)

main :: IO ()
main = do
  putStrLn $ "build time: " ++ $(runIO (unwords <$> dataDirVars) >>= stringE)
  putStrLn $ "build time: " ++ $(runIO neededData >>= stringE)
  vars <- dataDirVars
  putStrLn $ "run time: " ++ unwords vars
  contents <- neededData
  putStrLn $ "run time: " ++ contents
