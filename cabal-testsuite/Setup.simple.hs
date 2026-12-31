module Main (main) where

import Distribution.Simple
import System.IO (hSetEncoding, stderr, stdout, utf8)

main :: IO ()
main = do
  -- The test harness reads Setup output as UTF-8.
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  defaultMain
