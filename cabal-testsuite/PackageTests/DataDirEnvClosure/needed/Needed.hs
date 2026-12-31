module Needed where

import Paths_needed (getDataFileName)

neededData :: IO String
neededData = getDataFileName "needed.txt" >>= readFile
