module DataDirVars (dataDirVars, neededData) where

import Control.Monad (filterM)
import Data.Maybe (isJust)
import Needed (neededData)
import System.Environment (lookupEnv)

-- | Which packages have their datadir variable set.
dataDirVars :: IO [String]
dataDirVars =
  filterM
    (\pkg -> isJust <$> lookupEnv (pkg ++ "_datadir"))
    ["consumer", "needed", "unrelated"]
