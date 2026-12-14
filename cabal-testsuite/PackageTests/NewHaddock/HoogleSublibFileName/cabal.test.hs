import Test.Cabal.Prelude

import Distribution.Simple.Utils (getDirectoryContentsRecursive)
import System.FilePath (splitDirectories, takeFileName)

-- https://github.com/haskell/cabal/issues/10973
-- Haddock names the Hoogle file after --package-name. For a sublibrary that
-- used to be <pkg>:<sublib>, which made a file name with a colon in it. Hackage
-- rejects such a docs tarball, and on Windows the file isn't created at all.
main = cabalTest . recordMode DoNotRecord $ do
  cabal "haddock" ["--haddock-for-hackage", "all"]
  env <- getTestEnv
  files <- liftIO $ getDirectoryContentsRecursive (testDistDir env)

  let withColon = filter ((':' `elem`) . takeFileName) files
  assertBool ("file names with a colon: " ++ show withColon) (null withColon)

  -- The sublibrary's Hoogle file is named after the package.
  let isSublibHoogle f = case reverse (splitDirectories f) of
        "hoogle-sublib.txt" : "internal" : _ -> True
        _ -> False
  assertBool "the Hoogle file of the sublibrary is missing" (any isSublibHoogle files)
