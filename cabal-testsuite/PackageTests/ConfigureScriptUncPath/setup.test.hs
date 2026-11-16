import Test.Cabal.Prelude
import Test.Cabal.Script (runghc)

import System.Directory (doesDirectoryExist)
import System.FilePath (dropTrailingPathSeparator, normalise, splitDrive)

-- On Windows, Setup runs from the package directory given as a UNC path,
-- through the administrative share of its drive. Cabal used to turn that
-- path into MSYS form itself, and sh could not find the script at the result.
--
-- The UNC path is Setup's current directory and not a --working-dir
-- argument: an argument reaches a Setup run with runghc with its backslashes
-- repeated, and a path that starts with two of them does not survive that.
--
-- On other systems this is an ordinary configure.
main = setupTest . recordMode DoNotRecord $ do
  env <- getTestEnv
  let pkgDir = viaAdminShare (testCurrentDir env)
  reachable <- liftIO $ doesDirectoryExist pkgDir
  skipUnless ("cannot reach " ++ pkgDir) reachable
  ghcPath <- programPathM ghcProgram
  r <-
    liftIO $
      runghc
        (testScriptEnv env)
        (Just pkgDir)
        (testEnvironment env)
        "Setup.hs"
        ["configure", "--with-ghc", ghcPath]
  recordLog r
  void $ requireSuccess r

-- | @C:\\dir@ as @\\\\localhost\\C$\\dir@. Paths without a drive letter are
-- only normalised.
viaAdminShare :: FilePath -> FilePath
viaAdminShare path = case splitDrive dir of
  ([letter, ':', _], rest) -> "\\\\localhost\\" ++ [letter] ++ "$\\" ++ rest
  _ -> dir
  where
    dir = dropTrailingPathSeparator (normalise path)
