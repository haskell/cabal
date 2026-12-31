import Test.Cabal.Prelude

import System.Directory (doesFileExist)
import System.FilePath ((<.>), (</>))

-- Test that a bare target name that matches both the package and one of its
-- executables is resolved by the usual (cwd-dependent) target selector rules:
-- from the package directory the bare name selects the executable, so only
-- that executable is installed; from the project root it selects the whole
-- package, so all of the package's executables are installed. See #8614.
main = cabalTest $ do
  env <- getTestEnv
  recordMode DoNotRecord $ do
    let installdir = testPrefixDir env </> "bin"
        exeExt = if isWindows then "exe" else ""
        twoExe = installdir </> "two" <.> exeExt
        otherExe = installdir </> "other" <.> exeExt

    -- From the package directory: bare `two` selects the executable.
    withDirectory "two" $ do
      cabal "install"
        ["two", "--installdir", installdir, "--overwrite-policy=always"]
    twoInstalled <- liftIO $ doesFileExist twoExe
    otherInstalled <- liftIO $ doesFileExist otherExe
    assertBool "two should have been installed" twoInstalled
    assertBool
      "other should not have been installed from the package directory"
      (not otherInstalled)

    -- From the project root: bare `two` selects the whole package.
    cabal "install"
      ["two", "--installdir", installdir, "--overwrite-policy=always"]
    otherInstalledFromRoot <- liftIO $ doesFileExist otherExe
    assertBool
      "other should have been installed from the project root"
      otherInstalledFromRoot
