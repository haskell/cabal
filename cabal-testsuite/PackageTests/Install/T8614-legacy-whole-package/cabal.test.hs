import Test.Cabal.Prelude

import System.Directory (doesFileExist)
import System.FilePath ((<.>), (</>))

-- Legacy packages (cabal-version < 1.8) are built as a single store unit, so
-- component targets collapse into the whole package: installing any of the
-- package's executables installs all of them, as before per-executable
-- install support. See #8614.
main = cabalTest $ do
  env <- getTestEnv
  recordMode DoNotRecord $ do
    let installdir = testPrefixDir env </> "bin"
        exeExt = if isWindows then "exe" else ""

    withDirectory "two" $ do
      cabal "install"
        ["two", "--installdir", installdir, "--overwrite-policy=always"]
    twoInstalled <- liftIO $ doesFileExist (installdir </> "two" <.> exeExt)
    otherInstalled <- liftIO $ doesFileExist (installdir </> "other" <.> exeExt)
    assertBool "two should have been installed" twoInstalled
    assertBool
      "other should have been installed as well (whole-package build)"
      otherInstalled

    cabal "install"
      ["other", "--installdir", installdir, "--overwrite-policy=always"]
    assertBool "other should still be installed" otherInstalled
