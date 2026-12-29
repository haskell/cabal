import Test.Cabal.Prelude

import System.Directory (doesFileExist)
import System.FilePath ((<.>), (</>))

-- Custom packages are built as a whole, so component targets collapse into
-- the whole package (old behaviour): installing one executable installs all
-- of them, and a component-scoped install cannot leave the store unit
-- partially built. See #8614.
main = cabalTest $ do
  env <- getTestEnv
  recordMode DoNotRecord $ do
    let installdir = testPrefixDir env </> "bin"
        exeExt = if isWindows then "exe" else ""

    -- Component-scoped install on a Custom package installs everything.
    withDirectory "two" $ do
      cabal "install"
        ["two:exe:two", "--installdir", installdir, "--overwrite-policy=always"]
    twoInstalled <- liftIO $ doesFileExist (installdir </> "two" <.> exeExt)
    otherInstalled <- liftIO $ doesFileExist (installdir </> "other" <.> exeExt)
    assertBool "two should have been installed" twoInstalled
    assertBool
      "other should have been installed as well (whole-package build)"
      otherInstalled

    -- Later installs keep working, no manual store cleanup needed.
    cabal "install"
      ["other", "--installdir", installdir, "--overwrite-policy=always"]
