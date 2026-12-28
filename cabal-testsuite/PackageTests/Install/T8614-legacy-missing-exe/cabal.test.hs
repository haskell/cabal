import Test.Cabal.Prelude

import System.Directory (doesFileExist)
import System.FilePath ((<.>), (</>))

-- For legacy packages (cabal-version < 1.8) all executables live in a single
-- store unit. A component-scoped `cabal install` registers that unit with only
-- the requested executable built; a later install of another executable of the
-- same unit considers the unit up to date and would silently create a dangling
-- symlink. Instead, cabal must fail loudly. See #8614.
main = cabalTest $ do
  env <- getTestEnv
  recordMode DoNotRecord $ do
    let installdir = testPrefixDir env </> "bin"
        exeExt = if isWindows then "exe" else ""
        otherExe = installdir </> "other" <.> exeExt

    -- Builds only the `two` executable and registers the single legacy unit.
    withDirectory "two" $ do
      cabal "install"
        ["two", "--installdir", installdir, "--overwrite-policy=always"]
    twoInstalled <- liftIO $ doesFileExist (installdir </> "two" <.> exeExt)
    assertBool "two should have been installed" twoInstalled

    -- Installing another executable of the already registered unit must fail
    -- loudly instead of creating a dangling symlink.
    r <- fails $ do
      cabal' "install"
        ["other", "--installdir", installdir, "--overwrite-policy=always"]
    assertOutputContains "missing from the install store directory" r
    otherInstalled <- liftIO $ doesFileExist otherExe
    assertBool "other should not have been installed" (not otherInstalled)
