import Test.Cabal.Prelude

import System.Directory (createDirectory)

-- A registration names the directory of its package file from ${pkgroot}, the
-- parent of the package database, as that of the base of mhs does.
main = cabalTest $ do
    skipUnless "no mhs" =<< isAvailableProgram mhsProgram
    env <- getTestEnv
    let lib = testCurrentDir env </> "lib"
    recordMode DoNotRecord $ do
        liftIO $ createDirectory lib
        version <- resultOutput <$> runProgramM mhsProgram ["--numeric-version"] Nothing
        liftIO $ appendFile (testCurrentDir env </> "db" </> "dep-1.0.conf") $ "depends: base-" ++ version
        _ <- runProgramM mhsProgram ["-Pdep-1.0", "-idep", "-o" ++ lib </> "dep-1.0.pkg", "Dep"] Nothing
        cabal' "v2-run" ["mhs-pkgroot"] >>= assertOutputContains "from a relative registration"
