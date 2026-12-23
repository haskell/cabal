import Test.Cabal.Prelude

import System.Directory (createDirectoryIfMissing, createDirectoryLink, doesDirectoryExist, renameDirectory)

-- A package behind a symlink can not use a build directory with @..@.
main = do
  skipIfWindows "symlinks need extra privileges"
  cabalTest $ recordMode DoNotRecord $ do
    root <- testCurrentDir <$> getTestEnv
    liftIO $ do
      createDirectoryIfMissing True (root </> "deep" </> "er")
      renameDirectory (root </> "pkgs" </> "sub") (root </> "deep" </> "er" </> "sub")
      createDirectoryLink (".." </> "deep" </> "er" </> "sub") (root </> "pkgs" </> "sub")
    cabal' "run" ["--builddir=dist-reloc", "rr-exe"] >>= assertOutputContains "hello from relocatable lib"
    -- With @..@, the package would build next to its link target.
    stray <- liftIO $ doesDirectoryExist (root </> "deep" </> "dist-reloc")
    assertBool "the build directory is outside the project" (not stray)
