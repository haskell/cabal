import Test.Cabal.Prelude

-- | cabal clean removes the checkout of a source-repository-package, git's
-- read-only files included (#10182). The repository is the directory dep,
-- made a git repository here, so that the test needs no network.
-- See Note [Local source repositories in tests] in Test.Cabal.Prelude.
main = cabalTest $ do
  env <- getTestEnv
  commit <- initGitRepo "dep"
  writeSourceFile "cabal.project" $
    unlines
      [ "packages: ."
      , ""
      , "source-repository-package"
      , "  type: git"
      , "  location: " ++ fileUri (testCurrentDir env </> "dep")
      , "  tag: " ++ commit
      ]
  withProjectFile "cabal.project" $ do
    void $ cabal' "build" ["--dry-run"]
    void $ cabal' "clean" []
