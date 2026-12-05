import Test.Cabal.Prelude

-- | The post-checkout-command of a source-repository-package runs in its
-- checkout, and its failure stops the build. The repository is the directory
-- dep, made a git repository here, so that the test needs no network.
-- See Note [Local source repositories in tests] in Test.Cabal.Prelude.
main = cabalTest $ do
  env <- getTestEnv
  commit <- initGitRepo "dep"
  let project command =
        unlines
          [ "packages: ."
          , ""
          , "source-repository-package"
          , "  type: git"
          , "  location: " ++ fileUri (testCurrentDir env </> "dep")
          , "  tag: " ++ commit
          , "  post-checkout-command: " ++ command
          ]
  -- https://en.wikipedia.org/wiki/True_and_false_(commands)
  writeSourceFile "cabal.positive.project" (project "true")
  writeSourceFile "cabal.negative.project" (project "false")
  withProjectFile "cabal.positive.project" $ do
    cabal "v2-build" []
  withProjectFile "cabal.negative.project" $ do
    fails $ cabal "v2-build" []
