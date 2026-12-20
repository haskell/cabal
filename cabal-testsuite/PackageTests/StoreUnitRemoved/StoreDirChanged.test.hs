import Test.Cabal.Prelude

-- With the project unchanged, a dependency built into one store is planned
-- again against a second, empty store, and not planned once back on the first.
main = cabalTest $ recordMode DoNotRecord $ withShorterPathForNewBuildStore $ withRepo "repo" $ do
  otherStore <- (</> "other-store") . testWorkDir <$> getTestEnv
  cabal "v2-build" ["current"]
  dryRun [] >>= assertOutputDoesNotContain "remote-1 (lib)"
  dryRun ["--store-dir=" ++ otherStore] >>= assertOutputContains "remote-1 (lib)"
  dryRun [] >>= assertOutputDoesNotContain "remote-1 (lib)"
  where
    dryRun globalArgs = cabalG' globalArgs "v2-build" ["current", "--dry-run"]
