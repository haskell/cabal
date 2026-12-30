import Test.Cabal.Prelude

-- The setup script of the local package custom depends on the local package
-- bottom. With --only-configure, bottom has to be built, because configuring
-- custom runs its setup script, which is linked against bottom.
main = cabalTest . recordMode DoNotRecord . withRepo "repo" . withProjectFile "cabal.custom.project" $ do
  res <- cabal' "v2-build" ["all", "--only-configure"]
  assertOutputContains "Building library for bottom-1.0" res
  assertOutputContains "Configuring custom-1.0" res
  assertOutputDoesNotContain "Building custom-1.0" res
