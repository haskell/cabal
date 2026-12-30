import Test.Cabal.Prelude

-- `documentation: False` in the user-wide configuration file turns off the
-- documentation of dependencies that `cabal haddock` implies, and
-- `--enable-documentation` turns it on again.
main = cabalTest . withRepo "repo" $ do
  env <- getTestEnv
  liftIO $ appendFile (testUserCabalConfigFile env) "documentation: False\n"
  r <- cabal' "v2-haddock" ["B"]
  assertOutputDoesNotContain "Running Haddock on library for A" r
  r' <- cabal' "v2-haddock" ["--enable-documentation", "B"]
  assertOutputContains "Running Haddock on library for A" r'
