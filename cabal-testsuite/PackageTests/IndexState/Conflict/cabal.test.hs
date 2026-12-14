import Test.Cabal.Prelude

-- cabal.project sets index-state: 2025-01-01T00:00:00Z.
main = skipIfCIAndWindows 10230 >> cabalTest (recordMode DoNotRecord . withRemoteRepo "repo" $ do
  -- Before the package index has been downloaded there is nothing to compare
  -- the values against. This used to fail trying to read the missing index cache.
  out1 <- cabal' "v2-build" ["--dry-run", "all", "--index-state=2025-06-01T00:00:00Z"]
  assertOutputDoesNotContain "Several index-state values" out1

  cabal "v2-update" []

  -- The entries of the test repository are newer than both values, so they
  -- resolve to the same (empty) state of the index and there is no conflict.
  out2 <- cabal' "v2-build" ["--dry-run", "all", "--index-state=2025-06-01T00:00:00Z"]
  assertOutputDoesNotContain "Several index-state values" out2

  -- HEAD resolves to the latest entry, which is not what the project file's
  -- value resolves to.
  out3 <- cabal' "v2-build" ["--dry-run", "all", "--index-state=HEAD"]
  assertOutputContains "Several index-state values were given" out3
  assertOutputContains "- cabal.project: 2025-01-01T00:00:00Z" out3
  assertOutputContains "- the command line: HEAD" out3

  let build args = cabal' "v2-build" (["-v2", "--dry-run", "all"] ++ args)
  project <- build []
  assertOutputContains "(from cabal.project)" project

  dir <- testCurrentDir <$> getTestEnv
  liftIO $ writeFile (dir </> "cabal.project.local") "index-state: 2025-06-01T00:00:00Z\n"
  local <- build []
  assertOutputContains "(from cabal.project.local)" local

  -- Repeat the original project value. The command line still wins.
  cli <- build ["--index-state=2025-01-01T00:00:00Z"]
  assertOutputContains "(from the command line)" cli)
