import Test.Cabal.Prelude

-- The local package top depends on the local package bottom, on the
-- repository package middle (which depends on bottom, so is built in place),
-- and on the executable of the local package tool. With --only-configure,
-- none of these is built, but each is configured. The repository package leaf
-- goes in the store, and is built because bottom needs it to be configured.
main = cabalTest . recordMode DoNotRecord . withRepo "repo" $ do
  res <- cabal' "v2-build" ["all", "--only-configure"]
  assertOutputContains "Building library for leaf-1.0" res
  assertOutputContains "Configuring library for bottom-1.0" res
  assertOutputContains "Configuring library for middle-1.0" res
  assertOutputContains "Configuring executable 'tool' for tool-1.0" res
  assertOutputContains "Configuring library for top-1.0" res
  assertOutputDoesNotContain "Building library for bottom-1.0" res
  assertOutputDoesNotContain "Building library for middle-1.0" res
  assertOutputDoesNotContain "Building executable 'tool' for tool-1.0" res
  assertOutputDoesNotContain "Building library for top-1.0" res
  -- A later build builds everything, using the registrations made when the
  -- libraries were configured.
  build <- cabal' "v2-build" ["all"]
  assertOutputContains "Building library for top-1.0" build
