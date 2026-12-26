import Test.Cabal.Prelude

-- A top-level `documentation: False` in the project file turns off the
-- documentation of dependencies that `cabal haddock` implies.
main = cabalTest . withRepo "repo" . withProjectFile "top-level.project" $ do
  r <- cabal' "v2-haddock" ["B"]
  assertOutputDoesNotContain "Running Haddock on library for A" r
