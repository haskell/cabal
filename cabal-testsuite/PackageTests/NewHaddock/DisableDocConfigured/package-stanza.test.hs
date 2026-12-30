import Test.Cabal.Prelude

-- `documentation: False` in the stanza of a dependency turns off the
-- documentation that `cabal haddock` implies for it.
main = cabalTest . withRepo "repo" . withProjectFile "package-stanza.project" $ do
  r <- cabal' "v2-haddock" ["B"]
  assertOutputDoesNotContain "Running Haddock on library for A" r
