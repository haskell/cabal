import Test.Cabal.Prelude

-- The hint names the project field of the stanza that is missing from the plan
-- (#7524).
main = cabalTest $ do
  bench <- fails $ cabal' "bench" []
  assertOutputContains "'benchmarks: True'" bench
  assertOutputDoesNotContain "'tests: True'" bench

  test <- fails $ cabal' "test" []
  assertOutputContains "'tests: True'" test
