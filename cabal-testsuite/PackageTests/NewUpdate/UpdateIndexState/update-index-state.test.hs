import Test.Cabal.Prelude

main = skipIfWindows "uses a file URL" >> cabalTest (withSecureFileRepo "repo" $ do

  -- The _first_ update call is not part of the recorded test expectations, so
  -- we check the output manually.
  res <- recordMode DoNotRecord $
          cabal' "update" ["repository.localhost,2022-01-28T02:36:41Z"]
  assertOutputContains "The index-state is set to 2022-01-28T02:36:41Z" res
  assertOutputDoesNotContain "revert" res
  cabal "update" ["repository.localhost,2016-09-24T17:47:48Z"]
  cabal "update" ["repository.localhost,2022-01-28T02:36:41Z"])
