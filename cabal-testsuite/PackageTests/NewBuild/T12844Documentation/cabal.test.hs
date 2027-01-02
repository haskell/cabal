import Test.Cabal.Prelude

-- The documentation of q shows a comment of p, so with documentation on q is
-- built whenever p is (#12844).
main = cabalTest . recordMode DoNotRecord $ do
  let writeP doc = writeSourceFile "p/P.hs" ("module P where\n-- | " ++ doc ++ "\np :: Int\np = 1\n")
  writeP "One"
  cabal "v2-build" ["all"]

  delay
  writeP "Two"
  cabal' "v2-build" ["all"] >>= assertOutputContains "Running Haddock on library for q-1.0"

  delay
  writeP "Three"
  cabal "v2-build" ["p"]
  cabal' "v2-build" ["all"] >>= assertOutputContains "Running Haddock on library for q-1.0"
