import Test.Cabal.Prelude

-- Cabal does not see what a configure script adds to q, so q is built
-- whenever p is (#12844).
main = cabalTest . recordMode DoNotRecord $ do
  let writeP comment = writeSourceFile "p/P.hs" ("module P where\np :: Int\np = 1\n" ++ comment)
  writeP ""
  cabal "v2-build" ["all"]

  delay
  writeP "-- a comment\n"
  cabal' "v2-build" ["all"] >>= assertOutputContains "Building library for q-1.0"
