import Test.Cabal.Prelude

-- q includes a header of p that p does not declare. Cabal cannot watch it,
-- so q is built whenever p is (#12844).
main = cabalTest . recordMode DoNotRecord $ do
  let writeP comment = writeSourceFile "p/P.hs" ("module P where\np :: Int\np = 1\n" ++ comment)
      writeHeader n = writeSourceFile "p/undeclared.h" ("#define UNDECLARED " ++ n ++ "\n")
  writeP ""
  writeHeader "1"
  cabal "v2-build" ["all"]

  delay
  writeP "-- a comment\n"
  writeHeader "2"
  cabal' "v2-build" ["all"] >>= assertOutputContains "Building library for q-1.0"
