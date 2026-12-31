import Test.Cabal.Prelude

-- With -i among its GHC options q can have modules that cabal does not
-- watch, so q is built whenever p is (#12844).
main = cabalTest . recordMode DoNotRecord $ do
  let writeP comment = writeSourceFile "p/P.hs" ("module P where\np :: Int\np = 1\n" ++ comment)
      writeB ty = writeSourceFile "q/extra/B.hs" ("module B where\ntype T = " ++ ty ++ "\n")
  writeP ""
  writeB "Int"
  cabal "v2-build" ["all"]

  delay
  writeP "-- a comment\n"
  writeB "Integer"
  cabal' "v2-build" ["all"] >>= assertOutputContains "Building library for q-1.0"
