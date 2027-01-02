import Test.Cabal.Prelude

-- A module of q is missing from q.cabal, so cabal does not watch it, and q is
-- built whenever p is (#12844).
main = cabalTest . recordMode DoNotRecord $ do
  let writeP comment = writeSourceFile "p/P.hs" ("module P where\np :: Int\np = 1\n" ++ comment)
      writeB ty = writeSourceFile "q/internal/B.hs" ("module B where\ntype T = " ++ ty ++ "\n")
  writeP ""
  writeB "Int"
  cabal "v2-build" ["all"]

  delay
  writeP "-- a comment\n"
  writeB "Integer"
  cabal' "v2-build" ["all"] >>= assertOutputContains "Building library 'q-internal' for q-1.0"
