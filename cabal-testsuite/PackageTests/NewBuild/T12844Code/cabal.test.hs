import Test.Cabal.Prelude

-- Only the code of p changes. The library q is left alone, and the splice in
-- t and the executable behind q still get the new code (#12844).
main = cabalTest . recordMode DoNotRecord $ do
  let writeP n = writeSourceFile "p/P.hs" ("module P where\np :: Int\np = " ++ n ++ "\n")
      runX = withPlan (runPlanExe' "x" "x" [])
  -- An older GHC does not tell which libraries run the code of p.
  knowsSplices <- isGhcVersion ">= 9.8"
  writeP "1"
  cabal "v2-build" ["all"]

  delay
  writeP "2"
  oneRun <- cabal' "v2-build" ["all"]
  when knowsSplices $ assertOutputDoesNotContain "Building library for q-1.0" oneRun
  runX >>= assertOutputContains "(2,2)"

  delay
  writeP "3"
  cabal "v2-build" ["p"]
  twoRuns <- cabal' "v2-build" ["all"]
  when knowsSplices $ assertOutputDoesNotContain "Building library for q-1.0" twoRuns
  runX >>= assertOutputContains "(3,3)"
