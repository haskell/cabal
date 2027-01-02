import Test.Cabal.Prelude

-- With skip-unchanged-dependents the build step of q runs only when p exposes
-- something else (#12844).
main = cabalTest . recordMode DoNotRecord $ do
  let writeP comment =
        writeSourceFile "p/P.hs" $
          "module P (p, h) where\nimport Hidden\np :: Int\np = 1\n" ++ comment
      writeHidden ty =
        writeSourceFile "p/Hidden.hs" $
          "module Hidden where\nh :: " ++ ty ++ "\nh = 2\n"
  writeP ""
  writeHidden "Int"
  cabal "v2-build" ["all"]

  delay
  writeP "-- a comment\n"
  comment <- cabal' "v2-build" ["all"]
  assertOutputContains "Building library for p-1.0" comment
  assertOutputDoesNotContain "Building library for q-1.0" comment

  delay
  writeHidden "Integer"
  hidden <- cabal' "v2-build" ["all"]
  assertOutputContains "Building library for q-1.0" hidden

  -- Once the setting is off, q is built after p again.
  delay
  writeP "-- another comment\n"
  cabal "v2-build" ["p", "--no-skip-unchanged-dependents"]
  off <- cabal' "v2-build" ["all", "--no-skip-unchanged-dependents"]
  assertOutputContains "Building library for q-1.0" off
