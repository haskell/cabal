import Test.Cabal.Prelude

-- A source of p that is not one of its modules can be read by q, so q is
-- built when it changes (#12844).
main = cabalTest . recordMode DoNotRecord $ do
  let writeFragment n = writeSourceFile "p/fragment.hs" ("#define FRAGMENT " ++ n ++ "\n")
  writeFragment "1"
  cabal "v2-build" ["all"]

  delay
  writeFragment "2"
  cabal' "v2-build" ["all"] >>= assertOutputContains "Building library for q-1.0"
