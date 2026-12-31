import Test.Cabal.Prelude

-- Check that we set <pkg>_datadir env-vars for precisely the dependency closure
-- of what we are building/running, not including unrelated local packages (#10072).
main = do
  cabalTest' "build" $ recordMode DoNotRecord $ do
    -- Build everything, so that the unrelated package is in the plan too.
    cabal "build" ["all"]
    r <- cabal' "run" ["consumer"]
    assertOutputContains "build time: consumer needed" r
    assertOutputDoesNotContain "build time: consumer needed unrelated" r
    assertOutputContains "build time: data from needed" r
    assertOutputContains "run time: consumer needed" r
    assertOutputContains "run time: data from needed" r

  cabalTest' "multi-repl" $ recordMode DoNotRecord $ do
    skipIfCIAndWindows 11933
    skipUnlessGhcVersion ">= 9.4"
    r <-
      cabalWithStdin
        "repl"
        ["--enable-multi-repl", "lib:consumer", "lib:unrelated"]
        "import DataDirVars\ndataDirVars\nneededData\n"
    assertOutputContains "[\"consumer\",\"needed\",\"unrelated\"]" r
    assertOutputContains "data from needed" r
