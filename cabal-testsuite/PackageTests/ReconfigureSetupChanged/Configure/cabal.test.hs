import Test.Cabal.Prelude

-- | #12773: a change to ./configure or its templates re-configures the package.
main = do
  skipIfWindows "runs ./configure"
  cabalTest . recordMode DoNotRecord $ do
    assertOutputContains "configuring with v1, ghc-options: -O0" =<< build
    assertOutputContains "Up to date" =<< build
    delay
    writeSourceFile "pkg.buildinfo.in" "ghc-options: -O1\n"
    assertOutputContains "configuring with v1, ghc-options: -O1" =<< build
    delay
    writeSourceFile "configure" "#!/bin/sh\necho \"configuring with v2\"\n"
    rebuilt <- build
    assertOutputContains "configuring with v2" rebuilt
    assertOutputDoesNotContain "Configuring test suite" rebuilt
    assertOutputContains "Up to date" =<< build
  where
    build = cabal' "v2-build" ["--enable-tests", "all"]
