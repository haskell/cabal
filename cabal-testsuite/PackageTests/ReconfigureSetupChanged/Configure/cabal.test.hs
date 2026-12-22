import Test.Cabal.Prelude

-- | #12773: a change to ./configure re-configures the package.
main = do
  skipIfWindows "runs ./configure"
  cabalTest . recordMode DoNotRecord $ do
    assertOutputContains "configuring with v1" =<< build
    assertOutputContains "Up to date" =<< build
    delay
    writeSourceFile "configure" "#!/bin/sh\necho \"configuring with v2\"\n"
    assertOutputContains "configuring with v2" =<< build
    assertOutputContains "Up to date" =<< build
  where
    build = cabal' "v2-build" []
