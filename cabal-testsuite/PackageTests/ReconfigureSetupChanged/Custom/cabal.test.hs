import Test.Cabal.Prelude

-- | #12773: a change to a module that Setup.hs imports re-configures the package.
main = cabalTest . recordMode DoNotRecord $ do
  assertOutputContains "configuring with v1" =<< build
  assertOutputContains "Up to date" =<< build
  delay
  writeSourceFile "Helper.hs" (helperModule "Helper" [] "\"v2\"")
  assertOutputContains "configuring with v2" =<< build
  delay
  writeSourceFile "Helper2.hs" (helperModule "Helper2" [] "\"v3\"")
  writeSourceFile "Helper.hs" (helperModule "Helper" ["import qualified Helper2"] "Helper2.helper")
  assertOutputContains "configuring with v3" =<< build
  delay
  writeSourceFile "Helper2.hs" (helperModule "Helper2" [] "\"v4\"")
  assertOutputContains "configuring with v4" =<< build
  delay
  writeSourceFile "Helper2.hs-boot" "module Helper2 where\nhelper :: String\n"
  writeSourceFile "Helper2.hs" (helperModule "Helper2" ["import qualified Helper3"] "Helper3.v5")
  writeSourceFile "Helper3.hs" "module Helper3 where\nimport {-# SOURCE #-} Helper2 ()\nv5 :: String\nv5 = \"v5\"\n"
  assertOutputContains "configuring with v5" =<< build
  assertOutputContains "Up to date" =<< build
  delay
  writeSourceFile "Helper2.hs-boot" "module Helper2 where\n\nhelper :: String\n"
  assertOutputContains "configuring with v5" =<< build
  assertOutputContains "Up to date" =<< build
  where
    build = cabal' "v2-build" []
    helperModule name imports value =
      unlines $
        ["module " ++ name ++ " where"] ++ imports ++ ["helper :: String", "helper = " ++ value]
