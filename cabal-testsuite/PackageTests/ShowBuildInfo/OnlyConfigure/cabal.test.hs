{-# LANGUAGE OverloadedStrings #-}
import Test.Cabal.DecodeShowBuildInfo
import Test.Cabal.Plan
import Test.Cabal.Prelude

import Data.List (isPrefixOf)

-- Configuring a package with --enable-build-info writes build-info.json, so
-- that it's there without building anything. Each component then has its
-- build info as separate fields.
main = cabalTest . recordMode DoNotRecord $ do
  cabal "build" ["--only-configure", "--enable-build-info", "all"]
  withPlan $ do
    Just plan <- testPlan <$> getTestEnv
    [lib] <- decodeConfiguredComponents (buildInfoFile plan "p" mainLib)
    assertEqual "exposed-modules" (Just ["P"]) (configuredExposedModules lib)
    assertEqual "other-modules" ["P.Internal", "Paths_p"] (configuredOtherModules lib)
    assertEqual "autogen-modules" ["Paths_p"] (configuredAutogenModules lib)
    case configuredReexports lib of
      Just [("P.List", unit, "Data.List")] ->
        assertBool "P.List comes from base" ("base-" `isPrefixOf` unit)
      other -> assertFailure ("reexported-modules: " ++ show other)
    assertBool "the library depends on base" (any ("base-" `isPrefixOf`) (configuredDepends lib))
    assertEqual "ghc-options" ["-Wall"] (configuredGhcOptions lib)
    assertEqual "cpp-options" ["-DP_DEFINE"] (configuredCppOptions lib)
    assertEqual "c-sources" ["cbits/p.c"] (configuredCSources lib)
    assertEqual "default-language" (Just "Haskell2010") (configuredDefaultLanguage lib)

    [exe] <- decodeConfiguredComponents (buildInfoFile plan "p" (exe "p-exe"))
    assertEqual "the exe has no exposed-modules" Nothing (configuredExposedModules exe)
    assertBool "the exe depends on the library" ("p-1.0" `elem` map (take 5) (configuredDepends exe))
