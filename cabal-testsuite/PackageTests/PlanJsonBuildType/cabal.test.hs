{-# LANGUAGE OverloadedStrings #-}

import Test.Cabal.Plan
import Test.Cabal.Prelude

import Distribution.Types.BuildType (BuildType (..))

-- plan.json gives the build type of each configured unit.
main = cabalTest . recordMode DoNotRecord $ do
  cabal "v2-build" ["--dry-run", "all"]
  withPlan $ do
    Just plan <- testPlan <$> getTestEnv
    let buildType name = [t | AConfiguredInplace p <- planInstallPlan plan, configuredInplacePackageName p == name, Just t <- [configuredInplaceBuildType p]]
    assertEqual "the build type of simple" [Simple] (buildType "simple")
    assertEqual "the build type of custom" [Custom] (buildType "custom")
