import Test.Cabal.Plan
import Test.Cabal.Prelude

import qualified Data.Map as Map
import Distribution.Package (PackageName, mkPackageName)

-- plan.json gives the settings that cabal configures each unit with. Each
-- package here has its own settings in the project file. The test and
-- benchmark options are templates, which plan.json gives unexpanded.
main = cabalTest . recordMode DoNotRecord . withRepo "repo" $ do
  cabal "v2-build" ["--dry-run", "all"]
  withPlan $ do
    Just plan <- testPlan <$> getTestEnv
    let settingsOf :: PackageName -> [Maybe BuildSettings]
        settingsOf name =
          [configuredInplaceBuildSettings c | AConfiguredInplace c <- planInstallPlan plan, configuredInplacePackageName c == name]
            ++ [configuredGlobalBuildSettings c | AConfiguredGlobal c <- planInstallPlan plan, configuredGlobalPackageName c == name]
        ghcOptions = Map.findWithDefault [] "ghc" . buildSettingsProgramOptions
    case settingsOf (mkPackageName "p") of
      [Just p] -> do
        assertEqual "the optimization of p" 2 (buildSettingsOptimization p)
        assertEqual "the extra-lib-dirs of p" ["/p/lib"] (buildSettingsExtraLibDirs p)
        assertBool "p's ghc options include -Wall" ("-Wall" `elem` ghcOptions p)
        assertEqual "the test-options of p" ["--name=$test-suite", "--seed=1"] (buildSettingsTestOptions p)
        assertEqual "the benchmark-options of p" ["--quick"] (buildSettingsBenchmarkOptions p)
      other -> assertFailure ("the build settings of p: " ++ show other)
    case settingsOf (mkPackageName "leaf") of
      [Just leaf] -> do
        assertEqual "the optimization of leaf" 0 (buildSettingsOptimization leaf)
        assertEqual "the extra-lib-dirs of leaf" [] (buildSettingsExtraLibDirs leaf)
        assertBool "leaf's ghc options don't include -Wall" ("-Wall" `notElem` ghcOptions leaf)
        assertEqual "the test-options of leaf" [] (buildSettingsTestOptions leaf)
      other -> assertFailure ("the build settings of leaf: " ++ show other)
