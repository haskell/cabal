{-# LANGUAGE OverloadedStrings #-}

import Test.Cabal.Plan
import Test.Cabal.Prelude

import System.FilePath (normalise, (</>))

-- plan.json gives the source directory of each unit that is built in place.
-- A local package is built from its own directory. The package b, which
-- comes from a repository, is built in place because it depends on the
-- local package a, so it is unpacked into the project's dist directory.
main = cabalTest . recordMode DoNotRecord . withRepo "repo" $ do
  cabal "v2-build" ["--dry-run", "all"]
  env <- getTestEnv
  withPlan $ do
    Just plan <- testPlan <$> getTestEnv
    let srcDir name = [normalise dir | AConfiguredInplace p <- planInstallPlan plan, configuredInplacePackageName p == name, Just dir <- [configuredInplaceSrcDir p]]
    assertEqual "the src-dir of a" [normalise (testCurrentDir env </> "a")] (srcDir "a")
    assertEqual "the src-dir of b" [normalise (testDistDir env </> "src" </> "b-1.0")] (srcDir "b")
