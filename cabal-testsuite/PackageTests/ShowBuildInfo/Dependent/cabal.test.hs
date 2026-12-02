{-# LANGUAGE OverloadedStrings #-}

import Test.Cabal.Plan
import Test.Cabal.Prelude

import Distribution.Types.ComponentName (ComponentName (CLibName))
import Distribution.Types.LibraryName (LibraryName (LMainLibName))
import System.Directory (doesFileExist)

-- The package b comes from a repository, so it isn't a package of the
-- project. It is built in place because it depends on the local package a.
-- --enable-build-info on the command line applies to b as well as to the
-- packages of the project, so b gets a build-info.json too.
main = cabalTest . recordMode DoNotRecord . withRepo "repo" $ do
  cabal "build" ["--only-configure", "--enable-build-info", "all"]
  withPlan $ do
    Just plan <- testPlan <$> getTestEnv
    forM_ ["a", "b", "c"] $ \name -> do
      exists <- liftIO (doesFileExist (buildInfoFile plan name (CLibName LMainLibName)))
      assertBool ("the build-info.json of " ++ show name) exists
