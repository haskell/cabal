import Test.Cabal.Prelude

import Data.List (isPrefixOf)
import Distribution.Types.LocalBuildInfo (withPrograms)
import System.Directory (createDirectory, getPermissions, removeFile, setOwnerExecutable, setPermissions)

-- #12694: the ghc-pkg given by the user, with --with-ghc-pkg or with
-- ghc-pkg-location in a program-locations section, is the one that is run.
main = do
  skipIfWindows "uses a shell script as ghc-pkg"
  cabalTest $ recordMode DoNotRecord $ do
    env <- getTestEnv
    ghcPkg <- programPathM ghcPkgProgram
    let dir = testCurrentDir env
        wrapper = dir </> "bin" </> "my-ghc-pkg"
        logFile = dir </> "ghc-pkg.log"
        check what pkg = do
          progs <- withPlan $ withPrograms <$> getPlanLocalBuildInfoM pkg
          assertEqual
            (what ++ ": ghc-pkg location")
            (Just wrapper)
            (programPath <$> lookupProgram ghcPkgProgram progs)
          runs <- liftIO $ lines <$> readFile logFile
          assertBool (what ++ ": the given ghc-pkg registers " ++ pkg) (any (isPrefixOf "update") runs)
          liftIO $ removeFile logFile
    liftIO $ do
      createDirectory (dir </> "bin")
      writeFile wrapper $
        unlines
          [ "#!/bin/sh"
          , "echo \"$@\" >> " ++ shellQuote logFile
          , "exec " ++ shellQuote ghcPkg ++ " \"$@\""
          ]
      perms <- getPermissions wrapper
      setPermissions wrapper (setOwnerExecutable True perms)

    cabal "v2-build" ["p", "--with-ghc-pkg=" ++ wrapper]
    check "--with-ghc-pkg" "p"

    liftIO $
      writeFile (dir </> "cabal.project") $
        unlines
          [ "packages: p q"
          , "program-locations"
          , "  ghc-pkg-location: " ++ wrapper
          ]
    cabal "v2-build" ["q"]
    check "ghc-pkg-location" "q"
