import Test.Cabal.Prelude

import Distribution.Simple.Compiler (OptimisationLevel (..))
import Distribution.Types.Flag (lookupFlagAssignment, mkFlagName)
import Distribution.Types.LocalBuildInfo (flagAssignment, withOptimization, withPrograms)
import System.Directory (removeFile)

-- Precedence of the configuration of a package: a later configuration source
-- (cabal.project, cabal.project.local, the command line) takes precedence over
-- an earlier one, and within one source the most specific stanza wins.
main = cabalTest $ recordMode DoNotRecord $ do
  env <- getTestEnv
  let dir = testCurrentDir env
      topDir = dir </> "top-level"
      pkgDir = dir </> "package-p"
  liftIO $
    writeFile (dir </> "cabal.project") $
      unlines
        [ "packages: p"
        , "optimization: 0"
        , "flags: -foo"
        , "extra-prog-path: " ++ topDir
        , "package p"
        , "  optimization: 2"
        , "  flags: +foo"
        , "  extra-prog-path: " ++ pkgDir
        ]
  let check what opt foo = do
        lbi <- withPlan $ getPlanLocalBuildInfoM "p"
        assertEqual (what ++ ": optimization") opt (withOptimization lbi)
        assertEqual (what ++ ": flag foo") (Just foo) (lookupFlagAssignment (mkFlagName "foo") (flagAssignment lbi))
        let searchDirs = [d | ProgramSearchPathDir d <- getProgramSearchPath (withPrograms lbi)]
        assertEqual (what ++ ": extra-prog-path") [pkgDir, topDir] (filter (`elem` [pkgDir, topDir]) searchDirs)

  -- Within cabal.project, the package stanza wins over the top level.
  cabal "v2-build" ["p"]
  check "cabal.project" MaximumOptimisation True

  -- The command line wins over cabal.project.
  cabal "v2-build" ["p", "-O1", "-f-foo"]
  check "command line" NormalOptimisation False

  -- cabal.project.local wins over cabal.project.
  liftIO $ writeFile (dir </> "cabal.project.local") (unlines ["optimization: 1", "flags: -foo"])
  cabal "v2-build" ["p"]
  check "cabal.project.local" NormalOptimisation False
  liftIO $ removeFile (dir </> "cabal.project.local")
