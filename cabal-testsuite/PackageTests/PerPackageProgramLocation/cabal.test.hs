import Test.Cabal.Prelude

import Distribution.Types.LocalBuildInfo (withPrograms)
import System.Directory (createDirectory)

-- #12535: a per-package location of a program that comes with GHC, such as
--
--     package p
--       hsc2hs-location: /path/to/hsc2hs
--
-- is honoured, also when the plan is read back from the cache (as the
-- '--dry-run' first makes the plan).
main = do
  skipIfWindows "uses a shell script as hsc2hs"
  cabalTest $ recordMode DoNotRecord $ do
    env <- getTestEnv
    hsc2hs <- programPathM hsc2hsProgram
    let bin = testCurrentDir env </> "bin"
        fakeHsc2hs = bin </> "hsc2hs"
    liftIO $ do
      createDirectory bin
      writeProgramWrapper fakeHsc2hs hsc2hs
      writeFile (testCurrentDir env </> "cabal.project") $
        unlines
          [ "packages: p"
          , "package p"
          , "  hsc2hs-location: " ++ fakeHsc2hs
          ]
    cabal "v2-build" ["p", "--dry-run"]
    cabal "v2-build" ["p"]
    progs <- withPlan $ withPrograms <$> getPlanLocalBuildInfoM "p"
    assertEqual
      "hsc2hs location"
      (Just fakeHsc2hs)
      (programPath <$> lookupProgram hsc2hsProgram progs)
