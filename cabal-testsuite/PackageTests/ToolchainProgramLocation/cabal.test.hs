import Test.Cabal.Prelude

import Data.Foldable (for_)
import Data.Maybe (fromMaybe)
import Distribution.Types.LocalBuildInfo (withPrograms)
import System.Directory (createDirectory)

-- Check that we honour a bare program name in 'program-locations', in this
-- case:
--
--     program-locations
--       gcc-location: mygcc
main = do
  skipIfWindows "uses a shell script as gcc"
  cabalTest $ recordMode DoNotRecord $ do
    env <- getTestEnv
    ghcInfo <- read . resultOutput <$> runProgramM ghcProgram ["--info"] Nothing
    let ghcInfoField field =
          fromMaybe (error ("ghc --info has no " ++ show field)) $
            lookup field (ghcInfo :: [(String, String)])
        ghcCcFlags =
          concatMap
            (words . ghcInfoField)
            ["C compiler flags", "C compiler link flags"]
    skipIf "GHC passes no flags to the C compiler" (null ghcCcFlags)
    let bin = testCurrentDir env </> "bin"
        fakeGcc = bin </> "mygcc"
    liftIO $ do
      createDirectory bin
      writeProgramWrapper fakeGcc (ghcInfoField "C compiler command")
    addToPath bin $ do
      cabal "v2-build" ["p", "--dry-run"]
      cabal "v2-build" ["p"]
    progs <- withPlan $ withPrograms <$> getPlanLocalBuildInfoM "p"
    let gcc = fromMaybe (error "gcc is not configured") $ lookupProgram gccProgram progs
    assertEqual "gcc location" fakeGcc (programPath gcc)
    for_ ghcCcFlags $ \flag ->
      assertBool
        ("gcc has the C compiler flag " ++ show flag ++ " of GHC")
        (flag `elem` programDefaultArgs gcc)
