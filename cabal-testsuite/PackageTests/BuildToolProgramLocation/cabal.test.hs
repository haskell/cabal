import Test.Cabal.Prelude

import Distribution.Simple.BuildPaths (exeExtension)
import Distribution.System (buildPlatform)
import Distribution.Types.LocalBuildInfo (withPrograms)

-- A program given by 'build-tool-depends' takes precedence over the program
-- of the same name that comes with the compiler (here hsc2hs).
main = cabalTest $ recordMode DoNotRecord $ do
  cabal "v2-build" ["p"]
  withPlan $ do
    progs <- withPrograms <$> getPlanLocalBuildInfoM "p"
    buildTool <- planExePath "fake-hsc2hs" "hsc2hs"
    assertEqual
      "hsc2hs location"
      (Just (FoundOnSystem (buildTool <.> exeExtension buildPlatform)))
      (programLocation <$> lookupProgram hsc2hsProgram progs)
