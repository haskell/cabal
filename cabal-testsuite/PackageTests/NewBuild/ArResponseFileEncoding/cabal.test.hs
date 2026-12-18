import Test.Cabal.Prelude

import Distribution.Simple.Utils (copyDirectoryRecursive)
import Distribution.Verbosity (defaultVerbosityHandles, mkVerbosity, silent)

-- | A library in a directory whose name has a character of the Windows code
-- page but is not ASCII: the paths in @ar@'s response file must reach
-- llvm-ar, which reads the file as UTF-8.
main = do
  skipUnlessWindows
  cabalTest . recordMode DoNotRecord $ do
    env <- getTestEnv
    let dir = testCurrentDir env </> "proj-\233"
    liftIO $
      copyDirectoryRecursive
        (mkVerbosity defaultVerbosityHandles silent)
        (testCurrentDir env </> "proj")
        dir
    withDirectory dir $
      cabal "v2-build" ["--builddir", dir </> "dist", "all"]
