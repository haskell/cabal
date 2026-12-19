import Test.Cabal.Prelude

import Distribution.Simple.Program.Ar (createArLibArchive)
import Distribution.Utils.Path (makeSymbolicPath)
import Distribution.Verbosity (defaultVerbosityHandles, mkVerbosity, normal)
import Control.Exception (bracket_)
import GHC.IO.Encoding (getLocaleEncoding, setLocaleEncoding)
import System.Directory (copyFile, createDirectory, doesFileExist)
import System.IO (latin1)

-- | ar finds an object file in a directory with é under a Latin-1 locale.
main = setupTest . recordMode DoNotRecord $ do
  setup "configure" []
  setup "build" []
  lbi <- getLocalBuildInfoM
  env <- getTestEnv
  let dir = testWorkDir env </> "objs-\233"
      obj = dir </> "P.o"
      archive = dir </> "libp.a"
  liftIO $ do
    createDirectory dir
    copyFile (testDistDir env </> "build" </> "P.o") obj
    locale <- getLocaleEncoding
    bracket_ (setLocaleEncoding latin1) (setLocaleEncoding locale) $
      createArLibArchive
        (mkVerbosity defaultVerbosityHandles normal)
        lbi
        (makeSymbolicPath archive)
        [makeSymbolicPath obj]
  created <- liftIO (doesFileExist archive)
  assertBool "ar did not create the archive" created
