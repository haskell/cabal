import Test.Cabal.Prelude

import Distribution.Simple.Program.Ar (createArLibArchive)
import Distribution.Utils.Path (makeSymbolicPath)
import Distribution.Verbosity (defaultVerbosityHandles, mkVerbosity, normal)
import GHC.IO.Encoding (setLocaleEncoding)
import System.Directory (copyFile, createDirectory, doesFileExist)
import System.IO (latin1)

-- | The object files that @ar@'s response file names must reach @ar@ whatever
-- the locale encoding is. Here it is Latin-1 and the path has é, as under
-- code page 1252 on Windows, where llvm-ar reads the file as UTF-8.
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
    setLocaleEncoding latin1
    createArLibArchive
      (mkVerbosity defaultVerbosityHandles normal)
      lbi
      (makeSymbolicPath archive)
      [makeSymbolicPath obj]
  created <- liftIO (doesFileExist archive)
  assertBool "ar did not create the archive" created
