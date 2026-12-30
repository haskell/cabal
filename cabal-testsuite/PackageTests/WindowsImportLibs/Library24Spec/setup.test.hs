import Test.Cabal.Prelude

import Control.Monad (when)
import Distribution.Simple.BuildPaths (mkProfSharedLibName, mkSharedLibName)
import Distribution.Simple.Compiler (compilerId)
import Distribution.Simple.InstallDirs (CopyDest (NoCopyDest), InstallDirs (..))
import Distribution.Simple.LocalBuildInfo
  ( absoluteComponentInstallDirs
  , compiler
  , hostPlatform
  , localPkgDescr
  , localUnitId
  )
import System.FilePath ((<.>), (</>))

-- On Windows, GHC writes a COFF import library (<name>.dll.a) next to every DLL
-- it links. Installing a library must also install the import library, next to
-- the DLL in the dynlib directory.
--
-- This package uses cabal-version < 3.0, which takes a separate code path in
-- the library install. ../Library covers cabal-version 3.0.
main = do
  skipUnlessWindows
  setupAndCabalTest . recordMode DoNotRecord $ do
    skipIfNoSharedLibraries
    hasProfShared <- hasProfiledSharedLibraries
    withPackageDb $ do
      setup_install $
        "--enable-shared" : ["--enable-profiling-shared" | hasProfShared]
      lbi <- getLocalBuildInfoM
      let platform = hostPlatform lbi
          compId = compilerId (compiler lbi)
          uid = localUnitId lbi
          dyndir =
            dynlibdir $
              absoluteComponentInstallDirs (localPkgDescr lbi) lbi uid NoCopyDest
          shouldInstallWithImportLib dll = do
            shouldExist (dyndir </> dll)
            shouldExist (dyndir </> dll <.> "a")
      shouldInstallWithImportLib (mkSharedLibName platform compId uid)
      when hasProfShared $
        shouldInstallWithImportLib (mkProfSharedLibName platform compId uid)
