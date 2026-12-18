import qualified Data.Map as Map
import Distribution.Simple.Compiler (compilerProperties, compilerVersion)
import Distribution.System (OS (Windows), buildOS)
import System.Directory (copyFile, createDirectoryIfMissing, doesFileExist)
import Test.Cabal.Prelude

main = cabalTest $ do
  env <- getTestEnv
  let srcDir = testSourceDir env
      projDir = testWorkDir env </> "proj-文档"
      buildDir = projDir </> "dist-newstyle"
  liftIO $ do
    createDirectoryIfMissing True projDir
    copyFile (srcDir </> "proj.cabal") (projDir </> "proj.cabal")
    copyFile (srcDir </> "Main.hs") (projDir </> "Main.hs")

  ghcExe <- liftIO $ findUnwrappedGhc env
  withDirectory projDir $
    cabal "v2-build" ["-w", ghcExe, "--builddir", buildDir, "exe:unicode-project-dir"]

findUnwrappedGhc :: TestEnv -> IO FilePath
findUnwrappedGhc env = do
  let defaultGhc = testGhcPath env
  if buildOS /= Windows
    then pure defaultGhc
    else case Map.lookup "LibDir" (compilerProperties (testCompiler env)) of
      Nothing -> pure defaultGhc
      Just libdir -> do
        let ver = prettyShow (compilerVersion (testCompiler env))
            candidate = takeDirectory libdir </> "bin" </> ("ghc-" ++ ver ++ ".exe")
        exists <- doesFileExist candidate
        pure $ if exists then candidate else defaultGhc
