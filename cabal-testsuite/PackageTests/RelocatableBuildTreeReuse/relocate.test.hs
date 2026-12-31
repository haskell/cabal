import Test.Cabal.Prelude
import Test.Cabal.Monad (testSourceCopyDir, testVerbosity)

import Control.Monad.Trans.Reader (withReaderT)
import Distribution.Simple.Utils (copyDirectoryRecursive)
import System.Directory (copyFile, createDirectoryIfMissing)
import System.Process (callProcess)

main = do
  skipIfWindows "build-tree relocation is not verified on Windows"
  cabalTest $ recordMode DoNotRecord $ do
    env <- getTestEnv
    let v = testVerbosity env
        root = testCurrentDir env
        origSrc = testSourceCopyDir env </> "orig"
        relocSrc = testSourceCopyDir env </> "relocated"
        relocBuild = ["--builddir=dist-reloc"]
        copyPkg from to = liftIO $ do
          createDirectoryIfMissing True to
          copyFile (from </> "relocatable-reuse.cabal") (to </> "relocatable-reuse.cabal")
          copyFile (from </> "cabal.project") (to </> "cabal.project")
          copyDirectoryRecursive v (from </> "src") (to </> "src")
          copyDirectoryRecursive v (from </> "app") (to </> "app")
          copyDirectoryRecursive v (from </> "data") (to </> "data")
          copyDirectoryRecursive v (from </> "pkgs") (to </> "pkgs")

    copyPkg root origSrc
    withReaderT (\e -> e{testRelativeCurrentDir = "orig"}) $
      cabal "build" relocBuild

    -- Keep the timestamps, otherwise GHC may rebuild modules.
    liftIO $ callProcess "cp" ["-Rp", origSrc, relocSrc]

    withReaderT (\e -> e{testRelativeCurrentDir = "relocated"}) $ do
      r <- cabal' "build" relocBuild
      assertOutputDoesNotContain "Compiling" r

      -- An edit in the copy must be built in the copy, not in the original.
      writeSourceFile ("pkgs" </> "sub" </> "src" </> "Sub.hs") $
        unlines
          [ "module Sub (subGreeting) where"
          , "subGreeting :: String"
          , "subGreeting = \"edited\""
          ]
      cabal' "run" (relocBuild ++ ["rr-exe"]) >>= assertOutputContains "edited"
