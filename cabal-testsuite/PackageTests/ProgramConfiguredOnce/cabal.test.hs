import Test.Cabal.Prelude

import System.Directory (createDirectory, getPermissions, setOwnerExecutable, setPermissions)

-- The programs configured once for the whole project (here hsc2hs) are not
-- configured again for each package whose configuration leads to the same
-- programs.
main = do
  skipIfWindows "uses a shell script as hsc2hs"
  cabalTest $ recordMode DoNotRecord $ do
    env <- getTestEnv
    hsc2hs <- programPathM hsc2hsProgram
    let dir = testCurrentDir env
        wrapper = dir </> "bin" </> "hsc2hs"
        logFile = dir </> "hsc2hs.log"
    liftIO $ do
      createDirectory (dir </> "bin")
      writeFile wrapper $
        unlines
          [ "#!/bin/sh"
          , "echo \"$@\" >> " ++ shellQuote logFile
          , "exec " ++ shellQuote hsc2hs ++ " \"$@\""
          ]
      setExecutable wrapper
      writeFile (dir </> "cabal.project") $
        unlines
          [ "packages: p q"
          , "package *"
          , "  hsc2hs-location: " ++ wrapper
          ]
    cabal "v2-build" ["all"]
    runs <- liftIO $ lines <$> readFile logFile
    assertEqual "runs of hsc2hs" ["--version"] runs
  where
    setExecutable path = do
      perms <- getPermissions path
      setPermissions path (setOwnerExecutable True perms)
