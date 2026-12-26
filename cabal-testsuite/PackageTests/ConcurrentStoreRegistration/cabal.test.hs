import Test.Cabal.Prelude

import Control.Exception (finally)
import Control.Monad (filterM)
import Data.List (isInfixOf)
import Distribution.Simple.Program.Run (getEffectiveEnvironment)
import GHC.IO.Handle.Lock (LockMode (ExclusiveLock), hLock, hUnlock)
import System.Directory (doesDirectoryExist, listDirectory)
import System.Exit (ExitCode (ExitSuccess))
import System.IO
import System.Process
import System.Timeout (timeout)

-- | Regression test for #12687: a build that registers a unit in the store waits
-- for the lock of the store's package db, which the test holds.
main = cabalTest . recordMode DoNotRecord . withShorterPathForNewBuildStore . withRepo "repo" $ do
  cabal "v2-build" ["no-deps"]

  testEnv <- getTestEnv
  let store = testStoreDir testEnv
  compilerDirs <-
    liftIO $
      filterM (\d -> doesDirectoryExist (store </> d </> "package.db"))
        =<< listDirectory store
  compilerDir <- case compilerDirs of
    [d] -> return (store </> d)
    _ -> assertFailure $ "Expected one package db in the store, but found: " ++ show compilerDirs
  let registrations =
        filter ((== ".conf") . takeExtension)
          <$> listDirectory (compilerDir </> "package.db")
  before <- liftIO registrations
  assertEqual "Units in the store before the build" [] before

  cabalPath <- programPath <$> requireProgramM cabalProgram
  buildEnv <- liftIO $ getEffectiveEnvironment (testEnvironment testEnv)
  let args =
        [ "--store-dir=" ++ store
        , "v2-build"
        , "-v2"
        , "--builddir=" ++ testDistDir testEnv
        , "-j1"
        , "with-dep"
        ]
  (waited, exitCode) <- liftIO $ do
    lock <- openFile (compilerDir </> ".package.db.lock") ReadWriteMode
    (`finally` hClose lock) $ do
      hLock lock ExclusiveLock
      (readEnd, writeEnd) <- createPipe
      hSetEncoding readEnd utf8
      let build =
            (proc cabalPath args)
              { cwd = Just (testCurrentDir testEnv)
              , env = buildEnv
              , std_out = UseHandle writeEnd
              , std_err = UseHandle writeEnd
              }
          untilItWaits = do
            eof <- hIsEOF readEnd
            if eof
              then return False
              else do
                line <- hGetLine readEnd
                putStrLn line
                if "Waiting for file lock on package database" `isInfixOf` line
                  then return True
                  else untilItWaits
      withCreateProcess build $ \_ _ _ process -> do
        waited <-
          timeout (5 * 60 * 1000000) untilItWaits
            >>= maybe (fail "The build did not finish and did not wait for the lock in 5 minutes") return
        hUnlock lock
        hGetContents readEnd >>= putStr
        exitCode <- waitForProcess process
        return (waited, exitCode)

  assertBool "cabal registered a unit in the store and did not wait for the lock of the package db" waited
  assertEqual "Exit code of the build" ExitSuccess exitCode
  after <- liftIO registrations
  assertEqual "Number of units in the store after the build" 1 (length after)
