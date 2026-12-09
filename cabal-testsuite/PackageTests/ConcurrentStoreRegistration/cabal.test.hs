import Test.Cabal.Prelude

import Control.Exception (finally)
import Control.Monad (filterM)
import Data.List (isInfixOf)
import Distribution.Simple.Program.Run (getEffectiveEnvironment)
import GHC.IO.Handle.Lock (LockMode (ExclusiveLock), hLock, hUnlock)
import System.Directory (doesDirectoryExist, listDirectory)
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath (takeExtension)
import System.IO
import System.Process
import System.Timeout (timeout)

-- | Regression test for #12687.
--
-- To register a unit in the store, cabal writes the registration file of the
-- unit into the package db of the store and then runs @ghc-pkg recache@. When
-- two cabal processes do this at the same time, @ghc-pkg@ can write a
-- @package.cache@ that lacks one of the two units (GHC issue #28239). So a
-- cabal process has to hold the lock of the package db during the two steps.
--
-- The race needs two registrations at almost the same time, so this test does
-- not try to hit it. The test holds the lock itself, and checks that a build
-- with a unit to register waits for the lock.
main = cabalTest . recordMode DoNotRecord . withShorterPathForNewBuildStore . withRepo "repo" $ do
  -- Make cabal create the package db of the store. Once the package db is
  -- there, the only use that cabal has for its lock is to register a unit, and
  -- this build registers none.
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
        , -- cabal says that it waits for a lock at this verbosity.
          "-v2"
        , "--builddir=" ++ testDistDir testEnv
        , "-j1"
        , "with-dep"
        ]
  (waited, exitCode) <- liftIO $ do
    -- The lock file is next to the package db: see withPackageDBLock in
    -- Distribution.Client.Store.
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
          -- Copy the output of the build to ours, up to the line where cabal
          -- says that it waits for the lock, or up to the end of the output.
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
        -- Without the lock, the build can go on.
        hUnlock lock
        hGetContents readEnd >>= putStr
        exitCode <- waitForProcess process
        return (waited, exitCode)

  assertBool "cabal registered a unit in the store and did not wait for the lock of the package db" waited
  assertEqual "Exit code of the build" ExitSuccess exitCode
  after <- liftIO registrations
  assertEqual "Number of units in the store after the build" 1 (length after)
