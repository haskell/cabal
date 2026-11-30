module UnitTests.Distribution.Client.ProjectBuilding.Types (tests) where

import Distribution.Client.ProjectBuilding.Types

import Distribution.Client.Compat.Prelude
import Prelude ()

import Distribution.InstalledPackageInfo (InstalledPackageInfo (..), emptyInstalledPackageInfo)
import Distribution.Package (PackageIdentifier (..), mkPackageName, mkUnitId)
import Distribution.Simple.PackageIndex (InstalledPackageIndex)
import qualified Distribution.Simple.PackageIndex as PackageIndex
import Distribution.Version (mkVersion)

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (ErrorCall (..), try)
import Control.Monad (replicateM)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)

import Test.Tasty
import Test.Tasty.HUnit

-- | The per-project installed package index: the bulk read of the package dbs
-- runs once, on first use, and the libraries registered during the run are
-- in the index whether they were registered before or after that read.
tests :: [TestTree]
tests =
  [ testCase "reads the package dbs once, on first read" $ do
      (count, index) <- counted (pure (PackageIndex.fromList [fromDbs]))
      assertEqual "before any read" 0 =<< readIORef count
      ipis <- replicateM 3 (readProjectInstalledIndex index)
      assertEqual "reads" 1 =<< readIORef count
      assertEqual "contents" (replicate 3 [fromDbs]) (map PackageIndex.allPackages ipis)
  , testCase "a library registered before the read is in it" $ do
      (_, index) <- counted (pure (PackageIndex.fromList [fromDbs]))
      insertProjectInstalledIndex registered index
      ipi <- readProjectInstalledIndex index
      assertEqual "contents" [fromDbs, registered] (PackageIndex.allPackages ipi)
  , testCase "a library registered after the read is in it" $ do
      (_, index) <- counted (pure (PackageIndex.fromList [fromDbs]))
      _ <- readProjectInstalledIndex index
      insertProjectInstalledIndex registered index
      ipi <- readProjectInstalledIndex index
      assertEqual "contents" [fromDbs, registered] (PackageIndex.allPackages ipi)
  , testCase "a library registered this run replaces the dbs' entry" $ do
      -- The same unit id and package id, so the index invariants hold, with
      -- a field that tells the two apart.
      let stale = registered{libraryDirs = ["from-the-dbs"]}
      (_, index) <- counted (pure (PackageIndex.fromList [fromDbs, stale]))
      insertProjectInstalledIndex registered index
      ipi <- readProjectInstalledIndex index
      assertEqual "entry" (Just registered) (PackageIndex.lookupUnitId ipi (installedUnitId registered))
  , testCase "a read that fails is retried by the next read" $ do
      -- TODO: Use memoizeMVar to fix this. A failed read is not kept, so every
      -- later read, one per package configured, runs the package db dumps again
      -- to fail again. The read should run once and its failure be kept.
      (count, index) <- counted (throwIO (ErrorCall "no ghc-pkg") :: IO InstalledPackageIndex)
      rs <- replicateM 3 (try (readProjectInstalledIndex index))
      assertEqual "failures" (replicate 3 (Left (ErrorCall "no ghc-pkg"))) (map (fmap PackageIndex.allPackages) rs)
      assertEqual "reads" 3 =<< readIORef count
  , testCase "concurrent first readers share one read" $ do
      (count, index) <- counted (threadDelay 10000 >> pure (PackageIndex.fromList [fromDbs]))
      dones <- replicateM 8 $ do
        done <- newEmptyMVar
        _ <- forkIO (readProjectInstalledIndex index >>= putMVar done)
        return done
      ipis <- traverse takeMVar dones
      assertEqual "reads" 1 =<< readIORef count
      assertEqual "contents" (replicate 8 [fromDbs]) (map PackageIndex.allPackages ipis)
  ]
  where
    -- An index over the given bulk read, with a count of how many times the
    -- read has been started.
    counted :: IO InstalledPackageIndex -> IO (IORef Int, ProjectInstalledIndex)
    counted readPackageDbs = do
      count <- newIORef (0 :: Int)
      index <- newProjectInstalledIndex $ do
        atomicModifyIORef' count (\n -> (n + 1, ()))
        readPackageDbs
      return (count, index)

    -- A library the package dbs hold, and one registered during the run.
    fromDbs, registered :: InstalledPackageInfo
    fromDbs = library "dbs" [1]
    registered = library "reg" [1]

    library :: String -> [Int] -> InstalledPackageInfo
    library name version =
      emptyInstalledPackageInfo
        { sourcePackageId = PackageIdentifier (mkPackageName name) (mkVersion version)
        , installedUnitId = mkUnitId (name ++ "-" ++ intercalate "." (map show version) ++ "-inplace")
        }
