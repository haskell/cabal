-- | Adapted from the @unliftio@ library's @UnliftIO.MemoizeSpec@
-- Copyright (c) 2017 FP Complete
-- Licensed under MIT
--
-- The @memoizeRef@ cases are left out with the function, and hspec's
-- @replicateConcurrently_@ is forked threads joined on 'MVar's.
module UnitTests.Distribution.Client.Compat.Memoize (tests) where

import Distribution.Client.Compat.Memoize

import Distribution.Client.Compat.Prelude
import Prelude ()

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (try)
import Control.Monad (replicateM, replicateM_)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)

import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

data Dummy = Dummy
  deriving (Show)

instance Exception Dummy

tests :: [TestTree]
tests =
  [ testProperty "sanity" $ \i -> ioProperty $ do
      x <- memoizeMVar $ return (i :: Int)
      (== i) <$> runMemoized x
  , testProperty "runs once" $ \i -> ioProperty $ do
      count <- newIORef (0 :: Int)
      x <- memoizeMVar $ do
        modifyIORef' count (+ 1)
        return (i :: Int)
      rs <- replicateM 10 (runMemoized x)
      n <- readIORef count
      return (all (== i) rs && n == 1)
  , testCase "runs once with exception" $ do
      count <- newIORef (0 :: Int)
      x <- memoizeMVar $ do
        modifyIORef' count (+ 1)
        throwIO Dummy
      replicateM_ 10 $ do
        r <- try (runMemoized x)
        case r of
          Left Dummy -> return ()
          Right () -> assertFailure "expected Dummy"
      assertEqual "runs" 1 =<< readIORef count
  , testProperty "runs once in multiple threads" $ \i -> ioProperty $ do
      count <- newIORef (0 :: Int)
      x <- memoizeMVar $ do
        threadDelay 10000
        atomicModifyIORef' count $ \cnt -> (cnt + 1, ())
        return (i :: Int)
      dones <- replicateM 10 $ do
        done <- newEmptyMVar
        _ <- forkIO (runMemoized x >>= putMVar done)
        return done
      rs <- traverse takeMVar dones
      n <- readIORef count
      return (all (== i) rs && n == 1)
  ]
