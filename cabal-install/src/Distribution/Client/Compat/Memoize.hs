-- | Run an action once, on demand, and keep its result.
--
-- Adapted from the @unliftio@ library, module "UnliftIO.Memoize"
-- Copyright (c) 2017 FP Complete
-- Licensed under MIT
--
-- Only the 'MVar' variant is kept, in 'IO' rather than @MonadUnliftIO@.
--
-- If a synchronous exception is thrown while performing the computation,
-- that result is saved and rethrown each time 'runMemoized' is called
-- subsequently. An asynchronous exception is not saved, so the computation
-- runs again on the next call.
module Distribution.Client.Compat.Memoize
  ( Memoized
  , runMemoized
  , memoizeMVar
  ) where

import Distribution.Client.Compat.Prelude
import Prelude ()

import Control.Concurrent.MVar (modifyMVar, newMVar)
import qualified Control.Exception.Safe as Safe

-- | A "run once" value, with the result saved. Extract the value with
-- 'runMemoized'. Make one with 'memoizeMVar', which guarantees that only one
-- thread runs the action, and that it runs at most once.
newtype Memoized a = Memoized (IO a)
  deriving (Functor, Applicative, Monad)

instance Show (Memoized a) where
  show _ = "<<Memoized>>"

-- | Extract a value from a 'Memoized', running its action if no result is
-- saved yet.
runMemoized :: Memoized a -> IO a
runMemoized (Memoized m) = m
{-# INLINE runMemoized #-}

-- | Make a 'Memoized' value, using an 'MVar' so that the action runs only
-- once, even when several threads ask for the value at the same time.
memoizeMVar :: IO a -> IO (Memoized a)
memoizeMVar action = do
  var <- newMVar Nothing
  pure $ Memoized $ join $ modifyMVar var $ \mres -> do
    res <- maybe (Safe.tryAny action) pure mres
    pure (Just res, either throwIO pure res)
