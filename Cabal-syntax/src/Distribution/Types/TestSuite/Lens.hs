module Distribution.Types.TestSuite.Lens
  ( TestSuite
  , module Distribution.Types.TestSuite.Lens
  ) where

import Distribution.Compat.Lens
import Distribution.Compat.Prelude
import Prelude ()

import qualified Data.Set as Set

import Distribution.Types.BuildInfo (BuildInfo)
import Distribution.Types.ComponentNameOf (TestSuiteName)
import Distribution.Types.TestSuite (TestSuite)
import Distribution.Types.TestSuiteInterface (TestSuiteInterface)

import qualified Distribution.Types.TestSuite as T

testInterface :: Lens' TestSuite TestSuiteInterface
testInterface f s = fmap (\x -> s{T.testInterface = x}) (f (T.testInterface s))
{-# INLINE testInterface #-}

testBuildInfo :: Lens' TestSuite BuildInfo
testBuildInfo f s = fmap (\x -> s{T.testBuildInfo = x}) (f (T.testBuildInfo s))
{-# INLINE testBuildInfo #-}

class HasTestSuites a where
  -- | Traverse the testSuites, with their names.
  traverseTestSuitesWithKey :: TraversalWithKey' TestSuiteName a TestSuite

-- | Traverse the testSuites.
traverseTestSuites :: HasTestSuites a => Traversal' a TestSuite
traverseTestSuites f = traverseTestSuitesWithKey (const f)

-- | The names of the testSuites.
testSuiteNames :: HasTestSuites a => a -> Set TestSuiteName
testSuiteNames = getConst . traverseTestSuitesWithKey (\n _ -> Const (Set.singleton n))
