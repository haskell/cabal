module Distribution.Types.PackageComponents.Lens
  ( PackageComponents
  , module Distribution.Types.PackageComponents.Lens
  ) where

import Distribution.Compat.Lens
import Distribution.Compat.Prelude
import Prelude ()

import Distribution.Types.Benchmark (Benchmark)
import Distribution.Types.ComponentNameOf
import Distribution.Types.Executable (Executable)
import Distribution.Types.ForeignLib (ForeignLib)
import Distribution.Types.Library (Library)
import Distribution.Types.PackageComponents (PackageComponents, Wrap)
import Distribution.Types.TestSuite (TestSuite)

import qualified Distribution.Types.PackageComponents as T

library :: Lens' (PackageComponents f) (Maybe (Wrap f Library))
library f s = fmap (\x -> s{T.library = x}) (f (T.library s))
{-# INLINE library #-}

subLibraries :: Lens' (PackageComponents f) (Map SubLibraryName (Wrap f Library))
subLibraries f s = fmap (\x -> s{T.subLibraries = x}) (f (T.subLibraries s))
{-# INLINE subLibraries #-}

foreignLibs :: Lens' (PackageComponents f) (Map ForeignLibName (Wrap f ForeignLib))
foreignLibs f s = fmap (\x -> s{T.foreignLibs = x}) (f (T.foreignLibs s))
{-# INLINE foreignLibs #-}

executables :: Lens' (PackageComponents f) (Map ExecutableName (Wrap f Executable))
executables f s = fmap (\x -> s{T.executables = x}) (f (T.executables s))
{-# INLINE executables #-}

testSuites :: Lens' (PackageComponents f) (Map TestSuiteName (Wrap f TestSuite))
testSuites f s = fmap (\x -> s{T.testSuites = x}) (f (T.testSuites s))
{-# INLINE testSuites #-}

benchmarks :: Lens' (PackageComponents f) (Map BenchmarkName (Wrap f Benchmark))
benchmarks f s = fmap (\x -> s{T.benchmarks = x}) (f (T.benchmarks s))
{-# INLINE benchmarks #-}
