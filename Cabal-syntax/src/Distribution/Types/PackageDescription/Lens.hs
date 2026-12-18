{-# LANGUAGE DataKinds #-}

module Distribution.Types.PackageDescription.Lens
  ( PackageDescription
  , module Distribution.Types.PackageDescription.Lens
  ) where

import qualified Data.Map as Map
import Distribution.Compat.Lens
import Distribution.Compat.Prelude
import Prelude ()

import Distribution.Types.ComponentNameOf

import Distribution.ModuleName (ModuleName)
import Distribution.Types.Benchmark (Benchmark, benchmarkModules)
import Distribution.Types.Benchmark.Lens (benchmarkBuildInfo)
import Distribution.Types.BuildInfo (BuildInfo)
import Distribution.Types.ComponentName (ComponentName (..))
import Distribution.Types.Executable (Executable, exeModules)
import Distribution.Types.Executable.Lens (exeBuildInfo)
import Distribution.Types.ForeignLib (ForeignLib, foreignLibModules)
import Distribution.Types.ForeignLib.Lens (foreignLibBuildInfo)
import Distribution.Types.Library (Library, explicitLibModules)
import Distribution.Types.Library.Lens (libBuildInfo)
import Distribution.Types.LibraryName (LibraryName (..))
import Distribution.Types.PackageDescription (PackageDescription)
import Distribution.Types.TestSuite (TestSuite, testModules)
import Distribution.Types.TestSuite.Lens (testBuildInfo)

import qualified Distribution.Types.PackageDescription as T

library :: Lens' PackageDescription (Maybe Library)
library f s = fmap (\x -> s{T.library = x}) (f (T.library s))
{-# INLINE library #-}

subLibraries :: Lens' PackageDescription (Map SubLibraryName Library)
subLibraries f s = fmap (\x -> s{T.subLibraries = x}) (f (T.subLibraries s))
{-# INLINE subLibraries #-}

executables :: Lens' PackageDescription (Map ExecutableName Executable)
executables f s = fmap (\x -> s{T.executables = x}) (f (T.executables s))
{-# INLINE executables #-}

foreignLibs :: Lens' PackageDescription (Map ForeignLibName ForeignLib)
foreignLibs f s = fmap (\x -> s{T.foreignLibs = x}) (f (T.foreignLibs s))
{-# INLINE foreignLibs #-}

testSuites :: Lens' PackageDescription (Map TestSuiteName TestSuite)
testSuites f s = fmap (\x -> s{T.testSuites = x}) (f (T.testSuites s))
{-# INLINE testSuites #-}

benchmarks :: Lens' PackageDescription (Map BenchmarkName Benchmark)
benchmarks f s = fmap (\x -> s{T.benchmarks = x}) (f (T.benchmarks s))
{-# INLINE benchmarks #-}

-- | @since 3.0.0.0
allLibraries :: Traversal' PackageDescription Library
allLibraries f pd = mk <$> traverse f (T.library pd) <*> traverse f (T.subLibraries pd)
  where
    mk l ls = pd{T.library = l, T.subLibraries = ls}

-- | @since 2.4
componentModules :: Monoid r => ComponentName -> Getting r PackageDescription [ModuleName]
componentModules cname = case cname of
  CLibName name -> library' name . getting explicitLibModules
  CFLibName name -> foreignLibs . atKey name . getting foreignLibModules
  CExeName name -> executables . atKey name . getting exeModules
  CTestName name -> testSuites . atKey name . getting testModules
  CBenchName name -> benchmarks . atKey name . getting benchmarkModules

-- | @since 2.4
componentBuildInfo :: ComponentName -> Traversal' PackageDescription BuildInfo
componentBuildInfo cname = case cname of
  CLibName name -> library' name . libBuildInfo
  CFLibName name -> foreignLibs . atKey name . foreignLibBuildInfo
  CExeName name -> executables . atKey name . exeBuildInfo
  CTestName name -> testSuites . atKey name . testBuildInfo
  CBenchName name -> benchmarks . atKey name . benchmarkBuildInfo

-- | The library of the given name, if the package has it.
library' :: LibraryName -> Traversal' PackageDescription Library
library' LMainLibName = library . traverse
library' (LSubLibName name) = subLibraries . atKey name

-- | The value at the given key, if there is one.
atKey :: Ord k => k -> Traversal' (Map k v) v
atKey k f m = case Map.lookup k m of
  Just v -> (\v' -> Map.insert k v' m) <$> f v
  Nothing -> pure m
