module Distribution.Types.GenericPackageDescription
  ( GenericPackageDescription (..)
  , emptyGenericPackageDescription
  , condLibrary
  , condSubLibraries
  , condForeignLibs
  , condExecutables
  , condTestSuites
  , condBenchmarks
  ) where

import Distribution.Compat.Prelude
import Prelude ()

-- lens
import qualified Distribution.Types.Benchmark.Lens as L
import qualified Distribution.Types.BuildInfo.Lens as L
import qualified Distribution.Types.Executable.Lens as L
import qualified Distribution.Types.ForeignLib.Lens as L
import qualified Distribution.Types.Library.Lens as L
import qualified Distribution.Types.PackageHeader.Lens as L
import qualified Distribution.Types.TestSuite.Lens as L

import Distribution.Types.PackageComponents
import Distribution.Types.PackageHeader

import Distribution.Package
import Distribution.Types.Benchmark
import Distribution.Types.ComponentNameOf
import Distribution.Types.CondTree
import Distribution.Types.ConfVar
import Distribution.Types.Executable
import Distribution.Types.Flag
import Distribution.Types.ForeignLib
import Distribution.Types.Library
import Distribution.Types.TestSuite
import Distribution.Version

-- ---------------------------------------------------------------------------
-- The 'GenericPackageDescription' type

data GenericPackageDescription = GenericPackageDescription
  { gpdPackageHeader :: PackageHeader
  -- ^ The package-level fields, which this has in common with a
  -- 'PackageDescription'.
  , gpdScannedVersion :: Maybe Version
  -- ^ This is a version as specified in source.
  --   We populate this field in index reading for dummy GPDs,
  --   only when GPD reading failed, but scanning haven't.
  --
  --   Cabal-the-library never produces GPDs with Just as gpdScannedVersion.
  --
  --   Perfectly, PackageIndex should have sum type, so we don't need to
  --   have dummy GPDs.
  , genPackageFlags :: [PackageFlag]
  , gpdComponents :: PackageComponents (CondTree ConfVar)
  -- ^ The components, each a condition tree.
  }
  deriving (Show, Eq, Data, Generic)

instance Package GenericPackageDescription where
  packageId = packageId . gpdPackageHeader

instance Binary GenericPackageDescription
instance Structured GenericPackageDescription
instance NFData GenericPackageDescription

emptyGenericPackageDescription :: GenericPackageDescription
emptyGenericPackageDescription = GenericPackageDescription emptyPackageHeader Nothing [] emptyPackageComponents

-- | The main library's condition tree.
condLibrary :: GenericPackageDescription -> Maybe (CondTree ConfVar Library)
condLibrary = library . gpdComponents

-- | The sub-libraries' condition trees.
condSubLibraries :: GenericPackageDescription -> Map SubLibraryName (CondTree ConfVar Library)
condSubLibraries = subLibraries . gpdComponents

-- | The foreign libraries' condition trees.
condForeignLibs :: GenericPackageDescription -> Map ForeignLibName (CondTree ConfVar ForeignLib)
condForeignLibs = foreignLibs . gpdComponents

-- | The executables' condition trees.
condExecutables :: GenericPackageDescription -> Map ExecutableName (CondTree ConfVar Executable)
condExecutables = executables . gpdComponents

-- | The test suites' condition trees.
condTestSuites :: GenericPackageDescription -> Map TestSuiteName (CondTree ConfVar TestSuite)
condTestSuites = testSuites . gpdComponents

-- | The benchmarks' condition trees.
condBenchmarks :: GenericPackageDescription -> Map BenchmarkName (CondTree ConfVar Benchmark)
condBenchmarks = benchmarks . gpdComponents

-- -----------------------------------------------------------------------------
-- Traversal Instances

instance L.HasBuildInfos GenericPackageDescription where
  traverseBuildInfos f s = (\x -> s{gpdComponents = x}) <$> L.traverseBuildInfos f (gpdComponents s)

instance L.HasLibraries GenericPackageDescription where
  traverseLibrariesWithKey f s = (\x -> s{gpdComponents = x}) <$> L.traverseLibrariesWithKey f (gpdComponents s)

instance L.HasExecutables GenericPackageDescription where
  traverseExecutablesWithKey f s = (\x -> s{gpdComponents = x}) <$> L.traverseExecutablesWithKey f (gpdComponents s)

instance L.HasForeignLibs GenericPackageDescription where
  traverseForeignLibsWithKey f s = (\x -> s{gpdComponents = x}) <$> L.traverseForeignLibsWithKey f (gpdComponents s)

instance L.HasTestSuites GenericPackageDescription where
  traverseTestSuitesWithKey f s = (\x -> s{gpdComponents = x}) <$> L.traverseTestSuitesWithKey f (gpdComponents s)

instance L.HasBenchmarks GenericPackageDescription where
  traverseBenchmarksWithKey f s = (\x -> s{gpdComponents = x}) <$> L.traverseBenchmarksWithKey f (gpdComponents s)

instance L.HasPackageHeader GenericPackageDescription where
  packageHeader f s = fmap (\x -> s{gpdPackageHeader = x}) (f (gpdPackageHeader s))
