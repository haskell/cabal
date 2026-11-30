module Distribution.Types.GenericPackageDescription
  ( GenericPackageDescription (..)
  , emptyGenericPackageDescription
  ) where

import Distribution.Compat.Prelude
import Prelude ()

import qualified Data.Map as Map

-- lens
import qualified Distribution.Types.Benchmark.Lens as L
import qualified Distribution.Types.BuildInfo.Lens as L
import qualified Distribution.Types.Executable.Lens as L
import qualified Distribution.Types.ForeignLib.Lens as L
import qualified Distribution.Types.Library.Lens as L
import qualified Distribution.Types.PackageHeader.Lens as L
import qualified Distribution.Types.TestSuite.Lens as L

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
import Distribution.Types.LibraryName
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
  , condLibrary :: Maybe (CondTree ConfVar Library)
  , condSubLibraries
      :: Map
          SubLibraryName
          (CondTree ConfVar Library)
  , condForeignLibs
      :: Map
          ForeignLibName
          (CondTree ConfVar ForeignLib)
  , condExecutables
      :: Map
          ExecutableName
          (CondTree ConfVar Executable)
  , condTestSuites
      :: Map
          TestSuiteName
          (CondTree ConfVar TestSuite)
  , condBenchmarks
      :: Map
          BenchmarkName
          (CondTree ConfVar Benchmark)
  }
  deriving (Show, Eq, Data, Generic)

instance Package GenericPackageDescription where
  packageId = packageId . gpdPackageHeader

instance Binary GenericPackageDescription
instance Structured GenericPackageDescription
instance NFData GenericPackageDescription

emptyGenericPackageDescription :: GenericPackageDescription
emptyGenericPackageDescription = GenericPackageDescription emptyPackageHeader Nothing [] Nothing mempty mempty mempty mempty mempty

-- -----------------------------------------------------------------------------
-- Traversal Instances

instance L.HasBuildInfos GenericPackageDescription where
  traverseBuildInfos f (GenericPackageDescription p v a1 x1 x2 x3 x4 x5 x6) =
    GenericPackageDescription p v a1
      <$> (traverse . traverse . L.buildInfo) f x1
      <*> (traverse . traverse . L.buildInfo) f x2
      <*> (traverse . traverse . L.buildInfo) f x3
      <*> (traverse . traverse . L.buildInfo) f x4
      <*> (traverse . traverse . L.buildInfo) f x5
      <*> (traverse . traverse . L.buildInfo) f x6

instance L.HasLibraries GenericPackageDescription where
  traverseLibrariesWithKey f (GenericPackageDescription p v a1 x1 x2 x3 x4 x5 x6) =
    GenericPackageDescription p v a1
      <$> (traverse . traverse) (f LMainLibName) x1
      <*> Map.traverseWithKey (traverse . f . LSubLibName) x2
      <*> pure x3
      <*> pure x4
      <*> pure x5
      <*> pure x6

instance L.HasExecutables GenericPackageDescription where
  traverseExecutablesWithKey f s = fmap (\x -> s{condExecutables = x}) (Map.traverseWithKey (traverse . f) (condExecutables s))

instance L.HasForeignLibs GenericPackageDescription where
  traverseForeignLibsWithKey f s = fmap (\x -> s{condForeignLibs = x}) (Map.traverseWithKey (traverse . f) (condForeignLibs s))

instance L.HasTestSuites GenericPackageDescription where
  traverseTestSuitesWithKey f s = fmap (\x -> s{condTestSuites = x}) (Map.traverseWithKey (traverse . f) (condTestSuites s))

instance L.HasBenchmarks GenericPackageDescription where
  traverseBenchmarksWithKey f s = fmap (\x -> s{condBenchmarks = x}) (Map.traverseWithKey (traverse . f) (condBenchmarks s))

instance L.HasPackageHeader GenericPackageDescription where
  packageHeader f s = fmap (\x -> s{gpdPackageHeader = x}) (f (gpdPackageHeader s))
