module Distribution.Types.GenericPackageDescription.Lens
  ( GenericPackageDescription
  , PackageFlag
  , FlagName
  , ConfVar (..)
  , module Distribution.Types.GenericPackageDescription.Lens
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Distribution.Compat.Lens
import Distribution.Compat.Prelude
import Prelude ()

import Distribution.Types.ComponentNameOf

import qualified Distribution.Types.GenericPackageDescription as T

-- We import types from their packages, so we can remove unused imports
-- and have wider inter-module dependency graph

import Distribution.Compiler (CompilerFlavor)
import Distribution.System (Arch, OS)
import Distribution.Types.Benchmark (Benchmark)
import Distribution.Types.CondTree (CondTree)
import Distribution.Types.ConfVar (ConfVar (..))
import Distribution.Types.Executable (Executable)
import Distribution.Types.Flag (FlagName, PackageFlag (MkPackageFlag))
import Distribution.Types.ForeignLib (ForeignLib)
import Distribution.Types.GenericPackageDescription (GenericPackageDescription (GenericPackageDescription))
import Distribution.Types.Library (Library)
import Distribution.Types.PackageComponents (PackageComponents (..))
import qualified Distribution.Types.PackageComponents.Lens as PC
import Distribution.Types.TestSuite (TestSuite)
import Distribution.Version (Version, VersionRange)

-------------------------------------------------------------------------------
-- GenericPackageDescription
-------------------------------------------------------------------------------

gpdScannedVersion :: Lens' GenericPackageDescription (Maybe Version)
gpdScannedVersion f s = fmap (\x -> s{T.gpdScannedVersion = x}) (f (T.gpdScannedVersion s))
{-# INLINE gpdScannedVersion #-}

genPackageFlags :: Lens' GenericPackageDescription [PackageFlag]
genPackageFlags f s = fmap (\x -> s{T.genPackageFlags = x}) (f (T.genPackageFlags s))
{-# INLINE genPackageFlags #-}

gpdComponents :: Lens' GenericPackageDescription (PackageComponents (CondTree ConfVar))
gpdComponents f s = fmap (\x -> s{T.gpdComponents = x}) (f (T.gpdComponents s))
{-# INLINE gpdComponents #-}

condLibrary :: Lens' GenericPackageDescription (Maybe (CondTree ConfVar Library))
condLibrary = gpdComponents . PC.library
{-# INLINE condLibrary #-}

condSubLibraries :: Lens' GenericPackageDescription (Map SubLibraryName (CondTree ConfVar Library))
condSubLibraries = gpdComponents . PC.subLibraries
{-# INLINE condSubLibraries #-}

condForeignLibs :: Lens' GenericPackageDescription (Map ForeignLibName (CondTree ConfVar ForeignLib))
condForeignLibs = gpdComponents . PC.foreignLibs
{-# INLINE condForeignLibs #-}

condExecutables :: Lens' GenericPackageDescription (Map ExecutableName (CondTree ConfVar Executable))
condExecutables = gpdComponents . PC.executables
{-# INLINE condExecutables #-}

condTestSuites :: Lens' GenericPackageDescription (Map TestSuiteName (CondTree ConfVar TestSuite))
condTestSuites = gpdComponents . PC.testSuites
{-# INLINE condTestSuites #-}

condBenchmarks :: Lens' GenericPackageDescription (Map BenchmarkName (CondTree ConfVar Benchmark))
condBenchmarks = gpdComponents . PC.benchmarks
{-# INLINE condBenchmarks #-}

allCondTrees
  :: Applicative f
  => ( forall a
        . CondTree ConfVar a
       -> f (CondTree ConfVar a)
     )
  -> GenericPackageDescription
  -> f GenericPackageDescription
allCondTrees f (GenericPackageDescription p v a1 (PackageComponents x1 x2 x3 x4 x5 x6)) =
  fmap (GenericPackageDescription p v a1) $
    PackageComponents
      <$> traverse f x1
      <*> traverse f x2
      <*> traverse f x3
      <*> traverse f x4
      <*> traverse f x5
      <*> traverse f x6

-------------------------------------------------------------------------------
-- Flag
-------------------------------------------------------------------------------

flagName :: Lens' PackageFlag FlagName
flagName f (MkPackageFlag x1 x2 x3 x4) = fmap (\y1 -> MkPackageFlag y1 x2 x3 x4) (f x1)
{-# INLINE flagName #-}

flagDescription :: Lens' PackageFlag Text
flagDescription f (MkPackageFlag x1 x2 x3 x4) = fmap (\y1 -> MkPackageFlag x1 (T.unpack y1) x3 x4) (f (T.pack x2))
{-# INLINE flagDescription #-}

flagDefault :: Lens' PackageFlag Bool
flagDefault f (MkPackageFlag x1 x2 x3 x4) = fmap (\y1 -> MkPackageFlag x1 x2 y1 x4) (f x3)
{-# INLINE flagDefault #-}

flagManual :: Lens' PackageFlag Bool
flagManual f (MkPackageFlag x1 x2 x3 x4) = fmap (\y1 -> MkPackageFlag x1 x2 x3 y1) (f x4)
{-# INLINE flagManual #-}

-------------------------------------------------------------------------------
-- ConfVar
-------------------------------------------------------------------------------

_OS :: Traversal' ConfVar OS
_OS f (OS os) = OS <$> f os
_OS _ x = pure x

_Arch :: Traversal' ConfVar Arch
_Arch f (Arch arch) = Arch <$> f arch
_Arch _ x = pure x

_PackageFlag :: Traversal' ConfVar FlagName
_PackageFlag f (PackageFlag flag) = PackageFlag <$> f flag
_PackageFlag _ x = pure x

_Impl :: Traversal' ConfVar (CompilerFlavor, VersionRange)
_Impl f (Impl cf vr) = uncurry Impl <$> f (cf, vr)
_Impl _ x = pure x
