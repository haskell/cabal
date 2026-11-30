{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | The components of a package, each wrapped in a functor: the condition
-- trees of a 'Distribution.Types.GenericPackageDescription.GenericPackageDescription'
-- are @'PackageComponents' ('CondTree' 'ConfVar')@, and the configured
-- components of a 'Distribution.Types.PackageDescription.PackageDescription'
-- are @'PackageComponents' 'Identity'@.
module Distribution.Types.PackageComponents
  ( PackageComponents (..)
  , Wrap
  , ForAllComponents
  , emptyPackageComponents
  , TraverseWrapped (..)
  , unconditionalComponents
  , ignoreComponentConditions
  ) where

import Distribution.Compat.Prelude
import Prelude ()

import Data.Kind (Constraint, Type)

import Distribution.Types.Benchmark
import Distribution.Types.ComponentNameOf
import Distribution.Types.CondTree
import Distribution.Types.Executable
import Distribution.Types.ForeignLib
import Distribution.Types.Library
import Distribution.Types.LibraryName
import Distribution.Types.TestSuite

import qualified Data.Map as Map
import qualified Distribution.Types.Benchmark.Lens as L
import qualified Distribution.Types.BuildInfo.Lens as L
import qualified Distribution.Types.Executable.Lens as L
import qualified Distribution.Types.ForeignLib.Lens as L
import qualified Distribution.Types.Library.Lens as L
import qualified Distribution.Types.TestSuite.Lens as L

-- | A component wrapped in @f@, except that 'Identity' wraps nothing, so
-- that the components of a
-- 'Distribution.Types.PackageDescription.PackageDescription' are plain.
type family Wrap (f :: Type -> Type) (a :: Type) :: Type where
  Wrap Identity a = a
  Wrap f a = f a

-- | The components of a package, each wrapped in @f@.
data PackageComponents (f :: Type -> Type) = PackageComponents
  { library :: Maybe (Wrap f Library)
  -- ^ The main library, which has no name.
  , subLibraries :: Map SubLibraryName (Wrap f Library)
  , foreignLibs :: Map ForeignLibName (Wrap f ForeignLib)
  , executables :: Map ExecutableName (Wrap f Executable)
  , testSuites :: Map TestSuiteName (Wrap f TestSuite)
  , benchmarks :: Map BenchmarkName (Wrap f Benchmark)
  }
  deriving (Generic)

-- | @c@ holds for each kind of component, wrapped in @f@.
type ForAllComponents (c :: Type -> Constraint) (f :: Type -> Type) =
  ( c (Wrap f Library)
  , c (Wrap f ForeignLib)
  , c (Wrap f Executable)
  , c (Wrap f TestSuite)
  , c (Wrap f Benchmark)
  )

deriving instance ForAllComponents Show f => Show (PackageComponents f)
deriving instance ForAllComponents Read f => Read (PackageComponents f)
deriving instance ForAllComponents Eq f => Eq (PackageComponents f)
deriving instance ForAllComponents Ord f => Ord (PackageComponents f)
deriving instance (Typeable f, ForAllComponents Data f) => Data (PackageComponents f)

instance ForAllComponents Binary f => Binary (PackageComponents f)
instance (Typeable f, ForAllComponents Structured f) => Structured (PackageComponents f)
instance ForAllComponents NFData f => NFData (PackageComponents f)

-- | No components at all.
emptyPackageComponents :: PackageComponents f
emptyPackageComponents =
  PackageComponents
    { library = Nothing
    , subLibraries = mempty
    , foreignLibs = mempty
    , executables = mempty
    , testSuites = mempty
    , benchmarks = mempty
    }

-- | Functors whose wrapped components can be traversed, so that the
-- components of a 'PackageComponents' can be traversed whatever wraps them.
class TraverseWrapped (f :: Type -> Type) where
  traverseWrapped :: Applicative g => proxy f -> (a -> g a) -> Wrap f a -> g (Wrap f a)

instance TraverseWrapped Identity where
  traverseWrapped _ = id

instance TraverseWrapped (CondTree v) where
  traverseWrapped _ = traverse

instance TraverseWrapped f => L.HasBuildInfos (PackageComponents f) where
  traverseBuildInfos g (PackageComponents x1 x2 x3 x4 x5 x6) =
    PackageComponents
      <$> traverse (traverseWrapped p (L.libBuildInfo g)) x1
      <*> traverse (traverseWrapped p (L.libBuildInfo g)) x2
      <*> traverse (traverseWrapped p (L.foreignLibBuildInfo g)) x3
      <*> traverse (traverseWrapped p (L.exeBuildInfo g)) x4
      <*> traverse (traverseWrapped p (L.testBuildInfo g)) x5
      <*> traverse (traverseWrapped p (L.benchmarkBuildInfo g)) x6
    where
      p = Proxy :: Proxy f

instance TraverseWrapped f => L.HasLibraries (PackageComponents f) where
  traverseLibrariesWithKey f s =
    (\l ls -> s{library = l, subLibraries = ls})
      <$> traverse (traverseWrapped (Proxy :: Proxy f) (f LMainLibName)) (library s)
      <*> Map.traverseWithKey (traverseWrapped (Proxy :: Proxy f) . f . LSubLibName) (subLibraries s)

instance TraverseWrapped f => L.HasForeignLibs (PackageComponents f) where
  traverseForeignLibsWithKey f s =
    (\x -> s{foreignLibs = x}) <$> Map.traverseWithKey (traverseWrapped (Proxy :: Proxy f) . f) (foreignLibs s)

instance TraverseWrapped f => L.HasExecutables (PackageComponents f) where
  traverseExecutablesWithKey f s =
    (\x -> s{executables = x}) <$> Map.traverseWithKey (traverseWrapped (Proxy :: Proxy f) . f) (executables s)

instance TraverseWrapped f => L.HasTestSuites (PackageComponents f) where
  traverseTestSuitesWithKey f s =
    (\x -> s{testSuites = x}) <$> Map.traverseWithKey (traverseWrapped (Proxy :: Proxy f) . f) (testSuites s)

instance TraverseWrapped f => L.HasBenchmarks (PackageComponents f) where
  traverseBenchmarksWithKey f s =
    (\x -> s{benchmarks = x}) <$> Map.traverseWithKey (traverseWrapped (Proxy :: Proxy f) . f) (benchmarks s)

-- | Components without conditions, as condition trees of one node each.
unconditionalComponents :: PackageComponents Identity -> PackageComponents (CondTree v)
unconditionalComponents (PackageComponents x1 x2 x3 x4 x5 x6) =
  PackageComponents (node <$> x1) (node <$> x2) (node <$> x3) (node <$> x4) (node <$> x5) (node <$> x6)
  where
    node :: a -> CondTree v a
    node x = CondNode x []

-- | Each component's condition tree with all its branches taken, as by
-- 'ignoreConditions'.
ignoreComponentConditions :: PackageComponents (CondTree v) -> PackageComponents Identity
ignoreComponentConditions (PackageComponents x1 x2 x3 x4 x5 x6) =
  PackageComponents (ic <$> x1) (ic <$> x2) (ic <$> x3) (ic <$> x4) (ic <$> x5) (ic <$> x6)
  where
    ic :: Semigroup a => CondTree v a -> a
    ic = ignoreConditions
