module Distribution.Types.Component
  ( Component (..)
  , foldComponent
  , componentBuildInfo
  , componentBuildable
  , componentName
  , partitionComponents
  ) where

import Distribution.Compat.Prelude
import Prelude ()

import qualified Data.Map as Map

import Distribution.Types.Benchmark
import Distribution.Types.Executable
import Distribution.Types.ForeignLib
import Distribution.Types.Library
import Distribution.Types.TestSuite

import Distribution.Types.BuildInfo
import Distribution.Types.ComponentName
import Distribution.Types.ComponentNameOf
import Distribution.Types.LibraryName
import Distribution.Types.PackageComponents

import qualified Distribution.Types.BuildInfo.Lens as L

data Component
  = CLib LibraryName Library
  | CFLib ForeignLibName ForeignLib
  | CExe ExecutableName Executable
  | CTest TestSuiteName TestSuite
  | CBench BenchmarkName Benchmark
  deriving (Generic, Show, Eq, Read)

instance Binary Component
instance Structured Component

instance Semigroup Component where
  CLib n l <> CLib n' l' | n == n' = CLib n (l <> l')
  CFLib n l <> CFLib n' l' | n == n' = CFLib n (l <> l')
  CExe n e <> CExe n' e' | n == n' = CExe n (e <> e')
  CTest n t <> CTest n' t' | n == n' = CTest n (t <> t')
  CBench n b <> CBench n' b' | n == n' = CBench n (b <> b')
  _ <> _ = error "Cannot merge Component"

instance L.HasBuildInfo Component where
  buildInfo f (CLib n l) = CLib n <$> L.buildInfo f l
  buildInfo f (CFLib n l) = CFLib n <$> L.buildInfo f l
  buildInfo f (CExe n e) = CExe n <$> L.buildInfo f e
  buildInfo f (CTest n t) = CTest n <$> L.buildInfo f t
  buildInfo f (CBench n b) = CBench n <$> L.buildInfo f b

foldComponent
  :: (Library -> a)
  -> (ForeignLib -> a)
  -> (Executable -> a)
  -> (TestSuite -> a)
  -> (Benchmark -> a)
  -> Component
  -> a
foldComponent f _ _ _ _ (CLib _ lib) = f lib
foldComponent _ f _ _ _ (CFLib _ flib) = f flib
foldComponent _ _ f _ _ (CExe _ exe) = f exe
foldComponent _ _ _ f _ (CTest _ tst) = f tst
foldComponent _ _ _ _ f (CBench _ bch) = f bch

componentBuildInfo :: Component -> BuildInfo
componentBuildInfo =
  foldComponent libBuildInfo foreignLibBuildInfo buildInfo testBuildInfo benchmarkBuildInfo

-- | Is a component buildable (i.e., not marked with @buildable: False@)?
-- See also this note in
-- "Distribution.Types.ComponentRequestedSpec#buildable_vs_enabled_components".
--
-- @since 2.0.0.2
componentBuildable :: Component -> Bool
componentBuildable = buildable . componentBuildInfo

componentName :: Component -> ComponentName
componentName (CLib n _) = CLibName n
componentName (CFLib n _) = CFLibName n
componentName (CExe n _) = CExeName n
componentName (CTest n _) = CTestName n
componentName (CBench n _) = CBenchName n

-- | Sort components by kind: the main library, if any, and the others by
-- name. A later component of the same kind and name replaces an earlier one.
partitionComponents :: [Component] -> PackageComponents Identity
partitionComponents = foldl' add emptyPackageComponents
  where
    add pc c = case c of
      CLib LMainLibName x -> pc{library = Just x}
      CLib (LSubLibName n) x -> pc{subLibraries = Map.insert n x (subLibraries pc)}
      CFLib n x -> pc{foreignLibs = Map.insert n x (foreignLibs pc)}
      CExe n x -> pc{executables = Map.insert n x (executables pc)}
      CTest n x -> pc{testSuites = Map.insert n x (testSuites pc)}
      CBench n x -> pc{benchmarks = Map.insert n x (benchmarks pc)}
