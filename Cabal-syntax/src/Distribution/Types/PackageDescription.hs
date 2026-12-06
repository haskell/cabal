{-# LANGUAGE DataKinds #-}

-- |
-- Module      :  Distribution.Types.PackageDescription
-- Copyright   :  Isaac Jones 2003-2005
-- License     :  BSD3
--
-- Maintainer  :  cabal-devel@haskell.org
-- Portability :  portable
--
-- This defines the data structure for the @.cabal@ file format. There are
-- several parts to this structure. It has top level info and then 'Library',
-- 'Executable', 'TestSuite', and 'Benchmark' sections each of which have
-- associated 'BuildInfo' data that's used to build the library, exe, test, or
-- benchmark.  To further complicate things there is both a 'PackageDescription'
-- and a 'GenericPackageDescription'. This distinction relates to cabal
-- configurations. When we initially read a @.cabal@ file we get a
-- 'GenericPackageDescription' which has all the conditional sections.
-- Before actually building a package we have to decide
-- on each conditional. Once we've done that we get a 'PackageDescription'.
-- It was done this way initially to avoid breaking too much stuff when the
-- feature was introduced. It could probably do with being rationalised at some
-- point to make it simpler.
module Distribution.Types.PackageDescription
  ( PackageDescription (..)
  , emptyPackageDescription
  , hasPublicLib
  , hasLibs
  , allLibraries
  , withLib
  , hasExes
  , withExe
  , hasTests
  , withTest
  , hasBenchmarks
  , withBenchmark
  , hasForeignLibs
  , withForeignLib
  , allBuildInfo
  , enabledBuildInfos
  , allBuildDepends
  , enabledBuildDepends
  , updatePackageDescription
  , pkgComponents
  , pkgBuildableComponents
  , enabledComponents
  , lookupComponent
  , getComponent
  ) where

import qualified Data.Map as Map
import Distribution.Compat.Lens (toListOf)
import Distribution.Compat.Prelude
import Prelude ()

import Distribution.Types.ComponentNameOf

import Control.Monad ((<=<))

-- lens

import Distribution.Types.Benchmark
import qualified Distribution.Types.Benchmark.Lens as L
import qualified Distribution.Types.BuildInfo.Lens as L
import Distribution.Types.Executable
import qualified Distribution.Types.Executable.Lens as L
import Distribution.Types.ForeignLib
import qualified Distribution.Types.ForeignLib.Lens as L
import Distribution.Types.Library
import qualified Distribution.Types.Library.Lens as L
import Distribution.Types.LibraryName
import qualified Distribution.Types.PackageHeader.Lens as L
import Distribution.Types.TestSuite
import qualified Distribution.Types.TestSuite.Lens as L

import Distribution.Types.BuildInfo
import Distribution.Types.Component
import Distribution.Types.ComponentName
import Distribution.Types.ComponentRequestedSpec
import Distribution.Types.Dependency
import Distribution.Types.HookedBuildInfo
import Distribution.Types.PackageComponents
import Distribution.Types.PackageHeader

import Distribution.Package

-- -----------------------------------------------------------------------------
-- The PackageDescription type

-- | This data type is the internal representation of the file @pkg.cabal@.
-- It contains two kinds of information about the package: information
-- which is needed for all packages, such as the package name and version, and
-- information which is needed for the simple build system only, such as
-- the compiler options and library name.
data PackageDescription = PackageDescription
  { packageHeader :: PackageHeader
  -- ^ The package-level fields, which this has in common with a
  -- 'Distribution.Types.GenericPackageDescription.GenericPackageDescription'.
  , packageComponents :: PackageComponents Identity
  -- ^ The components, each configured.
  }
  deriving (Generic, Show, Read, Eq, Ord, Data)

instance Binary PackageDescription
instance Structured PackageDescription

instance NFData PackageDescription

instance Package PackageDescription where
  packageId = packageId . packageHeader

emptyPackageDescription :: PackageDescription
emptyPackageDescription =
  PackageDescription
    { packageHeader = emptyPackageHeader
    , packageComponents = emptyPackageComponents
    }

-- ---------------------------------------------------------------------------
-- The Library type

-- | Does this package have a buildable PUBLIC library?
hasPublicLib :: PackageComponents Identity -> Bool
hasPublicLib p =
  case library p of
    Just lib -> buildable (libBuildInfo lib)
    Nothing -> False

-- | Does this package have any libraries?
hasLibs :: PackageComponents Identity -> Bool
hasLibs p = any (buildable . libBuildInfo) (allLibraries p)

-- | All the libraries of the package, by name: its main library, if it has
-- one, under 'LMainLibName', and its sub-libraries.
allLibraries :: PackageComponents Identity -> Map LibraryName Library
allLibraries p =
  maybe id (Map.insert LMainLibName) (library p) $
    Map.mapKeysMonotonic LSubLibName (subLibraries p)

-- | If the package description has a buildable library section,
-- call the given function with the library build info as argument.
-- You probably want 'withLibLBI' if you have a 'LocalBuildInfo',
-- see the note in
-- "Distribution.Types.ComponentRequestedSpec#buildable_vs_enabled_components"
-- for more information.
withLib :: PackageComponents Identity -> (LibraryName -> Library -> IO ()) -> IO ()
withLib pkg_descr f =
  sequence_ [f n lib | (n, lib) <- Map.toList (allLibraries pkg_descr), buildable (libBuildInfo lib)]

-- ---------------------------------------------------------------------------
-- The Executable type

-- | does this package have any executables?
hasExes :: PackageComponents Identity -> Bool
hasExes p = any (buildable . buildInfo) (executables p)

-- | Perform the action on each buildable 'Executable' in the package
-- description.  You probably want 'withExeLBI' if you have a
-- 'LocalBuildInfo', see the note in
-- "Distribution.Types.ComponentRequestedSpec#buildable_vs_enabled_components"
-- for more information.
withExe :: PackageComponents Identity -> (ExecutableName -> Executable -> IO ()) -> IO ()
withExe pkg_descr f =
  sequence_ [f n exe | (n, exe) <- Map.toList (executables pkg_descr), buildable (buildInfo exe)]

-- ---------------------------------------------------------------------------
-- The TestSuite type

-- | Does this package have any test suites?
hasTests :: PackageComponents Identity -> Bool
hasTests = any (buildable . testBuildInfo) . testSuites

-- | Perform an action on each buildable 'TestSuite' in a package.
-- You probably want 'withTestLBI' if you have a 'LocalBuildInfo', see the note in
-- "Distribution.Types.ComponentRequestedSpec#buildable_vs_enabled_components"
-- for more information.
withTest :: PackageComponents Identity -> (TestSuiteName -> TestSuite -> IO ()) -> IO ()
withTest pkg_descr f =
  sequence_ [f n test | (n, test) <- Map.toList (testSuites pkg_descr), buildable (testBuildInfo test)]

-- ---------------------------------------------------------------------------
-- The Benchmark type

-- | Does this package have any benchmarks?
hasBenchmarks :: PackageComponents Identity -> Bool
hasBenchmarks = any (buildable . benchmarkBuildInfo) . benchmarks

-- | Perform an action on each buildable 'Benchmark' in a package.
-- You probably want 'withBenchLBI' if you have a 'LocalBuildInfo', see the note in
-- "Distribution.Types.ComponentRequestedSpec#buildable_vs_enabled_components"
-- for more information.
withBenchmark :: PackageComponents Identity -> (BenchmarkName -> Benchmark -> IO ()) -> IO ()
withBenchmark pkg_descr f =
  sequence_ [f n bench | (n, bench) <- Map.toList (benchmarks pkg_descr), buildable (benchmarkBuildInfo bench)]

-- ---------------------------------------------------------------------------
-- The ForeignLib type

-- | Does this package have any foreign libraries?
hasForeignLibs :: PackageComponents Identity -> Bool
hasForeignLibs p = any (buildable . foreignLibBuildInfo) (foreignLibs p)

-- | Perform the action on each buildable 'ForeignLib' in the package
-- description.
withForeignLib :: PackageComponents Identity -> (ForeignLibName -> ForeignLib -> IO ()) -> IO ()
withForeignLib pkg_descr f =
  sequence_
    [ f n flib
    | (n, flib) <- Map.toList (foreignLibs pkg_descr)
    , buildable (foreignLibBuildInfo flib)
    ]

-- ---------------------------------------------------------------------------
-- The BuildInfo type

-- | All 'BuildInfo' in a package description: of its libraries, foreign
-- libraries, executables, test-suites and benchmarks, in that order. For a
-- 'Distribution.Types.GenericPackageDescription.GenericPackageDescription',
-- that is the 'BuildInfo' of every node of every condition tree, as
-- 'Distribution.PackageDescription.Configuration.flattenPackageDescription'
-- would combine them.
--
-- Useful for implementing package checks.
allBuildInfo
  :: ( L.HasLibraries pkg
     , L.HasForeignLibs pkg
     , L.HasExecutables pkg
     , L.HasTestSuites pkg
     , L.HasBenchmarks pkg
     )
  => pkg
  -> [BuildInfo]
allBuildInfo pkg =
  map libBuildInfo (toListOf L.traverseLibraries pkg)
    ++ map foreignLibBuildInfo (toListOf L.traverseForeignLibs pkg)
    ++ map buildInfo (toListOf L.traverseExecutables pkg)
    ++ map testBuildInfo (toListOf L.traverseTestSuites pkg)
    ++ map benchmarkBuildInfo (toListOf L.traverseBenchmarks pkg)

-- | Return all of the 'BuildInfo's of enabled components, i.e., all of
-- the ones that would be built if you run @./Setup build@.
enabledBuildInfos :: PackageComponents Identity -> ComponentRequestedSpec -> [BuildInfo]
enabledBuildInfos pkg enabled =
  [ componentBuildInfo comp
  | comp <- enabledComponents pkg enabled
  ]

-- ------------------------------------------------------------

-- * Utils

-- ------------------------------------------------------------

-- | Get the combined build-depends entries of all components.
allBuildDepends
  :: ( L.HasLibraries pkg
     , L.HasForeignLibs pkg
     , L.HasExecutables pkg
     , L.HasTestSuites pkg
     , L.HasBenchmarks pkg
     )
  => pkg
  -> [Dependency]
allBuildDepends = targetBuildDepends <=< allBuildInfo

-- | Get the combined build-depends entries of all enabled components, per the
-- given request spec.
enabledBuildDepends :: PackageComponents Identity -> ComponentRequestedSpec -> [Dependency]
enabledBuildDepends spec pd = targetBuildDepends =<< enabledBuildInfos spec pd

updatePackageDescription :: HookedBuildInfo -> PackageDescription -> PackageDescription
updatePackageDescription (mb_lib_bi, exe_bi) p =
  p
    { packageComponents =
        (packageComponents p)
          { executables = updateExecutables exe_bi (executables (packageComponents p))
          , library = updateLibrary mb_lib_bi (library (packageComponents p))
          }
    }
  where
    updateLibrary :: Maybe BuildInfo -> Maybe Library -> Maybe Library
    updateLibrary (Just bi) (Just lib) = Just (lib{libBuildInfo = bi <> libBuildInfo lib})
    updateLibrary Nothing mb_lib = mb_lib
    updateLibrary (Just _) Nothing = Nothing

    -- Add the build info of each named executable to it.
    updateExecutables
      :: [(ExecutableName, BuildInfo)]
      -> Map ExecutableName Executable
      -> Map ExecutableName Executable
    updateExecutables exe_bi' executables' =
      foldr
        (\(name, bi) -> Map.adjust (\exe -> exe{buildInfo = bi <> buildInfo exe}) name)
        executables'
        exe_bi'

-- -----------------------------------------------------------------------------
-- Source-representation of buildable components

-- | All the components in the package.
pkgComponents :: PackageComponents Identity -> [Component]
pkgComponents pkg =
  [CLib n lib | (n, lib) <- Map.toList (allLibraries pkg)]
    ++ [CFLib n flib | (n, flib) <- Map.toList (foreignLibs pkg)]
    ++ [CExe n exe | (n, exe) <- Map.toList (executables pkg)]
    ++ [CTest n tst | (n, tst) <- Map.toList (testSuites pkg)]
    ++ [CBench n bm | (n, bm) <- Map.toList (benchmarks pkg)]

-- | A list of all components in the package that are buildable,
-- i.e., were not marked with @buildable: False@.  This does NOT
-- indicate if we are actually going to build the component,
-- see 'enabledComponents' instead.
--
-- @since 2.0.0.2
pkgBuildableComponents :: PackageComponents Identity -> [Component]
pkgBuildableComponents = filter componentBuildable . pkgComponents

-- | A list of all components in the package that are enabled.
--
-- @since 2.0.0.2
enabledComponents :: PackageComponents Identity -> ComponentRequestedSpec -> [Component]
enabledComponents pkg enabled = filter (componentEnabled enabled) $ pkgBuildableComponents pkg

lookupComponent :: PackageComponents Identity -> ComponentName -> Maybe Component
lookupComponent pkg (CLibName name) =
  CLib name <$> Map.lookup name (allLibraries pkg)
lookupComponent pkg (CFLibName name) =
  CFLib name <$> Map.lookup name (foreignLibs pkg)
lookupComponent pkg (CExeName name) =
  CExe name <$> Map.lookup name (executables pkg)
lookupComponent pkg (CTestName name) =
  CTest name <$> Map.lookup name (testSuites pkg)
lookupComponent pkg (CBenchName name) =
  CBench name <$> Map.lookup name (benchmarks pkg)

getComponent :: PackageComponents Identity -> ComponentName -> Component
getComponent pkg cname = fromMaybe missingComponent (lookupComponent pkg cname)
  where
    missingComponent =
      error $
        "internal error: the package description contains no "
          ++ "component corresponding to "
          ++ show cname

-- -----------------------------------------------------------------------------
-- Traversal Instances

instance L.HasBuildInfos PackageDescription where
  traverseBuildInfos f s = (\x -> s{packageComponents = x}) <$> L.traverseBuildInfos f (packageComponents s)

instance L.HasLibraries PackageDescription where
  traverseLibrariesWithKey f s = (\x -> s{packageComponents = x}) <$> L.traverseLibrariesWithKey f (packageComponents s)

instance L.HasExecutables PackageDescription where
  traverseExecutablesWithKey f s = (\x -> s{packageComponents = x}) <$> L.traverseExecutablesWithKey f (packageComponents s)

instance L.HasForeignLibs PackageDescription where
  traverseForeignLibsWithKey f s = (\x -> s{packageComponents = x}) <$> L.traverseForeignLibsWithKey f (packageComponents s)

instance L.HasTestSuites PackageDescription where
  traverseTestSuitesWithKey f s = (\x -> s{packageComponents = x}) <$> L.traverseTestSuitesWithKey f (packageComponents s)

instance L.HasBenchmarks PackageDescription where
  traverseBenchmarksWithKey f s = (\x -> s{packageComponents = x}) <$> L.traverseBenchmarksWithKey f (packageComponents s)

instance L.HasPackageHeader PackageDescription where
  packageHeader f s = fmap (\x -> s{packageHeader = x}) (f (packageHeader s))
