module UnitTests.Distribution.Solver.Types.ComponentPlan (tests) where

import qualified Data.ByteString.Char8 as BS8
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)

import Distribution.Types.Component (componentName)
import Distribution.Types.Module (Module (..))
import Distribution.Types.UnitId (unsafeMkDefUnitId)
import Distribution.Backpack.LinkedComponent (LinkedComponent (..))
import Distribution.Backpack.ModuleShape (ModuleShape (..))
import Distribution.Compat.Graph (IsNode (..))
import qualified Distribution.ModuleName as ModuleName
import qualified Distribution.Compat.Graph as Graph
import Distribution.Compiler (AbiTag (..), buildCompilerId, unknownCompilerInfo)
import Distribution.Package
import Distribution.PackageDescription
import Distribution.PackageDescription.Parsec (parseGenericPackageDescriptionMaybe)
import Distribution.System (buildPlatform)
import Distribution.Version (mkVersion)

import qualified Distribution.Solver.Types.ComponentDeps as CD
import Distribution.Solver.Types.ComponentPlan
import Distribution.Solver.Types.OptionalStanza (optStanzaSetFromList)
import Distribution.Solver.Types.ResolverPackage (ResolverPackage (..))
import Distribution.Solver.Types.SolverId (SolverId (..))
import Distribution.Solver.Types.SolverPackage (SolverPackage (..))
import Distribution.Solver.Types.SourcePackage (SourcePackage (..))

import Test.Tasty
import Test.Tasty.HUnit

tests :: [TestTree]
tests =
  [ testCase "components of a package depend on each other" $
      nodeDeps [pkg "a" [aCabal] []] (key "a" (CExeName (mkComponentNameOf "a-exe")))
        @?= [key "a" (CLibName LMainLibName)]
  , testCase "a component depends on the library of another package" $
      nodeDeps [pkg "a" [aCabal] [], pkg "b" [bCabal "a"] [("a", [CD.ComponentLib])]] (key "b" (CLibName LMainLibName))
        @?= [key "a" (CLibName LMainLibName)]
  , testCase "a Custom package is one whole node" $ do
      let plan = expectPlan [pkg "c" [customCabal] []]
      sort (map nodeKey (Graph.toList plan)) @?= [wholeKey "c"]
  , testCase "a dependency on a Custom package points at its whole node" $
      nodeDeps [pkg "c" [customCabal] [], pkg "b" [bCabal "c"] [("c", [CD.ComponentLib])]] (key "b" (CLibName LMainLibName))
        @?= [wholeKey "c"]
  , testCase "a dependency the solver chose nothing for is a problem" $
      case componentPlan True False buildPlatform compiler [pkg "b" [bCabal "a"] []] of
        Left (NoSolverChoice _ _ pn :| []) -> pn @?= mkPackageName "a"
        other -> assertFailure ("expected a NoSolverChoice problem, got " ++ show (fmap Graph.toList other))
  , testCase "components that depend on each other in a cycle are a problem" $
      case componentPlan True False buildPlatform compiler [pkg "y" [cycleCabal] []] of
        Left (ComponentCycle pid cns :| []) -> do
          pid @?= pkgId "y"
          sort cns @?= [CLibName LMainLibName, CExeName (mkComponentNameOf "y-exe")]
        other -> assertFailure ("expected a ComponentCycle problem, got " ++ show (fmap Graph.toList other))
  , testCase "a package's components are ordered by their dependencies" $
      fmap (map (componentName . fst)) (packageComponentsInOrder (expectPlan [pkg "a" [aCabal] []]) (pkgId "a"))
        @?= Just [CLibName LMainLibName, CExeName (mkComponentNameOf "a-exe")]
  , testGroup
      "Backpack"
      [ testCase "an indefinite library has holes and no instantiation of its own" $ do
          let plan = expectPlan [pkg "p" [indefCabal] []]
          fmap modShapeRequires (shapeOf plan (key "p" (CLibName LMainLibName)))
            @?= Just (Set.singleton (ModuleName.fromString "Str"))
          [k | k@PlanInstantiationKey{} <- map nodeKey (Graph.toList plan)] @?= []
      , testCase "a package that fills the holes depends on an instantiation" $ do
          let plan = expectPlan backpackPkgs
          nodeDepsIn plan (key "q" (CLibName LMainLibName))
            @?= sort [strImplKey, pInstKey]
      , testCase "the instantiation depends on the indefinite library and the hole's filler" $ do
          let plan = expectPlan backpackPkgs
          nodeDepsIn plan pInstKey @?= sort [key "p" (CLibName LMainLibName), strImplKey]
      , testCase "a definite library has no holes" $ do
          let plan = expectPlan backpackPkgs
          fmap modShapeRequires (shapeOf plan (key "q" (CLibName LMainLibName)))
            @?= Just Set.empty
      , testCase "a mix-in of a library that isn't depended on is a problem" $
          case componentPlan True False buildPlatform compiler [pkg "r" [badMixinCabal] []] of
            Left (LinkingProblem pid _ _ :| []) -> pid @?= pkgId "r"
            other -> assertFailure ("expected a LinkingProblem, got " ++ show (fmap Graph.toList other))
      ]
  ]
  where
    backpackPkgs =
      [ pkg "p" [indefCabal] []
      , pkg "str-impl" [strImplCabal] []
      , pkg "q" [instCabal] [("p", [CD.ComponentLib]), ("str-impl", [CD.ComponentLib])]
      ]
    strImplKey = key "str-impl" (CLibName LMainLibName)
    -- The instantiation of @p@ with @str-impl@'s @Str@, under the plan's
    -- deterministic ids.
    pInstKey =
      PlanInstantiationKey
        (PlannedId (pkgId "p"))
        (CLibName LMainLibName)
        ( Map.singleton
            (ModuleName.fromString "Str")
            ( Module
                (unsafeMkDefUnitId (newSimpleUnitId (planComponentId (pkgId "str-impl") (CLibName LMainLibName))))
                (ModuleName.fromString "Str")
            )
        )

    nodeDepsIn plan k = sort (maybe [] nodeNeighbors (Graph.lookup k plan))

    shapeOf plan k = case Graph.lookup k plan of
      Just (PlanComponent c) -> lc_shape <$> plannedComponentLinked c
      _ -> Nothing

    compiler = unknownCompilerInfo buildCompilerId NoAbiTag

    expectPlan pkgs = either (\ps -> error ("componentPlan failed: " ++ show ps)) id (componentPlan True False buildPlatform compiler pkgs)

    nodeDeps pkgs k = sort (maybe [] nodeNeighbors (Graph.lookup k (expectPlan pkgs)))

    key n cn = PlanNodeKey (PlannedId (pkgId n)) (Just cn)
    wholeKey n = PlanNodeKey (PlannedId (pkgId n)) Nothing

pkgId :: String -> PackageId
pkgId n = PackageIdentifier (mkPackageName n) (mkVersion [1])

-- | A source package of the solver's plan, with the solver's choice of
-- packages for each of its components' library dependencies.
pkg :: String -> [String] -> [(String, [CD.Component])] -> ResolverPackage ()
pkg n cabalLines deps =
  Configured
    SolverPackage
      { solverPkgSource =
          SourcePackage
            { srcpkgPackageId = pkgId n
            , srcpkgDescription = gpd
            , srcpkgSource = ()
            , srcpkgDescrOverride = Nothing
            }
      , solverPkgFlags = mempty
      , solverPkgStanzas = optStanzaSetFromList []
      , solverPkgLibDeps =
          CD.fromList [(c, [PlannedId (pkgId d)]) | (d, cs) <- deps, c <- cs]
      , solverPkgExeDeps = mempty
      }
  where
    gpd =
      fromMaybe (error ("can't parse the .cabal file of " ++ n)) $
        parseGenericPackageDescriptionMaybe (BS8.pack (unlines cabalLines))

-- | A package with a library and an executable that uses it.
aCabal :: String
aCabal =
  unlines
    [ "cabal-version: 3.0"
    , "name: a"
    , "version: 1"
    , "library"
    , "  default-language: Haskell2010"
    , "executable a-exe"
    , "  main-is: Main.hs"
    , "  build-depends: a"
    , "  default-language: Haskell2010"
    ]

-- | A package @b@ whose library uses package @dep@'s library.
bCabal :: String -> String
bCabal dep =
  unlines
    [ "cabal-version: 3.0"
    , "name: b"
    , "version: 1"
    , "library"
    , "  build-depends: " ++ dep
    , "  default-language: Haskell2010"
    ]

-- | A package @c@ with a Custom setup.
customCabal :: String
customCabal =
  unlines
    [ "cabal-version: 3.0"
    , "name: c"
    , "version: 1"
    , "build-type: Custom"
    , "custom-setup"
    , "  setup-depends: base"
    , "library"
    , "  default-language: Haskell2010"
    ]

-- | A package @p@ with an indefinite library: it has a hole @Str@.
indefCabal :: String
indefCabal =
  unlines
    [ "cabal-version: 3.0"
    , "name: p"
    , "version: 1"
    , "library"
    , "  signatures: Str"
    , "  exposed-modules: P"
    , "  default-language: Haskell2010"
    ]

-- | A package @str-impl@ whose library provides a module @Str@.
strImplCabal :: String
strImplCabal =
  unlines
    [ "cabal-version: 3.0"
    , "name: str-impl"
    , "version: 1"
    , "library"
    , "  exposed-modules: Str"
    , "  default-language: Haskell2010"
    ]

-- | A package @q@ that fills @p@'s hole with @str-impl@'s @Str@, just by
-- having both in scope.
instCabal :: String
instCabal =
  unlines
    [ "cabal-version: 3.0"
    , "name: q"
    , "version: 1"
    , "library"
    , "  build-depends: p, str-impl"
    , "  exposed-modules: Q"
    , "  default-language: Haskell2010"
    ]

-- | A package @r@ with a mix-in of a package it doesn't depend on.
badMixinCabal :: String
badMixinCabal =
  unlines
    [ "cabal-version: 3.0"
    , "name: r"
    , "version: 1"
    , "library"
    , "  mixins: p"
    , "  default-language: Haskell2010"
    ]

-- | A package @y@ whose library needs its own executable as a build tool,
-- and whose executable needs its library.
cycleCabal :: String
cycleCabal =
  unlines
    [ "cabal-version: 3.0"
    , "name: y"
    , "version: 1"
    , "library"
    , "  build-tool-depends: y:y-exe"
    , "  default-language: Haskell2010"
    , "executable y-exe"
    , "  main-is: Main.hs"
    , "  build-depends: y"
    , "  default-language: Haskell2010"
    ]
