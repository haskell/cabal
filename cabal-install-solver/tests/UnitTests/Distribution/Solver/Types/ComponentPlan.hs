module UnitTests.Distribution.Solver.Types.ComponentPlan (tests) where

import qualified Data.ByteString.Char8 as BS8
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)

import Distribution.Compat.Graph (IsNode (..))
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
      case componentPlan True buildPlatform compiler [pkg "b" [bCabal "a"] []] of
        Left (NoSolverChoice _ _ pn :| []) -> pn @?= mkPackageName "a"
        other -> assertFailure ("expected a NoSolverChoice problem, got " ++ show (fmap Graph.toList other))
  ]
  where
    compiler = unknownCompilerInfo buildCompilerId NoAbiTag

    expectPlan pkgs = either (\ps -> error ("componentPlan failed: " ++ show ps)) id (componentPlan True buildPlatform compiler pkgs)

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
