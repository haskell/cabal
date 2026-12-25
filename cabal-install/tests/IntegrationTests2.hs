{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
-- For the handy instance IsString PackageIdentifier
{-# OPTIONS_GHC -Wno-orphans #-}

module Main where

import Distribution.Client.Compat.Prelude
import Prelude ()

import Distribution.Client.DistDirLayout
import qualified Distribution.Client.FileMonitor as FileMonitor
import Distribution.Client.HttpUtils
import qualified Distribution.Client.InstallPlan as InstallPlan
import qualified Distribution.Client.NixStyleOptions as NixStyleOptions
import Distribution.Client.ProjectBuilding
import Distribution.Client.ProjectBuilding.PackageFileMonitor
import Distribution.Client.ProjectConfig
import Distribution.Client.ProjectOrchestration
  ( distinctTargetComponents
  , resolveTargetsFromSolver
  )
import Distribution.Client.ProjectPlanning
import Distribution.Client.ProjectPlanning.Types
import Distribution.Client.TargetProblem
  ( TargetProblem (..)
  , TargetProblem'
  )
import Distribution.Client.TargetSelector hiding (DirActions (..))
import qualified Distribution.Client.TargetSelector as TS (DirActions (..))
import Distribution.Client.Targets
  ( UserConstraint (..)
  , UserConstraintScope (UserAnyQualifier)
  )
import Distribution.Client.Types
  ( GenericReadyPackage (..)
  , PackageLocation (..)
  , PackageSpecifier (..)
  , UnresolvedSourcePackage
  )
import Distribution.Solver.Types.ConstraintSource
  ( ConstraintSource (ConstraintSourceUnknown)
  )
import Distribution.Solver.Types.PackageConstraint
  ( PackageProperty (PackagePropertySource)
  )
import Distribution.Solver.Types.SourcePackage as SP

import qualified Distribution.Client.CmdBench as CmdBench
import qualified Distribution.Client.CmdBuild as CmdBuild
import qualified Distribution.Client.CmdHaddock as CmdHaddock
import qualified Distribution.Client.CmdListBin as CmdListBin
import qualified Distribution.Client.CmdRepl as CmdRepl
import qualified Distribution.Client.CmdRun as CmdRun
import qualified Distribution.Client.CmdTest as CmdTest

import qualified Distribution.Client.CmdHaddockProject as CmdHaddockProject
import Distribution.Client.Config (createDefaultConfigFile)
import Distribution.Client.GlobalFlags (defaultGlobalFlags)
import Distribution.Client.Setup (globalStoreDir)
import Distribution.InstalledPackageInfo (InstalledPackageInfo)
import Distribution.ModuleName (ModuleName)
import Distribution.Package
import Distribution.PackageDescription
import Distribution.Simple.Command (CommandParse (..), commandDefaultFlags, commandParseArgs)
import Distribution.Simple.Compiler
import qualified Distribution.Simple.Flag as Flag
import Distribution.Simple.InstallDirs (toPathTemplate)
import Distribution.Simple.Setup (CommonSetupFlags (..), HaddockFlags (..), HaddockProjectFlags (..), HaddockTarget (..), defaultCommonSetupFlags, defaultHaddockFlags, defaultHaddockProjectFlags, toFlag)
import Distribution.System
import Distribution.Text
import Distribution.Utils.Path (unsafeMakeSymbolicPath)
import Distribution.Version

import Data.List (isInfixOf)
import qualified Data.Map as Map
import qualified Data.Set as Set

import Control.Concurrent (threadDelay)
import Control.Exception hiding (assert)
import Control.Monad
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import GHC.ResponseFile (unescapeArgs)
import System.Directory
import System.Environment (setEnv)
import System.FilePath
import System.IO (IOMode (ReadMode), hClose, hPutStrLn, readFile', stderr, stdin, stdout, withFile)
import qualified System.Info
import System.Process (callProcess)

import Data.Tagged (Tagged (..))
import Test.Tasty
import Test.Tasty.ExpectedFailure
import Test.Tasty.HUnit hiding (testCase)
import qualified Test.Tasty.HUnit as T (testCase)
import Test.Tasty.Options
import qualified Test.Tasty.QuickCheck as QC
import Test.Tasty.Runners

import System.IO.Silently

import qualified Data.ByteString as BS
import Distribution.Simple.Flag (pattern Flag)
import Distribution.Simple.Utils (removeFileForcibly)
import Distribution.Types.ParStrat
import Distribution.Verbosity

main :: IO ()
main = do
  -- this is needed to ensure tests aren't affected by the user's cabal config
  cwd <- getCurrentDirectory
  let configDir = cwd </> basedir </> "config" </> "cabal-config"
  setEnv "CABAL_DIR" configDir
  removePathForcibly configDir <|> return ()
  createDirectoryIfMissing True configDir
  -- sigh
  -- NOTE: This is running the `cabal` from the user environment, which is
  -- generally not the `cabal` being tested!
  callProcess "cabal" ["-v0", "user-config", "init", "-f"]
  callProcess "cabal" ["update"]
  defaultMainWithIngredients
    (defaultIngredients ++ [includingOptions projectConfigOptionDescriptions])
    ( localOption (NumThreads 1) $ withProjectConfig $ \config ->
        dependentTestGroup
          "Integration tests (internal)"
          AllFinish
          (tests config)
    )

-- Tests are run silently, unless they fail. Firstly because it is annoying to
-- see lots of stderr from your unit tests. Secondly because this output
-- leaks into the result of github actions (#8419)
--
-- Note that this capture is safe to use as the testsuite runs sequentially.
silentTest :: TestTree -> TestTree
silentTest = wrapTest silentHelper
  where
    silentHelper t = do
      (out, res) <- hCapture [stderr] t

      return $
        if not (resultSuccessful res)
          then res{resultDescription = resultDescription res <> "\nCaptured output:\n" <> out}
          else res

testCase :: String -> Assertion -> TestTree
testCase desc action = T.testCase desc action

tests :: ProjectConfig -> [TestTree]
tests config =
  -- TODO: tests for:
  -- \* normal success
  -- \* dry-run tests with changes
  [ dependentTestGroup
      "Discovery and planning"
      AllFinish
      [ testCase "no package" (testExceptionInFindingPackage config)
      , testCase "no package2" (testExceptionInFindingPackage2 config)
      , testCase "proj conf1" (testExceptionInProjectConfig config)
      ]
  , dependentTestGroup
      "Target selectors"
      AllFinish
      [ testCaseSteps "valid" testTargetSelectors
      , testCase "bad syntax" testTargetSelectorBadSyntax
      , testCaseSteps "ambiguous syntax" testTargetSelectorAmbiguous
      , testCase "no current pkg" testTargetSelectorNoCurrentPackage
      , testCase "no targets" testTargetSelectorNoTargets
      , testCase "project empty" testTargetSelectorProjectEmpty
      , testCase "canonicalized path" testTargetSelectorCanonicalizedPath
      , testCase "problems (common)" (testTargetProblemsCommon config)
      , testCaseSteps "problems (build)" (testTargetProblemsBuild config)
      , testCaseSteps "problems (repl)" (testTargetProblemsRepl config)
      , testCaseSteps "problems (run)" (testTargetProblemsRun config)
      , testCaseSteps "problems (list-bin)" (testTargetProblemsListBin config)
      , testCaseSteps "problems (test)" (testTargetProblemsTest config)
      , testCaseSteps "problems (bench)" (testTargetProblemsBench config)
      , testCaseSteps "problems (haddock)" (testTargetProblemsHaddock config)
      ]
  , dependentTestGroup
      "Exceptions during building (local inplace)"
      AllFinish
      [ testCase "configure" (testExceptionInConfigureStep config)
      , testCase "build" (testExceptionInBuildStep config)
      --    , testCase "register"   testExceptionInRegisterStep
      ]
  , -- TODO: need to repeat for packages for the store
    -- TODO: need to check we can build sub-libs, foreign libs and exes
    -- components for non-local packages / packages in the store.

    dependentTestGroup "Successful builds" AllFinish $
      [ testCaseSteps "Setup script styles" (testSetupScriptStyles config)
      , testCase "keep-going" (testBuildKeepGoing config)
      ]
        ++
        -- disabled because https://github.com/haskell/cabal/issues/6272
        [testCase "local tarball" (testBuildLocalTarball config) | System.Info.os /= "mingw32"]
  , dependentTestGroup
      "Regression tests"
      AllFinish
      [ testCase "issue #3324" (testRegressionIssue3324 config)
      , testCase "program options scope all" (testProgramOptionsAll config)
      , testCase "program options scope local" (testProgramOptionsLocal config)
      , testCase "program options scope specific" (testProgramOptionsSpecific config)
      ]
  , dependentTestGroup
      "Flag tests"
      AllFinish
      [ QC.testProperty "documentation source settings" (propHaddockDocumentation config)
      , QC.testProperty "Haddock output settings preserve the configuration cache" (propHaddockConfigurationCache config)
      , testCase "Test Config options for commented options" testConfigOptionComments
      , testCase "Test Ignore Project Flag" testIgnoreProjectFlag
      ]
  , dependentTestGroup
      "Documentation in the repl"
      AllFinish
      [ testCase "documentation flags" (testDocumentationReplFlags config)
      , testCase "build cache" (testReplBuildCache config)
      , testCase "build cache of a session" (testReplSessionBuildCache config)
      ]
  , dependentTestGroup
      "Documentation build cache"
      AllFinish
      [ testCase "documentation flags" (testDocumentationFlags config)
      , testCase "hyperlinked source" (testHyperlinkedSourceArtifacts config)
      , testCase "Haddock output settings" (testHaddockOutputSettings config)
      , testCase "cabal haddock" (testHaddockBuildCache config)
      , testCase "cabal haddock with a sublibrary dependency" (testHaddockSublibraryBuildCache config)
      , testCase "cabal haddock with a chain of dependencies" (testHaddockDependencyChainBuildCache config)
      , testCase "cabal haddock with an executable" (testHaddockExecutableArtifacts config)
      ]
  , dependentTestGroup
      "Documentation output directory"
      AllFinish
      [ testCase "links to dependencies" (testHaddockOutputDirLinks config)
      , testCase "documentation of another unit" (testHaddockOutputDirOtherUnit config)
      ]
  , dependentTestGroup
      "haddock-project"
      AllFinish
      [ testCase "dependencies" (testHaddockProjectDependencies config)
      , testCase "Haddock runs once" (testHaddockProjectDocumentsOnce config)
      , testCase "repeated runs" (testHaddockProjectBuildCache config)
      , testCase "output directory" (testHaddockProjectOutputDir config)
      , localOption (QC.QuickCheckTests 5) $
          QC.testProperty "custom build directory" (propHaddockProjectBuildDir config)
      , localOption (QC.QuickCheckTests 10) $
          QC.testProperty "dependency documentation settings are preserved" (propHaddockProjectDependencyCache config)
      , localOption (QC.QuickCheckTests 4) $
          QC.testProperty "configured compiler arguments and plugins are preserved" (propHaddockCompilerArguments config)
      ]
  ]

testTargetSelectors :: (String -> IO ()) -> Assertion
testTargetSelectors reportSubCase = do
  (_, _, _, localPackages, _) <- configureProject testdir config
  let readTargetSelectors' =
        readTargetSelectorsWith
          (dirActions testdir)
          localPackages
          Nothing

  reportSubCase "cwd"
  do
    Right ts <- readTargetSelectors' []
    ts @?= [TargetPackage TargetImplicitCwd ["p-0.1"] Nothing]

  reportSubCase "all"
  do
    Right ts <-
      readTargetSelectors'
        ["all", ":all"]
    ts @?= replicate 2 (TargetAllPackages Nothing)

  reportSubCase "filter"
  do
    Right ts <-
      readTargetSelectors'
        [ "libs"
        , ":cwd:libs"
        , "flibs"
        , ":cwd:flibs"
        , "exes"
        , ":cwd:exes"
        , "tests"
        , ":cwd:tests"
        , "benchmarks"
        , ":cwd:benchmarks"
        ]
    zipWithM_
      (@?=)
      ts
      [ TargetPackage TargetImplicitCwd ["p-0.1"] (Just kind)
      | kind <- concatMap (replicate 2) [LibKind ..]
      ]

  reportSubCase "all:filter"
  do
    Right ts <-
      readTargetSelectors'
        [ "all:libs"
        , ":all:libs"
        , "all:flibs"
        , ":all:flibs"
        , "all:exes"
        , ":all:exes"
        , "all:tests"
        , ":all:tests"
        , "all:benchmarks"
        , ":all:benchmarks"
        ]
    zipWithM_
      (@?=)
      ts
      [ TargetAllPackages (Just kind)
      | kind <- concatMap (replicate 2) [LibKind ..]
      ]

  reportSubCase "pkg"
  do
    Right ts <-
      readTargetSelectors'
        [ ":pkg:p"
        , "."
        , "./"
        , "p.cabal"
        , "q"
        , ":pkg:q"
        , "q/"
        , "./q/"
        , "q/q.cabal"
        ]
    ts
      @?= replicate 4 (mkTargetPackage "p-0.1")
        ++ replicate 5 (mkTargetPackage "q-0.1")

  reportSubCase "pkg:filter"
  do
    Right ts <-
      readTargetSelectors'
        [ "p:libs"
        , ".:libs"
        , ":pkg:p:libs"
        , "p:flibs"
        , ".:flibs"
        , ":pkg:p:flibs"
        , "p:exes"
        , ".:exes"
        , ":pkg:p:exes"
        , "p:tests"
        , ".:tests"
        , ":pkg:p:tests"
        , "p:benchmarks"
        , ".:benchmarks"
        , ":pkg:p:benchmarks"
        , "q:libs"
        , "q/:libs"
        , ":pkg:q:libs"
        , "q:flibs"
        , "q/:flibs"
        , ":pkg:q:flibs"
        , "q:exes"
        , "q/:exes"
        , ":pkg:q:exes"
        , "q:tests"
        , "q/:tests"
        , ":pkg:q:tests"
        , "q:benchmarks"
        , "q/:benchmarks"
        , ":pkg:q:benchmarks"
        ]
    zipWithM_ (@?=) ts $
      [ TargetPackage TargetExplicitNamed ["p-0.1"] (Just kind)
      | kind <- concatMap (replicate 3) [LibKind ..]
      ]
        ++ [ TargetPackage TargetExplicitNamed ["q-0.1"] (Just kind)
           | kind <- concatMap (replicate 3) [LibKind ..]
           ]

  reportSubCase "component"
  do
    Right ts <-
      readTargetSelectors'
        [ "p"
        , "lib:p"
        , "p:lib:p"
        , ":pkg:p:lib:p"
        , "lib:q"
        , "q:lib:q"
        , ":pkg:q:lib:q"
        ]
    ts
      @?= replicate 4 (TargetComponent "p-0.1" (CLibName LMainLibName) WholeComponent)
        ++ replicate 3 (TargetComponent "q-0.1" (CLibName LMainLibName) WholeComponent)

  reportSubCase "module"
  do
    Right ts <-
      readTargetSelectors'
        [ "P"
        , "lib:p:P"
        , "p:p:P"
        , ":pkg:p:lib:p:module:P"
        , "QQ"
        , "lib:q:QQ"
        , "q:q:QQ"
        , ":pkg:q:lib:q:module:QQ"
        , "pexe:PMain" -- p:P or q:QQ would be ambiguous here
        , "qexe:QMain" -- package p vs component p
        ]
    ts
      @?= replicate 4 (TargetComponent "p-0.1" (CLibName LMainLibName) (ModuleTarget "P"))
        ++ replicate 4 (TargetComponent "q-0.1" (CLibName LMainLibName) (ModuleTarget "QQ"))
        ++ [ TargetComponent "p-0.1" (CExeName "pexe") (ModuleTarget "PMain")
           , TargetComponent "q-0.1" (CExeName "qexe") (ModuleTarget "QMain")
           ]

  reportSubCase "file"
  do
    Right ts <-
      readTargetSelectors'
        [ "./P.hs"
        , "p:P.lhs"
        , "lib:p:P.hsc"
        , "p:p:P.hsc"
        , ":pkg:p:lib:p:file:P.y"
        , "q/QQ.hs"
        , "q:QQ.lhs"
        , "lib:q:QQ.hsc"
        , "q:q:QQ.hsc"
        , ":pkg:q:lib:q:file:QQ.y"
        , "q/Q.hs"
        , "q:Q.lhs"
        , "lib:q:Q.hsc"
        , "q:q:Q.hsc"
        , ":pkg:q:lib:q:file:Q.y"
        , "app/Main.hs"
        , "p:app/Main.hs"
        , "exe:ppexe:app/Main.hs"
        , "p:ppexe:app/Main.hs"
        , ":pkg:p:exe:ppexe:file:app/Main.hs"
        , "a p p/Main.hs"
        , "p:a p p/Main.hs"
        , "exe:pppexe:a p p/Main.hs"
        , "p:pppexe:a p p/Main.hs"
        , ":pkg:p:exe:pppexe:file:a p p/Main.hs"
        ]
    ts
      @?= replicate 5 (TargetComponent "p-0.1" (CLibName LMainLibName) (FileTarget "P"))
        ++ replicate 5 (TargetComponent "q-0.1" (CLibName LMainLibName) (FileTarget "QQ"))
        ++ replicate 5 (TargetComponent "q-0.1" (CLibName LMainLibName) (FileTarget "Q"))
        ++ replicate 5 (TargetComponent "p-0.1" (CExeName "ppexe") (FileTarget ("app" </> "Main.hs")))
        ++ replicate 5 (TargetComponent "p-0.1" (CExeName "pppexe") (FileTarget ("a p p" </> "Main.hs")))
  -- Note there's a bit of an inconsistency here: for the single-part
  -- syntax the target has to point to a file that exists, whereas for
  -- all the other forms we don't require that.

  cleanProject testdir
  where
    testdir = "targets/simple"
    config = mempty

testTargetSelectorBadSyntax :: Assertion
testTargetSelectorBadSyntax = do
  (_, _, _, localPackages, _) <- configureProject testdir config
  let targets =
        [ "foo:"
        , "foo::bar"
        , " :foo"
        , "foo: :bar"
        , "a:b:c:d:e:f"
        , "a:b:c:d:e:f:g:h"
        ]
  Left errs <- readTargetSelectors localPackages Nothing targets
  zipWithM_ (@?=) errs (map TargetSelectorUnrecognised targets)
  cleanProject testdir
  where
    testdir = "targets/empty"
    config = mempty

testTargetSelectorAmbiguous :: (String -> IO ()) -> Assertion
testTargetSelectorAmbiguous reportSubCase = do
  -- 'all' is ambiguous with packages and cwd components
  reportSubCase "ambiguous: all vs pkg"
  assertAmbiguous
    "all"
    [mkTargetPackage "all", mkTargetAllPackages]
    [mkpkg "all" []]

  reportSubCase "ambiguous: all vs cwd component"
  assertAmbiguous
    "all"
    [mkTargetComponent "other" (CExeName "all"), mkTargetAllPackages]
    [mkpkg "other" [mkexe "all"]]

  -- but 'all' is not ambiguous with non-cwd components, modules or files
  reportSubCase "unambiguous: all vs non-cwd comp, mod, file"
  assertUnambiguous
    "All"
    mkTargetAllPackages
    [ mkpkgAt "foo" [mkexe "All"] "foo"
    , mkpkg
        "bar"
        [ mkexe "bar" `withModules` ["All"]
        , mkexe "baz" `withCFiles` ["All"]
        ]
    ]

  -- filters 'libs', 'exes' etc are ambiguous with packages and
  -- local components
  reportSubCase "ambiguous: cwd-pkg filter vs pkg"
  assertAmbiguous
    "libs"
    [ mkTargetPackage "libs"
    , TargetPackage TargetImplicitCwd ["libs"] (Just LibKind)
    ]
    [mkpkg "libs" []]

  reportSubCase "ambiguous: filter vs cwd component"
  assertAmbiguous
    "exes"
    [ mkTargetComponent "other" (CExeName "exes")
    , TargetPackage TargetImplicitCwd ["other"] (Just ExeKind)
    ]
    [mkpkg "other" [mkexe "exes"]]

  -- but filters are not ambiguous with non-cwd components, modules or files
  reportSubCase "unambiguous: filter vs non-cwd comp, mod, file"
  assertUnambiguous
    "Libs"
    (TargetPackage TargetImplicitCwd ["bar"] (Just LibKind))
    [ mkpkgAt "foo" [mkexe "Libs"] "foo"
    , mkpkg
        "bar"
        [ mkexe "bar" `withModules` ["Libs"]
        , mkexe "baz" `withCFiles` ["Libs"]
        ]
    ]

  -- local components shadow packages and other components
  reportSubCase "unambiguous: cwd comp vs pkg, non-cwd comp"
  assertUnambiguous
    "foo"
    (mkTargetComponent "other" (CExeName "foo"))
    [ mkpkg "other" [mkexe "foo"]
    , mkpkgAt "other2" [mkexe "foo"] "other2" -- shadows non-local foo
    , mkpkg "foo" [] -- shadows package foo
    ]

  -- local components shadow modules and files
  reportSubCase "unambiguous: cwd comp vs module, file"
  assertUnambiguous
    "Foo"
    (mkTargetComponent "bar" (CExeName "Foo"))
    [ mkpkg "bar" [mkexe "Foo"]
    , mkpkg
        "other"
        [ mkexe "other" `withModules` ["Foo"]
        , mkexe "other2" `withCFiles` ["Foo"]
        ]
    ]

  -- packages shadow non-local components
  reportSubCase "unambiguous: pkg vs non-cwd comp"
  assertUnambiguous
    "foo"
    (mkTargetPackage "foo")
    [ mkpkg "foo" []
    , mkpkgAt "other" [mkexe "foo"] "other" -- shadows non-local foo
    ]

  -- packages shadow modules and files
  reportSubCase "unambiguous: pkg vs module, file"
  assertUnambiguous
    "Foo"
    (mkTargetPackage "Foo")
    [ mkpkgAt "Foo" [] "foo"
    , mkpkg
        "other"
        [ mkexe "other" `withModules` ["Foo"]
        , mkexe "other2" `withCFiles` ["Foo"]
        ]
    ]

  -- File target is ambiguous, part of multiple components
  reportSubCase "ambiguous: file in multiple comps"
  assertAmbiguous
    "Bar.hs"
    [ mkTargetFile "foo" (CExeName "bar") "Bar"
    , mkTargetFile "foo" (CExeName "bar2") "Bar"
    ]
    [ mkpkg
        "foo"
        [ mkexe "bar" `withModules` ["Bar"]
        , mkexe "bar2" `withModules` ["Bar"]
        ]
    ]
  reportSubCase "ambiguous: file in multiple comps with path"
  assertAmbiguous
    ("src" </> "Bar.hs")
    [ mkTargetFile "foo" (CExeName "bar") ("src" </> "Bar")
    , mkTargetFile "foo" (CExeName "bar2") ("src" </> "Bar")
    ]
    [ mkpkg
        "foo"
        [ mkexe "bar" `withModules` ["Bar"] `withHsSrcDirs` ["src"]
        , mkexe "bar2" `withModules` ["Bar"] `withHsSrcDirs` ["src"]
        ]
    ]

  -- non-exact case packages and components are ambiguous
  reportSubCase "ambiguous: non-exact-case pkg names"
  assertAmbiguous
    "Foo"
    [mkTargetPackage "foo", mkTargetPackage "FOO"]
    [mkpkg "foo" [], mkpkg "FOO" []]
  reportSubCase "ambiguous: non-exact-case comp names"
  assertAmbiguous
    "Foo"
    [ mkTargetComponent "bar" (CExeName "foo")
    , mkTargetComponent "bar" (CExeName "FOO")
    ]
    [mkpkg "bar" [mkexe "foo", mkexe "FOO"]]

  -- exact-case Module or File over non-exact case package or component
  reportSubCase "unambiguous: module vs non-exact-case pkg, comp"
  assertUnambiguous
    "Baz"
    (mkTargetModule "other" (CExeName "other") "Baz")
    [ mkpkg "baz" [mkexe "BAZ"]
    , mkpkg "other" [mkexe "other" `withModules` ["Baz"]]
    ]
  reportSubCase "unambiguous: file vs non-exact-case pkg, comp"
  assertUnambiguous
    "Baz"
    (mkTargetFile "other" (CExeName "other") "Baz")
    [ mkpkg "baz" [mkexe "BAZ"]
    , mkpkg "other" [mkexe "other" `withCFiles` ["Baz"]]
    ]
  where
    assertAmbiguous
      :: String
      -> [TargetSelector]
      -> [SourcePackage (PackageLocation a)]
      -> Assertion
    assertAmbiguous str tss pkgs = do
      res <-
        readTargetSelectorsWith
          fakeDirActions
          (map SpecificSourcePackage pkgs)
          Nothing
          [str]
      case res of
        Left [TargetSelectorAmbiguous _ tss'] ->
          sort (map snd tss') @?= sort tss
        _ ->
          assertFailure $
            "expected Left [TargetSelectorAmbiguous _ _], "
              ++ "got "
              ++ show res

    assertUnambiguous
      :: String
      -> TargetSelector
      -> [SourcePackage (PackageLocation a)]
      -> Assertion
    assertUnambiguous str ts pkgs = do
      res <-
        readTargetSelectorsWith
          fakeDirActions
          (map SpecificSourcePackage pkgs)
          Nothing
          [str]
      case res of
        Right [ts'] -> ts' @?= ts
        _ ->
          assertFailure $
            "expected Right [Target...], "
              ++ "got "
              ++ show res

    fakeDirActions =
      TS.DirActions
        { TS.doesFileExist = \_p -> return True
        , TS.doesDirectoryExist = \_p -> return True
        , TS.canonicalizePath = \p -> return ("/" </> p) -- FilePath.Unix.</> ?
        , TS.getCurrentDirectory = return "/"
        }

    mkpkg :: String -> [Executable] -> SourcePackage (PackageLocation a)
    mkpkg pkgidstr exes = mkpkgAt pkgidstr exes ""

    mkpkgAt
      :: String
      -> [Executable]
      -> FilePath
      -> SourcePackage (PackageLocation a)
    mkpkgAt pkgidstr exes loc =
      SourcePackage
        { srcpkgPackageId = pkgid
        , srcpkgSource = LocalUnpackedPackage loc
        , srcpkgDescrOverride = Nothing
        , srcpkgDescription =
            GenericPackageDescription
              { packageDescription = emptyPackageDescription{package = pkgid}
              , gpdScannedVersion = Nothing
              , genPackageFlags = []
              , condLibrary = Nothing
              , condSubLibraries = []
              , condForeignLibs = []
              , condExecutables =
                  [ (exeName exe, CondNode exe [])
                  | exe <- exes
                  ]
              , condTestSuites = []
              , condBenchmarks = []
              }
        }
      where
        pkgid = fromMaybe (error $ "failed to parse " ++ pkgidstr) $ simpleParse pkgidstr

    mkexe :: String -> Executable
    mkexe name = mempty{exeName = fromString name}

    withModules :: Executable -> [String] -> Executable
    withModules exe mods =
      exe{buildInfo = (buildInfo exe){otherModules = map fromString mods}}

    withCFiles :: Executable -> [FilePath] -> Executable
    withCFiles exe files =
      exe{buildInfo = (buildInfo exe){cSources = map unsafeMakeSymbolicPath files}}

    withHsSrcDirs :: Executable -> [FilePath] -> Executable
    withHsSrcDirs exe srcDirs =
      exe{buildInfo = (buildInfo exe){hsSourceDirs = map unsafeMakeSymbolicPath srcDirs}}

mkTargetPackage :: PackageId -> TargetSelector
mkTargetPackage pkgid =
  TargetPackage TargetExplicitNamed [pkgid] Nothing

mkTargetComponent :: PackageId -> ComponentName -> TargetSelector
mkTargetComponent pkgid cname =
  TargetComponent pkgid cname WholeComponent

mkTargetModule :: PackageId -> ComponentName -> ModuleName -> TargetSelector
mkTargetModule pkgid cname mname =
  TargetComponent pkgid cname (ModuleTarget mname)

mkTargetFile :: PackageId -> ComponentName -> String -> TargetSelector
mkTargetFile pkgid cname fname =
  TargetComponent pkgid cname (FileTarget fname)

mkTargetAllPackages :: TargetSelector
mkTargetAllPackages = TargetAllPackages Nothing

instance IsString PackageIdentifier where
  fromString pkgidstr = pkgid
    where
      pkgid = fromMaybe (error $ "fromString @PackageIdentifier " ++ show pkgidstr) $ simpleParse pkgidstr

testTargetSelectorNoCurrentPackage :: Assertion
testTargetSelectorNoCurrentPackage = do
  (_, _, _, localPackages, _) <- configureProject testdir config
  let readTargetSelectors' =
        readTargetSelectorsWith
          (dirActions testdir)
          localPackages
          Nothing
      targets =
        [ "libs"
        , ":cwd:libs"
        , "flibs"
        , ":cwd:flibs"
        , "exes"
        , ":cwd:exes"
        , "tests"
        , ":cwd:tests"
        , "benchmarks"
        , ":cwd:benchmarks"
        ]
  Left errs <- readTargetSelectors' targets
  zipWithM_
    (@?=)
    errs
    [ TargetSelectorNoCurrentPackage ts
    | target <- targets
    , let ts = fromMaybe (error $ "failed to parse target string " ++ target) $ parseTargetString target
    ]
  cleanProject testdir
  where
    testdir = "targets/complex"
    config = mempty

testTargetSelectorNoTargets :: Assertion
testTargetSelectorNoTargets = do
  (_, _, _, localPackages, _) <- configureProject testdir config
  Left errs <- readTargetSelectors localPackages Nothing []
  errs @?= [TargetSelectorNoTargetsInCwd True]
  cleanProject testdir
  where
    testdir = "targets/complex"
    config = mempty

testTargetSelectorProjectEmpty :: Assertion
testTargetSelectorProjectEmpty = do
  (_, _, _, localPackages, _) <- configureProject testdir config
  Left errs <- readTargetSelectors localPackages Nothing []
  errs @?= [TargetSelectorNoTargetsInProject]
  cleanProject testdir
  where
    testdir = "targets/empty"
    config = mempty

-- | Ensure we don't miss primary package and produce
-- TargetSelectorNoTargetsInCwd error due to symlink or
-- drive capitalisation mismatch when no targets are given
testTargetSelectorCanonicalizedPath :: Assertion
testTargetSelectorCanonicalizedPath = do
  (_, _, _, localPackages, _) <- configureProject testdir config
  cwd <- getCurrentDirectory
  let virtcwd = cwd </> basedir </> symlink
  -- Check that the symlink is there before running test as on Windows
  -- some versions/configurations of git won't pull down/create the symlink
  canRunTest <- doesDirectoryExist virtcwd
  when
    canRunTest
    ( do
        let dirActions' = (dirActions symlink){TS.getCurrentDirectory = return virtcwd}
        Right ts <- readTargetSelectorsWith dirActions' localPackages Nothing []
        ts @?= [TargetPackage TargetImplicitCwd ["p-0.1"] Nothing]
    )
  cleanProject testdir
  where
    testdir = "targets/simple"
    symlink = "targets/symbolic-link-to-simple"
    config = mempty

testTargetProblemsCommon :: ProjectConfig -> Assertion
testTargetProblemsCommon config0 = do
  (_, elaboratedPlan, _) <- planProject testdir config

  let pkgIdMap :: Map.Map PackageName PackageId
      pkgIdMap =
        Map.fromList
          [ (packageName p, packageId p)
          | p <- InstallPlan.toList elaboratedPlan
          ]

      cases
        :: [ ( TargetSelector -> TargetProblem'
             , TargetSelector
             )
           ]
      cases =
        [ -- Cannot resolve packages outside of the project

          ( \_ -> TargetProblemNoSuchPackage "foobar"
          , mkTargetPackage "foobar"
          )
        , -- We cannot currently build components like testsuites or
          -- benchmarks from packages that are not local to the project

          ( \_ ->
              TargetComponentNotProjectLocal
                (pkgIdMap Map.! "bytestring")
                (CTestName "bytestring-tests")
                WholeComponent
          , mkTargetComponent
              (pkgIdMap Map.! "bytestring")
              (CTestName "bytestring-tests")
          )
        , -- Components can be explicitly @buildable: False@

          ( \_ -> TargetComponentNotBuildable "q-0.1" (CExeName "buildable-false") WholeComponent
          , mkTargetComponent "q-0.1" (CExeName "buildable-false")
          )
        , -- Testsuites and benchmarks can be disabled by the solver if it
          -- cannot satisfy deps

          ( \_ -> TargetOptionalStanzaDisabledBySolver "q-0.1" (CTestName "solver-disabled") WholeComponent
          , mkTargetComponent "q-0.1" (CTestName "solver-disabled")
          )
        , -- Testsuites and benchmarks can be disabled explicitly by the
          -- user via config

          ( \_ ->
              TargetOptionalStanzaDisabledByUser
                "q-0.1"
                (CBenchName "user-disabled")
                WholeComponent
          , mkTargetComponent "q-0.1" (CBenchName "user-disabled")
          )
        , -- An unknown package. The target selector resolution should only
          -- produce known packages, so this should not happen with the
          -- output from 'readTargetSelectors'.

          ( \_ -> TargetProblemNoSuchPackage "foobar"
          , mkTargetPackage "foobar"
          )
        , -- An unknown component of a known package. The target selector
          -- resolution should only produce known packages, so this should
          -- not happen with the output from 'readTargetSelectors'.

          ( \_ -> TargetProblemNoSuchComponent "q-0.1" (CExeName "no-such")
          , mkTargetComponent "q-0.1" (CExeName "no-such")
          )
        ]
  assertTargetProblems
    elaboratedPlan
    CmdBuild.selectPackageTargets
    CmdBuild.selectComponentTarget
    cases
  where
    testdir = "targets/complex"
    config =
      config0
        { projectConfigLocalPackages =
            (projectConfigLocalPackages config0)
              { packageConfigBenchmarks = toFlag False
              }
        , projectConfigShared =
            (projectConfigShared config0)
              { projectConfigConstraints =
                  -- Constrain bytestring to a source instance, not the
                  -- installed one, so that its test suite is in the plan.  Any
                  -- package with a test suite would do but the bytestring
                  -- package has wide upper bounds.
                  [
                    ( UserConstraint (UserAnyQualifier "bytestring") PackagePropertySource
                    , ConstraintSourceUnknown
                    )
                  ]
              }
        }

testTargetProblemsBuild :: ProjectConfig -> (String -> IO ()) -> Assertion
testTargetProblemsBuild config reportSubCase = do
  reportSubCase "empty-pkg"
  assertProjectTargetProblems
    "targets/empty-pkg"
    config
    CmdBuild.selectPackageTargets
    CmdBuild.selectComponentTarget
    [ (TargetProblemNoTargets, mkTargetPackage "p-0.1")
    ]

  reportSubCase "all-disabled"
  assertProjectTargetProblems
    "targets/all-disabled"
    config
      { projectConfigLocalPackages =
          (projectConfigLocalPackages config)
            { packageConfigBenchmarks = toFlag False
            }
      }
    CmdBuild.selectPackageTargets
    CmdBuild.selectComponentTarget
    [
      ( flip
          TargetProblemNoneEnabled
          [ AvailableTarget
              "p-0.1"
              (CBenchName "user-disabled")
              TargetDisabledByUser
              True
          , AvailableTarget
              "p-0.1"
              (CTestName "solver-disabled")
              TargetDisabledBySolver
              True
          , AvailableTarget
              "p-0.1"
              (CExeName "buildable-false")
              TargetNotBuildable
              True
          , AvailableTarget
              "p-0.1"
              (CLibName LMainLibName)
              TargetNotBuildable
              True
          ]
      , mkTargetPackage "p-0.1"
      )
    ]

  reportSubCase "enabled component kinds"
  -- When we explicitly enable all the component kinds then selecting the
  -- whole package selects those component kinds too
  do
    (_, elaboratedPlan, _) <-
      planProject
        "targets/variety"
        config
          { projectConfigLocalPackages =
              (projectConfigLocalPackages config)
                { packageConfigTests = toFlag True
                , packageConfigBenchmarks = toFlag True
                }
          }
    assertProjectDistinctTargets
      elaboratedPlan
      CmdBuild.selectPackageTargets
      CmdBuild.selectComponentTarget
      [mkTargetPackage "p-0.1"]
      [ ("p-0.1-inplace", CLibName LMainLibName)
      , ("p-0.1-inplace-a-benchmark", CBenchName "a-benchmark")
      , ("p-0.1-inplace-a-testsuite", CTestName "a-testsuite")
      , ("p-0.1-inplace-an-exe", CExeName "an-exe")
      , ("p-0.1-inplace-libp", CFLibName "libp")
      ]

  reportSubCase "disabled component kinds"
  -- When we explicitly disable all the component kinds then selecting the
  -- whole package only selects the library, foreign lib and exes
  do
    (_, elaboratedPlan, _) <-
      planProject
        "targets/variety"
        config
          { projectConfigLocalPackages =
              (projectConfigLocalPackages config)
                { packageConfigTests = toFlag False
                , packageConfigBenchmarks = toFlag False
                }
          }
    assertProjectDistinctTargets
      elaboratedPlan
      CmdBuild.selectPackageTargets
      CmdBuild.selectComponentTarget
      [mkTargetPackage "p-0.1"]
      [ ("p-0.1-inplace", CLibName LMainLibName)
      , ("p-0.1-inplace-an-exe", CExeName "an-exe")
      , ("p-0.1-inplace-libp", CFLibName "libp")
      ]

  reportSubCase "requested component kinds"
  -- When we selecting the package with an explicit filter then we get those
  -- components even though we did not explicitly enable tests/benchmarks
  do
    (_, elaboratedPlan, _) <- planProject "targets/variety" config
    assertProjectDistinctTargets
      elaboratedPlan
      CmdBuild.selectPackageTargets
      CmdBuild.selectComponentTarget
      [ TargetPackage TargetExplicitNamed ["p-0.1"] (Just TestKind)
      , TargetPackage TargetExplicitNamed ["p-0.1"] (Just BenchKind)
      ]
      [ ("p-0.1-inplace-a-benchmark", CBenchName "a-benchmark")
      , ("p-0.1-inplace-a-testsuite", CTestName "a-testsuite")
      ]

testTargetProblemsRepl :: ProjectConfig -> (String -> IO ()) -> Assertion
testTargetProblemsRepl config reportSubCase = do
  reportSubCase "multiple-libs"
  assertProjectTargetProblems
    "targets/multiple-libs"
    config
    (CmdRepl.selectPackageTargets (CmdRepl.MultiReplDecision Nothing False))
    CmdRepl.selectComponentTarget
    [
      ( flip
          (CmdRepl.matchesMultipleProblem (CmdRepl.MultiReplDecision Nothing False))
          [ AvailableTarget
              "p-0.1"
              (CLibName LMainLibName)
              (TargetBuildable () TargetRequestedByDefault)
              True
          , AvailableTarget
              "q-0.1"
              (CLibName LMainLibName)
              (TargetBuildable () TargetRequestedByDefault)
              True
          ]
      , mkTargetAllPackages
      )
    ]

  reportSubCase "multiple-exes"
  assertProjectTargetProblems
    "targets/multiple-exes"
    config
    (CmdRepl.selectPackageTargets (CmdRepl.MultiReplDecision Nothing False))
    CmdRepl.selectComponentTarget
    [
      ( flip
          (CmdRepl.matchesMultipleProblem (CmdRepl.MultiReplDecision Nothing False))
          [ AvailableTarget
              "p-0.1"
              (CExeName "p2")
              (TargetBuildable () TargetRequestedByDefault)
              True
          , AvailableTarget
              "p-0.1"
              (CExeName "p1")
              (TargetBuildable () TargetRequestedByDefault)
              True
          ]
      , mkTargetPackage "p-0.1"
      )
    ]

  reportSubCase "multiple-tests"
  assertProjectTargetProblems
    "targets/multiple-tests"
    config
    (CmdRepl.selectPackageTargets (CmdRepl.MultiReplDecision Nothing False))
    CmdRepl.selectComponentTarget
    [
      ( flip
          (CmdRepl.matchesMultipleProblem (CmdRepl.MultiReplDecision Nothing False))
          [ AvailableTarget
              "p-0.1"
              (CTestName "p2")
              (TargetBuildable () TargetNotRequestedByDefault)
              True
          , AvailableTarget
              "p-0.1"
              (CTestName "p1")
              (TargetBuildable () TargetNotRequestedByDefault)
              True
          ]
      , TargetPackage TargetExplicitNamed ["p-0.1"] (Just TestKind)
      )
    ]

  reportSubCase "multiple targets"
  do
    (_, elaboratedPlan, _) <- planProject "targets/multiple-exes" config
    assertProjectDistinctTargets
      elaboratedPlan
      (CmdRepl.selectPackageTargets (CmdRepl.MultiReplDecision Nothing False))
      CmdRepl.selectComponentTarget
      [ mkTargetComponent "p-0.1" (CExeName "p1")
      , mkTargetComponent "p-0.1" (CExeName "p2")
      ]
      [ ("p-0.1-inplace-p1", CExeName "p1")
      , ("p-0.1-inplace-p2", CExeName "p2")
      ]

  reportSubCase "libs-disabled"
  assertProjectTargetProblems
    "targets/libs-disabled"
    config
    (CmdRepl.selectPackageTargets (CmdRepl.MultiReplDecision Nothing False))
    CmdRepl.selectComponentTarget
    [
      ( flip
          TargetProblemNoneEnabled
          [AvailableTarget "p-0.1" (CLibName LMainLibName) TargetNotBuildable True]
      , mkTargetPackage "p-0.1"
      )
    ]

  reportSubCase "exes-disabled"
  assertProjectTargetProblems
    "targets/exes-disabled"
    config
    (CmdRepl.selectPackageTargets (CmdRepl.MultiReplDecision Nothing False))
    CmdRepl.selectComponentTarget
    [
      ( flip
          TargetProblemNoneEnabled
          [ AvailableTarget "p-0.1" (CExeName "p") TargetNotBuildable True
          ]
      , mkTargetPackage "p-0.1"
      )
    ]

  reportSubCase "test-only"
  assertProjectTargetProblems
    "targets/test-only"
    config
    (CmdRepl.selectPackageTargets (CmdRepl.MultiReplDecision Nothing False))
    CmdRepl.selectComponentTarget
    [
      ( flip
          TargetProblemNoneEnabled
          [ AvailableTarget
              "p-0.1"
              (CTestName "pexe")
              (TargetBuildable () TargetNotRequestedByDefault)
              True
          ]
      , mkTargetPackage "p-0.1"
      )
    ]

  reportSubCase "empty-pkg"
  assertProjectTargetProblems
    "targets/empty-pkg"
    config
    (CmdRepl.selectPackageTargets (CmdRepl.MultiReplDecision Nothing False))
    CmdRepl.selectComponentTarget
    [ (TargetProblemNoTargets, mkTargetPackage "p-0.1")
    ]

  reportSubCase "requested component kinds"
  do
    (_, elaboratedPlan, _) <- planProject "targets/variety" config
    -- by default we only get the lib
    assertProjectDistinctTargets
      elaboratedPlan
      (CmdRepl.selectPackageTargets (CmdRepl.MultiReplDecision Nothing False))
      CmdRepl.selectComponentTarget
      [TargetPackage TargetExplicitNamed ["p-0.1"] Nothing]
      [("p-0.1-inplace", CLibName LMainLibName)]
    -- When we select the package with an explicit filter then we get those
    -- components even though we did not explicitly enable tests/benchmarks
    assertProjectDistinctTargets
      elaboratedPlan
      (CmdRepl.selectPackageTargets (CmdRepl.MultiReplDecision Nothing False))
      CmdRepl.selectComponentTarget
      [TargetPackage TargetExplicitNamed ["p-0.1"] (Just TestKind)]
      [("p-0.1-inplace-a-testsuite", CTestName "a-testsuite")]
    assertProjectDistinctTargets
      elaboratedPlan
      (CmdRepl.selectPackageTargets (CmdRepl.MultiReplDecision Nothing False))
      CmdRepl.selectComponentTarget
      [TargetPackage TargetExplicitNamed ["p-0.1"] (Just BenchKind)]
      [("p-0.1-inplace-a-benchmark", CBenchName "a-benchmark")]

testTargetProblemsListBin :: ProjectConfig -> (String -> IO ()) -> Assertion
testTargetProblemsListBin config reportSubCase = do
  reportSubCase "one-of-each"
  do
    (_, elaboratedPlan, _) <- planProject "targets/one-of-each" config
    assertProjectDistinctTargets
      elaboratedPlan
      CmdListBin.selectPackageTargets
      CmdListBin.selectComponentTarget
      [ TargetPackage TargetExplicitNamed ["p-0.1"] Nothing
      ]
      [ ("p-0.1-inplace-p1", CExeName "p1")
      ]

  reportSubCase "multiple-exes"
  assertProjectTargetProblems
    "targets/multiple-exes"
    config
    CmdListBin.selectPackageTargets
    CmdListBin.selectComponentTarget
    [
      ( flip
          CmdListBin.matchesMultipleProblem
          [ AvailableTarget
              "p-0.1"
              (CExeName "p2")
              (TargetBuildable () TargetRequestedByDefault)
              True
          , AvailableTarget
              "p-0.1"
              (CExeName "p1")
              (TargetBuildable () TargetRequestedByDefault)
              True
          ]
      , mkTargetPackage "p-0.1"
      )
    ]

  reportSubCase "multiple targets"
  do
    (_, elaboratedPlan, _) <- planProject "targets/multiple-exes" config
    assertProjectDistinctTargets
      elaboratedPlan
      CmdListBin.selectPackageTargets
      CmdListBin.selectComponentTarget
      [ mkTargetComponent "p-0.1" (CExeName "p1")
      , mkTargetComponent "p-0.1" (CExeName "p2")
      ]
      [ ("p-0.1-inplace-p1", CExeName "p1")
      , ("p-0.1-inplace-p2", CExeName "p2")
      ]

  reportSubCase "exes-disabled"
  assertProjectTargetProblems
    "targets/exes-disabled"
    config
    CmdListBin.selectPackageTargets
    CmdListBin.selectComponentTarget
    [
      ( flip
          TargetProblemNoneEnabled
          [ AvailableTarget "p-0.1" (CExeName "p") TargetNotBuildable True
          ]
      , mkTargetPackage "p-0.1"
      )
    ]

  reportSubCase "empty-pkg"
  assertProjectTargetProblems
    "targets/empty-pkg"
    config
    CmdListBin.selectPackageTargets
    CmdListBin.selectComponentTarget
    [ (TargetProblemNoTargets, mkTargetPackage "p-0.1")
    ]

  reportSubCase "lib-only"
  assertProjectTargetProblems
    "targets/lib-only"
    config
    CmdListBin.selectPackageTargets
    CmdListBin.selectComponentTarget
    [ (CmdListBin.noComponentsProblem, mkTargetPackage "p-0.1")
    ]

testTargetProblemsRun :: ProjectConfig -> (String -> IO ()) -> Assertion
testTargetProblemsRun config reportSubCase = do
  reportSubCase "one-of-each"
  do
    (_, elaboratedPlan, _) <- planProject "targets/one-of-each" config
    assertProjectDistinctTargets
      elaboratedPlan
      CmdRun.selectPackageTargets
      CmdRun.selectComponentTarget
      [ TargetPackage TargetExplicitNamed ["p-0.1"] Nothing
      ]
      [ ("p-0.1-inplace-p1", CExeName "p1")
      ]

  reportSubCase "multiple-exes"
  assertProjectTargetProblems
    "targets/multiple-exes"
    config
    CmdRun.selectPackageTargets
    CmdRun.selectComponentTarget
    [
      ( flip
          CmdRun.matchesMultipleProblem
          [ AvailableTarget
              "p-0.1"
              (CExeName "p2")
              (TargetBuildable () TargetRequestedByDefault)
              True
          , AvailableTarget
              "p-0.1"
              (CExeName "p1")
              (TargetBuildable () TargetRequestedByDefault)
              True
          ]
      , mkTargetPackage "p-0.1"
      )
    ]

  reportSubCase "multiple targets"
  do
    (_, elaboratedPlan, _) <- planProject "targets/multiple-exes" config
    assertProjectDistinctTargets
      elaboratedPlan
      CmdRun.selectPackageTargets
      CmdRun.selectComponentTarget
      [ mkTargetComponent "p-0.1" (CExeName "p1")
      , mkTargetComponent "p-0.1" (CExeName "p2")
      ]
      [ ("p-0.1-inplace-p1", CExeName "p1")
      , ("p-0.1-inplace-p2", CExeName "p2")
      ]

  reportSubCase "exes-disabled"
  assertProjectTargetProblems
    "targets/exes-disabled"
    config
    CmdRun.selectPackageTargets
    CmdRun.selectComponentTarget
    [
      ( flip
          TargetProblemNoneEnabled
          [ AvailableTarget "p-0.1" (CExeName "p") TargetNotBuildable True
          ]
      , mkTargetPackage "p-0.1"
      )
    ]

  reportSubCase "empty-pkg"
  assertProjectTargetProblems
    "targets/empty-pkg"
    config
    CmdRun.selectPackageTargets
    CmdRun.selectComponentTarget
    [ (TargetProblemNoTargets, mkTargetPackage "p-0.1")
    ]

  reportSubCase "lib-only"
  assertProjectTargetProblems
    "targets/lib-only"
    config
    CmdRun.selectPackageTargets
    CmdRun.selectComponentTarget
    [ (CmdRun.noExesProblem, mkTargetPackage "p-0.1")
    ]

testTargetProblemsTest :: ProjectConfig -> (String -> IO ()) -> Assertion
testTargetProblemsTest config reportSubCase = do
  reportSubCase "disabled by config"
  assertProjectTargetProblems
    "targets/tests-disabled"
    config
      { projectConfigLocalPackages =
          (projectConfigLocalPackages config)
            { packageConfigTests = toFlag False
            }
      }
    CmdTest.selectPackageTargets
    CmdTest.selectComponentTarget
    [
      ( flip
          TargetProblemNoneEnabled
          [ AvailableTarget
              "p-0.1"
              (CTestName "user-disabled")
              TargetDisabledByUser
              True
          , AvailableTarget
              "p-0.1"
              (CTestName "solver-disabled")
              TargetDisabledByUser
              True
          ]
      , mkTargetPackage "p-0.1"
      )
    ]

  reportSubCase "disabled by solver & buildable false"
  assertProjectTargetProblems
    "targets/tests-disabled"
    config
    CmdTest.selectPackageTargets
    CmdTest.selectComponentTarget
    [
      ( flip
          TargetProblemNoneEnabled
          [ AvailableTarget
              "p-0.1"
              (CTestName "user-disabled")
              TargetDisabledBySolver
              True
          , AvailableTarget
              "p-0.1"
              (CTestName "solver-disabled")
              TargetDisabledBySolver
              True
          ]
      , mkTargetPackage "p-0.1"
      )
    ,
      ( flip
          TargetProblemNoneEnabled
          [ AvailableTarget
              "q-0.1"
              (CTestName "buildable-false")
              TargetNotBuildable
              True
          ]
      , mkTargetPackage "q-0.1"
      )
    ]

  reportSubCase "empty-pkg"
  assertProjectTargetProblems
    "targets/empty-pkg"
    config
    CmdTest.selectPackageTargets
    CmdTest.selectComponentTarget
    [ (TargetProblemNoTargets, mkTargetPackage "p-0.1")
    ]

  reportSubCase "no tests"
  assertProjectTargetProblems
    "targets/simple"
    config
    CmdTest.selectPackageTargets
    CmdTest.selectComponentTarget
    [ (CmdTest.noTestsProblem, mkTargetPackage "p-0.1")
    , (CmdTest.noTestsProblem, mkTargetPackage "q-0.1")
    ]

  reportSubCase "not a test"
  assertProjectTargetProblems
    "targets/variety"
    config
    CmdTest.selectPackageTargets
    CmdTest.selectComponentTarget
    $ [
        ( const
            ( CmdTest.notTestProblem
                "p-0.1"
                (CLibName LMainLibName)
            )
        , mkTargetComponent "p-0.1" (CLibName LMainLibName)
        )
      ,
        ( const
            ( CmdTest.notTestProblem
                "p-0.1"
                (CExeName "an-exe")
            )
        , mkTargetComponent "p-0.1" (CExeName "an-exe")
        )
      ,
        ( const
            ( CmdTest.notTestProblem
                "p-0.1"
                (CFLibName "libp")
            )
        , mkTargetComponent "p-0.1" (CFLibName "libp")
        )
      ,
        ( const
            ( CmdTest.notTestProblem
                "p-0.1"
                (CBenchName "a-benchmark")
            )
        , mkTargetComponent "p-0.1" (CBenchName "a-benchmark")
        )
      ]
      ++ [ ( const
              ( CmdTest.isSubComponentProblem
                  "p-0.1"
                  cname
                  (ModuleTarget modname)
              )
           , mkTargetModule "p-0.1" cname modname
           )
         | (cname, modname) <-
            [ (CTestName "a-testsuite", "TestModule")
            , (CBenchName "a-benchmark", "BenchModule")
            , (CExeName "an-exe", "ExeModule")
            , (CLibName LMainLibName, "P")
            ]
         ]
      ++ [ ( const
              ( CmdTest.isSubComponentProblem
                  "p-0.1"
                  cname
                  (FileTarget fname)
              )
           , mkTargetFile "p-0.1" cname fname
           )
         | (cname, fname) <-
            [ (CTestName "a-testsuite", "Test.hs")
            , (CBenchName "a-benchmark", "Bench.hs")
            , (CExeName "an-exe", "Main.hs")
            ]
         ]

testTargetProblemsBench :: ProjectConfig -> (String -> IO ()) -> Assertion
testTargetProblemsBench config reportSubCase = do
  reportSubCase "disabled by config"
  assertProjectTargetProblems
    "targets/benchmarks-disabled"
    config
      { projectConfigLocalPackages =
          (projectConfigLocalPackages config)
            { packageConfigBenchmarks = toFlag False
            }
      }
    CmdBench.selectPackageTargets
    CmdBench.selectComponentTarget
    [
      ( flip
          TargetProblemNoneEnabled
          [ AvailableTarget
              "p-0.1"
              (CBenchName "user-disabled")
              TargetDisabledByUser
              True
          , AvailableTarget
              "p-0.1"
              (CBenchName "solver-disabled")
              TargetDisabledByUser
              True
          ]
      , mkTargetPackage "p-0.1"
      )
    ]

  reportSubCase "disabled by solver & buildable false"
  assertProjectTargetProblems
    "targets/benchmarks-disabled"
    config
    CmdBench.selectPackageTargets
    CmdBench.selectComponentTarget
    [
      ( flip
          TargetProblemNoneEnabled
          [ AvailableTarget
              "p-0.1"
              (CBenchName "user-disabled")
              TargetDisabledBySolver
              True
          , AvailableTarget
              "p-0.1"
              (CBenchName "solver-disabled")
              TargetDisabledBySolver
              True
          ]
      , mkTargetPackage "p-0.1"
      )
    ,
      ( flip
          TargetProblemNoneEnabled
          [ AvailableTarget
              "q-0.1"
              (CBenchName "buildable-false")
              TargetNotBuildable
              True
          ]
      , mkTargetPackage "q-0.1"
      )
    ]

  reportSubCase "empty-pkg"
  assertProjectTargetProblems
    "targets/empty-pkg"
    config
    CmdBench.selectPackageTargets
    CmdBench.selectComponentTarget
    [ (TargetProblemNoTargets, mkTargetPackage "p-0.1")
    ]

  reportSubCase "no benchmarks"
  assertProjectTargetProblems
    "targets/simple"
    config
    CmdBench.selectPackageTargets
    CmdBench.selectComponentTarget
    [ (CmdBench.noBenchmarksProblem, mkTargetPackage "p-0.1")
    , (CmdBench.noBenchmarksProblem, mkTargetPackage "q-0.1")
    ]

  reportSubCase "not a benchmark"
  assertProjectTargetProblems
    "targets/variety"
    config
    CmdBench.selectPackageTargets
    CmdBench.selectComponentTarget
    $ [
        ( const
            ( CmdBench.componentNotBenchmarkProblem
                "p-0.1"
                (CLibName LMainLibName)
            )
        , mkTargetComponent "p-0.1" (CLibName LMainLibName)
        )
      ,
        ( const
            ( CmdBench.componentNotBenchmarkProblem
                "p-0.1"
                (CExeName "an-exe")
            )
        , mkTargetComponent "p-0.1" (CExeName "an-exe")
        )
      ,
        ( const
            ( CmdBench.componentNotBenchmarkProblem
                "p-0.1"
                (CFLibName "libp")
            )
        , mkTargetComponent "p-0.1" (CFLibName "libp")
        )
      ,
        ( const
            ( CmdBench.componentNotBenchmarkProblem
                "p-0.1"
                (CTestName "a-testsuite")
            )
        , mkTargetComponent "p-0.1" (CTestName "a-testsuite")
        )
      ]
      ++ [ ( const
              ( CmdBench.isSubComponentProblem
                  "p-0.1"
                  cname
                  (ModuleTarget modname)
              )
           , mkTargetModule "p-0.1" cname modname
           )
         | (cname, modname) <-
            [ (CTestName "a-testsuite", "TestModule")
            , (CBenchName "a-benchmark", "BenchModule")
            , (CExeName "an-exe", "ExeModule")
            , (CLibName LMainLibName, "P")
            ]
         ]
      ++ [ ( const
              ( CmdBench.isSubComponentProblem
                  "p-0.1"
                  cname
                  (FileTarget fname)
              )
           , mkTargetFile "p-0.1" cname fname
           )
         | (cname, fname) <-
            [ (CTestName "a-testsuite", "Test.hs")
            , (CBenchName "a-benchmark", "Bench.hs")
            , (CExeName "an-exe", "Main.hs")
            ]
         ]

testTargetProblemsHaddock :: ProjectConfig -> (String -> IO ()) -> Assertion
testTargetProblemsHaddock config reportSubCase = do
  reportSubCase "all-disabled"
  assertProjectTargetProblems
    "targets/all-disabled"
    config
    ( let haddockFlags = mkHaddockFlags False True True False
       in CmdHaddock.selectPackageTargets haddockFlags
    )
    CmdHaddock.selectComponentTarget
    [
      ( flip
          TargetProblemNoneEnabled
          [ AvailableTarget
              "p-0.1"
              (CBenchName "user-disabled")
              TargetDisabledByUser
              True
          , AvailableTarget
              "p-0.1"
              (CTestName "solver-disabled")
              TargetDisabledBySolver
              True
          , AvailableTarget
              "p-0.1"
              (CExeName "buildable-false")
              TargetNotBuildable
              True
          , AvailableTarget
              "p-0.1"
              (CLibName LMainLibName)
              TargetNotBuildable
              True
          ]
      , mkTargetPackage "p-0.1"
      )
    ]

  reportSubCase "empty-pkg"
  assertProjectTargetProblems
    "targets/empty-pkg"
    config
    ( let haddockFlags = mkHaddockFlags False False False False
       in CmdHaddock.selectPackageTargets haddockFlags
    )
    CmdHaddock.selectComponentTarget
    [ (TargetProblemNoTargets, mkTargetPackage "p-0.1")
    ]

  reportSubCase "enabled component kinds"
  -- When we explicitly enable all the component kinds then selecting the
  -- whole package selects those component kinds too
  (_, elaboratedPlan, _) <- planProject "targets/variety" config
  let haddockFlags = mkHaddockFlags True True True True
   in assertProjectDistinctTargets
        elaboratedPlan
        (CmdHaddock.selectPackageTargets haddockFlags)
        CmdHaddock.selectComponentTarget
        [mkTargetPackage "p-0.1"]
        [ ("p-0.1-inplace", CLibName LMainLibName)
        , ("p-0.1-inplace-a-benchmark", CBenchName "a-benchmark")
        , ("p-0.1-inplace-a-testsuite", CTestName "a-testsuite")
        , ("p-0.1-inplace-an-exe", CExeName "an-exe")
        , ("p-0.1-inplace-libp", CFLibName "libp")
        ]

  reportSubCase "disabled component kinds"
  -- When we explicitly disable all the component kinds then selecting the
  -- whole package only selects the library
  let haddockFlags = mkHaddockFlags False False False False
   in assertProjectDistinctTargets
        elaboratedPlan
        (CmdHaddock.selectPackageTargets haddockFlags)
        CmdHaddock.selectComponentTarget
        [mkTargetPackage "p-0.1"]
        [("p-0.1-inplace", CLibName LMainLibName)]

  reportSubCase "requested component kinds"
  -- When we selecting the package with an explicit filter then it does not
  -- matter if the config was to disable all the component kinds
  let haddockFlags = mkHaddockFlags False False False False
   in assertProjectDistinctTargets
        elaboratedPlan
        (CmdHaddock.selectPackageTargets haddockFlags)
        CmdHaddock.selectComponentTarget
        [ TargetPackage TargetExplicitNamed ["p-0.1"] (Just FLibKind)
        , TargetPackage TargetExplicitNamed ["p-0.1"] (Just ExeKind)
        , TargetPackage TargetExplicitNamed ["p-0.1"] (Just TestKind)
        , TargetPackage TargetExplicitNamed ["p-0.1"] (Just BenchKind)
        ]
        [ ("p-0.1-inplace-a-benchmark", CBenchName "a-benchmark")
        , ("p-0.1-inplace-a-testsuite", CTestName "a-testsuite")
        , ("p-0.1-inplace-an-exe", CExeName "an-exe")
        , ("p-0.1-inplace-libp", CFLibName "libp")
        ]
  where
    mkHaddockFlags flib exe test bench =
      defaultHaddockFlags
        { haddockForeignLibs = toFlag flib
        , haddockExecutables = toFlag exe
        , haddockTestSuites = toFlag test
        , haddockBenchmarks = toFlag bench
        }

assertProjectDistinctTargets
  :: forall err
   . Show err
  => ElaboratedInstallPlan
  -> (forall k. TargetSelector -> [AvailableTarget k] -> Either (TargetProblem err) [k])
  -> (forall k. SubComponentTarget -> AvailableTarget k -> Either (TargetProblem err) k)
  -> [TargetSelector]
  -> [(UnitId, ComponentName)]
  -> Assertion
assertProjectDistinctTargets
  elaboratedPlan
  selectPackageTargets
  selectComponentTarget
  targetSelectors
  expectedTargets
    | Right targets <- results =
        distinctTargetComponents targets @?= Set.fromList expectedTargets
    | otherwise =
        assertFailure $
          "assertProjectDistinctTargets: expected "
            ++ "(Right targets) but got "
            ++ show results
    where
      results =
        resolveTargetsFromSolver
          selectPackageTargets
          selectComponentTarget
          elaboratedPlan
          Nothing
          targetSelectors

assertProjectTargetProblems
  :: forall err
   . (Eq err, Show err)
  => FilePath
  -> ProjectConfig
  -> ( forall k
        . TargetSelector
       -> [AvailableTarget k]
       -> Either (TargetProblem err) [k]
     )
  -> ( forall k
        . SubComponentTarget
       -> AvailableTarget k
       -> Either (TargetProblem err) k
     )
  -> [(TargetSelector -> TargetProblem err, TargetSelector)]
  -> Assertion
assertProjectTargetProblems
  testdir
  config
  selectPackageTargets
  selectComponentTarget
  cases = do
    (_, elaboratedPlan, _) <- planProject testdir config
    assertTargetProblems
      elaboratedPlan
      selectPackageTargets
      selectComponentTarget
      cases

assertTargetProblems
  :: forall err
   . (Eq err, Show err)
  => ElaboratedInstallPlan
  -> (forall k. TargetSelector -> [AvailableTarget k] -> Either (TargetProblem err) [k])
  -> (forall k. SubComponentTarget -> AvailableTarget k -> Either (TargetProblem err) k)
  -> [(TargetSelector -> TargetProblem err, TargetSelector)]
  -> Assertion
assertTargetProblems elaboratedPlan selectPackageTargets selectComponentTarget =
  mapM_ (uncurry assertTargetProblem)
  where
    assertTargetProblem expected targetSelector =
      let res =
            resolveTargetsFromSolver
              selectPackageTargets
              selectComponentTarget
              elaboratedPlan
              Nothing
              [targetSelector]
       in case res of
            Left [problem] ->
              problem @?= expected targetSelector
            unexpected ->
              assertFailure $
                "expected resolveTargetsFromSolver result: (Left [problem]) "
                  ++ "but got: "
                  ++ show unexpected

testExceptionInFindingPackage :: ProjectConfig -> Assertion
testExceptionInFindingPackage config = do
  BadPackageLocations _ locs <-
    expectException "BadPackageLocations" $
      void $
        planProject testdir config
  case locs of
    [BadLocGlobEmptyMatch "./*.cabal"] -> return ()
    _ -> assertFailure "expected BadLocGlobEmptyMatch"
  cleanProject testdir
  where
    testdir = "exception/no-pkg"

testExceptionInFindingPackage2 :: ProjectConfig -> Assertion
testExceptionInFindingPackage2 config = do
  BadPackageLocations _ locs <-
    expectException "BadPackageLocations" $
      void $
        planProject testdir config
  case locs of
    [BadPackageLocationFile (BadLocDirNoCabalFile ".")] -> return ()
    _ -> assertFailure $ "expected BadLocDirNoCabalFile, got " ++ show locs
  cleanProject testdir
  where
    testdir = "exception/no-pkg2"

testExceptionInProjectConfig :: ProjectConfig -> Assertion
testExceptionInProjectConfig config = do
  BadPerPackageCompilerPaths ps <-
    expectException "BadPerPackageCompilerPaths" $
      void $
        planProject testdir config
  case ps of
    [(pn, "ghc")] | "foo" == pn -> return ()
    _ ->
      assertFailure $
        "expected (PackageName \"foo\",\"ghc\"), got "
          ++ show ps
  cleanProject testdir
  where
    testdir = "exception/bad-config"

testExceptionInConfigureStep :: ProjectConfig -> Assertion
testExceptionInConfigureStep config = do
  (plan, res) <- executePlan =<< planProject testdir config
  (_pkga1, failure) <- expectPackageFailed plan res pkgidA1
  case buildFailureReason failure of
    ConfigureFailed _ -> return ()
    _ -> assertFailure $ "expected ConfigureFailed, got " ++ show failure
  cleanProject testdir
  where
    testdir = "exception/configure"
    pkgidA1 = PackageIdentifier "a" (mkVersion [1])

testExceptionInBuildStep :: ProjectConfig -> Assertion
testExceptionInBuildStep config = do
  (plan, res) <- executePlan =<< planProject testdir config
  (_pkga1, failure) <- expectPackageFailed plan res pkgidA1
  expectBuildFailed failure
  where
    testdir = "exception/build"
    pkgidA1 = PackageIdentifier "a" (mkVersion [1])

testSetupScriptStyles :: ProjectConfig -> (String -> IO ()) -> Assertion
testSetupScriptStyles config reportSubCase = do
  reportSubCase (show SetupCustomExplicitDeps)

  plan0@(_, _, sharedConfig) <- planProject testdir1 config

  let compilerVer = compilerVersion (pkgConfigCompiler sharedConfig)
  -- Skip the Custom tests when the shipped Cabal library is buggy
  -- 9.10 ships Cabal 3.12.0.0 affected by #9940
  unless (mkVersion [9, 10] <= compilerVer && compilerVer < mkVersion [9, 11]) $
    do
      (plan1, res1) <- executePlan plan0
      pkg1 <- expectPackageInstalled plan1 res1 pkgidA
      elabSetupScriptStyle pkg1 @?= SetupCustomExplicitDeps
      hasDefaultSetupDeps pkg1 @?= Just False
      marker1 <- readFile (basedir </> testdir1 </> "marker")
      marker1 @?= "ok"
      removeFileForcibly (basedir </> testdir1 </> "marker")

      -- implicit deps implies 'Cabal < 2' which conflicts w/ GHC 8.2 or later
      when (compilerVersion (pkgConfigCompiler sharedConfig) < mkVersion [8, 2]) $ do
        reportSubCase (show SetupCustomImplicitDeps)
        (plan2, res2) <- executePlan =<< planProject testdir2 config
        pkg2 <- expectPackageInstalled plan2 res2 pkgidA
        elabSetupScriptStyle pkg2 @?= SetupCustomImplicitDeps
        hasDefaultSetupDeps pkg2 @?= Just True
        marker2 <- readFile (basedir </> testdir2 </> "marker")
        marker2 @?= "ok"
        removeFileForcibly (basedir </> testdir2 </> "marker")

      reportSubCase (show SetupNonCustomInternalLib)
      (plan3, res3) <- executePlan =<< planProject testdir3 config
      pkg3 <- expectPackageInstalled plan3 res3 pkgidA
      elabSetupScriptStyle pkg3 @?= SetupNonCustomInternalLib
  where
    {-
        --TODO: the SetupNonCustomExternalLib case is hard to test since it
        -- requires a version of Cabal that's later than the one we're testing
        -- e.g. needs a .cabal file that specifies cabal-version: >= 2.0
        -- and a corresponding Cabal package that we can use to try and build a
        -- default Setup.hs.
        reportSubCase (show SetupNonCustomExternalLib)
        (plan4, res4) <- executePlan =<< planProject testdir4 config
        pkg4          <- expectPackageInstalled plan4 res4 pkgidA
        pkgSetupScriptStyle pkg4 @?= SetupNonCustomExternalLib
    -}

    testdir1 = "build/setup-custom1"
    testdir2 = "build/setup-custom2"
    testdir3 = "build/setup-simple"
    pkgidA = PackageIdentifier "a" (mkVersion [0, 1])
    -- The solver fills in default setup deps explicitly, but marks them as such
    hasDefaultSetupDeps =
      fmap defaultSetupDepends
        . setupBuildInfo
        . elabPkgDescription

-- | Test the behaviour with and without @--keep-going@
testBuildKeepGoing :: ProjectConfig -> Assertion
testBuildKeepGoing config = do
  -- P is expected to fail, Q does not depend on P but without
  -- parallel build and without keep-going then we don't build Q yet.
  (plan1, res1) <- executePlan =<< planProject testdir (config <> keepGoing False)
  (_, failure1) <- expectPackageFailed plan1 res1 "p-0.1"
  expectBuildFailed failure1
  _ <- expectPackageConfigured plan1 res1 "q-0.1"

  -- With keep-going then we should go on to successfully build Q
  (plan2, res2) <-
    executePlan
      =<< planProject testdir (config <> keepGoing True)
  (_, failure2) <- expectPackageFailed plan2 res2 "p-0.1"
  expectBuildFailed failure2
  _ <- expectPackageInstalled plan2 res2 "q-0.1"
  return ()
  where
    testdir = "build/keep-going"
    keepGoing kg =
      mempty
        { projectConfigBuildOnly =
            mempty
              { projectConfigKeepGoing = toFlag kg
              }
        }

-- | Test we can successfully build packages from local tarball files.
testBuildLocalTarball :: ProjectConfig -> Assertion
testBuildLocalTarball config = do
  -- P is a tarball package, Q is a local dir package that depends on it.
  (plan, res) <- executePlan =<< planProject testdir config
  _ <- expectPackageInstalled plan res "p-0.1"
  _ <- expectPackageInstalled plan res "q-0.1"
  return ()
  where
    testdir = "build/local-tarball"

-- | See <https://github.com/haskell/cabal/issues/3324>
--
-- This test just doesn't seem to work on Windows,
-- due filesystem woes.
testRegressionIssue3324 :: ProjectConfig -> Assertion
testRegressionIssue3324 config = when (buildOS /= Windows) $ do
  -- expected failure first time due to missing dep
  (plan1, res1) <- executePlan =<< planProject testdir config
  (_pkgq, failure) <- expectPackageFailed plan1 res1 "q-0.1"
  expectBuildFailed failure

  -- add the missing dep, now it should work
  let qcabal = basedir </> testdir </> "q" </> "q.cabal"
  withFileFinallyRestore qcabal $ do
    tryFewTimes $ BS.appendFile qcabal "  build-depends: p\n"
    (plan2, res2) <- executePlan =<< planProject testdir config
    _ <- expectPackageInstalled plan2 res2 "p-0.1"
    _ <- expectPackageInstalled plan2 res2 "q-0.1"
    return ()
  where
    testdir = "regression/3324"

-- | Test global program options are propagated correctly
-- from ProjectConfig to ElaboratedInstallPlan
testProgramOptionsAll :: ProjectConfig -> Assertion
testProgramOptionsAll config0 = do
  -- P is a tarball package, Q is a local dir package that depends on it.
  (_, elaboratedPlan, _) <- planProject testdir config
  let packages = filterConfiguredPackages $ InstallPlan.toList elaboratedPlan

  assertEqual
    "q"
    (Just [ghcFlag])
    (getProgArgs packages "q")
  assertEqual
    "p"
    (Just [ghcFlag])
    (getProgArgs packages "p")
  where
    testdir = "regression/program-options"
    programArgs = MapMappend (Map.fromList [("ghc", [ghcFlag])])
    ghcFlag = "-fno-full-laziness"

    -- Insert flag into global config
    config =
      config0
        { projectConfigAllPackages =
            (projectConfigAllPackages config0)
              { packageConfigProgramArgs = programArgs
              }
        }

-- | Test local program options are propagated correctly
-- from ProjectConfig to ElaboratedInstallPlan
testProgramOptionsLocal :: ProjectConfig -> Assertion
testProgramOptionsLocal config0 = do
  (_, elaboratedPlan, _) <- planProject testdir config
  let localPackages = filterConfiguredPackages $ InstallPlan.toList elaboratedPlan

  assertEqual
    "q"
    (Just [ghcFlag])
    (getProgArgs localPackages "q")
  assertEqual
    "p"
    Nothing
    (getProgArgs localPackages "p")
  where
    testdir = "regression/program-options"
    programArgs = MapMappend (Map.fromList [("ghc", [ghcFlag])])
    ghcFlag = "-fno-full-laziness"

    -- Insert flag into local config
    config =
      config0
        { projectConfigLocalPackages =
            (projectConfigLocalPackages config0)
              { packageConfigProgramArgs = programArgs
              }
        }

-- | Test package specific program options are propagated correctly
-- from ProjectConfig to ElaboratedInstallPlan
testProgramOptionsSpecific :: ProjectConfig -> Assertion
testProgramOptionsSpecific config0 = do
  (_, elaboratedPlan, _) <- planProject testdir config
  let packages = filterConfiguredPackages $ InstallPlan.toList elaboratedPlan

  assertEqual
    "q"
    Nothing
    (getProgArgs packages "q")
  assertEqual
    "p"
    (Just [ghcFlag])
    (getProgArgs packages "p")
  where
    testdir = "regression/program-options"
    programArgs = MapMappend (Map.fromList [("ghc", [ghcFlag])])
    ghcFlag = "-fno-full-laziness"

    -- Insert flag into package "p" config
    config =
      config0
        { projectConfigSpecificPackage = MapMappend (Map.fromList [(mkPackageName "p", configArgs)])
        }
    configArgs =
      mempty
        { packageConfigProgramArgs = programArgs
        }

-- | Check the elaborated plan, including explicit overrides of the source default.
propHaddockDocumentation :: ProjectConfig -> Bool -> Maybe Bool -> QC.Property
propHaddockDocumentation config0 documentation linkedSource =
  QC.label (show (documentation, linkedSource)) $ QC.ioProperty $ do
    (_, elaboratedPlan, shared) <- planProject testdir config
    let packages = filterConfiguredPackages (InstallPlan.toList elaboratedPlan)
        settings pkg =
          let args = elabHaddockProgramArgs pkg
           in ( elabHaddockLinkedSource pkg
              , "-haddock" `elem` args
              , "-fwrite-ide-info" `elem` args
              )
        supportsHie = compilerVersion (pkgConfigCompiler shared) >= mkVersion [8, 8]
    cleanProject testdir
    return $
      map settings packages
        QC.=== [(expectedLinkedSource, documentation, documentation && expectedLinkedSource && supportsHie)]
  where
    testdir = "targets/lib-only"
    expectedLinkedSource = fromMaybe documentation linkedSource
    config =
      config0
        { projectConfigLocalPackages =
            (projectConfigLocalPackages config0)
              { packageConfigDocumentation = Flag documentation
              , packageConfigHaddockLinkedSource = maybe Flag.NoFlag Flag linkedSource
              }
        }

-- Haddock options may change in either direction without reconfiguring, but
-- compiler options must still invalidate the persisted configuration cache.
propHaddockConfigurationCache :: ProjectConfig -> Bool -> Maybe String -> QC.Property
propHaddockConfigurationCache config0 enabled value = QC.ioProperty $ do
  ((layout, _, _, _, _), plan, shared) <- planProject testdir config
  results <- for (filterConfiguredPackages (InstallPlan.toList plan)) $ \pkg -> do
    let monitor = newPackageFileMonitor shared layout (elabDistDirParams shared pkg)
        root = distProjectRootDirectory layout
        checkConfig p =
          FileMonitor.checkFileMonitorChanged
            (pkgFileMonitorConfig monitor)
            root
            (fst (packageFileMonitorKeyValues p))
        changed (FileMonitor.MonitorChanged _) = True
        changed (FileMonitor.MonitorUnchanged _ _) = False
        haddockPkg =
          pkg
            { elabHaddockHoogle = enabled
            , elabHaddockHtml = enabled
            , elabHaddockHtmlLocation = value
            , elabHaddockForeignLibs = enabled
            , elabHaddockForHackage = if enabled then ForHackage else ForDevelopment
            , elabHaddockExecutables = enabled
            , elabHaddockTestSuites = enabled
            , elabHaddockBenchmarks = enabled
            , elabHaddockInternal = enabled
            , elabHaddockCss = value
            , elabHaddockLinkedSource = enabled
            , elabHaddockQuickJump = enabled
            , elabHaddockHscolourCss = value
            , elabHaddockContents = toPathTemplate <$> value
            , elabHaddockIndex = toPathTemplate <$> value
            , elabHaddockBaseUrl = value
            , elabHaddockResourcesDir = value
            , elabHaddockOutputDir = value
            , elabHaddockUseUnicode = enabled
            }
        compilerPkg =
          haddockPkg
            { elabProgramArgs = Map.insertWith (++) "ghc" ["-XOverloadedStrings"] (elabProgramArgs haddockPkg)
            }
        programPkg =
          haddockPkg
            { elabProgramArgs = Map.insertWith (++) "haddock" ["--no-warnings"] (elabProgramArgs haddockPkg)
            }
        configureFlags p =
          setupHsConfigureFlags
            (pure . unsafeMakeSymbolicPath)
            plan
            (ReadyPackage p)
            shared
            defaultCommonSetupFlags
    originalFlags <- configureFlags pkg
    haddockFlags <- configureFlags haddockPkg
    createDirectoryIfMissing True (takeDirectory (FileMonitor.fileMonitorCacheFile (pkgFileMonitorConfig monitor)))
    updatePackageConfigFileMonitor monitor root pkg
    forward <- changed <$> checkConfig haddockPkg
    updatePackageConfigFileMonitor monitor root haddockPkg
    backward <- changed <$> checkConfig pkg
    compilerChanged <- changed <$> checkConfig compilerPkg
    explicitArtifactArgsChanged <-
      and
        <$> forM
          ["-haddock", "-fwrite-ide-info"]
          ( \arg ->
              changed <$> checkConfig haddockPkg{elabProgramArgs = Map.insertWith (++) "ghc" [arg] (elabProgramArgs haddockPkg)}
          )
    programChanged <- changed <$> checkConfig programPkg
    return (originalFlags == haddockFlags, forward, backward, compilerChanged && explicitArtifactArgsChanged, programChanged)
  cleanProject testdir
  return (results QC.=== [(True, False, False, True, True)])
  where
    testdir = "targets/lib-only"
    config =
      config0
        { projectConfigLocalPackages =
            (projectConfigLocalPackages config0){packageConfigDocumentation = Flag True}
        }

filterConfiguredPackages :: [ElaboratedPlanPackage] -> [ElaboratedConfiguredPackage]
filterConfiguredPackages [] = []
filterConfiguredPackages (InstallPlan.PreExisting _ : pkgs) = filterConfiguredPackages pkgs
filterConfiguredPackages (InstallPlan.Installed elab : pkgs) = elab : filterConfiguredPackages pkgs
filterConfiguredPackages (InstallPlan.Configured elab : pkgs) = elab : filterConfiguredPackages pkgs

getProgArgs :: [ElaboratedConfiguredPackage] -> String -> Maybe [String]
getProgArgs [] _ = Nothing
getProgArgs (elab : pkgs) name
  | pkgName (elabPkgSourceId elab) == mkPackageName name =
      removeHideAllPackages $ Map.lookup "ghc" (elabProgramArgs elab)
  | otherwise =
      getProgArgs pkgs name
  where
    removeHideAllPackages mbArgs =
      -- Filter out "-hide-all-packages", as we pass that by default
      -- to GHC invocations in order to avoid it picking up environment files.
      -- See https://github.com/haskell/cabal/issues/4010
      case filter (/= "-hide-all-packages") <$> mbArgs of
        Just args'
          | null args' ->
              Nothing
          | otherwise ->
              Just args'
        Nothing -> Nothing

---------------------------------
-- Test utils to plan and build
--

basedir :: FilePath
basedir = "tests" </> "IntegrationTests2"

dirActions :: FilePath -> TS.DirActions IO
dirActions testdir =
  defaultDirActions
    { TS.doesFileExist = \p ->
        TS.doesFileExist defaultDirActions (virtcwd </> p)
    , TS.doesDirectoryExist = \p ->
        TS.doesDirectoryExist defaultDirActions (virtcwd </> p)
    , TS.canonicalizePath = \p ->
        TS.canonicalizePath defaultDirActions (virtcwd </> p)
    , TS.getCurrentDirectory =
        TS.canonicalizePath defaultDirActions virtcwd
    }
  where
    virtcwd = basedir </> testdir

type ProjDetails =
  ( DistDirLayout
  , CabalDirLayout
  , ProjectConfigs
  , [PackageSpecifier UnresolvedSourcePackage]
  , BuildTimeSettings
  )

configureProject :: FilePath -> ProjectConfig -> IO ProjDetails
configureProject testdir cliConfig = do
  cabalDirLayout <- defaultCabalDirLayout

  projectRootDir <- canonicalizePath (basedir </> testdir)
  isexplict <- doesFileExist (projectRootDir </> defaultProjectFile)

  let projectRoot
        | isexplict = ProjectRootExplicit projectRootDir defaultProjectFile
        | otherwise = ProjectRootImplicit projectRootDir
      distDirLayout = defaultDistDirLayout projectRoot Nothing Nothing

  -- Clear state between test runs. The state remains if the previous run
  -- ended in an exception (as we leave the files to help with debugging).
  cleanProject testdir

  httpTransport <- configureTransport testVerbosity [] Nothing

  (projectConfig, localPackages) <-
    rebuildProjectConfig
      testVerbosity
      httpTransport
      distDirLayout
      cliConfig

  let buildSettings =
        resolveBuildTimeSettings
          testVerbosity
          cabalDirLayout
          projectConfig

  return
    ( distDirLayout
    , cabalDirLayout
    , projectConfig
    , localPackages
    , buildSettings
    )

type PlanDetails =
  ( ProjDetails
  , ElaboratedInstallPlan
  , ElaboratedSharedConfig
  )

planProject :: FilePath -> ProjectConfig -> IO PlanDetails
planProject testdir cliConfig = do
  projDetails@( distDirLayout
                , cabalDirLayout
                , projectConfig
                , localPackages
                , _buildSettings
                ) <-
    configureProject testdir cliConfig

  (elaboratedPlan, _, elaboratedShared, _, _) <-
    rebuildInstallPlan
      testVerbosity
      distDirLayout
      cabalDirLayout
      projectConfig
      localPackages
      mempty
      Nothing

  return
    ( projDetails
    , elaboratedPlan
    , elaboratedShared
    )

executePlan :: PlanDetails -> IO (ElaboratedInstallPlan, BuildOutcomes)
executePlan
  ( (distDirLayout, cabalDirLayout, config, _, buildSettings)
    , elaboratedPlan
    , elaboratedShared
    ) = do
    let targets :: Map.Map UnitId [ComponentTarget]
        targets =
          Map.fromList
            [ (unitid, [ComponentTarget cname WholeComponent])
            | ts <- Map.elems (availableTargets elaboratedPlan)
            , AvailableTarget
                { availableTargetStatus = TargetBuildable (unitid, cname) _
                } <-
                ts
            ]
        elaboratedPlan' =
          pruneInstallPlanToTargets
            TargetActionBuild
            targets
            elaboratedPlan

    pkgsBuildStatus <-
      rebuildTargetsDryRun
        distDirLayout
        elaboratedShared
        elaboratedPlan'

    let elaboratedPlan'' =
          improveInstallPlanWithUpToDatePackages
            pkgsBuildStatus
            elaboratedPlan'

    buildOutcomes <-
      rebuildTargets
        testVerbosity
        config
        distDirLayout
        (cabalStoreDirLayout cabalDirLayout)
        elaboratedPlan''
        elaboratedShared
        pkgsBuildStatus
        -- Avoid trying to use act-as-setup mode:
        buildSettings{buildSettingNumJobs = Serial}

    return (elaboratedPlan'', buildOutcomes)

cleanProject :: FilePath -> IO ()
cleanProject testdir = removePathForcibly distDir
  where
    projectRoot = ProjectRootImplicit (basedir </> testdir)
    distDirLayout = defaultDistDirLayout projectRoot Nothing Nothing
    distDir = distDirectory distDirLayout

testVerbosity :: Verbosity
testVerbosity = mkVerbosity defaultVerbosityHandles silent

-------------------------------------------
-- Tasty integration to adjust the config
--

withProjectConfig :: (ProjectConfig -> TestTree) -> TestTree
withProjectConfig testtree =
  askOption $ \ghcPath ->
    testtree (mkProjectConfig ghcPath)

mkProjectConfig :: GhcPath -> ProjectConfig
mkProjectConfig (GhcPath ghcPath) =
  mempty
    { projectConfigShared =
        mempty
          { projectConfigHcPath = maybeToFlag ghcPath
          }
    , projectConfigBuildOnly =
        mempty
          { projectConfigNumJobs = toFlag (Just 1)
          }
    }
  where
    maybeToFlag = maybe mempty toFlag

data GhcPath = GhcPath (Maybe FilePath)

instance IsOption GhcPath where
  defaultValue = GhcPath Nothing
  optionName = Tagged "with-ghc"
  optionHelp = Tagged "The ghc compiler to use"
  parseValue = Just . GhcPath . Just

projectConfigOptionDescriptions :: [OptionDescription]
projectConfigOptionDescriptions = [Option (Proxy :: Proxy GhcPath)]

---------------------------------------
-- HUint style utils for this context
--

expectException :: Exception e => String -> IO a -> IO e
expectException expected action = do
  res <- try action
  case res of
    Left e -> return e
    Right _ -> throwIO $ HUnitFailure Nothing $ "expected an exception " ++ expected

expectPackagePreExisting
  :: ElaboratedInstallPlan
  -> BuildOutcomes
  -> PackageId
  -> IO InstalledPackageInfo
expectPackagePreExisting plan buildOutcomes pkgid = do
  planpkg <- expectPlanPackage plan pkgid
  case (planpkg, InstallPlan.lookupBuildOutcome planpkg buildOutcomes) of
    (InstallPlan.PreExisting pkg, Nothing) ->
      return pkg
    (_, buildResult) -> unexpectedBuildResult "PreExisting" planpkg buildResult

expectPackageConfigured
  :: ElaboratedInstallPlan
  -> BuildOutcomes
  -> PackageId
  -> IO ElaboratedConfiguredPackage
expectPackageConfigured plan buildOutcomes pkgid = do
  planpkg <- expectPlanPackage plan pkgid
  case (planpkg, InstallPlan.lookupBuildOutcome planpkg buildOutcomes) of
    (InstallPlan.Configured pkg, Nothing) ->
      return pkg
    (_, buildResult) -> unexpectedBuildResult "Configured" planpkg buildResult

expectPackageInstalled
  :: ElaboratedInstallPlan
  -> BuildOutcomes
  -> PackageId
  -> IO ElaboratedConfiguredPackage
expectPackageInstalled plan buildOutcomes pkgid = do
  planpkg <- expectPlanPackage plan pkgid
  case (planpkg, InstallPlan.lookupBuildOutcome planpkg buildOutcomes) of
    (InstallPlan.Configured pkg, Just (Right _result)) ->
      -- result isn't used by any test
      return pkg
    -- package can be installed in the global .store!
    -- (when installing from tarball!)
    (InstallPlan.Installed pkg, Nothing) ->
      return pkg
    (_, buildResult) -> unexpectedBuildResult "Installed" planpkg buildResult

expectPackageFailed
  :: ElaboratedInstallPlan
  -> BuildOutcomes
  -> PackageId
  -> IO (ElaboratedConfiguredPackage, BuildFailure)
expectPackageFailed plan buildOutcomes pkgid = do
  planpkg <- expectPlanPackage plan pkgid
  case (planpkg, InstallPlan.lookupBuildOutcome planpkg buildOutcomes) of
    (InstallPlan.Configured pkg, Just (Left failure)) ->
      return (pkg, failure)
    (_, buildResult) -> unexpectedBuildResult "Failed" planpkg buildResult

unexpectedBuildResult
  :: String
  -> ElaboratedPlanPackage
  -> Maybe (Either BuildFailure BuildResult)
  -> IO a
unexpectedBuildResult expected planpkg buildResult =
  throwIO $
    HUnitFailure Nothing $
      "expected to find "
        ++ display (packageId planpkg)
        ++ " in the "
        ++ expected
        ++ " state, but it is actually in the "
        ++ actual
        ++ " state."
  where
    actual = case (buildResult, planpkg) of
      (Nothing, InstallPlan.PreExisting{}) -> "PreExisting"
      (Nothing, InstallPlan.Configured{}) -> "Configured"
      (Just (Right _), InstallPlan.Configured{}) -> "Installed"
      (Just (Left _), InstallPlan.Configured{}) -> "Failed"
      (Nothing, InstallPlan.Installed{}) -> "Installed globally"
      _ -> "Impossible! " ++ show buildResult ++ show planpkg

expectPlanPackage
  :: ElaboratedInstallPlan
  -> PackageId
  -> IO ElaboratedPlanPackage
expectPlanPackage plan pkgid =
  case [ pkg
       | pkg <- InstallPlan.toList plan
       , packageId pkg == pkgid
       ] of
    [pkg] -> return pkg
    [] ->
      throwIO $
        HUnitFailure Nothing $
          "expected to find "
            ++ display pkgid
            ++ " in the install plan but it's not there"
    _ ->
      throwIO $
        HUnitFailure Nothing $
          "expected to find only one instance of "
            ++ display pkgid
            ++ " in the install plan but there's several"

expectBuildFailed :: BuildFailure -> IO ()
expectBuildFailed (BuildFailure _ (BuildFailed _)) = return ()
expectBuildFailed (BuildFailure _ reason) =
  assertFailure $ "expected BuildFailed, got " ++ show reason

---------------------------------------
-- Other utils
--

-- | Allow altering a file during a test, but then restore it afterwards
--
-- We read into the memory, as filesystems are tricky. (especially Windows)
withFileFinallyRestore :: FilePath -> IO a -> IO a
withFileFinallyRestore file action = do
  originalContents <- BS.readFile file
  action `finally` handle onIOError (tryFewTimes $ BS.writeFile file originalContents)
  where
    onIOError :: IOException -> IO ()
    onIOError e = putStrLn $ "WARNING: Cannot restore " ++ file ++ "; " ++ show e

-- Hopefully works around some Windows file-locking things.
-- Use with care:
--
-- Try action 4 times, with small sleep in between,
-- retrying if it fails for 'IOException' reason.
--
tryFewTimes :: forall a. IO a -> IO a
tryFewTimes action = go (3 :: Int)
  where
    go :: Int -> IO a
    go !n
      | n <= 0 = action
      | otherwise = action `catch` onIOError n

    onIOError :: Int -> IOException -> IO a
    onIOError n e = do
      hPutStrLn stderr $ "Trying " ++ show n ++ " after " ++ show e
      threadDelay 10000
      go (n - 1)

-- Tests whether config options are commented or not
testConfigOptionComments :: Assertion
testConfigOptionComments = do
  let
    -- \| Find the first line containing a target setting name.
    --
    -- If `isComment` is set, only comment lines will be found.
    findLineWith :: Bool -> String -> String -> String
    findLineWith isComment target text =
      case findLinesWith isComment target text of
        [] -> text
        (l : _) -> removeColonAndAfter l

    -- \| Find lines containing a target setting name.
    findLinesWith :: Bool -> String -> String -> [String]
    findLinesWith isComment target
      | isComment = filter (isInfixOf ("-- " ++ target ++ ":")) . lines
      | otherwise = filter (isInfixOf (target ++ ":")) . lines

    -- \| Transform @-- puppy: doggy@ into @-- puppy@.
    removeColonAndAfter :: String -> String
    removeColonAndAfter = takeWhile (/= ':')

  cwd <- getCurrentDirectory
  let configFile = cwd </> basedir </> "config" </> "default-config"
  _ <- createDefaultConfigFile testVerbosity [] configFile
  defaultConfigFile <- readFile configFile

  let
    -- TODO: These assertions are fairly weak. Potential improvements:
    --
    -- - Include the section name in the assertion, so that (e.g.) a
    --   `keep-temp-files` setting in the `haddock` section won't be confused
    --   with a `keep-temp-files` setting in the `init` section.
    --
    -- - Check all matching lines to confirm that settings are not listed
    --   multiple times. For example, `cabal-file` is listed twice right now,
    --   once under the `haddock` settings!
    --
    -- - Consume the file as we go, ensuring that the settings are in a given
    --   order.
    --
    -- - Check the generated config file into Git (replacing e.g. `$HOME` with
    --   a sentinel value) so changes show up in PR diffs.
    assertHasLine' :: Bool -> String -> String -> Assertion
    assertHasLine' isComment expected settingName =
      let actual = findLineWith isComment settingName defaultConfigFile
          messagePrefix =
            "Did not find expected line for setting "
              <> show settingName
              <> " in configuration file "
              <> configFile
       in assertEqual messagePrefix expected actual

    assertHasLine :: String -> String -> Assertion
    assertHasLine = assertHasLine' False

    assertHasCommentLine :: String -> String -> Assertion
    assertHasCommentLine = assertHasLine' True

  "  url" `assertHasLine` "url"
  "  -- secure" `assertHasCommentLine` "secure"
  "  -- root-keys" `assertHasCommentLine` "root-keys"
  "  -- key-threshold" `assertHasCommentLine` "key-threshold"

  "-- ignore-expiry" `assertHasCommentLine` "ignore-expiry"
  "-- http-transport" `assertHasCommentLine` "http-transport"
  "-- store-dir" `assertHasCommentLine` "store-dir"
  "-- active-repositories" `assertHasCommentLine` "active-repositories"
  "-- local-no-index-repo" `assertHasCommentLine` "local-no-index-repo"
  "remote-repo-cache" `assertHasLine` "remote-repo-cache"
  "-- logs-dir" `assertHasCommentLine` "logs-dir"
  "-- default-user-config" `assertHasCommentLine` "default-user-config"
  "-- verbose" `assertHasCommentLine` "verbose"
  "-- compiler" `assertHasCommentLine` "compiler"
  "-- cabal-file" `assertHasCommentLine` "cabal-file"
  "-- keep-temp-files" `assertHasCommentLine` "keep-temp-files"
  "-- with-compiler" `assertHasCommentLine` "with-compiler"
  "-- with-hc-pkg" `assertHasCommentLine` "with-hc-pkg"
  "-- program-prefix" `assertHasCommentLine` "program-prefix"
  "-- program-suffix" `assertHasCommentLine` "program-suffix"
  "-- library-vanilla" `assertHasCommentLine` "library-vanilla"
  "-- library-profiling" `assertHasCommentLine` "library-profiling"
  "-- shared" `assertHasCommentLine` "shared"
  "-- static" `assertHasCommentLine` "static"
  "-- executable-dynamic" `assertHasCommentLine` "executable-dynamic"
  "-- executable-static" `assertHasCommentLine` "executable-static"
  "-- profiling" `assertHasCommentLine` "profiling"
  "-- executable-profiling" `assertHasCommentLine` "executable-profiling"
  "-- profiling-detail" `assertHasCommentLine` "profiling-detail"
  "-- library-profiling-detail" `assertHasCommentLine` "library-profiling-detail"
  "-- optimization" `assertHasCommentLine` "optimization"
  "-- debug-info" `assertHasCommentLine` "debug-info"
  "-- build-info" `assertHasCommentLine` "build-info"
  "-- library-for-ghci" `assertHasCommentLine` "library-for-ghci"
  "-- split-sections" `assertHasCommentLine` "split-sections"
  "-- split-objs" `assertHasCommentLine` "split-objs"
  "-- executable-stripping" `assertHasCommentLine` "executable-stripping"
  "-- library-stripping" `assertHasCommentLine` "library-stripping"
  "-- configure-option" `assertHasCommentLine` "configure-option"
  "-- user-install" `assertHasCommentLine` "user-install"
  "-- package-db" `assertHasCommentLine` "package-db"
  "-- flags" `assertHasCommentLine` "flags"
  "-- extra-include-dirs" `assertHasCommentLine` "extra-include-dirs"
  "-- deterministic" `assertHasCommentLine` "deterministic"
  "-- cid" `assertHasCommentLine` "cid"
  "-- extra-lib-dirs" `assertHasCommentLine` "extra-lib-dirs"
  "-- extra-lib-dirs-static" `assertHasCommentLine` "extra-lib-dirs-static"
  "-- extra-framework-dirs" `assertHasCommentLine` "extra-framework-dirs"
  "-- extra-prog-path" `assertHasLine` "extra-prog-path"
  "-- instantiate-with" `assertHasCommentLine` "instantiate-with"
  "-- tests" `assertHasCommentLine` "tests"
  "-- coverage" `assertHasCommentLine` "coverage"
  "-- library-coverage" `assertHasCommentLine` "library-coverage"
  "-- exact-configuration" `assertHasCommentLine` "exact-configuration"
  "-- benchmarks" `assertHasCommentLine` "benchmarks"
  "-- relocatable" `assertHasCommentLine` "relocatable"
  "-- response-files" `assertHasCommentLine` "response-files"
  "-- allow-depending-on-private-libs" `assertHasCommentLine` "allow-depending-on-private-libs"
  "-- cabal-lib-version" `assertHasCommentLine` "cabal-lib-version"
  "-- append" `assertHasCommentLine` "append"
  "-- backup" `assertHasCommentLine` "backup"
  "-- constraint" `assertHasCommentLine` "constraint"
  "-- preference" `assertHasCommentLine` "preference"
  "-- solver" `assertHasCommentLine` "solver"
  "-- allow-older" `assertHasCommentLine` "allow-older"
  "-- allow-newer" `assertHasCommentLine` "allow-newer"
  "-- write-ghc-environment-files" `assertHasCommentLine` "write-ghc-environment-files"
  "-- documentation" `assertHasCommentLine` "documentation"
  "-- doc-index-file" `assertHasCommentLine` "doc-index-file"
  "-- only-download" `assertHasCommentLine` "only-download"
  "-- target-package-db" `assertHasCommentLine` "target-package-db"
  "-- max-backjumps" `assertHasCommentLine` "max-backjumps"
  "-- reorder-goals" `assertHasCommentLine` "reorder-goals"
  "-- count-conflicts" `assertHasCommentLine` "count-conflicts"
  "-- fine-grained-conflicts" `assertHasCommentLine` "fine-grained-conflicts"
  "-- minimize-conflict-set" `assertHasCommentLine` "minimize-conflict-set"
  "-- independent-goals" `assertHasCommentLine` "independent-goals"
  "-- prefer-oldest" `assertHasCommentLine` "prefer-oldest"
  "-- prefer-version" `assertHasCommentLine` "prefer-version"
  "-- shadow-installed-packages" `assertHasCommentLine` "shadow-installed-packages"
  "-- strong-flags" `assertHasCommentLine` "strong-flags"
  "-- allow-boot-library-installs" `assertHasCommentLine` "allow-boot-library-installs"
  "-- reject-unconstrained-dependencies" `assertHasCommentLine` "reject-unconstrained-dependencies"
  "-- reinstall" `assertHasCommentLine` "reinstall"
  "-- avoid-reinstalls" `assertHasCommentLine` "avoid-reinstalls"
  "-- force-reinstalls" `assertHasCommentLine` "force-reinstalls"
  "-- upgrade-dependencies" `assertHasCommentLine` "upgrade-dependencies"
  "-- index-state" `assertHasCommentLine` "index-state"
  "-- root-cmd" `assertHasCommentLine` "root-cmd"
  "-- symlink-bindir" `assertHasCommentLine` "symlink-bindir"
  "build-summary" `assertHasLine` "build-summary"
  "-- build-log" `assertHasCommentLine` "build-log"
  "remote-build-reporting" `assertHasLine` "remote-build-reporting"
  "-- report-planning-failure" `assertHasCommentLine` "report-planning-failure"
  "-- per-component" `assertHasCommentLine` "per-component"
  "-- run-tests" `assertHasCommentLine` "run-tests"
  "jobs" `assertHasLine` "jobs"
  "-- keep-going" `assertHasCommentLine` "keep-going"
  "-- offline" `assertHasCommentLine` "offline"
  "-- lib" `assertHasCommentLine` "lib"
  "-- package-env" `assertHasCommentLine` "package-env"
  "-- overwrite-policy" `assertHasCommentLine` "overwrite-policy"
  "-- install-method" `assertHasCommentLine` "install-method"
  "installdir" `assertHasLine` "installdir"
  "-- token" `assertHasCommentLine` "token"
  "-- token-command" `assertHasCommentLine` "token-command"
  "-- username" `assertHasCommentLine` "username"
  "-- password" `assertHasCommentLine` "password"
  "-- password-command" `assertHasCommentLine` "password-command"

  "  -- hoogle" `assertHasCommentLine` "hoogle"
  "  -- html" `assertHasCommentLine` "html"
  "  -- html-location" `assertHasCommentLine` "html-location"
  "  -- executables" `assertHasCommentLine` "executables"
  "  -- foreign-libraries" `assertHasCommentLine` "foreign-libraries"
  "  -- all" `assertHasCommentLine` "all"
  "  -- internal" `assertHasCommentLine` "internal"
  "  -- css" `assertHasCommentLine` "css"
  "  -- hyperlink-source" `assertHasCommentLine` "hyperlink-source"
  "  -- quickjump" `assertHasCommentLine` "quickjump"
  "  -- hscolour-css" `assertHasCommentLine` "hscolour-css"
  "  -- contents-location" `assertHasCommentLine` "contents-location"
  "  -- index-location" `assertHasCommentLine` "index-location"
  "  -- base-url" `assertHasCommentLine` "base-url"
  "  -- resources-dir" `assertHasCommentLine` "resources-dir"
  "  -- output-dir" `assertHasCommentLine` "output-dir"
  "  -- use-unicode" `assertHasCommentLine` "use-unicode"

  "  -- interactive" `assertHasCommentLine` "interactive"
  "  -- quiet" `assertHasCommentLine` "quiet"
  "  -- no-comments" `assertHasCommentLine` "no-comments"
  "  -- minimal" `assertHasCommentLine` "minimal"
  "  -- cabal-version" `assertHasCommentLine` "cabal-version"
  "  -- license" `assertHasCommentLine` "license"
  "  -- extra-doc-file" `assertHasCommentLine` "extra-doc-file"
  "  -- test-dir" `assertHasCommentLine` "test-dir"
  "  -- simple" `assertHasCommentLine` "simple"
  "  -- language" `assertHasCommentLine` "language"
  "  -- application-dir" `assertHasCommentLine` "application-dir"
  "  -- source-dir" `assertHasCommentLine` "source-dir"

  "  -- prefix" `assertHasCommentLine` "prefix"
  "  -- bindir" `assertHasCommentLine` "bindir"
  "  -- libdir" `assertHasCommentLine` "libdir"
  "  -- libsubdir" `assertHasCommentLine` "libsubdir"
  "  -- dynlibdir" `assertHasCommentLine` "dynlibdir"
  "  -- libexecdir" `assertHasCommentLine` "libexecdir"
  "  -- libexecsubdir" `assertHasCommentLine` "libexecsubdir"
  "  -- datadir" `assertHasCommentLine` "datadir"
  "  -- datasubdir" `assertHasCommentLine` "datasubdir"
  "  -- docdir" `assertHasCommentLine` "docdir"
  "  -- htmldir" `assertHasCommentLine` "htmldir"
  "  -- haddockdir" `assertHasCommentLine` "haddockdir"
  "  -- sysconfdir" `assertHasCommentLine` "sysconfdir"

  "  -- alex-location" `assertHasCommentLine` "alex-location"
  "  -- ar-location" `assertHasCommentLine` "ar-location"
  "  -- c2hs-location" `assertHasCommentLine` "c2hs-location"
  "  -- cpphs-location" `assertHasCommentLine` "cpphs-location"
  "  -- doctest-location" `assertHasCommentLine` "doctest-location"
  "  -- gcc-location" `assertHasCommentLine` "gcc-location"
  "  -- ghc-location" `assertHasCommentLine` "ghc-location"
  "  -- ghc-pkg-location" `assertHasCommentLine` "ghc-pkg-location"
  "  -- haddock-location" `assertHasCommentLine` "haddock-location"
  "  -- happy-location" `assertHasCommentLine` "happy-location"
  "  -- hpc-location" `assertHasCommentLine` "hpc-location"
  "  -- hscolour-location" `assertHasCommentLine` "hscolour-location"
  "  -- jhc-location" `assertHasCommentLine` "jhc-location"
  "  -- ld-location" `assertHasCommentLine` "ld-location"
  "  -- pkg-config-location" `assertHasCommentLine` "pkg-config-location"
  "  -- runghc-location" `assertHasCommentLine` "runghc-location"
  "  -- strip-location" `assertHasCommentLine` "strip-location"
  "  -- tar-location" `assertHasCommentLine` "tar-location"

  "  -- alex-options" `assertHasCommentLine` "alex-options"
  "  -- ar-options" `assertHasCommentLine` "ar-options"
  "  -- c2hs-options" `assertHasCommentLine` "c2hs-options"
  "  -- cpphs-options" `assertHasCommentLine` "cpphs-options"
  "  -- doctest-options" `assertHasCommentLine` "doctest-options"
  "  -- gcc-options" `assertHasCommentLine` "gcc-options"
  "  -- ghc-options" `assertHasCommentLine` "ghc-options"
  "  -- ghc-pkg-options" `assertHasCommentLine` "ghc-pkg-options"
  "  -- haddock-options" `assertHasCommentLine` "haddock-options"
  "  -- happy-options" `assertHasCommentLine` "happy-options"
  "  -- hpc-options" `assertHasCommentLine` "hpc-options"
  "  -- hsc2hs-options" `assertHasCommentLine` "hsc2hs-options"
  "  -- hscolour-options" `assertHasCommentLine` "hscolour-options"
  "  -- jhc-options" `assertHasCommentLine` "jhc-options"
  "  -- ld-options" `assertHasCommentLine` "ld-options"
  "  -- pkg-config-options" `assertHasCommentLine` "pkg-config-options"
  "  -- runghc-options" `assertHasCommentLine` "runghc-options"
  "  -- strip-options" `assertHasCommentLine` "strip-options"
  "  -- tar-options" `assertHasCommentLine` "tar-options"

testIgnoreProjectFlag :: Assertion
testIgnoreProjectFlag = do
  -- Coverage flag should be false globally by default.
  -- This should be covered by the vanilla config file created in `main`.
  (_, _, prjConfigGlobal, _, _) <- configureProject testdir ignoreSetConfig
  let globalCoverageFlag = resolvePackageOption prjConfigGlobal AnyLocalPackage packageConfigCoverage
  False @=? Flag.fromFlagOrDefault False globalCoverageFlag
  -- It is set to true in the cabal.project file
  (_, _, prjConfigLocal, _, _) <- configureProject testdir emptyConfig
  let localCoverageFlag = resolvePackageOption prjConfigLocal AnyLocalPackage packageConfigCoverage
  True @=? Flag.fromFlagOrDefault False localCoverageFlag
  where
    testdir = "build/ignore-project"
    emptyConfig = mempty
    ignoreSetConfig :: ProjectConfig
    ignoreSetConfig = mempty{projectConfigShared = mempty{projectConfigIgnoreProject = Flag True}}

cleanHaddockProject :: FilePath -> IO ()
cleanHaddockProject testdir = do
  cleanProject testdir
  let haddocksdir = basedir </> testdir </> "haddocks"
  removePathForcibly haddocksdir
  let storedir = basedir </> testdir </> "store"
  removePathForcibly storedir

testHaddockProjectDependencies :: ProjectConfig -> Assertion
testHaddockProjectDependencies config = do
  (_, _, sharedConfig) <- planProject testdir config
  -- `haddock-project` is only supported by `haddock-2.26.1` and above which is
  -- shipped with `ghc-9.4`
  -- And doesn't work with older ghc on Windows for some reason (file in the
  -- wrong place, perhaps?).
  let safeMinor = if buildOS == Windows then 10 else 4
  when (compilerVersion (pkgConfigCompiler sharedConfig) > mkVersion [9, safeMinor]) $ do
    let dir = basedir </> testdir
    cleanHaddockProject testdir
    withCurrentDirectory dir $ do
      CmdHaddockProject.haddockProjectAction
        defaultHaddockProjectFlags
          { haddockProjectCommonFlags =
              defaultCommonSetupFlags
                { setupVerbosity = Flag $ verbosityFlags testVerbosity
                }
          }
        ["all"]
        defaultGlobalFlags{globalStoreDir = Flag "store"}

      let haddock = "haddocks" </> "time" </> "time.haddock"
      hasHaddock <- doesFileExist haddock
      unless hasHaddock $ assertFailure ("File `" ++ haddock ++ "` does not exist.")
    cleanHaddockProject testdir
  where
    testdir = "haddock-project/dependencies"

-- | Without documentation enabled, haddock-project runs Haddock on a package
-- once, for its output directory, creates no haddocks in the build directory,
-- and leaves the build up to date.
testHaddockProjectDocumentsOnce :: ProjectConfig -> Assertion
testHaddockProjectDocumentsOnce config = withDocumentationProject "documentation-cache/library" config $ \buildDir -> do
  (output, ()) <-
    hCapture [stdout, stderr] $
      CmdHaddockProject.haddockProjectAction
        defaultHaddockProjectFlags{haddockProjectCommonFlags = documentationCommonFlags}
        ["all"]
        defaultGlobalFlags{globalStoreDir = Flag "store"}
  let runs = filter ("Running Haddock on library for p-0.1" `isInfixOf`) (lines output)
  assertEqual output 1 (length runs)
  doesDirectoryExist (buildDir </> "doc") >>= assertEqual "documentation in the build directory" False
  build <- buildAllPackages
  assertBool build ("Up to date" `isInfixOf` build)

-- | Run a test on a documentation build cache test project, from its
-- directory, unless the compiler predates the documentation artifacts these
-- tests rely on. The test receives the build directory of the main library of
-- package @p@. Afterwards the project's build products, documentation and local
-- configuration are removed, and the module @P@ of @p@ is restored.
withDocumentationProject :: FilePath -> ProjectConfig -> (FilePath -> IO ()) -> Assertion
withDocumentationProject testdir config test = do
  let dir = basedir </> testdir
      source = dir </> "p" </> "P.hs"
      clean = cleanHaddockProject testdir >> removeFileForcibly (dir </> "cabal.project.local")
  originalSource <- BS.readFile source
  clean
  flip finally (BS.writeFile source originalSource >> clean) $ do
    ((layout, _, _, _, _), plan, shared) <- planProject testdir config
    let safeMinor = if buildOS == Windows then 10 else 4
    when (compilerVersion (pkgConfigCompiler shared) > mkVersion [9, safeMinor]) $ do
      pkg <- case filter (\p -> packageName p == mkPackageName "p" && elabComponentName p == Just (CLibName LMainLibName)) (filterConfiguredPackages (InstallPlan.toList plan)) of
        [p] -> return p
        _ -> fail "Expected one library p"
      withCurrentDirectory dir $ test (distBuildDirectory layout (elabDistDirParams shared pkg))

-- | Replace the local configuration of the project in the current directory.
writeLocalConfig :: [String] -> IO ()
writeLocalConfig = writeFile "cabal.project.local" . unlines

-- | Common flags of the commands run by documentation build cache tests, which
-- report the build plans and the compiled modules.
documentationCommonFlags :: CommonSetupFlags
documentationCommonFlags = defaultCommonSetupFlags{setupVerbosity = Flag normal}

-- | Build all packages of the project in the current directory, returning the
-- output.
buildAllPackages :: IO String
buildAllPackages =
  fst
    <$> hCapture
      [stdout, stderr]
      ( CmdBuild.buildAction
          (NixStyleOptions.updNixStyleCommonSetupFlags (const documentationCommonFlags) (commandDefaultFlags CmdBuild.buildCommand))
          ["all"]
          defaultGlobalFlags{globalStoreDir = Flag "store"}
      )

-- | Run the repl on a target of the project in the current directory, with the
-- GHC arguments it would start GHCi with written to a directory instead, and
-- return the arguments of the target's unit.
replArguments :: String -> IO [String]
replArguments target = do
  dir <- makeAbsolute ("dist-newstyle" </> "repl-arguments")
  removePathForcibly dir
  createDirectoryIfMissing True dir
  writeFlags <- case commandParseArgs CmdRepl.replCommand False ["--repl-multi-file=" ++ dir] of
    CommandReadyToGo (setFlags, []) -> return setFlags
    _ -> assertFailure "Could not parse --repl-multi-file"
  _ <-
    hCapture
      [stdout, stderr]
      ( CmdRepl.replAction
          (writeFlags (NixStyleOptions.updNixStyleCommonSetupFlags (const documentationCommonFlags) (commandDefaultFlags CmdRepl.replCommand)))
          [target]
          defaultGlobalFlags{globalStoreDir = Flag "store"}
      )
  units <- filter (/= "paths") <$> listDirectory dir
  case units of
    [unit] -> unescapeArgs <$> readFile' (dir </> unit)
    _ -> assertFailure ("Expected the arguments of one unit, found " ++ show units)

-- | Documentation gives the repl @-haddock@, so that @:doc@ finds the
-- documentation of the project's own definitions, without reconfiguring. It
-- does not give it @-fwrite-ide-info@, which would make GHCi write over the
-- HIE files of the build.
testDocumentationReplFlags :: ProjectConfig -> Assertion
testDocumentationReplFlags config = withDocumentationProject testdir config $ \buildDir -> do
  let setupConfig = buildDir </> "setup-config"
      settings documentation =
        writeLocalConfig
          [ "documentation: " ++ show documentation
          , "haddock-hyperlink-source: True"
          ]
  settings False
  disabled <- replArguments "lib:p"
  assertBool ("-haddock without documentation: " ++ unwords disabled) ("-haddock" `notElem` disabled)
  initialConfig <- BS.readFile setupConfig
  settings True
  enabled <- replArguments "lib:p"
  assertBool ("no -haddock with documentation: " ++ unwords enabled) ("-haddock" `elem` enabled)
  assertBool ("-fwrite-ide-info in the repl: " ++ unwords enabled) ("-fwrite-ide-info" `notElem` enabled)
  BS.readFile setupConfig >>= assertEqual "setup-config after enabling documentation" initialConfig
  where
    testdir = "documentation-cache/library"

-- | A repl that does not write over the compilation artifacts of a build,
-- here one that only writes the GHC arguments, keeps its build cache.
testReplBuildCache :: ProjectConfig -> Assertion
testReplBuildCache config = withDocumentationProject "documentation-cache/library" config $ \buildDir -> do
  let buildCache = buildDir </> "cache" </> "build"
  _ <- buildAllPackages
  doesFileExist buildCache >>= assertBool "build cache after a build"
  _ <- replArguments "lib:p"
  doesFileExist buildCache >>= assertBool "build cache after a repl"

-- | A repl session that only interprets the code keeps the build caches of the
-- units it loads, while one with @-fobject-code@, which writes over their
-- compilation artifacts, removes them, with one unit and with several.
testReplSessionBuildCache :: ProjectConfig -> Assertion
testReplSessionBuildCache config = withDocumentationProject "documentation-cache/library" config $ \buildDir -> do
  -- The build directory of the library of q is next to that of p.
  let buildCache dir = dir </> "cache" </> "build"
      pCache = buildCache buildDir
      qCache = buildCache (takeDirectory buildDir </> "q-0.1")
      sessions =
        [ ("single unit", [], ["lib:p"], [pCache])
        , ("multiple units", ["--enable-multi-repl"], ["lib:p", "lib:q"], [pCache, qCache])
        ]
  for_ sessions $ \(name, args, targets, caches) -> do
    let assertCaches expected what =
          for_ caches $ \cache ->
            doesFileExist cache >>= assertEqual (name ++ ": " ++ cache ++ " " ++ what) expected
    _ <- buildAllPackages
    assertCaches True "after a build"
    replSession args targets
    assertCaches True "after an interpreted repl session"
    _ <- buildAllPackages
    assertCaches True "after a build"
    -- A GHCi that is not dynamically linked, as on Windows, finds the object
    -- files of the build up to date, so force it to compile them again.
    replSession (args ++ ["--repl-options=-fobject-code", "--repl-options=-fforce-recomp"]) targets
    assertCaches False "after a repl session with -fobject-code"

-- | Run a repl session on targets of the project in the current directory,
-- with the given arguments. GHCi reads an empty input, so it loads the
-- targets and quits.
replSession :: [String] -> [String] -> IO ()
replSession args targets = do
  setFlags <- case commandParseArgs CmdRepl.replCommand False args of
    CommandReadyToGo (setFlags, []) -> return setFlags
    _ -> assertFailure ("Could not parse " ++ unwords args)
  void . withEmptyStdin . hCapture [stdout, stderr] $
    CmdRepl.replAction
      (setFlags (NixStyleOptions.updNixStyleCommonSetupFlags (const documentationCommonFlags) (commandDefaultFlags CmdRepl.replCommand)))
      targets
      defaultGlobalFlags{globalStoreDir = Flag "store"}

-- | Run an action with the standard input, which child processes such as GHCi
-- inherit, read from an empty file in the build directory of the project in
-- the current directory. Windows has no null device that 'withFile' can open.
withEmptyStdin :: IO a -> IO a
withEmptyStdin action = do
  let input = "dist-newstyle" </> "empty-input"
  createDirectoryIfMissing True (takeDirectory input)
  writeFile input ""
  bracket (hDuplicate stdin) (\saved -> hDuplicateTo saved stdin >> hClose saved) $ \_ ->
    withFile input ReadMode $ \h -> hDuplicateTo h stdin >> action

-- | Documentation adds flags to the compiler invocations, not to the package
-- configuration: enabling it compiles again, but does not reconfigure. The
-- same flag given explicitly is a configuration change.
testDocumentationFlags :: ProjectConfig -> Assertion
testDocumentationFlags config = withDocumentationProject testdir config $ \buildDir -> do
  let setupConfig = buildDir </> "setup-config"
      settings documentation args =
        writeLocalConfig
          [ "documentation: " ++ show documentation
          , "haddock-hyperlink-source: False"
          , "package *"
          , "  ghc-options: " ++ unwords args
          ]
  settings False []
  _ <- buildAllPackages
  initialConfig <- BS.readFile setupConfig
  settings True []
  enabled <- buildAllPackages
  assertBool enabled ("documentation artifacts required" `isInfixOf` enabled)
  BS.readFile setupConfig >>= assertEqual "setup-config after enabling documentation" initialConfig
  -- A build that needs fewer flags reuses the artifacts of the last one.
  settings False []
  disabled <- buildAllPackages
  assertBool disabled ("Up to date" `isInfixOf` disabled)
  settings False ["-haddock"]
  _ <- buildAllPackages
  explicitConfig <- BS.readFile setupConfig
  assertBool "explicit -haddock must reconfigure" (explicitConfig /= initialConfig)
  where
    testdir = "documentation-cache/library"

-- | With documentation, hyperlinked source is enabled by default, and the
-- compilation writes the HIE files Haddock needs, without reconfiguring.
-- The same flag given explicitly is a configuration change.
testHyperlinkedSourceArtifacts :: ProjectConfig -> Assertion
testHyperlinkedSourceArtifacts config = withDocumentationProject testdir config $ \buildDir -> do
  let setupConfig = buildDir </> "setup-config"
      hie = buildDir </> "build" </> "extra-compilation-artifacts" </> "hie" </> "P.hie"
      settings documentation args =
        writeLocalConfig
          [ "documentation: " ++ show documentation
          , "package *"
          , "  ghc-options: " ++ unwords args
          ]
      assertHie expected = doesFileExist hie >>= assertEqual "HIE artifact" expected
  settings False []
  _ <- buildAllPackages
  initialConfig <- BS.readFile setupConfig
  assertHie False
  settings True []
  _ <- buildAllPackages
  assertHie True
  BS.readFile setupConfig >>= assertEqual "setup-config after enabling documentation" initialConfig
  -- Compiling without documentation drops the recorded artifacts, so enabling
  -- documentation again compiles to produce them.
  removeFile hie
  settings False []
  BS.appendFile ("p" </> "P.hs") "\n-- edited\n"
  _ <- buildAllPackages
  assertHie False
  settings True []
  _ <- buildAllPackages
  assertHie True
  settings False ["-fwrite-ide-info"]
  removeFile hie
  _ <- buildAllPackages
  assertHie True
  explicitConfig <- BS.readFile setupConfig
  assertBool "explicit -fwrite-ide-info must reconfigure" (explicitConfig /= initialConfig)
  where
    testdir = "documentation-cache/library"

-- | Haddock output settings rerun Haddock without reconfiguring or compiling,
-- and settings that produce the same output do not rerun it. A sublibrary
-- that a normal build does not document is not rescheduled either.
testHaddockOutputSettings :: ProjectConfig -> Assertion
testHaddockOutputSettings config = withDocumentationProject testdir config $ \buildDir -> do
  let setupConfig = buildDir </> "setup-config"
  writeLocalConfig ["documentation: True"]
  _ <- buildAllPackages
  initialConfig <- BS.readFile setupConfig
  writeLocalConfig ["documentation: True", "haddock-quickjump: True"]
  changed <- buildAllPackages
  assertBool changed ("Running Haddock on library for p-0.1" `isInfixOf` changed)
  assertBool changed (not ("Compiling " `isInfixOf` changed))
  BS.readFile setupConfig >>= assertEqual "setup-config after changing Haddock output" initialConfig
  -- HTML is the default output, so requesting it changes nothing.
  writeLocalConfig ["documentation: True", "haddock-quickjump: True", "haddock-html: True"]
  same <- buildAllPackages
  assertBool same ("Up to date" `isInfixOf` same)
  where
    testdir = "documentation-cache/library"

-- | Run cabal haddock on all packages of the project in the current
-- directory, returning the output.
documentAllPackages :: IO String
documentAllPackages = documentPackages ["all"]

-- | Document the given targets of the project in the current directory,
-- returning the output.
documentPackages :: [String] -> IO String
documentPackages targets =
  fst
    <$> hCapture
      [stdout, stderr]
      ( CmdHaddock.haddockAction
          (NixStyleOptions.updNixStyleCommonSetupFlags (const documentationCommonFlags) (commandDefaultFlags CmdHaddock.haddockCommand))
          targets
          defaultGlobalFlags{globalStoreDir = Flag "store"}
      )

-- | A build after cabal haddock is up to date.
assertBuildUpToDateAfterHaddock :: Assertion
assertBuildUpToDateAfterHaddock = do
  writeLocalConfig ["documentation: True"]
  _ <- buildAllPackages
  _ <- documentAllPackages
  output <- buildAllPackages
  assertBool output ("Up to date" `isInfixOf` output)

-- | cabal haddock compiles the libraries that other targets need, but does
-- not complete a build: a later build is up to date. The compilation still
-- replaces the build cache, so reverting a change that cabal haddock
-- compiled compiles the library again.
testHaddockBuildCache :: ProjectConfig -> Assertion
testHaddockBuildCache config = withDocumentationProject "documentation-cache/library" config $ \_ -> do
  assertBuildUpToDateAfterHaddock
  -- cabal haddock compiles p for q.
  original <- BS.readFile ("p" </> "P.hs")
  BS.writeFile ("p" </> "P.hs") (original <> "\n-- edited\n")
  _ <- documentAllPackages
  BS.writeFile ("p" </> "P.hs") original
  reverted <- buildAllPackages
  assertBool reverted ("Compiling P" `isInfixOf` reverted)

-- | A build after cabal haddock is up to date when q depends on a sublibrary
-- of p, which cabal haddock compiles for q but does not document.
testHaddockSublibraryBuildCache :: ProjectConfig -> Assertion
testHaddockSublibraryBuildCache config =
  withDocumentationProject "documentation-cache/sublibrary" config (const assertBuildUpToDateAfterHaddock)

-- | A build after cabal haddock is up to date, also for a chain of
-- dependencies within the project: q depends on p:dependency, which
-- depends on p.
testHaddockDependencyChainBuildCache :: ProjectConfig -> Assertion
testHaddockDependencyChainBuildCache config =
  withDocumentationProject "documentation-cache/chain" config (const assertBuildUpToDateAfterHaddock)

-- | Haddock must use the compilation artifacts of an executable from the
-- directory GHC compiled it in, which is a subdirectory of its build
-- directory, rather than write HIE files into the build directory itself.
testHaddockExecutableArtifacts :: ProjectConfig -> Assertion
testHaddockExecutableArtifacts config = withDocumentationProject "documentation-cache/executable" config $ \buildDir -> do
  let exeDir = buildDir </> "x" </> "e" </> "build" </> "e"
  writeLocalConfig ["documentation: True", "package p", "  haddock-executables: True"]
  _ <- buildAllPackages
  _ <- documentAllPackages
  doesFileExist (exeDir </> "e-tmp" </> "extra-compilation-artifacts" </> "hie" </> "Main.hie")
    >>= assertBool "HIE file of the executable"
  doesDirectoryExist (exeDir </> "extra-compilation-artifacts")
    >>= assertEqual "artifacts outside the executable's compilation directory" False

-- | Assert that an HTML page links to each of the given files.
assertLinksTo :: FilePath -> [FilePath] -> Assertion
assertLinksTo page targets = do
  html <- backslashToSlash <$> readFile' page
  for_ targets $ \target ->
    assertBool (page ++ " must link to " ++ target) (backslashToSlash target `isInfixOf` html)
  where
    -- Links may be joined with the native path separator.
    backslashToSlash = map (\c -> if c == '\\' then '/' else c)

-- | Packages documented into the same output directory link to their
-- documentation there, including that of a sublibrary, with relative links.
testHaddockOutputDirLinks :: ProjectConfig -> Assertion
testHaddockOutputDirLinks config = withDocumentationProject "haddock-output-dir" config $ \_ -> do
  writeLocalConfig ["haddock-output-dir: haddocks"]
  _ <- documentAllPackages
  assertLinksTo
    ("haddocks" </> "q" </> "Q.html")
    ["../p/P.html#t:Value", "../p/helper/Helper.html#t:Helper"]
  assertLinksTo
    ("haddocks" </> "p" </> "helper" </> "Helper.html")
    ["../../p/P.html#t:Value"]

-- | Documentation in the output directory that was generated for another unit,
-- e.g. an earlier version of a dependency, is not linked to.
testHaddockOutputDirOtherUnit :: ProjectConfig -> Assertion
testHaddockOutputDirOtherUnit config = withDocumentationProject "haddock-output-dir" config $ \_ -> do
  let unitIdFile = "haddocks" </> "p" </> "p.haddock.unit-id"
  writeLocalConfig ["haddock-output-dir: haddocks"]
  _ <- documentAllPackages
  doesFileExist unitIdFile >>= assertBool "unit of the documentation of p"
  -- The first run for q alone documents p again, for its own targets.
  _ <- documentPackages ["q"]
  writeFile unitIdFile "p-0.0-other"
  output <- documentPackages ["q"]
  assertBool output ("Running Haddock on library for q-0.1" `isInfixOf` output)
  assertBool output (not ("Running Haddock on library for p-0.1" `isInfixOf` output))
  html <- readFile' ("haddocks" </> "q" </> "Q.html")
  assertBool "Q.html links to documentation of another unit" (not ("href=\"../p/P.html" `isInfixOf` html))
  assertLinksTo ("haddocks" </> "q" </> "Q.html") ["../p/helper/Helper.html#t:Helper"]

-- | Repeating haddock-project has no build work, and leaves a normal build up
-- to date. Its build phase prints a plan only when it has work to do, so each
-- run prints just the Haddock plan.
testHaddockProjectBuildCache :: ProjectConfig -> Assertion
testHaddockProjectBuildCache config = withDocumentationProject "documentation-cache/chain" config $ \_ -> do
  writeLocalConfig ["documentation: True"]
  _ <- buildAllPackages
  replicateM_ 2 $ do
    (output, ()) <-
      hCapture [stdout, stderr] $
        CmdHaddockProject.haddockProjectAction
          defaultHaddockProjectFlags{haddockProjectCommonFlags = documentationCommonFlags}
          ["all"]
          defaultGlobalFlags{globalStoreDir = Flag "store"}
    let plans = filter ("In order, the following will be built" `isInfixOf`) (lines output)
    assertEqual output 1 (length plans)
  replicateM_ 2 $ do
    output <- buildAllPackages
    assertBool output ("Up to date" `isInfixOf` output)

-- | haddock-project creates the haddocks of local packages directly in its
-- output directory, where their hyperlinked sources link to each other with
-- relative links and no page links to local files. The haddocks of the build
-- are left as they are, and the build up to date.
testHaddockProjectOutputDir :: ProjectConfig -> Assertion
testHaddockProjectOutputDir config = withDocumentationProject "haddock-output-dir" config $ \buildDir -> do
  writeLocalConfig ["documentation: True"]
  _ <- buildAllPackages
  let buildDocs = buildDir </> "doc" </> "html" </> "p" </> "P.html"
  original <- BS.readFile buildDocs
  (haddockOutput, ()) <-
    hCapture [stdout, stderr] $
      CmdHaddockProject.haddockProjectAction
        defaultHaddockProjectFlags{haddockProjectCommonFlags = documentationCommonFlags}
        ["all"]
        defaultGlobalFlags{globalStoreDir = Flag "store"}
  BS.readFile buildDocs >>= assertEqual (haddockOutput ++ "\ndocumentation of the build") original
  assertLinksTo
    ("haddocks" </> "q" </> "src" </> "Q.html")
    ["../../p/src/P.html", "../../p/helper/src/Helper.html"]
  assertLinksTo
    ("haddocks" </> "p" </> "helper" </> "src" </> "Helper.html")
    ["../../../p/src/P.html"]
  -- No page links to local files outside the output directory.
  for_ ["haddocks" </> "q" </> "Q.html", "haddocks" </> "q" </> "src" </> "Q.html"] $ \page -> do
    html <- readFile' page
    assertBool (page ++ " must not link to local files") (not ("href=\"file://" `isInfixOf` html))
  output <- buildAllPackages
  assertBool output ("Up to date" `isInfixOf` output)

-- | Check the generated index, including a sublibrary, with an arbitrary custom
-- build directory and no pre-existing documentation in the default directory.
-- A repeated invocation must also reuse the sublibrary's compilation artifacts.
propHaddockProjectBuildDir :: ProjectConfig -> QC.Positive Int -> QC.Property
propHaddockProjectBuildDir config (QC.Positive suffix) = QC.ioProperty $ do
  (_, _, sharedConfig) <- planProject testdir config
  let safeMinor = if buildOS == Windows then 10 else 4
  if compilerVersion (pkgConfigCompiler sharedConfig) <= mkVersion [9, safeMinor]
    then cleanProject testdir >> return (QC.property True)
    else do
      let dir = basedir </> testdir
          buildDir = "dist-custom-" ++ show suffix
          clean = cleanHaddockProject testdir >> removePathForcibly (dir </> buildDir)
          run =
            CmdHaddockProject.haddockProjectAction
              defaultHaddockProjectFlags
                { haddockProjectCommonFlags =
                    defaultCommonSetupFlags
                      { setupVerbosity = Flag $ verbosityFlags testVerbosity
                      , setupDistPref = Flag $ unsafeMakeSymbolicPath buildDir
                      }
                }
              ["all"]
              defaultGlobalFlags{globalStoreDir = Flag "store"}
      clean
      flip finally clean $ withCurrentDirectory dir $ do
        run
        index <- BS.readFile ("haddocks" </> "index.html")
        mainInterface <- doesFileExist ("haddocks" </> "index-probe" </> "index-probe.haddock")
        subInterface <- doesFileExist ("haddocks" </> "index-probe" </> "helper" </> "helper.haddock")
        defaultDir <- doesDirectoryExist "dist-newstyle"
        -- Compilation artifact reuse requires Haddock >= 2.28 (GHC >= 9.6).
        (repeatedOutput, ()) <-
          if compilerVersion (pkgConfigCompiler sharedConfig) >= mkVersion [9, 6]
            then hCapture [stdout, stderr] run
            else return ("", ())
        return $
          QC.counterexample repeatedOutput $
            (mainInterface, subInterface, "MainModule.html" `BS.isInfixOf` index, "HelperModule.html" `BS.isInfixOf` index, defaultDir, "Compiling " `isInfixOf` repeatedOutput)
              QC.=== (True, True, True, True, False, False)
  where
    testdir = "haddock-project/custom-builddir"

-- | Independently generated documentation options for a dependency.
data DependencyHaddockSettings = DependencyHaddockSettings
  { dependencyDocumentation :: Bool
  , dependencyHoogle :: Bool
  , dependencyHtml :: Bool
  , dependencyLinkedSource :: Bool
  , dependencyQuickJump :: Bool
  }
  deriving (Show)

instance QC.Arbitrary DependencyHaddockSettings where
  arbitrary =
    DependencyHaddockSettings <$> QC.arbitrary <*> QC.arbitrary <*> QC.arbitrary <*> QC.arbitrary <*> QC.arbitrary
  shrink (DependencyHaddockSettings documentation hoogle html linkedSource quickJump) =
    [ DependencyHaddockSettings documentation' hoogle' html' linkedSource' quickJump'
    | (documentation', hoogle', html', linkedSource', quickJump') <-
        QC.shrink (documentation, hoogle, html, linkedSource, quickJump)
    ]

-- | A normal build and haddock-project must use the same dependency instances,
-- including when dependencies have documentation disabled or different formats.
propHaddockProjectDependencyCache :: ProjectConfig -> DependencyHaddockSettings -> QC.Property
propHaddockProjectDependencyCache config settings@(DependencyHaddockSettings documentation hoogle html linkedSource quickJump) =
  QC.label (if documentation then "dependency docs enabled" else "dependency docs disabled") $ QC.ioProperty $ do
    let dir = basedir </> testdir
        localConfig = dir </> "cabal.project.local"
        clean = cleanHaddockProject testdir >> removeFileForcibly localConfig
    clean
    flip finally clean $ do
      writeFile localConfig $
        unlines
          [ "documentation: True"
          , "haddock-hyperlink-source: True"
          , "package *"
          , "  documentation: " ++ show documentation
          , "  haddock-hoogle: " ++ show hoogle
          , "  haddock-html: " ++ show html
          , "  haddock-hyperlink-source: " ++ show linkedSource
          , "  haddock-quickjump: " ++ show quickJump
          ]
      ((layout, _, _, _, _), plan, shared) <- planProject testdir config
      let safeMinor = if buildOS == Windows then 10 else 4
      if compilerVersion (pkgConfigCompiler shared) <= mkVersion [9, safeMinor]
        then return (QC.property True)
        else do
          pkg <- case filter ((== mkPackageName "q") . packageName) (filterConfiguredPackages (InstallPlan.toList plan)) of
            [q] -> return q
            _ -> fail "Expected one local package q"
          let setupConfig = distBuildDirectory layout (elabDistDirParams shared pkg) </> "setup-config"
              commonFlags = defaultCommonSetupFlags{setupVerbosity = Flag $ verbosityFlags testVerbosity}
              globals = defaultGlobalFlags{globalStoreDir = Flag "store"}
              buildFlags =
                NixStyleOptions.updNixStyleCommonSetupFlags (const commonFlags) (commandDefaultFlags CmdBuild.buildCommand)
              flags =
                defaultHaddockProjectFlags
                  { haddockProjectCommonFlags = commonFlags
                  , haddockProjectHoogle = Flag (not hoogle)
                  }
              run = CmdHaddockProject.haddockProjectAction flags ["all"] globals
              dependencyInstances =
                sort . filter ((== "p-0.1-") . take 6)
                  <$> listDirectory (storeDirectory (defaultStoreDirLayout "store") (pkgConfigCompiler shared))
          withCurrentDirectory dir $ do
            CmdBuild.buildAction buildFlags ["all"] globals
            initialInstances <- dependencyInstances
            initialConfigTime <- getModificationTime setupConfig
            run
            firstConfigTime <- getModificationTime setupConfig
            firstInstances <- dependencyInstances
            dependencyDocs <- doesFileExist ("haddocks" </> "p" </> "p.haddock")
            run
            repeatedConfigTime <- getModificationTime setupConfig
            repeatedInstances <- dependencyInstances
            return $
              QC.counterexample (show (settings, initialInstances, firstInstances, repeatedInstances)) $
                ( length initialInstances
                , firstInstances == initialInstances && repeatedInstances == initialInstances
                , dependencyDocs
                , initialConfigTime == firstConfigTime && firstConfigTime == repeatedConfigTime
                )
                  QC.=== (1, True, documentation, True)
  where
    testdir = "regression/program-options"

-- | Haddock must use the build's configured compiler arguments, including
-- plugins, and preserve component options in vanilla and shared-only builds.
propHaddockCompilerArguments :: ProjectConfig -> QC.Positive Int -> Bool -> QC.Property
propHaddockCompilerArguments config (QC.Positive value) requestSharedOnly = QC.ioProperty $ do
  let dir = basedir </> testdir
      localConfig = dir </> "cabal.project.local"
      clean = cleanHaddockProject testdir >> removeFileForcibly localConfig
      compilerArgs =
        [ "-UPROGRAM_OPTION_VALUE"
        , "-DPROGRAM_OPTION_VALUE=" ++ show (1 + value `mod` 1000)
        , "-plugin-package=haddock-probe-plugin"
        , "-fplugin=HaddockProbePlugin"
        ]
  clean
  flip finally clean $ do
    (_, _, shared) <- planProject testdir config
    let compiler = pkgConfigCompiler shared
        safeMinor = if buildOS == Windows then 10 else 4
        supportsShared = dynamicSupported compiler /= Just False
        sharedOnly = requestSharedOnly && supportsShared
        clientConfig =
          mempty
            { packageConfigProgramArgs = MapMappend (Map.singleton "ghc" compilerArgs)
            , packageConfigVanillaLib = Flag (not sharedOnly)
            , packageConfigSharedLib = Flag supportsShared
            }
    if compilerVersion compiler <= mkVersion [9, safeMinor]
      then return (QC.property True)
      else do
        writeProjectConfigFile localConfig $
          mempty
            { projectConfigLocalPackages = mempty{packageConfigDocumentation = Flag True}
            , projectConfigSpecificPackage = MapMappend (Map.singleton (mkPackageName "plugin-client") clientConfig)
            }
        let commonFlags = defaultCommonSetupFlags{setupVerbosity = Flag normal}
            globals = defaultGlobalFlags{globalStoreDir = Flag "store"}
            buildFlags =
              NixStyleOptions.updNixStyleCommonSetupFlags (const commonFlags) (commandDefaultFlags CmdBuild.buildCommand)
            haddockFlags =
              defaultHaddockProjectFlags
                { haddockProjectCommonFlags = commonFlags{setupVerbosity = Flag deafening}
                }
        withCurrentDirectory dir $ do
          _ <- hCapture [stdout, stderr] $ CmdBuild.buildAction buildFlags ["all"] globals
          (output, ()) <-
            hCapture [stdout, stderr] $
              CmdHaddockProject.haddockProjectAction haddockFlags ["all"] globals
          interface <- doesFileExist ("haddocks" </> "plugin-client" </> "plugin-client.haddock")
          let supportsReuse = compilerVersion compiler >= mkVersion [9, 6]
              -- Read the actual response-file arguments, independently of
              -- whether GHC initializes plugins when reusing interfaces.
              haddockCompilerArgs =
                [ arg
                | line <- lines output
                , [arg] <- [words line]
                , "--optghc=" `isPrefixOf` arg
                ]
              expectedArgs = map ("--optghc=" ++) compilerArgs
              recompiled =
                any (\line -> "[" `isPrefixOf` line && "] Compiling " `isInfixOf` line) (lines output)
          return $
            QC.label (if sharedOnly then "shared only" else "vanilla") $
              QC.counterexample (unlines haddockCompilerArgs) $
                ( interface
                , expectedArgs `isInfixOf` haddockCompilerArgs
                , supportsReuse && recompiled
                )
                  QC.=== (True, True, False)
  where
    testdir = "haddock-project/compiler-arguments"
