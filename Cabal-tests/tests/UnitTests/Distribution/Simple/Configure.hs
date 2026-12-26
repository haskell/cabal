{-# LANGUAGE RecordWildCards #-}

module UnitTests.Distribution.Simple.Configure
  ( tests
  ) where

import Data.Map qualified as Map
import Distribution.Compiler
import Distribution.PackageDescription
import Distribution.Simple.Compiler
import Distribution.Simple.Configure
import Distribution.Simple.Program.Db (emptyProgramDb)
import Distribution.Types.ComponentRequestedSpec
import Distribution.Types.LocalBuildConfig
import Distribution.Version
import Test.QuickCheck.Instances.Cabal ()
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

tests :: TestTree
tests =
  testGroup
    "Distribution.Simple.Configure"
    [ testGroup "adjustBuildOptions" adjustBuildOptionsTests
    , testGroup "inconsistentBuildOptionsWarnings" inconsistentBuildOptionsTests
    ]

adjustBuildOptionsTests :: [TestTree]
adjustBuildOptionsTests =
  [ testProperty "adjusting twice is the same as adjusting once" $
      forAllOptions $ \comp opts ->
        let adjusted = adjust comp opts
         in adjust comp adjusted === adjusted
  , testProperty "no warnings about adjusted options" $
      forAllOptions $ \comp opts ->
        let adjusted = adjust comp opts
         in buildOptionsAdjustmentWarnings comp adjusted (adjust comp adjusted) === []
  , -- cabal-install passes adjusted options to Setup as configure flags.
    testProperty "configure flags preserve adjusted options" $
      forAllOptions $ \comp opts ->
        let adjusted = adjust comp opts
            fromFlags = buildOptionsFromConfigFlags (buildOptionsConfigFlags adjusted) comp
         in adjust comp fromFlags === adjusted
  , testCase "debug info turns off stripping" $ do
      let opts = noOptions{withDebugInfo = NormalDebugInfo, stripLibs = True, stripExes = True}
          adjusted = adjust (ghcWithWays ["dyn", "p", "p_dyn"]) opts
      adjusted @?= noOptions{withDebugInfo = NormalDebugInfo}
  , testCase "profiled shared objects fall back to static ones" $ do
      let opts = noOptions{withProfLibShared = True, withProfExe = True, withDynExe = True}
          adjusted = adjust (ghcWithWays ["dyn", "p"]) opts
      adjusted @?= noOptions{withProfLib = True, withProfExe = True}
  , testCase "no static profiled libraries without the p way" $ do
      let opts = noOptions{withProfLib = True, withProfLibShared = True}
          adjusted = adjust (ghcWithWays ["dyn", "p_dyn"]) opts
      adjusted @?= noOptions{withProfLibShared = True}
  , testCase "no profiling without any profiling way" $ do
      let opts = noOptions{withProfLib = True, withProfLibShared = True, withProfExe = True, withDynExe = True}
          adjusted = adjust (ghcWithWays ["dyn"]) opts
      adjusted
        @?= noOptions
          { withDynExe = True
          , withProfLibDetail = ProfDetailNone
          , withProfExeDetail = ProfDetailNone
          }
  , testCase "no shared libraries without the dyn way" $ do
      let opts = noOptions{withSharedLib = True}
          adjusted = adjust (ghcWithWays ["p"]) opts
      adjusted @?= noOptions
  , testCase "unknown profiling detail levels are replaced by the default" $ do
      let opts = noOptions{withProfLibDetail = ProfDetailOther "foo", withProfExeDetail = ProfDetailOther "foo"}
          comp = ghcWithWays ["dyn", "p", "p_dyn"]
          adjusted = adjust comp opts
      adjusted @?= noOptions
      length (buildOptionsAdjustmentWarnings comp opts adjusted) @?= 1
  ]
  where
    adjust comp = adjustBuildOptions comp emptyProgramDb
    forAllOptions prop =
      forAll genCompiler $ \comp -> forAll genBuildOptions $ \opts -> prop comp opts

mkCompiler :: CompilerId -> [(String, String)] -> Compiler
mkCompiler cid props =
  Compiler
    { compilerId = cid
    , compilerAbiTag = NoAbiTag
    , compilerCompat = []
    , compilerLanguages = []
    , compilerExtensions = []
    , compilerProperties = Map.fromList props
    , compilerWiredInUnitIds = Nothing
    }

-- | A GHC recent enough to report accurately which ways it supports.
ghcWithWays :: [String] -> Compiler
ghcWithWays ways =
  mkCompiler
    (CompilerId GHC (mkVersion [9, 14, 1]))
    [("RTS ways", unwords ("v" : ways))]

genCompiler :: Gen Compiler
genCompiler =
  oneof
    [ ghcWithWays <$> sublistOf ["dyn", "p", "p_dyn"]
    , -- Versions of GHC for which we don't know what is supported.
      elements
        [ mkCompiler (CompilerId GHC (mkVersion v)) []
        | v <- [[7, 10, 3], [9, 4, 8]]
        ]
    , pure $ mkCompiler (CompilerId (OtherCompiler "other") (mkVersion [1])) []
    ]

-- | Build options that don't request anything.
noOptions :: BuildOptions
noOptions =
  BuildOptions
    { withVanillaLib = False
    , withProfLib = False
    , withProfLibShared = False
    , withSharedLib = False
    , withStaticLib = False
    , withBytecodeLib = False
    , withDynExe = False
    , withFullyStaticExe = False
    , withProfExe = False
    , withProfLibDetail = ProfDetailDefault
    , withProfExeDetail = ProfDetailDefault
    , withOptimization = NormalOptimisation
    , withDebugInfo = NoDebugInfo
    , withGHCiLib = False
    , splitSections = False
    , splitObjs = False
    , stripExes = False
    , stripLibs = False
    , exeCoverage = False
    , libCoverage = False
    , relocatable = False
    , programPrefix = Nothing
    , programSuffix = Nothing
    }

genBuildOptions :: Gen BuildOptions
genBuildOptions = do
  withVanillaLib <- arbitrary
  withProfLib <- arbitrary
  withProfLibShared <- arbitrary
  withSharedLib <- arbitrary
  withStaticLib <- arbitrary
  withBytecodeLib <- arbitrary
  withDynExe <- arbitrary
  withFullyStaticExe <- arbitrary
  withProfExe <- arbitrary
  withProfLibDetail <- genProfDetail
  withProfExeDetail <- genProfDetail
  withOptimization <- arbitrary
  withDebugInfo <- arbitrary
  withGHCiLib <- arbitrary
  splitSections <- arbitrary
  splitObjs <- arbitrary
  stripExes <- arbitrary
  stripLibs <- arbitrary
  -- 'buildOptionsConfigFlags' only renders a single flag for coverage, as
  -- --enable-library-coverage is deprecated.
  coverage <- arbitrary
  relocatable <- arbitrary
  programPrefix <- arbitrary
  programSuffix <- arbitrary
  return BuildOptions{exeCoverage = coverage, libCoverage = coverage, ..}
  where
    genProfDetail = frequency [(5, arbitrary), (1, pure (ProfDetailOther "foo"))]

inconsistentBuildOptionsTests :: [TestTree]
inconsistentBuildOptionsTests =
  [ testCase "configuring a library gives no warning" $
      warnings (OneComponentRequestedSpec (CLibName LMainLibName)) @?= []
  , testCase "configuring an executable warns about it" $
      warnings (OneComponentRequestedSpec (CExeName (mkUnqualComponentName "foo")))
        @?= [profilingProblem ++ " Linking will fail for executable 'foo', which depends on a library of this package."]
  , testCase "no warning for an executable that does not use the library" $
      warnings (OneComponentRequestedSpec (CExeName (mkUnqualComponentName "bar"))) @?= []
  , testCase "configuring the package warns once" $
      warnings (ComponentRequestedSpec{testsRequested = True, benchmarksRequested = True})
        @?= [profilingProblem ++ " Linking will fail for executable 'foo' and test suite 'foo-test', which depend on a library of this package."]
  ]
  where
    warnings spec =
      inconsistentBuildOptionsWarnings pkgDescr spec noOptions{withProfExe = True}
    profilingProblem =
      "Executables will be built with profiling, but library profiling is disabled."

    pkgName = mkPackageName "pkg"
    usesLib = emptyBuildInfo{targetBuildDepends = [mkDependency pkgName anyVersion mainLibSet]}
    pkgDescr =
      emptyPackageDescription
        { package = PackageIdentifier pkgName (mkVersion [0])
        , library = Just emptyLibrary
        , executables =
            [ emptyExecutable{exeName = mkUnqualComponentName "foo", buildInfo = usesLib}
            , emptyExecutable{exeName = mkUnqualComponentName "bar"}
            ]
        , testSuites =
            [emptyTestSuite{testName = mkUnqualComponentName "foo-test", testBuildInfo = usesLib}]
        }
