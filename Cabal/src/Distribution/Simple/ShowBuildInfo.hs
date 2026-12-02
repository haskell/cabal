{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- This module defines a simple JSON-based format for exporting basic
-- information about a Cabal package and the compiler configuration Cabal
-- would use to build it. This can be produced with the
-- @cabal build --enable-build-info@ command.
--
--
-- This format is intended for consumption by external tooling and should
-- therefore be rather stable. Moreover, this allows tooling users to avoid
-- linking against Cabal. This is an important advantage as direct API usage
-- tends to be rather fragile in the presence of user-initiated upgrades of
-- Cabal.
--
-- Below is an example of the output this module produces,
--
-- @
-- { "cabal-lib-version": "1.23.0.0",
--   "compiler": {
--     "flavour": "GHC",
--     "compiler-id": "ghc-7.10.2",
--     "path": "/usr/bin/ghc",
--   },
--   "components": [
--     { "type": "lib",
--       "name": "lib:Cabal",
--       "compiler-args":
--         ["-O", "-XHaskell98", "-Wall",
--          "-package-id", "parallel-3.2.0.6-b79c38c5c25fff77f3ea7271851879eb"]
--       "modules": ["Project.ModA", "Project.ModB", "Paths_project"],
--       "src-files": [],
--       "src-dirs": ["src"]
--     }
--   ]
-- }
-- @
--
-- The output format needs to be validated against 'doc/json-schemas/build-info.schema.json'.
-- If the format changes, update the schema as well!
--
-- The @cabal-lib-version@ property provides the version of the Cabal library
-- which generated the output. The @compiler@ property gives some basic
-- information about the compiler Cabal would use to compile the package.
--
-- The @components@ property gives a list of the Cabal 'Component's defined by
-- the package. Each has,
--
-- * @type@: the type of the component (one of @lib@, @exe@,
--   @test@, @bench@, or @flib@)
-- * @name@: a string serving to uniquely identify the component within the
--   package.
-- * @compiler-args@: the command-line arguments Cabal would pass to the
--   compiler to compile the component
-- * @modules@: the modules belonging to the component
-- * @src-dirs@: a list of directories where the modules might be found
-- * @src-files@: any other Haskell sources needed by the component
-- * @exposed-modules@, @other-modules@, @autogen-modules@ and @signatures@:
--   the modules of the component, by kind
-- * @reexported-modules@: the modules that a library re-exports
-- * @depends@ and @exe-depends@: the unit ids of the libraries and the
--   executables that the component depends on
-- * @build-info@: the build info of the component after configure, with each
--   field named after the field of the @.cabal@ file
-- * @main-is@, @test-module@, @interface@, @visibility@ and @exposed@: the
--   fields of the @.cabal@ file that only some kinds of component have
--
-- The @package@ property gives the fields of the package that don't belong
-- to any one component, and the names of all of its buildable components.
--
-- Note: At the moment this is only supported when using the GHC compiler.
module Distribution.Simple.ShowBuildInfo
  ( mkBuildInfo
  , mkBuildInfo'
  , mkCompilerInfo
  , mkComponentInfo
  , mkPackageInfo
  , writeBuildInfo
  ) where

import System.FilePath

import Distribution.Compat.Prelude
import Prelude ()

import qualified Distribution.Simple.GHC as GHC
import qualified Distribution.Simple.Program.GHC as GHC

import Distribution.Backpack (OpenModule (..))
import Distribution.Compiler
import Distribution.PackageDescription
import Distribution.Pretty
import Distribution.Simple.BuildPaths (buildInfoPref)
import Distribution.Simple.Compiler (Compiler, compilerFlavor, showCompilerId)
import Distribution.Simple.Errors (CabalException (UnknownCompilerFlavor))
import Distribution.Simple.Flag (fromFlagOrDefault)
import Distribution.Simple.LocalBuildInfo
import Distribution.Simple.Program
import Distribution.Simple.Setup.Config (ConfigFlags (configDumpBuildInfo))
import Distribution.Simple.Utils (cabalVersion, dieWithException, info, removeFileForcibly, warn)
import Distribution.Text (display)
import Distribution.Types.DumpBuildInfo (DumpBuildInfo (..))
import Distribution.Types.ExposedModule (ExposedModule (..))
import Distribution.Types.LocalBuildInfo (allTargetsInBuildOrder')
import Distribution.Types.TargetInfo
import Distribution.Utils.Json
import Distribution.Utils.Path
import Distribution.Verbosity

import qualified Data.ByteString.Lazy as LBS
import Data.Text (Text)
import qualified Data.Text as T

-- | Construct a JSON document describing the build information for a
-- package.
mkBuildInfo
  :: AbsolutePath (Dir Pkg)
  -- ^ The source directory of the package
  -> PackageDescription
  -- ^ Mostly information from the .cabal file
  -> LocalBuildInfo
  -- ^ Configuration information
  -> (ConfiguredProgram, Compiler)
  -- ^ Compiler information.
  -- Needs to be passed explicitly, as we can't extract that information here
  -- without some partial function.
  -> [TargetInfo]
  -> ([Text], Json)
  -- ^ Json representation of buildinfo alongside generated warnings
mkBuildInfo wdir pkg_descr lbi compilerInfo targetsToBuild = (warnings, JsonObject buildInfoFields)
  where
    buildInfoFields =
      mkBuildInfo' (uncurry mkCompilerInfo compilerInfo) componentInfos
        ++ ["package" .= mkPackageInfo pkg_descr]
    componentInfosWithWarnings = map (mkComponentInfo wdir pkg_descr lbi . targetCLBI) targetsToBuild
    componentInfos = map snd componentInfosWithWarnings
    warnings = concatMap fst componentInfosWithWarnings

-- | A variant of 'mkBuildInfo' if you need to call 'mkCompilerInfo' and
-- 'mkComponentInfo' yourself.
--
-- If you change the format or any name in the output json, don't forget to update
-- the schema at @\/doc\/json-schemas\/build-info.schema.json@ and the docs of
-- @--enable-build-info@\/@--disable-build-info@.
mkBuildInfo'
  :: Json
  -- ^ The 'Json' from 'mkCompilerInfo'
  -> [Json]
  -- ^ The 'Json' from 'mkComponentInfo'
  -> [(String, Json)]
mkBuildInfo' compilerInfo componentInfos =
  [ "cabal-lib-version" .= JsonString (display cabalVersion)
  , "compiler" .= compilerInfo
  , "components" .= JsonArray componentInfos
  ]

-- | The fields of the package that don't belong to any one component.
mkPackageInfo :: PackageDescription -> Json
mkPackageInfo pkg_descr =
  JsonObject
    [ "name" .= JsonString (prettyShow (pkgName (package pkg_descr)))
    , "version" .= JsonString (prettyShow (pkgVersion (package pkg_descr)))
    , "build-type" .= JsonString (prettyShow (buildType pkg_descr))
    , "data-dir" .= JsonString (getSymbolicPath (dataDir pkg_descr))
    , "data-files" .= JsonArray (map (JsonString . getSymbolicPath) (dataFiles pkg_descr))
    , "extra-source-files" .= JsonArray (map (JsonString . getSymbolicPath) (extraSrcFiles pkg_descr))
    , "components" .= JsonArray [JsonString (prettyShow (componentName c)) | c <- pkgBuildableComponents pkg_descr]
    ]

-- | Write @build-info.json@ to the given dist directory if the package was
-- configured with @--enable-build-info@. If it wasn't, remove any old
-- @build-info.json@, because it may be out of date.
--
-- Cabal calls this after it configures a package, and again when it builds
-- the package.
writeBuildInfo
  :: Verbosity
  -> SymbolicPath Pkg (Dir Dist)
  -> PackageDescription
  -> LocalBuildInfo
  -> IO ()
writeBuildInfo verbosity distPref pkg_descr lbi
  | fromFlagOrDefault NoDumpBuildInfo (configDumpBuildInfo (configFlags lbi)) == DumpBuildInfo = do
      -- Changing this line might break consumers of the dumped build info.
      -- Announce changes on mailing lists!
      let activeTargets = allTargetsInBuildOrder' pkg_descr lbi
      info verbosity $
        "Dump build information for: "
          ++ intercalate
            ", "
            ( map
                (showComponentName . componentLocalName . targetCLBI)
                activeTargets
            )

      (compilerProg, _) <- case flavorToProgram (compilerFlavor (compiler lbi)) of
        Nothing ->
          dieWithException verbosity $ UnknownCompilerFlavor (compilerFlavor (compiler lbi))
        Just program -> requireProgram verbosity program (withPrograms lbi)

      wdir <- absoluteWorkingDirLBI lbi
      let (warns, json) = mkBuildInfo wdir pkg_descr lbi (compilerProg, compiler lbi) activeTargets
      unless (null warns) $
        warn verbosity $
          "Encountered warnings while dumping build-info:\n"
            ++ unlines (map T.unpack warns)
      LBS.writeFile buildInfoFile (renderJson json)
  | otherwise = removeFileForcibly buildInfoFile
  where
    buildInfoFile = interpretSymbolicPathLBI lbi $ buildInfoPref distPref

    flavorToProgram :: CompilerFlavor -> Maybe Program
    flavorToProgram GHC = Just ghcProgram
    flavorToProgram JHC = Just jhcProgram
    flavorToProgram _ = Nothing

mkCompilerInfo :: ConfiguredProgram -> Compiler -> Json
mkCompilerInfo compilerProgram compilerInfo =
  JsonObject
    [ "flavour" .= JsonString (prettyShow $ compilerFlavor compilerInfo)
    , "compiler-id" .= JsonString (showCompilerId compilerInfo)
    , "path" .= JsonString (programPath compilerProgram)
    ]

mkComponentInfo :: AbsolutePath (Dir Pkg) -> PackageDescription -> LocalBuildInfo -> ComponentLocalBuildInfo -> ([Text], Json)
mkComponentInfo wdir pkg_descr lbi clbi =
  ( warnings
  , JsonObject $
      [ "type" .= JsonString compType
      , "name" .= JsonString (prettyShow name)
      , "unit-id" .= JsonString (prettyShow $ componentUnitId clbi)
      , "compiler-args" .= JsonArray (map JsonString compilerArgs)
      , "modules" .= JsonArray (map (JsonString . display) modules)
      , "src-files" .= JsonArray (map (JsonString . getSymbolicPath) sourceFiles)
      , "hs-src-dirs" .= JsonArray (map (JsonString . prettyShow) $ hsSourceDirs bi)
      , "src-dir" .= JsonString (addTrailingPathSeparator (getAbsolutePath wdir))
      , "other-modules" .= moduleNames (otherModules bi)
      , "autogen-modules" .= moduleNames (autogenModules bi)
      , "depends" .= JsonArray [JsonString (prettyShow uid) | (uid, _) <- componentPackageDeps clbi]
      , "exe-depends" .= JsonArray (map (JsonString . prettyShow) (componentExeDeps clbi))
      , "build-info" .= mkConfiguredBuildInfo bi
      ]
        <> libraryFields
        <> interfaceFields
        <> cabalFile
  )
  where
    moduleNames = JsonArray . map (JsonString . prettyShow)
    libraryFields = case comp of
      CLib lib ->
        [ "visibility" .= JsonString (prettyShow (libVisibility lib))
        , "exposed" .= JsonBool (libExposed lib)
        , "exposed-modules" .= moduleNames (exposedModules lib)
        , "signatures" .= moduleNames (signatures lib)
        , "reexported-modules"
            .= JsonArray
              [ JsonObject
                [ "name" .= JsonString (prettyShow name')
                , "unit-id" .= JsonString (prettyShow uid)
                , "module" .= JsonString (prettyShow original)
                ]
              | LibComponentLocalBuildInfo{componentExposedModules = exposed} <- [clbi]
              , ExposedModule name' (Just (OpenModule uid original)) <- exposed
              ]
        ]
      _ -> []
    -- The fields that say which file or module an executable, a test-suite
    -- or a benchmark starts from. The @interface@ field of a test-suite or a
    -- benchmark is the @type@ field of the @.cabal@ file, such as
    -- @exitcode-stdio-1.0@.
    interfaceFields = case comp of
      CExe exe -> [mainIs (modulePath exe)]
      CTest test -> case testInterface test of
        TestSuiteExeV10 ver fp -> [interface (TestTypeExe ver), mainIs fp]
        TestSuiteLibV09 ver modName -> [interface (TestTypeLib ver), "test-module" .= JsonString (prettyShow modName)]
        TestSuiteUnsupported ty -> [interface ty]
      CBench bench -> case benchmarkInterface bench of
        BenchmarkExeV10 ver fp -> [interface (BenchmarkTypeExe ver), mainIs fp]
        BenchmarkUnsupported ty -> [interface ty]
      _ -> []
      where
        interface :: Pretty a => a -> (String, Json)
        interface ty = "interface" .= JsonString (prettyShow ty)
        mainIs fp = "main-is" .= JsonString (getSymbolicPath fp)
    (warnings, compilerArgs) = getCompilerArgs bi lbi clbi
    name = componentLocalName clbi
    bi = componentBuildInfo comp
    -- If this error happens, a cabal invariant has been violated
    comp = fromMaybe (error $ "mkBuildInfo: no component " ++ prettyShow name) $ lookupComponent pkg_descr name
    compType = case comp of
      CLib _ -> "lib"
      CExe _ -> "exe"
      CTest _ -> "test"
      CBench _ -> "bench"
      CFLib _ -> "flib"
    modules = case comp of
      CLib lib -> explicitLibModules lib
      CExe exe -> exeModules exe
      CTest test ->
        case testInterface test of
          TestSuiteExeV10 _ _ -> []
          TestSuiteLibV09 _ modName -> [modName]
          TestSuiteUnsupported _ -> []
      CBench bench -> benchmarkModules bench
      CFLib flib -> foreignLibModules flib
    sourceFiles = case comp of
      CLib _ -> []
      CExe exe -> [modulePath exe]
      CTest test ->
        case testInterface test of
          TestSuiteExeV10 _ fp -> [fp]
          TestSuiteLibV09 _ _ -> []
          TestSuiteUnsupported _ -> []
      CBench bench -> case benchmarkInterface bench of
        BenchmarkExeV10 _ fp -> [fp]
        BenchmarkUnsupported _ -> []
      CFLib _ -> []
    cabalFile
      | Just fp <- pkgDescrFile lbi = [("cabal-file", JsonString $ getSymbolicPath fp)]
      | otherwise = []

-- | The build info of a component after configure, with each field named after
-- the field of the @.cabal@ file. This includes what configure adds to the
-- package description, for example the flags of the @pkgconfig-depends@.
mkConfiguredBuildInfo :: BuildInfo -> Json
mkConfiguredBuildInfo bi =
  JsonObject $
    [ "ghc-options" .= texts (hcOptions GHC bi)
    , "ghc-prof-options" .= texts (hcProfOptions GHC bi)
    , "ghc-shared-options" .= texts (hcSharedOptions GHC bi)
    , "cpp-options" .= texts (cppOptions bi)
    , "cc-options" .= texts (ccOptions bi)
    , "cxx-options" .= texts (cxxOptions bi)
    , "asm-options" .= texts (asmOptions bi)
    , "cmm-options" .= texts (cmmOptions bi)
    , "ld-options" .= texts (ldOptions bi)
    , "c-sources" .= paths (cSources bi)
    , "cxx-sources" .= paths (cxxSources bi)
    , "asm-sources" .= paths (asmSources bi)
    , "cmm-sources" .= paths (cmmSources bi)
    , "js-sources" .= paths (jsSources bi)
    , "include-dirs" .= paths (includeDirs bi)
    , "includes" .= paths (includes bi)
    , "install-includes" .= paths (installIncludes bi)
    , "extra-libraries" .= texts (extraLibs bi)
    , "extra-lib-dirs" .= paths (extraLibDirs bi)
    , "extra-framework-dirs" .= paths (extraFrameworkDirs bi)
    , "frameworks" .= paths (frameworks bi)
    , "build-depends" .= JsonArray (map (JsonString . prettyShow) (targetBuildDepends bi))
    , "build-tool-depends" .= JsonArray (map (JsonString . prettyShow) (buildToolDepends bi))
    , "pkgconfig-depends" .= JsonArray (map (JsonString . prettyShow) (pkgconfigDepends bi))
    , "default-extensions" .= JsonArray (map (JsonString . prettyShow) (defaultExtensions bi))
    , "other-extensions" .= JsonArray (map (JsonString . prettyShow) (otherExtensions bi))
    ]
      ++ ["default-language" .= JsonString (prettyShow lang) | Just lang <- [defaultLanguage bi]]
      -- A custom field can appear more than once, so the custom fields are
      -- a list rather than keys of this object.
      ++ [ "custom-fields"
            .= JsonArray
              [ JsonObject ["name" .= JsonString (T.unpack name), "value" .= JsonString (T.unpack value)]
              | (name, value) <- customFieldsBI bi
              ]
         ]
  where
    texts = JsonArray . map (JsonString . T.unpack)
    paths :: [SymbolicPathX allowAbs from to] -> Json
    paths = JsonArray . map (JsonString . getSymbolicPath)

-- | Get the command-line arguments that would be passed
-- to the compiler to build the given component.
getCompilerArgs
  :: BuildInfo
  -> LocalBuildInfo
  -> ComponentLocalBuildInfo
  -> ([Text], [String])
getCompilerArgs bi lbi clbi =
  case compilerFlavor $ compiler lbi of
    GHC -> (mempty, map T.unpack ghcArgs)
    c ->
      (
        [ "ShowBuildInfo.getCompilerArgs: Don't know how to get build "
            <> " arguments for compiler "
            <> T.pack (show c)
        ]
      , []
      )
  where
    -- This is absolutely awful
    ghcArgs =
      GHC.renderGhcOptions (compiler lbi) (hostPlatform lbi) baseOpts
    baseOpts =
      GHC.componentGhcOptions Normal lbi bi clbi $
        buildDir lbi
