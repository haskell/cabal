{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-redundant-constraints #-}
{- FOURMOLU_DISABLE -}

-----------------------------------------------------------------------------

-- |
-- Module      :  Distribution.Client.SetupWrapper
-- Copyright   :  (c) The University of Glasgow 2006,
--                    Duncan Coutts 2008
--
-- Maintainer  :  cabal-devel@haskell.org
-- Stability   :  alpha
-- Portability :  portable
--
-- An interface to building and installing Cabal packages.
-- If the @Built-Type@ field is specified as something other than
-- 'Custom', and the current version of Cabal is acceptable, this performs
-- setup actions directly.  Otherwise it builds the setup script and
-- runs it with the given arguments.
module Distribution.Client.SetupWrapper
  ( SetupRunnerArgs(..)
  , SPostConfigurePhase(..)
  , InLibraryArgs(..)
  , SetupRunnerRes
  , RightFlagsForPhase
  , setupWrapper
  , SetupScriptOptions (..)
  , SetupDependencies (..)
  , setupDependencies
  , defaultSetupScriptOptions
  , externalSetupMethod
  ) where

import Distribution.Client.Compat.Prelude
import Prelude ()

import qualified Distribution.Backpack as Backpack
import Distribution.CabalSpecVersion (cabalSpecMinimumLibraryVersion)
import Distribution.Package
  ( ComponentId
  , PackageId
  , PackageIdentifier (..)
  , mkPackageName
  , newSimpleUnitId
  , packageName
  , packageVersion
  , unsafeMkDefUnitId
  )
import Distribution.PackageDescription
  ( BuildType (..)
  , GenericPackageDescription (packageDescription)
  , PackageDescription (..)
  , buildType
  , specVersion
  )
import qualified Distribution.Simple as Simple
import Distribution.Simple.Build.Macros
  ( generatePackageVersionMacros
  )
import Distribution.Simple.BuildPaths
  ( exeExtension
  )
import Distribution.Simple.Compiler
import Distribution.Simple.Configure
  hiding ( getInstalledPackages )
import Distribution.Simple.Glob (matchDirFileGlobWithDie)
import Distribution.Simple.PackageDescription
  ( readGenericPackageDescription
  )
import Distribution.Simple.PreProcess
  ( ppUnlit
  , runSimplePreProcessor
  )
import Distribution.Simple.Program
import Distribution.Simple.Program.Db
import Distribution.Simple.Program.Find
  ( programSearchPathAsPATHVar
  )
import Distribution.Simple.Program.Run
  ( getEffectiveEnvironment
  )
import qualified Distribution.Simple.Program.Strip as Strip
import Distribution.Types.ModuleRenaming (defaultRenaming)
import Distribution.Version
  ( Version
  , VersionRange
  , anyVersion
  , intersectVersionRanges
  , mkVersion
  , orLaterVersion
  , thisVersion
  , versionNumbers
  , withinRange
  )

import Distribution.Client.Config
  ( defaultCacheDir
  )
import Distribution.Client.FileMonitor
  ( MonitorFilePath
  , monitorFileHashed
  , monitorFileHashedSearchPath
  )
import Distribution.Client.IndexUtils
  ( getInstalledPackages
  )
import Distribution.Client.JobControl
  ( Lock
  , criticalSection
  )
import Distribution.Client.Types
import Distribution.Client.Utils.MakeDepend (parseMakeDepend)
import Distribution.Client.Utils
  ( existsAndIsMoreRecentThan
  , makeRelativeToDirS
#ifdef mingw32_HOST_OS
  , canonicalizePathNoThrow
#endif
  , moreRecentFile
  , tryCanonicalizePath
  )
import Distribution.Utils.Path
  hiding ( (</>), (<.>) )
import qualified Distribution.Utils.Path as Cabal.Path
import qualified Distribution.InstalledPackageInfo as IPI
import Distribution.Simple.Command
  ( CommandUI (..)
  , commandShowOptions
  )
import Distribution.Simple.PackageIndex (InstalledPackageIndex)
import qualified Distribution.Simple.PackageIndex as PackageIndex
import Distribution.Simple.Program.GHC
  ( GhcMode (..)
  , GhcOptions (..)
  , renderGhcOptions
  )
import Distribution.Simple.Utils
  ( cabalVersion
  , copyFileVerbose
  , createDirectoryIfMissingVerbose
  , debug
  , die'
  , dieWithException
  , info
  , infoNoWrap
  , installExecutableFile
  , maybeExit
  , notice
  , rawSystemProc
  , rewriteFileEx
  , rewriteFileLBS
  , tryFindPackageDesc
  , withTempDirectory
  )
import Distribution.Compat.ResponseFile (escapeArgs)
import Distribution.Utils.Generic (toUTF8BS)

import Distribution.Compat.Stack
import Distribution.ReadE
import Distribution.Simple.Setup
import Distribution.Compat.Process (proc)
import Distribution.System (Platform (..), buildPlatform)
import Distribution.Utils.NubList
  ( toNubListR
  )
import Distribution.Types.LocalBuildInfo ( LocalBuildInfo )
import Distribution.Verbosity
import Distribution.Client.Errors
import qualified Distribution.Client.InLibrary as InLibrary
import Distribution.Client.ProjectPlanning.Types
import Distribution.Simple.SetupHooks.HooksMain
  ( hooksVersion )
import Distribution.Client.SetupHooks.CallHooksExe
  ( externalSetupHooksABI, hooksProgFilePath )

import Control.Concurrent.STM (TVar, readTVarIO)
import qualified Data.ByteString as SBS
import qualified Data.ByteString.Lazy as BS
import Data.Kind (Type, Constraint)
import qualified Data.Map.Lazy as Map
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import Data.Type.Equality  ( type (==) )
import Data.Type.Bool      ( If )
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , listDirectory
  , makeAbsolute
  , renameFile
  )
import System.FilePath (splitDirectories, takeExtension, (<.>), (</>))
import Data.Functor ((<&>))
import System.IO (Handle, hPutStr)
import System.Process (StdStream (..))
import qualified System.Process as Process

#ifdef mingw32_HOST_OS
import Control.Exception   ( bracket )
import System.FilePath     ( equalFilePath, takeDirectory, takeFileName )
import qualified System.Win32 as Win32
#endif

--------------------------------------------------------------------------------

data SPostConfigurePhase (flags :: Type) where
  SBuildPhase    :: SPostConfigurePhase BuildFlags
  SHaddockPhase  :: SPostConfigurePhase HaddockFlags
  SReplPhase     :: SPostConfigurePhase ReplFlags
  SCopyPhase     :: SPostConfigurePhase CopyFlags
  SRegisterPhase :: SPostConfigurePhase RegisterFlags
  STestPhase     :: SPostConfigurePhase TestFlags
  SBenchPhase    :: SPostConfigurePhase BenchmarkFlags

data SetupWrapperSpec
  = TryInLibrary Type
  | UseGeneralSetup

type family RightFlagsForPhase (flags :: Type) (setupSpec :: SetupWrapperSpec) :: Constraint where
  RightFlagsForPhase flags UseGeneralSetup = ()
  RightFlagsForPhase flags (TryInLibrary flags') = flags ~ flags'

data SetupRunnerArgs (spec :: SetupWrapperSpec) where
  NotInLibrary
    :: SetupRunnerArgs UseGeneralSetup
  InLibraryArgs
    :: InLibraryArgs (Maybe LocalBuildInfo) flags
    -> SetupRunnerArgs (TryInLibrary flags)

-- | What the in-library method needs for a phase.
--
-- @lbi@ is what post-configure phases carry in the 'LocalBuildInfo' slot.
-- Callers pass a @'Maybe' 'LocalBuildInfo'@, since they do not know ahead of
-- time whether the package was configured in-library (e.g. with the Hooks
-- build type it depends on whether the Cabal version used by the package
-- matches the one cabal-install was built against). Once the in-library method
-- is chosen (see 'inLibraryMethod') it holds a 'LocalBuildInfo' outright.
data InLibraryArgs (lbi :: Type) (flags :: Type) where
  InLibraryConfigureArgs
    :: ElaboratedSharedConfig
    -> ElaboratedReadyPackage
    -> TVar InstalledPackageIndex
    -> InLibraryArgs lbi ConfigFlags
  InLibraryPostConfigureArgs
    :: SPostConfigurePhase flags
    -> lbi
    -> InLibraryArgs lbi flags

type family SetupRunnerRes (spec :: SetupWrapperSpec) where
  SetupRunnerRes UseGeneralSetup = ()
  SetupRunnerRes (TryInLibrary phase) = InLibraryPhaseRes phase

type family InLibraryPhaseRes flags where
  InLibraryPhaseRes ConfigFlags  = (Maybe LocalBuildInfo, [MonitorFilePath])
  InLibraryPhaseRes BuildFlags   = [MonitorFilePath]
  InLibraryPhaseRes HaddockFlags = [MonitorFilePath]
  InLibraryPhaseRes ReplFlags    = [MonitorFilePath]
  InLibraryPhaseRes _            = ()

-- | @Setup@ encapsulates the outcome of configuring a setup method to build a
-- particular package.
data Setup spec = Setup
  { setupMethod :: SetupMethod spec
  , setupScriptOptions :: SetupScriptOptions
  , setupVersion :: Version
  , setupBuildType :: BuildType
  , setupPackage :: PackageDescription
  , setupMonitorFiles :: [MonitorFilePath]
  -- ^ files that make the package need configuring again when they change
  }

-- | @SetupMethod@ represents one of the methods used to run Cabal commands.
--
-- The in-library method can only be chosen when the 'SetupRunnerArgs' allow
-- it, and it carries everything needed to run in-library.
data SetupMethod (spec :: SetupWrapperSpec) where
  -- | Directly use Cabal library functions, bypassing the Setup
  -- mechanism entirely.
    LibraryMethod :: InLibraryArgs LocalBuildInfo flags -> SetupMethod (TryInLibrary flags)
  -- | run Cabal commands through a custom \"Setup\" executable
    ExternalMethod :: ExternalSetup -> SetupMethod spec

-- | How to invoke an external @Setup@ executable.
data ExternalSetup = ExternalSetup
  { externalSetupExe :: FilePath
  -- ^ path to the @Setup@ executable
  , externalSetupCwd :: Maybe FilePath
  -- ^ working directory of the @Setup@ process
  -- ('Nothing': the current working directory)
  , externalSetupGlobalArgs :: [String]
  -- ^ global arguments, passed before the @Setup@ command (e.g. @configure@)
  , externalSetupDistDir :: FilePath
  -- ^ value of the @HASKELL_DIST_DIR@ environment variable
  }

-- | The in-library method for the given arguments, if they permit one.
--
-- A post-configure phase without a 'LocalBuildInfo' means the package was
-- configured by an external Setup, so later phases must use one too.
inLibraryMethod :: SetupRunnerArgs spec -> Maybe (SetupMethod spec)
inLibraryMethod NotInLibrary = Nothing
inLibraryMethod (InLibraryArgs libArgs) =
  LibraryMethod <$> case libArgs of
    InLibraryConfigureArgs elabSharedConfig elabReadyPkg ipiTVar ->
      Just (InLibraryConfigureArgs elabSharedConfig elabReadyPkg ipiTVar)
    InLibraryPostConfigureArgs sPhase mbLBI ->
      InLibraryPostConfigureArgs sPhase <$> mbLBI

-- TODO: The 'setupWrapper' and 'SetupScriptOptions' should be split into two
-- parts: one that has no policy and just does as it's told with all the
-- explicit options, and an optional initial part that applies certain
-- policies (like if we should add the Cabal lib as a dep, and if so which
-- version). This could be structured as an action that returns a fully
-- elaborated 'SetupScriptOptions' containing no remaining policy choices.
--
-- See also the discussion at https://github.com/haskell/cabal/pull/3094

-- | The dependencies to use to compile an external @Setup@ executable.
data SetupDependencies
  = -- | An exhaustive set of dependencies to compile the Setup script against.
    --
    -- These are used __exclusively__, hiding every other package in the
    -- package databases.
    --
    -- Whether the @Cabal@ library is among these is the package's business: a
    -- @custom-setup@ stanza may leave it out if its @Setup.hs@ does not need
    -- it.
    ExplicitSetupDeps [(ComponentId, PackageId)]
  | -- | A non-exhaustive set of dependencies to compile the Setup script against.
    --
    -- We keep all other packages in the package databases visible as well.
    --
    -- We also go looking for a @Cabal@ library in the package databases, adding
    -- it to this list of dependencies if it doesn't already contain one.
    ImplicitSetupDeps [(ComponentId, PackageId)]

-- | The dependencies to use to compile an external @Setup@ executable, whether
-- or not they are to be used exclusively.
--
-- Prefer matching on 'SetupDependencies' where the distinction matters.
setupDependencies :: SetupDependencies -> [(ComponentId, PackageId)]
setupDependencies (ExplicitSetupDeps deps) = deps
setupDependencies (ImplicitSetupDeps deps) = deps

-- | @SetupScriptOptions@ are options used to configure and run 'Setup', as
-- opposed to options given to the Cabal command at runtime.
data SetupScriptOptions = SetupScriptOptions
  { useCabalVersion :: VersionRange
  -- ^ The acceptable Cabal library version range for this Setup script.
  --
  -- This determines:
  --  - whether the Cabal library that cabal-install is linked against can
  --    provide the Setup CLI,
  --  - which Cabal library to go looking for in package databases when
  --    'useSetupDependencies' is 'ImplicitSetupDeps', which in turn decides
  --    which Cabal specification we use to talk with the @Setup@ executable.
  , useCabalSpecVersion :: Maybe Version
  -- ^ This is the version of the Cabal specification that we believe that
  -- this package uses. This affects the semantics and in particular the
  -- Setup command line interface.
  --
  -- This is similar to 'useCabalVersion' but instead of probing the system
  -- for a version of the /Cabal library/ you just say exactly which version
  -- of the /spec/ we will use.
  , useCompiler :: Maybe Compiler
  , usePlatform :: Maybe Platform
  , usePackageDB :: PackageDBStackCWD
  , usePackageIndex :: Maybe InstalledPackageIndex
  , useProgramDb :: ProgramDb
  , useDistPref :: SymbolicPath Pkg (Dir Dist)
  , useLoggingHandle :: Maybe Handle
  , useWorkingDir :: Maybe (SymbolicPath CWD (Dir Pkg))
  , useProgramSearchDirs :: [FilePath]
  -- ^ The program search directories: (B) + (E) from
  -- Note [Program search paths] in "Distribution.Simple.Configure".
  , useExtraEnvOverrides :: [(String, Maybe FilePath)]
  -- ^ Extra environment variables paired with overrides, where
  --
  -- * @'Just' v@ means \"set the environment variable's value to @v@\".
  -- * 'Nothing' means \"unset the environment variable\".
  , useSetupDependencies :: SetupDependencies
  -- ^ The dependencies to use when building Setup.hs, and whether they are to
  -- be used exclusively.
  , useVersionMacros :: Bool
  -- ^ Should we build the Setup.hs with CPP version macros available?
  -- We turn this on when we have a setup stanza in .cabal that declares
  -- explicit setup dependencies.
  , -- Used only by 'cabal clean' on Windows.
    --
    -- Note: win32 clean hack
    -------------------------
    -- On Windows, running './dist/setup/setup clean' doesn't work because the
    -- setup script will try to delete itself (which causes it to fail horribly,
    -- unlike on Linux). So we have to move the setup exe out of the way first
    -- and then delete it manually. This applies only to the external setup
    -- method.
    useWin32CleanHack :: Bool
  , -- Used only when calling setupWrapper from parallel code to serialise
    -- access to the setup cache; should be Nothing otherwise.
    --
    -- Note: setup exe cache
    ------------------------
    -- When we are installing in parallel, we always use the external setup
    -- method. Since compiling the setup script each time adds noticeable
    -- overhead, we use a shared setup script cache
    -- ('$XDG_CACHE_HOME/cabal/setup-exe-cache'). For each (compiler, platform, Cabal
    -- version) combination the cache holds a compiled setup script
    -- executable. This only affects the Simple build type; for the Custom
    -- and Configure build types we always compile the setup script anew.
    setupCacheLock :: Maybe Lock
  , isInteractive :: Bool
  -- ^ Is the task we are going to run an interactive foreground task,
  -- or an non-interactive background task? Based on this flag we
  -- decide whether or not to delegate ctrl+c to the spawned task
  , isMainLibOrExeComponent :: Bool
  -- ^ Let the setup script logic know if it is being run to build a main
  -- library or executable component.  This is used to determine if we should
  -- use the configure command, if the build-type is 'Configure'.  For
  -- configure, only the main library and execomponents have 'configure'
  -- support, and thus we can skip running configure for other components.
  }

defaultSetupScriptOptions :: SetupScriptOptions
defaultSetupScriptOptions =
  SetupScriptOptions
    { useCabalVersion = anyVersion
    , useCabalSpecVersion = Nothing
    , useCompiler = Nothing
    , usePlatform = Nothing
    , usePackageDB = [GlobalPackageDB, UserPackageDB]
    , usePackageIndex = Nothing
    , useSetupDependencies = ImplicitSetupDeps []
    , useVersionMacros = False
    , useProgramDb = emptyProgramDb
    , useDistPref = defaultDistPref
    , useLoggingHandle = Nothing
    , useWorkingDir = Nothing
    , useProgramSearchDirs = []
    , useExtraEnvOverrides = []
    , useWin32CleanHack = False
    , setupCacheLock = Nothing
    , isInteractive = False
    , isMainLibOrExeComponent = True
    }

workingDir :: SetupScriptOptions -> FilePath
workingDir options = case useWorkingDir options of
  Just dir
    | let fp = getSymbolicPath dir
    , not $ null fp
    -> fp
  _ -> "."

-- | A @SetupRunner@ implements a 'SetupMethod'.
type SetupRunner kind =
  Verbosity
  -> SetupScriptOptions
  -> BuildType
  -> [String]
  -> SetupRunnerArgs kind
  -> IO (SetupRunnerRes kind)

-- | Prepare to build a package by configuring a 'SetupMethod'. The returned
-- 'Setup' object identifies the method. The 'SetupScriptOptions' may be changed
-- during the configuration process; the final values are given by
-- 'setupScriptOptions'.
getSetup
  :: Verbosity
  -> SetupScriptOptions
  -> Maybe PackageDescription
  -> Maybe (SetupMethod spec)
  -- ^ the in-library method, if the arguments permit one
  -> IO (Setup spec)
getSetup verbosity options mpkg mbLibraryMethod = do
  pkg <- maybe getPkg return mpkg
  let options' =
        options
          { useCabalVersion =
              intersectVersionRanges
                (useCabalVersion options)
                (orLaterVersion (mkVersion (cabalSpecMinimumLibraryVersion (specVersion pkg))))
          }
      -- We retain Configure only for the main library and executable components.
      -- For other components, we rewrite the buildType to Simple to skip the
      -- configure step.  This is because the configure step is not supported for
      -- other components.  Configure can only impact MainLib and Exe through
      -- .buildinfo files.
      buildType' = case (buildType pkg, isMainLibOrExeComponent options) of
        (Configure, False) -> Simple
        (bt, _) -> bt
  (version, method, options'', sourceFiles) <-
    chooseSetupMethod verbosity options' pkg buildType' mbLibraryMethod
  configureFiles <-
    if buildType' == Configure
      then configureScriptFiles verbosity mbWorkDir pkg
      else return []
  return Setup
    { setupMethod = method
    , setupScriptOptions = options''
    , setupVersion = version
    , setupBuildType = buildType'
    , setupPackage = pkg
    , setupMonitorFiles = configureFiles ++ sourceFiles
    }
  where
    mbWorkDir = useWorkingDir options
    getPkg =
      (tryFindPackageDesc verbosity mbWorkDir >>= readGenericPackageDescription verbosity mbWorkDir . relativeSymbolicPath)
        <&> packageDescription

-- | The @configure@ script of a package, and the templates (@*.in@) for it that
-- are listed in @extra-source-files@.
configureScriptFiles
  :: Verbosity
  -> Maybe (SymbolicPath CWD (Dir Pkg))
  -> PackageDescription
  -> IO [MonitorFilePath]
configureScriptFiles verbosity mbWorkDir pkg = do
  templates <-
    for (filter ((== ".in") . takeExtension . getSymbolicPath) (extraSrcFiles pkg)) $
      matchDirFileGlobWithDie verbosity (\_ _ -> return []) (specVersion pkg) mbWorkDir
  return $ map monitorFileHashed ("configure" : map getSymbolicPath (concat templates))

-- | Decide if we're going to be able to do a direct internal call to the
-- entry point in the Cabal library or if we're going to have to compile
-- and execute an external Setup.hs script.
chooseSetupMethod
  :: Verbosity
  -> SetupScriptOptions
  -> PackageDescription
  -> BuildType
  -> Maybe (SetupMethod spec)
  -- ^ the in-library method, if the arguments permit one
  -> IO (Version, SetupMethod spec, SetupScriptOptions, [MonitorFilePath])
chooseSetupMethod verbosity options pkg buildType' mbLibraryMethod =
  case mbLibraryMethod of
    Nothing -> externalMethod
    Just libraryMethod
      | buildType' == Custom
          || maybe False (cabalVersion /=) (useCabalSpecVersion options)
          || not (cabalVersion `withinRange` useCabalVersion options)
          || (buildType' == Hooks && not hasHooksMain) ->
          externalMethod
      | buildType' == Hooks -> do
          -- NB: needs 'hooksMain' available in Cabal to compile the external
          -- hooks executable, hence the 'not hasHooksMain' guard above.
          hooksFiles <- compileExternalExe verbosity options pkg buildType' WantHooks
          externalHooksABI <-
            externalSetupHooksABI verbosity $
              hooksProgFilePath (useWorkingDir options) (useDistPref options)
          let internalHooksABI = hooksVersion
          if externalHooksABI == internalHooksABI
            then do
              debug verbosity "Using in-library setup method with build-type Hooks."
              return (cabalVersion, libraryMethod, options, hooksFiles)
            else do
              debug verbosity "Hooks ABI mismatch; falling back to external setup method."
              externalMethod
      | otherwise -> do
          debug verbosity $ "Using in-library setup method with build-type " ++ show buildType'
          return (cabalVersion, libraryMethod, options, [])
  where
    hasHooksMain =
      case cabalLibFromOptions options of
        Just (v, _) -> v >= mkVersion [3, 17]
        Nothing     -> False
    externalMethod = do
      debug verbosity $ "Using external setup method with build-type " ++ show buildType'
      debug verbosity $ case useSetupDependencies options of
        ExplicitSetupDeps deps ->
          "Using explicit dependencies: "
            ++ show (map (prettyShow . snd) deps)
        ImplicitSetupDeps deps ->
          "Using implicit dependencies: "
            ++ show (map (prettyShow . snd) deps)
      (version, path, options', setupFiles) <-
        compileExternalExe verbosity options pkg buildType' WantSetup
      return (version, ExternalMethod (externalSetup options' buildType' version path), options', setupFiles)

runSetupMethod :: WithCallStack (Version -> SetupMethod UseGeneralSetup -> SetupRunner UseGeneralSetup)
runSetupMethod version (ExternalMethod ext) = externalSetupMethod version ext

-- | How to invoke an external @Setup@ executable for the package in
-- 'useWorkingDir'.
--
-- When possible, use @--working-dir@, as it leads to improved error messages
-- that are relative to the project directory, which is the most intuitive
-- for users.
--
-- For legacy build types (Custom, Make), always set the working directory of
-- the invoked process. This is a courtesy to avoid breaking old
-- @build-type: Custom@ packages that don't know about @--working-dir@.
externalSetup
  :: SetupScriptOptions
  -> BuildType
  -> Version
  -- ^ version of the Cabal library the @Setup@ executable was compiled against
  -> FilePath
  -- ^ path to the @Setup@ executable
  -> ExternalSetup
externalSetup options bt cabalLibVersion exe =
  case bt of
    Simple    -> invokeWithWorkingDirFlagIfSupported
    Hooks     -> invokeWithWorkingDirFlagIfSupported
    Configure -> invokeWithWorkingDirFlagIfSupported
    Custom    -> invokeInPackageDir
    Make      -> invokeInPackageDir
  where
    mbWorkDir = useWorkingDir options
    distPref = useDistPref options
    invokeWithWorkingDirFlagIfSupported
      | cabalLibVersion >= mkVersion [3, 13, 0] = invokeWithWorkingDirFlag
      | otherwise = invokeInPackageDir
    invokeWithWorkingDirFlag =
      ExternalSetup
        { externalSetupExe = exe
        , externalSetupCwd = Nothing
        , externalSetupGlobalArgs =
            commandShowOptions (globalCommand [])
              mempty { globalWorkingDir = maybeToFlag mbWorkDir }
        , externalSetupDistDir = interpretSymbolicPath mbWorkDir distPref
        }
    invokeInPackageDir =
      ExternalSetup
        { externalSetupExe = exe
        , externalSetupCwd = getSymbolicPath <$> mbWorkDir
        , externalSetupGlobalArgs = []
        , externalSetupDistDir = getSymbolicPath distPref
        }

-- | Run a configured 'Setup' with specific arguments.
runSetup
  :: Verbosity
  -> Setup UseGeneralSetup
  -> [String]
  -- ^ command-line arguments
  -> SetupRunnerArgs UseGeneralSetup
  -> IO (SetupRunnerRes UseGeneralSetup)
runSetup verbosity setup args0 setupArgs = do
  let method = setupMethod setup
      options = setupScriptOptions setup
      bt = setupBuildType setup
      args = verbosityHack (setupVersion setup) args0
  when (verbosityLevel verbosity >= Deafening {- avoid test if not debug -} && args /= args0) $
    infoNoWrap (verbosity { verbosityFlags = verbose }) $
      "Applied verbosity hack:\n"
        ++ "  Before: "
        ++ show args0
        ++ "\n"
        ++ "  After:  "
        ++ show args
        ++ "\n"
  runSetupMethod (setupVersion setup) method verbosity options bt args setupArgs

-- | Given the Cabal version, should we add @--extra-prog-path@ search dirs
-- to @PATH@?
--
-- Cabal 3.19 and later search the @--extra-prog-path@ directories before the
-- system @PATH@, so these directories don't need to be in @PATH@.
--
-- See Note [Program search paths] in "Distribution.Simple.Configure".
setupProgramSearchDirsInPATH :: Version -> [FilePath] -> [FilePath]
setupProgramSearchDirsInPATH ver dirs
  | ver < mkVersion [3, 19] = dirs
  | otherwise = []

-- | The 'ProgramDb' to use for the package the Setup script belongs to.
--
-- See Note [Program search paths] in "Distribution.Simple.Configure".
setupProgramDb
  :: Verbosity
  -> SetupScriptOptions
  -> [FilePath] -- ^ program search directories
  -> IO ProgramDb
setupProgramDb verbosity options searchDirs =
  prependProgramSearchPath verbosity searchDirs (useExtraEnvOverrides options) $
    setProgramSearchPath defaultProgramSearchPath (useProgramDb options)

-- | This is a horrible hack to make sure passing fancy verbosity
-- flags (e.g., @-v'info +callstack'@) doesn't break horribly on
-- old Setup.  We can't do it in 'filterConfigureFlags' because
-- verbosity applies to ALL commands.
verbosityHack :: Version -> [String] -> [String]
verbosityHack ver args0
  | ver >= mkVersion [2, 1] = args0
  | otherwise = go args0
  where
    go (('-' : 'v' : rest) : args)
      | Just rest' <- munch rest = ("-v" ++ rest') : go args
    go (('-' : '-' : 'v' : 'e' : 'r' : 'b' : 'o' : 's' : 'e' : '=' : rest) : args)
      | Just rest' <- munch rest = ("--verbose=" ++ rest') : go args
    go ("--verbose" : rest : args)
      | Just rest' <- munch rest = "--verbose" : rest' : go args
    go rest@("--" : _) = rest
    go (arg : args) = arg : go args
    go [] = []

    munch rest =
      case runReadE flagToVerbosity rest of
        Right v
          | ver < mkVersion [2, 0]
          , verboseHasFlags v ->
              -- We could preserve the prefix, but since we're assuming
              -- it's Cabal's verbosity flag, we can assume that
              -- any format is OK
              Just (showForCabal (verboseNoFlags v))
          | ver < mkVersion [2, 1]
          , isVerboseTimestamp v ->
              -- +timestamp wasn't yet available in Cabal-2.0.0
              Just (showForCabal (verboseNoTimestamp v))
        _ -> Nothing

-- | Run a command through a configured 'Setup'.
runSetupCommand
  :: Verbosity
  -> Setup UseGeneralSetup
  -> CommandUI flags
  -- ^ command definition
  -> flags
  -- ^ command flags
  -> [String]
  -- ^ extra command-line arguments
  -> SetupRunnerArgs UseGeneralSetup
  -> IO (SetupRunnerRes UseGeneralSetup)
runSetupCommand verbosity setup cmd flags extraArgs setupArgs =
  let args = commandName cmd : commandShowOptions cmd flags ++ extraArgs
  in runSetup verbosity setup args setupArgs

-- | Run a @Setup repl@ that writes multi-repl options files into a temporary
-- directory, then move these files into the given output directory, prefixed
-- with @-working-dir@ so that GHC resolves their relative paths against the
-- directory that the @Setup@ was run in.
withReplOptionsRelativeTo
  :: FilePath
  -- ^ working directory of the @Setup@ process
  -> FilePath
  -- ^ multi-repl output directory
  -> (FilePath -> IO a)
  -- ^ run @Setup repl@, writing options into the given directory
  -> IO a
withReplOptionsRelativeTo pkgDir outDir runSetupRepl =
  withTempDirectory outDir "setup-repl" $ \tmpDir -> do
    res <- runSetupRepl tmpDir
    unitFiles <- filter (/= "paths") <$> listDirectory tmpDir
    for_ unitFiles $ \unitFile -> do
      opts <- SBS.readFile (tmpDir </> unitFile)
      SBS.writeFile (outDir </> unitFile) $
        toUTF8BS (escapeArgs ["-working-dir", pkgDir]) <> opts
    let pathsDir = tmpDir </> "paths"
    hasPaths <- doesDirectoryExist pathsDir
    when hasPaths $ do
      createDirectoryIfMissing False (outDir </> "paths")
      pathFiles <- listDirectory pathsDir
      for_ pathFiles $ \pathFile ->
        renameFile (pathsDir </> pathFile) (outDir </> "paths" </> pathFile)
    return res

-- | Configure a 'Setup' and run a command in one step. The command flags
-- may depend on the Cabal library version in use.
setupWrapper
  :: forall setupSpec flags
  .  RightFlagsForPhase flags setupSpec
  => Verbosity
  -> SetupScriptOptions
  -> Maybe PackageDescription
  -> CommandUI flags
  -> (Version -> IO flags)
  -- ^ produce command flags given the Cabal library version
  -> (Version -> [String])
  -> SetupRunnerArgs setupSpec
  -> IO (SetupRunnerRes setupSpec)
setupWrapper verbosity options mpkg cmd getFlags getExtraArgs wrapperArgs = do
  setup <- getSetup verbosity options mpkg (inLibraryMethod wrapperArgs)
  let version = setupVersion setup
  flags <- getFlags version
  let
    verbHandles = verbosityHandles verbosity
    extraArgs = getExtraArgs version
  case setupMethod setup of
    ExternalMethod ext -> do
      let runExternal flags' =
            runSetupCommand verbosity setup{setupMethod = ExternalMethod ext}
              cmd flags' extraArgs NotInLibrary
      case wrapperArgs of
        InLibraryArgs (InLibraryPostConfigureArgs SReplPhase _)
          | Just pkgDir <- externalSetupCwd ext
          , Flag outDir <- replOptionsFlagOutput (replReplOptions flags)
          -> withReplOptionsRelativeTo pkgDir outDir $ \tmpDir ->
               runExternal flags
                 { replReplOptions =
                     (replReplOptions flags) { replOptionsFlagOutput = Flag tmpDir }
                 }
        _ -> runExternal flags
      return $ case wrapperArgs of
       NotInLibrary -> ()
       InLibraryArgs libArgs ->
         case libArgs of
           InLibraryConfigureArgs {} -> (Nothing, setupMonitorFiles setup)
           InLibraryPostConfigureArgs sPhase _ ->
             case sPhase of
               SBuildPhase    -> []
               SHaddockPhase  -> []
               SReplPhase     -> []
               SCopyPhase     -> ()
               SRegisterPhase -> ()
               STestPhase     -> ()
               SBenchPhase    -> ()
    LibraryMethod (InLibraryConfigureArgs elabSharedConfig elabReadyPkg ipiTVar) -> do
      -- Start from the project-level compiler ProgramDb with the default
      -- program search path; 'mkProgramDb' below prepends the search
      -- directories of the package. See (2) in Note [Constructing the ProgramDb].
      baseProgDb <- setupProgramDb verbosity options []
      setupProgDb <-
        -- Restore the unconfigured programs (see (1) in
        -- Note [Constructing the ProgramDb]), and apply the per-package
        -- user-supplied program paths and arguments with 'mkProgramDb'.
        mkProgramDb verbHandles flags $
          restoreCompilerProgDb (pkgConfigCompiler elabSharedConfig) builtinPrograms baseProgDb
      -- Read the project InstalledPackageIndex to avoid needing to query
      -- @ghc-pkg@ to obtain it.
      -- in Distribution.Client.ProjectBuilding.
      ipi <- readTVarIO ipiTVar
      lbi <-
        InLibrary.configure
          (InLibrary.libraryConfigureInputsFromElabPackage
             verbHandles
             (setupBuildType setup)
             setupProgDb
             elabSharedConfig
             elabReadyPkg
             ipi
             extraArgs
          )
          flags
      let mbWorkDir = useWorkingDir options
          distPref = useDistPref options
      -- Write the LocalBuildInfo to disk. This is needed, for instance, if we
      -- skip re-configuring; we retrieve the LocalBuildInfo stored on disk from
      -- the previous invocation of 'configure' and pass it to 'build'.
      writePersistBuildConfig mbWorkDir distPref lbi
      return (Just lbi, setupMonitorFiles setup)
    LibraryMethod (InLibraryPostConfigureArgs sPhase lbi) ->
      case sPhase of
        SBuildPhase    -> InLibrary.build    verbHandles flags lbi extraArgs
        SHaddockPhase  -> InLibrary.haddock  verbHandles flags lbi extraArgs
        SReplPhase     -> InLibrary.repl     verbHandles flags lbi extraArgs
        SCopyPhase     -> InLibrary.copy     verbHandles flags lbi extraArgs
        STestPhase     -> InLibrary.test     verbHandles flags lbi extraArgs
        SBenchPhase    -> InLibrary.bench    verbHandles flags lbi extraArgs
        SRegisterPhase -> InLibrary.register             flags lbi extraArgs

{- Note [Constructing the ProgramDb]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When using the in-library method for configuring a package, we want to start off
with the information cabal-install already has in hand, such as the compiler.
Specifically, we skip 'Cabal.Distribution.Simple.preConfigurePackage', which
includes the call to 'configCompilerEx'.

To obtain a program database with all the required information, we do a few
things:

  (1) We retrieve the compiler program database configured at the project
      level, which only contains configured programs (typically ghc, ghc-pkg,
      haddock, and toolchain programs such as ar, ld). On top of it, we restore
      as unconfigured entries the builtin programs (alex, happy, ...) and the
      programs associated to the compiler (see 'restoreCompilerProgDb').

      This serves three purposes:

        (a) The compiler programs (ghc, ghc-pkg, haddock, hsc2hs, ...) that were
            already configured at the project level appear in 'configuredProgs'.
            'mkProgramDb' keeps them unless the configuration of the package
            (e.g. a location for the program) leads to another program (see
            'reuseConfiguredPrograms'), so that the
            'configureAllKnownPrograms' call inside the Cabal per-package
            'configureFinal' only configures them again when needed, with their
            compiler-specific 'Program'. A build tool of the package of the
            same name replaces them: see (B) in Note [Program search paths]
            in Distribution.Simple.Configure.

        (b) Builtin preprocessors (e.g. alex, happy) are NOT configured at the
            project level; restoring them here means the call to
            'configureAllKnownPrograms' in 'configureFinal' can find them using
            the per-package search path (including 'extra-prog-path').

        (c) Compiler programs that were not found at the project level are
            looked for using the same logic as at the project level (e.g.
            hsc2hs next to ghc, gcc from the GHC settings file), rather than
            as plain builtin programs.

  (2) We replace the program search path of the compiler program database
      with the program search path of the package, which includes its build
      tools, as these may be used at compile time (e.g. with a Template Haskell
      splice). See Note [Program search paths] in Distribution.Simple.Configure.
-}

-- ------------------------------------------------------------

-- * 'invoke' function

-- ------------------------------------------------------------

-- | Run a @Setup@ executable.
invoke
  :: Verbosity
  -> Version
  -- ^ the version of Cabal the Setup uses
  -> ExternalSetup
  -> [String]
  -> SetupScriptOptions
  -> IO ()
invoke verbosity version ext args0 options = do
  info verbosity $ unwords (path : args)
  case useLoggingHandle options of
    Nothing -> return ()
    Just logHandle -> info verbosity $ "Redirecting build log to " ++ show logHandle

  -- See 'setupProgramSearchDirsInPATH'.
  progDb <-
    setupProgramDb verbosity options $
      setupProgramSearchDirsInPATH version (useProgramSearchDirs options)

  searchpath <-
    programSearchPathAsPATHVar $ getProgramSearchPath progDb

  env <-
    getEffectiveEnvironment $
      [ ("PATH", Just searchpath)
      , ("HASKELL_DIST_DIR", Just (externalSetupDistDir ext))
      ]
        ++ progOverrideEnv progDb

  let loggingHandle = maybe Inherit UseHandle (useLoggingHandle options)
      cp =
        (proc path args)
          { Process.cwd = externalSetupCwd ext
          , Process.env = env
          , Process.std_out = loggingHandle
          , Process.std_err = loggingHandle
          , Process.delegate_ctlc = isInteractive options
          }
  maybeExit $ rawSystemProc verbosity cp
  where
    path = externalSetupExe ext
    args = externalSetupGlobalArgs ext ++ args0

-- ------------------------------------------------------------

-- * External SetupMethod

-- ------------------------------------------------------------

externalSetupMethod :: WithCallStack (Version -> ExternalSetup -> SetupRunner UseGeneralSetup)
externalSetupMethod version ext verbosity options _ args NotInLibrary =
#ifndef mingw32_HOST_OS
  invoke
    verbosity
    version
    ext
    args
    options
#else
    -- See 'Note: win32 clean hack' above.
    if useWin32CleanHack options
      then invokeWithWin32CleanHack (externalSetupExe ext)
      else invoke' (externalSetupExe ext)
  where
    invoke' p = invoke verbosity version ext{externalSetupExe = p} args options

    invokeWithWin32CleanHack origPath = do
      info verbosity $ "Using the Win32 clean hack."
      -- Recursively removes the temp dir on exit.
      withTempDirectory (workingDir options) "cabal-tmp" $ \tmpDir ->
        bracket
          (moveOutOfTheWay tmpDir origPath)
          (\tmpPath -> maybeRestore origPath tmpPath)
          (\tmpPath -> invoke' tmpPath)

    moveOutOfTheWay tmpDir origPath = do
      let tmpPath = tmpDir </> takeFileName origPath
      Win32.moveFile origPath tmpPath
      return tmpPath

    maybeRestore origPath tmpPath = do
      let origPathDir = takeDirectory origPath
      origPathDirExists <- doesDirectoryExist origPathDir
      -- 'setup clean' didn't complete, 'dist/setup' still exists.
      when origPathDirExists $
        Win32.moveFile tmpPath origPath

#endif

useCachedSetupExecutable :: BuildType -> Bool
useCachedSetupExecutable bt =
  bt == Simple || bt == Configure

data ExternalExe = HooksExe | SetupExe
data WantedExternalExe (meth :: ExternalExe) where
  WantHooks :: WantedExternalExe HooksExe
  WantSetup :: WantedExternalExe SetupExe

compileExternalExe
  :: Verbosity
  -> SetupScriptOptions
  -> PackageDescription
  -> BuildType
  -> WantedExternalExe exe
  -> IO
      ( If
          (exe == HooksExe)
          [MonitorFilePath]
          (Version, FilePath, SetupScriptOptions, [MonitorFilePath])
      )
  -- ^ includes the source files of the package that the executable is made of
compileExternalExe verbosity options pkg bt wantedExe = do
  createDirectoryIfMissingVerbose verbosity True $ i (setupDir options)
  (cabalLibVersion, mCabalLibInstalledPkgId, options', scriptFiles) <-
    cabalLibVersionToUse verbosity options (package pkg) bt wantedExe
  debug verbosity $ "Using Cabal library version " ++ prettyShow cabalLibVersion
  (exePath, importedFiles) <-
    if useCachedSetupExecutable bt
      then
        (, []) <$> getCachedSetupExecutable
          verbosity
          platform
          (package pkg)
          bt
          options'
          cabalLibVersion
          mCabalLibInstalledPkgId
      else
        compileExe
          verbosity
          platform
          (package pkg)
          bt
          wantedExe
          options'
          cabalLibVersion
          mCabalLibInstalledPkgId

  -- Since useWorkingDir can change the relative path, the path argument must
  -- be turned into an absolute path. On some systems, runProcess' will take
  -- path as relative to the new working directory instead of the current
  -- working directory.
  exePath' <- tryCanonicalizePath exePath

  -- See 'Note: win32 clean hack' above.
#ifdef mingw32_HOST_OS
  -- setupProgFile may not exist if we're using a cached program
  setupProgFile' <- canonicalizePathNoThrow $ i (setupProgFile options)
  let win32CleanHackNeeded =
        (useWin32CleanHack options)
          -- Skip when a cached setup script is used.
          && setupProgFile' `equalFilePath` exePath'
#else
  let win32CleanHackNeeded = False
#endif
  let options'' = options'{useWin32CleanHack = win32CleanHackNeeded}
      sourceFiles = scriptFiles ++ importedFiles

  case wantedExe of
    WantHooks -> return sourceFiles
    WantSetup -> return (cabalLibVersion, exePath', options'', sourceFiles)
  where
    mbWorkDir = useWorkingDir options
    -- See Note [Symbolic paths] in Distribution.Utils.Path
    i :: SymbolicPathX allowAbs Pkg to -> FilePath
    i = interpretSymbolicPath mbWorkDir
    platform = fromMaybe buildPlatform (usePlatform options)

-- | Extract the Cabal library version from 'SetupScriptOptions' if it is
-- already determined: either by the solver via 'useSetupDependencies', or
-- directly via 'useCabalSpecVersion' (used for build-type: Custom packages
-- whose setup-depends does not include a transitive Cabal dependency).
cabalLibFromOptions
  :: SetupScriptOptions
  -> Maybe (Version, Maybe ComponentId)
cabalLibFromOptions options =
  case find (isCabalPkgId . snd) (setupDependencies (useSetupDependencies options)) of
    Just (unitId, pkgId) -> Just (pkgVersion pkgId, Just unitId)
    Nothing ->
      case useCabalSpecVersion options of
        Just version -> Just (version, Nothing)
        Nothing      -> Nothing

-- | Choose the version of Cabal to use if the setup script has a dependency
-- on Cabal. With v2 commands, 'cabalLibFromOptions' returns 'Just ...' and
-- we use that. With v1 commands, we fall back to a bunch of heuristics
-- (see 'v1CabalLibVersionToUse').
cabalLibVersionToUse
  :: Verbosity
  -> SetupScriptOptions
  -> PackageId
  -> BuildType
  -> WantedExternalExe exe
  -> IO (Version, Maybe ComponentId, SetupScriptOptions, [MonitorFilePath])
  -- ^ includes the result of 'updateSetupScript'
cabalLibVersionToUse verbosity options pkgId bt wantedExe =
  case cabalLibFromOptions options of
    Just (version, mUnitId) -> do
      scriptFiles <- updateSetupScript verbosity options version bt
      writeSetupVersionFile version
      return (version, mUnitId, options, scriptFiles)
    Nothing ->
      v1CabalLibVersionToUse verbosity options pkgId bt wantedExe
  where
    writeSetupVersionFile :: Version -> IO ()
    writeSetupVersionFile version =
      writeFile
        (interpretSymbolicPath (useWorkingDir options) (setupVersionFile options))
        (show version ++ "\n")

-- | Update a Setup.hs script, creating it if necessary. Returns the script of
-- the package that it comes from, if any.
updateSetupScript :: Verbosity -> SetupScriptOptions -> Version -> BuildType -> IO [MonitorFilePath]
updateSetupScript verbosity options _ Custom = do
  useHs <- doesFileExist customSetupHs
  useLhs <- doesFileExist customSetupLhs
  case (useHs, useLhs) of
    (False, False) -> dieWithException verbosity UpdateSetupScript
    (False, True) -> do
      srcNewer <- customSetupLhs `moreRecentFile` i (setupHs options)
      when srcNewer $
        runSimplePreProcessor ppUnlit customSetupLhs (i (setupHs options)) verbosity
      return $ monitorFileHashedSearchPath ["Setup.hs"] "Setup.lhs"
    (True, _) -> do
      when useLhs $
        notice verbosity "Setup.hs and Setup.lhs files are both present. Ignoring the latter."
      srcNewer <- customSetupHs `moreRecentFile` i (setupHs options)
      when srcNewer $
        copyFileVerbose verbosity customSetupHs (i (setupHs options))
      return [monitorFileHashed "Setup.hs"]
  where
    customSetupHs = workingDir options </> "Setup.hs"
    customSetupLhs = workingDir options </> "Setup.lhs"
    i = interpretSymbolicPath (useWorkingDir options)
updateSetupScript verbosity options cabalLibVersion Hooks = do
  unless (cabalLibVersion >= mkVersion [3, 14]) $
    die' verbosity $
      "Using 'build-type: Hooks' requires Cabal >= 3.14, but Cabal-"
        ++ prettyShow cabalLibVersion ++ " was selected."
  useHs <- doesFileExist setupHooksHs
  useLhs <- doesFileExist setupHooksLhs
  case (useHs, useLhs) of
    (False, False) ->
      die' verbosity "Using 'build-type: Hooks' but there is no SetupHooks.hs or SetupHooks.lhs file."
    (False, True) -> do
      runSimplePreProcessor ppUnlit setupHooksLhs (i (setupHooks options)) verbosity
      rewriteFiles
      return $ monitorFileHashedSearchPath ["SetupHooks.hs"] "SetupHooks.lhs"
    (True, _) -> do
      when useLhs $
        notice verbosity "Using 'build-type: Hooks' and SetupHooks.hs and SetupHooks.lhs files are both present. Ignoring the latter."
      copyFileVerbose verbosity setupHooksHs (i (setupHooks options))
      rewriteFiles
      return [monitorFileHashed "SetupHooks.hs"]
  where
    setupHooksHs = workingDir options </> "SetupHooks.hs"
    setupHooksLhs = workingDir options </> "SetupHooks.lhs"
    i = interpretSymbolicPath (useWorkingDir options)
    rewriteFiles = do
      rewriteFileLBS verbosity (i (setupHs options)) (buildTypeScript HooksSetupScript cabalLibVersion)
      rewriteFileLBS verbosity (i (hooksHs options)) hooksExeScript
updateSetupScript verbosity _ _ Make =
  die' verbosity "'build-type: Make' is no longer supported."
updateSetupScript verbosity options cabalLibVersion Simple =
  [] <$ rewriteFileLBS verbosity (i (setupHs options)) (buildTypeScript SimpleSetupScript cabalLibVersion)
  where
    i = interpretSymbolicPath (useWorkingDir options)
updateSetupScript verbosity options cabalLibVersion Configure =
  [] <$ rewriteFileLBS verbosity (i (setupHs options)) (buildTypeScript ConfigureSetupScript cabalLibVersion)
  where
    i = interpretSymbolicPath (useWorkingDir options)

-- | The build types for which we generate the @Setup.hs@ script ourselves.
data GeneratedSetupScript
  = SimpleSetupScript
  | ConfigureSetupScript
  | -- | Requires Cabal >= 3.14.
    HooksSetupScript

-- | The source code for a non-Custom 'Setup' executable.
buildTypeScript :: GeneratedSetupScript -> Version -> BS.ByteString
buildTypeScript bt cabalLibVersion = "{-# LANGUAGE NoImplicitPrelude #-}\n" <> case bt of
  SimpleSetupScript -> "import Distribution.Simple; main = defaultMain\n"
  ConfigureSetupScript
    | cabalLibVersion >= mkVersion [3, 14]
    -> "import Distribution.Simple; main = defaultMainWithSetupHooks autoconfSetupHooks\n"
    | cabalLibVersion >= mkVersion [1, 3, 10]
    -> "import Distribution.Simple; main = defaultMainWithHooks autoconfUserHooks\n"
    | otherwise
    -> "import Distribution.Simple; main = defaultMainWithHooks defaultUserHooks\n"
  HooksSetupScript ->
    "import Distribution.Simple; import SetupHooks; main = defaultMainWithSetupHooks setupHooks\n"

-- | The source code for an external hooks executable.
hooksExeScript :: BS.ByteString
hooksExeScript =
  "{-# LANGUAGE NoImplicitPrelude #-}\nimport Distribution.Simple.SetupHooks.HooksMain (hooksMain); import SetupHooks; main = hooksMain setupHooks\n"

-- | Figure out which compiler we are using to compile the Setup script.
configureCompiler
  :: Verbosity
  -> SetupScriptOptions
  -> IO (Compiler, ProgramDb, SetupScriptOptions)
configureCompiler verbosity options' = do
  (comp, progdb) <- case useCompiler options' of
    Just comp -> return (comp, useProgramDb options')
    Nothing -> do
      (comp, _, progdb) <-
        configCompilerEx
          (Just GHC)
          Nothing
          Nothing
          (useProgramDb options')
          verbosity
      return (comp, progdb)
  -- Whenever we need to call configureCompiler, we also need to access the
  -- package index, so let's cache it in SetupScriptOptions.
  index <- maybeGetInstalledPackages verbosity options' comp progdb
  return
    ( comp
    , progdb
    , options'
        { useCompiler = Just comp
        , usePackageIndex = Just index
        , useProgramDb = progdb
        }
    )

maybeGetInstalledPackages
  :: Verbosity
  -> SetupScriptOptions
  -> Compiler
  -> ProgramDb
  -> IO InstalledPackageIndex
maybeGetInstalledPackages verbosity options' comp progdb =
  case usePackageIndex options' of
    Just index -> return index
    Nothing ->
      getInstalledPackages
        verbosity
        comp
        (usePackageDB options')
        progdb

-- | Path to the setup exe cache directory and path to the cached setup
-- executable.
cachedSetupDirAndProg
  :: Platform
  -> BuildType
  -> SetupScriptOptions
  -> Version
  -> IO (FilePath, FilePath)
cachedSetupDirAndProg platform bt options' cabalLibVersion = do
  cacheDir <- defaultCacheDir
  let setupCacheDir = cacheDir </> "setup-exe-cache"
      cachedSetupProgFile =
        setupCacheDir
          </> ( "setup-"
                  ++ buildTypeString
                  ++ "-"
                  ++ cabalVersionString
                  ++ "-"
                  ++ platformString
                  ++ "-"
                  ++ compilerVersionString
              )
          <.> exeExtension buildPlatform
  return (setupCacheDir, cachedSetupProgFile)
  where
    buildTypeString = show bt
    cabalVersionString = "Cabal-" ++ prettyShow cabalLibVersion
    compilerVersionString =
      prettyShow $
        maybe buildCompilerId compilerId $
          useCompiler options'
    platformString = prettyShow platform

-- | Look up the executable in the cache; update the cache if the executable
-- is not found.
getCachedSetupExecutable
  :: Verbosity
  -> Platform
  -> PackageIdentifier
  -> BuildType
  -> SetupScriptOptions
  -> Version
  -> Maybe InstalledPackageId
  -> IO FilePath
getCachedSetupExecutable
  verbosity
  platform
  pkgId
  bt
  options'
  cabalLibVersion
  maybeCabalLibInstalledPkgId = do
    (setupCacheDir, cachedSetupProgFile) <-
      cachedSetupDirAndProg platform bt options' cabalLibVersion
    cachedSetupExists <- doesFileExist cachedSetupProgFile
    if cachedSetupExists
      then
        debug verbosity $
          "Found cached setup executable: " ++ cachedSetupProgFile
      else criticalSection' $ do
        -- The cache may have been populated while we were waiting.
        cachedSetupExists' <- doesFileExist cachedSetupProgFile
        if cachedSetupExists'
          then
            debug verbosity $
              "Found cached setup executable: " ++ cachedSetupProgFile
          else do
            debug verbosity "Setup executable not found in the cache."
            (src, _) <-
              compileExe
                verbosity
                platform
                pkgId
                bt
                WantSetup
                options'
                cabalLibVersion
                maybeCabalLibInstalledPkgId
            createDirectoryIfMissingVerbose verbosity True setupCacheDir
            installExecutableFile verbosity src cachedSetupProgFile
            -- Add the relevant PATH overrides for the package to the
            -- program database.
            setupProgDb
              <- setupProgramDb verbosity options' (useProgramSearchDirs options')
                   >>= configureAllKnownPrograms verbosity
            Strip.stripExe
              verbosity
              platform
              setupProgDb
              cachedSetupProgFile
    return cachedSetupProgFile
    where
      criticalSection' = maybe id criticalSection $ setupCacheLock options'

-- | Compile the Setup.hs. GHC decides whether there is anything to recompile.
-- Currently this is GHC only. It should really be generalised.
compileExe
  :: Verbosity
  -> Platform
  -> PackageIdentifier
  -> BuildType
  -> WantedExternalExe exe
  -> SetupScriptOptions
  -> Version
  -> Maybe ComponentId
  -> IO (FilePath, [MonitorFilePath])
compileExe verbosity platform pkgId bt wantedExe opts ver mbCompId =
  case wantedExe of
    WantHooks ->
      compileHooksScript verbosity platform pkgId opts ver mbCompId
    WantSetup ->
      compileSetupScript verbosity platform pkgId bt opts ver mbCompId

compileSetupScript
  :: Verbosity
  -> Platform
  -> PackageIdentifier
  -> BuildType
  -> SetupScriptOptions
  -> Version
  -> Maybe ComponentId
  -> IO (FilePath, [MonitorFilePath])
compileSetupScript verbosity platform pkgId bt opts ver mbCompId =
  compileSetupX "Setup"
    [setupHs opts] (setupProgFile opts)
    verbosity platform pkgId bt opts ver mbCompId

compileHooksScript
  :: Verbosity
  -> Platform
  -> PackageIdentifier
  -> SetupScriptOptions
  -> Version
  -> Maybe ComponentId
  -> IO (FilePath, [MonitorFilePath])
compileHooksScript verbosity platform pkgId opts ver mbCompId =
  compileSetupX "SetupHooks"
    [setupHooks opts, hooksHs opts] (hooksProgFile opts)
    verbosity platform pkgId Hooks opts ver mbCompId

setupDir :: SetupScriptOptions -> SymbolicPath Pkg (Dir setup)
setupDir opts = useDistPref opts Cabal.Path.</> makeRelativePathEx "setup"
setupVersionFile :: SetupScriptOptions -> SymbolicPath Pkg File
setupVersionFile opts = setupDir opts Cabal.Path.</> makeRelativePathEx ( "setup" <.> "version" )
setupHs, hooksHs, setupHooks, setupProgFile, hooksProgFile :: SetupScriptOptions -> SymbolicPath Pkg File
setupHs opts = setupDir opts Cabal.Path.</> makeRelativePathEx ( "setup" <.> "hs" )
hooksHs opts = setupDir opts Cabal.Path.</> makeRelativePathEx ( "hooks" <.> "hs" )
setupHooks opts = setupDir opts Cabal.Path.</> makeRelativePathEx ( "SetupHooks" <.> "hs" )
setupProgFile opts = setupDir opts Cabal.Path.</> makeRelativePathEx ( "setup" <.> exeExtension buildPlatform )
hooksProgFile opts = setupDir opts Cabal.Path.</> makeRelativePathEx ( "hooks" <.> exeExtension buildPlatform )

compileSetupX
  :: String
  -> [SymbolicPath Pkg File] -- input files
  -> SymbolicPath Pkg File   -- output file
  -> Verbosity
  -> Platform
  -> PackageIdentifier
  -> BuildType
  -> SetupScriptOptions
  -> Version
  -> Maybe ComponentId
  -> IO (FilePath, [MonitorFilePath])
compileSetupX
  what
  inPaths outPath
  verbosity
  platform
  pkgId
  bt
  options'
  cabalLibVersion
  maybeCabalLibInstalledPkgId = do
    debug verbosity $ "Compiling the " ++ what ++ " executable, if it is out of date..."
    (compiler, progdb, options'') <- configureCompiler verbosity options'
    pkgDbs <- traverse (traverse (makeRelativeToDirS mbWorkDir)) (coercePackageDBStack (usePackageDB options''))
    let cabalPkgid = PackageIdentifier (mkPackageName "Cabal") cabalLibVersion
        cabalDep =
          maybe
            []
            (\ipkgid -> [(ipkgid, cabalPkgid)])
            maybeCabalLibInstalledPkgId

        setupDeps = useSetupDependencies options'
        hideAllPackages = case setupDeps of
          ExplicitSetupDeps{} -> True
          ImplicitSetupDeps{} -> False

        selectedDeps = case setupDeps of
          ExplicitSetupDeps ds -> ds
          ImplicitSetupDeps ds
            | any (isCabalPkgId . snd) ds -> ds
            | otherwise -> ds ++ cabalDep
        addRenaming (ipid, _) =
          -- Assert 'DefUnitId' invariant
          ( Backpack.DefiniteUnitId (unsafeMkDefUnitId (newSimpleUnitId ipid))
          , defaultRenaming
          )
        cppMacrosFile = setupDir options' Cabal.Path.</> makeRelativePathEx "setup_macros.h"
        ghcOptions =
          mempty
            { -- Respect -v0, but don't crank up verbosity on GHC if
              -- Cabal verbosity is requested. For that, use
              -- --ghc-option=-v instead!
              ghcOptVerbosity = Flag $ min (verbosityLevel verbosity) Normal
            , ghcOptMode = Flag GhcModeMake
            , ghcOptInputFiles = toNubListR inPaths
            , ghcOptOutputFile = Flag outPath
            , ghcOptObjDir = Flag (setupDir options')
            , ghcOptHiDir = Flag (setupDir options')
            , ghcOptSourcePathClear = Flag True
            , ghcOptSourcePath = case bt of
                Custom -> toNubListR [sameDirectory]
                Hooks -> toNubListR [sameDirectory]
                _ -> mempty
            , ghcOptPackageDBs = pkgDbs
            , ghcOptHideAllPackages = Flag hideAllPackages
            , ghcOptCabal = Flag hideAllPackages
            , ghcOptPackages = toNubListR $ map addRenaming selectedDeps
            -- With 'useVersionMacros', use a version CPP macros .h file.
            , ghcOptCppIncludes =
                toNubListR
                  [ cppMacrosFile
                  | useVersionMacros options'
                  ]
            , ghcOptExtra = ["-threaded"]
            , ghcOptExtensions = toNubListR $
                [ Simple.DisableExtension Simple.ImplicitPrelude
                | not $ bt == Custom || any (isBasePkgId . snd) selectedDeps
                ]
                -- Pass -WNoImplicitPrelude to avoid depending on base
                -- when compiling a simple Setup.hs file.
            , ghcOptExtensionMap = Map.fromList . Simple.compilerExtensions $ compiler
            }
    -- Sanity check: if we generated Setup.hs ourselves (the non-Custom case),
    -- make sure we provide a Cabal dependency when building it.
    -- This allows us to report a custom message for #11416 instead of giving
    -- the user a confusing GHC error.
    when (hideAllPackages && bt /= Custom && not (any (isCabalPkgId . snd) selectedDeps)) $
      die' verbosity $ unwords
        [ "internal error: no Cabal library is available to compile the"
        , what
        , "executable for the"
        , prettyShow bt
        , "package"
        , prettyShow pkgId ++ "."
        ]
    when (useVersionMacros options') $
      rewriteFileEx verbosity (i cppMacrosFile) $
        generatePackageVersionMacros (pkgVersion pkgId) (map snd selectedDeps)
    let runGhc opts = do
          let ghcCmdLine = map Text.unpack (renderGhcOptions compiler platform opts)
          case useLoggingHandle options' of
            Nothing -> runDbProgramCwd verbosity mbWorkDir ghcProgram progdb ghcCmdLine
            -- If build logging is enabled, redirect compiler output to
            -- the log file.
            Just logHandle -> do
              output <-
                getDbProgramOutputCwd
                  verbosity
                  mbWorkDir
                  ghcProgram
                  progdb
                  ghcCmdLine
              hPutStr logHandle output
    runGhc ghcOptions
    importedFiles <-
      if bt `elem` [Custom, Hooks]
        then do
          relinked <- i outPath `moreRecentFile` i depsFile
          when relinked $
            runGhc
              ghcOptions
                { ghcOptMode = NoFlag
                , ghcOptOutputFile = NoFlag
                , ghcOptExtra = ["-M", "-dep-suffix", "", "-dep-makefile", Text.pack (getSymbolicPath depsFile)]
                }
          filterM (fmap not . isGenerated) . parseMakeDepend =<< Text.readFile (i depsFile)
        else return []
    return (i outPath, map monitorFileHashed importedFiles)
  where
    depsFile = outPath Cabal.Path.<.> "deps"
    isGenerated file = do
      dir <- makeAbsolute $ i (setupDir options')
      path <- makeAbsolute $ workingDir options' </> file
      return $ splitDirectories dir `isPrefixOf` splitDirectories path
    mbWorkDir = useWorkingDir options'
    -- See Note [Symbolic paths] in Distribution.Utils.Path
    i :: SymbolicPathX allowAbs Pkg to -> FilePath
    i = interpretSymbolicPath mbWorkDir

isCabalPkgId, isBasePkgId :: PackageIdentifier -> Bool
isCabalPkgId (PackageIdentifier pname _) = pname == mkPackageName "Cabal"
isBasePkgId (PackageIdentifier pname _) = pname == mkPackageName "base"

--------------------------------------------------------------------------------
-- THE FORSAKEN ZONE: v1-only logic
--
-- Hopefully we can get rid of all of this before long, simplifying this
-- annoyingly complex module.
--
-- These functions locate a Cabal library by searching the package databases.
-- They are reached whenever the 'SetupScriptOptions' do not already determine
-- one, i.e. when no Cabal library appears in 'useSetupDependencies' and
-- 'useCabalSpecVersion' is unset. In practice that is the v1 code path, which
-- leaves 'useCabalSpecVersion' unset; note that it is not the same thing as
-- 'ImplicitSetupDeps', which v1 uses only for packages without an explicit
-- @custom-setup@ stanza.

-- | **v1-only**
--
-- Fallback logic to find which Cabal library version to use: try the previously
-- saved version first, then search for available versions in the installed
-- package index, picking a "best" option heuristically.
v1CabalLibVersionToUse
  :: Verbosity
  -> SetupScriptOptions
  -> PackageId
  -> BuildType
  -> WantedExternalExe exe
  -> IO (Version, Maybe ComponentId, SetupScriptOptions, [MonitorFilePath])
v1CabalLibVersionToUse verbosity options pkgId bt wantedExe = do
  savedVer <- savedVersion
  case savedVer of
    Just version | version `withinRange` useCabalVersion options ->
      do
        scriptFiles <- updateSetupScript verbosity options version bt
        -- Does the previously compiled setup executable
        -- still exist and is it up-to date?
        useExisting <- canUseExistingSetup version
        if useExisting
          then do
            (_, mipkgid, options') <-
              if useCachedSetupExecutable bt
                then return (version, Nothing, options)
                else findInstalled options{useCabalVersion = thisVersion version}
            return (version, mipkgid, options', scriptFiles)
          else installedVersion
    _ -> installedVersion
  where
    platform = fromMaybe buildPlatform (usePlatform options)

    i :: SymbolicPath Pkg File -> FilePath
    i = interpretSymbolicPath (useWorkingDir options)

    writeSetupVersionFile :: Version -> IO ()
    writeSetupVersionFile version =
      writeFile (i (setupVersionFile options)) (show version ++ "\n")

    savedVersion :: IO (Maybe Version)
    savedVersion = do
      versionString <- readFile (i (setupVersionFile options)) `catchIO` \_ -> return ""
      case reads versionString of
        [(version, s)] | all isSpace s -> return (Just version)
        _ -> return Nothing

    canUseExistingSetup :: Version -> IO Bool
    canUseExistingSetup version =
      if useCachedSetupExecutable bt
        then do
          (_, cachedSetupProgFile) <- cachedSetupDirAndProg platform bt options version
          doesFileExist cachedSetupProgFile
        else case wantedExe of
          WantSetup ->
            (&&)
              <$> i (setupProgFile options) `existsAndIsMoreRecentThan` i (setupHs options)
              <*> i (setupProgFile options) `existsAndIsMoreRecentThan` i (setupVersionFile options)
          WantHooks ->
            (&&)
              <$> i (hooksProgFile options) `existsAndIsMoreRecentThan` i (setupHooks options)
              <*> i (hooksProgFile options) `existsAndIsMoreRecentThan` i (setupVersionFile options)

    installedVersion :: IO (Version, Maybe ComponentId, SetupScriptOptions, [MonitorFilePath])
    installedVersion = do
      (version, mipkgid, options') <- findInstalled options
      scriptFiles <- updateSetupScript verbosity options version bt
      writeSetupVersionFile version
      return (version, mipkgid, options', scriptFiles)

    findInstalled :: SetupScriptOptions -> IO (Version, Maybe ComponentId, SetupScriptOptions)
    findInstalled opts = do
      (comp, progdb, opts') <- configureCompiler verbosity opts
      installedCabalVersion verbosity pkgId bt opts' comp progdb

-- | **v1-only**
--
-- Find the version of the installed @Cabal@ package that satisfies the
-- version range in 'useCabalVersion'.
installedCabalVersion
  :: Verbosity
  -> PackageId
  -> BuildType
  -> SetupScriptOptions
  -> Compiler
  -> ProgramDb
  -> IO
      ( Version
      , Maybe InstalledPackageId
      , SetupScriptOptions
      )
installedCabalVersion _verbosity pkgId bt options' _ _
  | packageName pkgId == mkPackageName "Cabal"
      && bt == Custom =
      return (packageVersion pkgId, Nothing, options')
installedCabalVersion verbosity pkgId _bt options' compiler progdb = do
  index <- maybeGetInstalledPackages verbosity options' compiler progdb
  let cabalDepName = mkPackageName "Cabal"
      cabalDepVersion = useCabalVersion options'
      options'' = options'{usePackageIndex = Just index}
      pkgs = PackageIndex.lookupDependency index cabalDepName cabalDepVersion
  -- 'lookupDependency' never returns a version without any package, but
  -- the type does not say so.
  case nonEmpty [ (v, ipkginfo) | (v, ipkginfo : _) <- pkgs ] of
    Nothing ->
      dieWithException verbosity $ InstalledCabalVersion (packageName pkgId) (useCabalVersion options')
    Just pkgs' ->
      let ipkginfo = snd $ bestVersion fst pkgs'
       in return
            ( packageVersion ipkginfo
            , Just . IPI.installedComponentId $ ipkginfo
            , options''
            )

-- | **v1-only**
--
-- Pick the best version from a non-empty list, preferring the one that
-- matches or is closest to the currently running @cabal-install@\'s own
-- @Cabal@ library version.
bestVersion :: (a -> Version) -> NonEmpty a -> a
bestVersion f = firstMaximumBy (comparing (preference . f))
  where
    -- Like maximumBy, but picks the first maximum element instead of the
    -- last. In general, we expect the preferred version to go first in the
    -- list. For the default case, this has the effect of choosing the version
    -- installed in the user package DB instead of the global one. See #1463.
    --
    -- Note: firstMaximumBy could be written as just
    -- `maximumBy cmp . reverse`, but the problem is that the behaviour of
    -- maximumBy is not fully specified in the case when there is not a single
    -- greatest element.
    firstMaximumBy :: (a -> a -> Ordering) -> NonEmpty a -> a
    firstMaximumBy cmp (a0 :| as) = foldl' maxBy a0 as
      where
        maxBy x y = case cmp x y of GT -> x; EQ -> x; LT -> y

    preference version =
      ( sameVersion
      , sameMajorVersion
      , stableVersion
      , latestVersion
      )
      where
        sameVersion = version == cabalVersion
        sameMajorVersion = majorVersion version == majorVersion cabalVersion
        majorVersion = take 2 . versionNumbers
        stableVersion = case versionNumbers version of
          (_ : x : _) -> even x
          _ -> False
        latestVersion = version

-- End of v1-only logic
--------------------------------------------------------------------------------
