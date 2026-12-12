{-# LANGUAGE CPP #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE NamedFieldPuns #-}

-- | Handling project configuration, types.
module Distribution.Client.ProjectConfig.Types
  ( -- * Types for project config
    ProjectConfig (..)
  , ProjectConfigToParse (..)
  , ProjectConfigBuildOnly (..)
  , ProjectConfigShared (..)
  , ProjectConfigProvenance (..)
  , IndexStateSource (..)
  , withIndexStateSource
  , PackageConfig (..)
  , ProjectConfigs (..)
  , singletonProjectConfigs
  , projectSharedConfig
  , projectBuildOnlyConfig
  , PackageOptionTarget (..)
  , resolvePackageOption
  , ProjectFileParser (..)
  , defaultProjectFileParser

    -- * Resolving configuration
  , SolverSettings (..)
  , BuildTimeSettings (..)
  , ParStratX (..)
  , isParallelBuild
  , ParStrat

    -- * Extra useful Monoids
  , MapLast (..)
  , MapMappend (..)
  , SearchDirs (..)
  ) where

import Distribution.Client.Compat.Prelude
import Prelude ()

import qualified Data.ByteString.Char8 as BS
import Distribution.Client.BuildReports.Types
  ( ReportLevel (..)
  )
import Distribution.Client.Dependency.Types
  ( PreSolver
  )
import Distribution.Client.Targets
  ( UserConstraint
  )
import Distribution.Client.Types.AllowNewer (AllowNewer (..), AllowOlder (..))
import Distribution.Client.Types.Repo (LocalRepo, RemoteRepo)
import Distribution.Client.Types.SourceRepo (SourceRepoList)
import Distribution.Client.Types.WriteGhcEnvironmentFilesPolicy (WriteGhcEnvironmentFilesPolicy)

import Distribution.Client.IndexUtils.ActiveRepos
  ( ActiveRepos
  )
import Distribution.Client.IndexUtils.IndexState
  ( TotalIndexState
  )

import Distribution.Client.CmdInstall.ClientInstallFlags
  ( ClientInstallFlags (..)
  )

import Distribution.Solver.Types.ConstraintSource
import Distribution.Solver.Types.Settings

import Distribution.Package
  ( PackageId
  , PackageName
  , UnitId
  )
import Distribution.PackageDescription
  ( FlagAssignment
  )
import Distribution.Simple.Compiler
  ( Compiler
  , CompilerFlavor
  , DebugInfoLevel (..)
  , OptimisationLevel (..)
  , PackageDBCWD
  , ProfDetailLevel
  )
import Distribution.Simple.InstallDirs
  ( InstallDirs
  , PathTemplate
  )
import Distribution.Simple.Setup
  ( DumpBuildInfo (..)
  , Flag
  , HaddockTarget (..)
  , TestShowDetails (..)
  )
import Distribution.System
  ( Platform
  )
import Distribution.Types.PackageVersionConstraint
  ( PackageVersionConstraint
  )
import Distribution.Utils.NubList
  ( NubList
  )
import Distribution.Version
  ( Version
  )

import qualified Data.Map as Map
import Data.Monoid (Dual (..))
import Data.Text (Text)
import Distribution.Simple.Flag (flagToMaybe)
import Distribution.Solver.Types.ProjectConfigPath (ProjectConfigPath)
import Distribution.Types.ParStrat
import Distribution.Verbosity (VerbosityFlags)

-------------------------------
-- Project config types
--

-- | The project configuration is configuration that is parsed but parse
-- configuration may import more configuration. Holds the unparsed contents of
-- an imported file contributing to the project config.
newtype ProjectConfigToParse = ProjectConfigToParse BS.ByteString

-- | This type corresponds directly to what can be written in the
-- @cabal.project@ file. Other sources of configuration can also be injected
-- into this type, such as the user-wide config file and the
-- command line of @cabal configure@ or @cabal build@.
--
-- Since it corresponds to the external project file it is an instance of
-- 'Monoid' and all the fields can be empty. This also means there has to
-- be a step where we resolve configuration. At a minimum resolving means
-- applying defaults but it can also mean merging information from multiple
-- sources. For example for package-specific configuration the project file
-- can specify configuration that applies to all local packages, and then
-- additional configuration for a specific package.
--
-- Future directions: multiple profiles, conditionals. If we add these
-- features then the gap between configuration as written in the config file
-- and resolved settings we actually use will become even bigger.
data ProjectConfig = ProjectConfig
  { projectPackages :: [Text]
  -- ^ Packages in this project, including local dirs, local .cabal files
  -- local and remote tarballs. When these are file globs, they must
  -- match at least one package.
  , projectPackagesOptional :: [Text]
  -- ^ Like 'projectConfigPackageGlobs' but /optional/ in the sense that
  -- file globs are allowed to match nothing. The primary use case for
  -- this is to be able to say @optional-packages: */@ to automagically
  -- pick up deps that we unpack locally without erroring when
  -- there aren't any.
  , projectPackagesRepo :: [SourceRepoList]
  -- ^ Packages in this project from remote source repositories.
  , projectPackagesNamed :: [PackageVersionConstraint]
  -- ^ Packages in this project from hackage repositories.
  , -- See respective types for an explanation of what these
    -- values are about:
    projectConfigBuildOnly :: ProjectConfigBuildOnly
  , projectConfigShared :: ProjectConfigShared
  , projectConfigProvenance :: Set ProjectConfigProvenance
  , projectConfigAllPackages :: PackageConfig
  -- ^ Configuration to be applied to *all* packages,
  -- whether named in `cabal.project` or not.
  , projectConfigLocalPackages :: PackageConfig
  -- ^ Configuration to be applied to *local* packages; i.e.,
  -- any packages which are explicitly named in `cabal.project`.
  , projectConfigSpecificPackage :: MapMappend PackageName PackageConfig
  }
  deriving (Eq, Show, Generic)
  deriving (Semigroup, Monoid) via Generically ProjectConfig

-- | A stack of 'ProjectConfig's, with later ones overriding earlier ones.
--
-- In order:
--
--  - the user-wide @cabal/config@ file,
--  - @cabal.project@ (including its imports),
--  - @cabal.project.freeze@,
--  - @cabal.project.local@,
--  - command-line arguments.
newtype ProjectConfigs = ProjectConfigs
  { projectConfigs :: NonEmpty ProjectConfig
  }
  deriving (Eq, Show, Generic)
  deriving (Semigroup) via NonEmpty ProjectConfig

-- | The configuration of a project that has a single configuration source.
singletonProjectConfigs :: ProjectConfig -> ProjectConfigs
singletonProjectConfigs config = ProjectConfigs (config :| [])

-- | The settings of a project that are shared by all its packages. A later
-- configuration source takes precedence over an earlier one.
projectSharedConfig :: ProjectConfigs -> ProjectConfigShared
projectSharedConfig (ProjectConfigs configs) = foldMap projectConfigShared configs

-- | The settings of a project that only affect how it is built. A later
-- configuration source takes precedence over an earlier one.
projectBuildOnlyConfig :: ProjectConfigs -> ProjectConfigBuildOnly
projectBuildOnlyConfig (ProjectConfigs configs) = foldMap projectConfigBuildOnly configs

-- | Which packages an option applies to.
data PackageOptionTarget
  = -- | All packages: options given in a @package *@ stanza or in the
    -- user-wide configuration file.
    AnyPackage
  | -- | All local packages: options given at the top level of a project file
    -- or on the command line. Also includes 'AnyPackage'.
    AnyLocalPackage
  | -- | A local package: options given in its @package name@ stanza.
    -- Also includes 'AnyLocalPackage'.
    LocalPackage PackageName
  | -- | A non-local package: options given in its @package name@ stanza.
    -- Also includes 'AnyPackage'.
    NonLocalPackage PackageName

-- | The value of a per-package option for the given packages: the values
-- that the project configuration gives for it, combined in order of
-- increasing precedence. A later configuration source takes precedence over
-- an earlier one, and within one source the most specific stanza takes
-- precedence (@package name@ over the top level over @package *@).
--
-- For an option with a single value (e.g. a 'Flag'), the value with the
-- highest precedence wins.
resolvePackageOption
  :: Monoid m
  => ProjectConfigs
  -> PackageOptionTarget
  -> (PackageConfig -> m)
  -> m
resolvePackageOption (ProjectConfigs configs) target option =
  foldMap optionInSource configs
  where
    optionInSource
      ProjectConfig
        { projectConfigAllPackages
        , projectConfigLocalPackages
        , projectConfigSpecificPackage
        } =
        option projectConfigAllPackages
          <> case target of
            AnyPackage -> mempty
            AnyLocalPackage -> option projectConfigLocalPackages
            LocalPackage pkgname -> option projectConfigLocalPackages <> specific pkgname
            NonLocalPackage pkgname -> specific pkgname
        where
          specific pkgname =
            foldMap option (Map.lookup pkgname (getMapMappend projectConfigSpecificPackage))

-- | That part of the project configuration that only affects /how/ we build
-- and not the /value/ of the things we build. This means this information
-- does not need to be tracked for changes since it does not affect the
-- outcome.
data ProjectConfigBuildOnly = ProjectConfigBuildOnly
  { projectConfigVerbosity :: Flag VerbosityFlags
  , projectConfigDryRun :: Flag Bool
  , projectConfigOnlyDeps :: Flag Bool
  , projectConfigOnlyDownload :: Flag Bool
  , projectConfigSummaryFile :: NubList PathTemplate
  , projectConfigLogFile :: Flag PathTemplate
  , projectConfigBuildReports :: Flag ReportLevel
  , projectConfigReportPlanningFailure :: Flag Bool
  , projectConfigSymlinkBinDir :: Flag FilePath
  , projectConfigNumJobs :: Flag (Maybe Int)
  -- ^ Use 'Just n' for number of jobs, 'Nothing' for number of jobs equal to the number of CPUs and 'NoFlag' if flag is not given.
  , projectConfigUseSemaphore :: Flag Bool
  , projectConfigKeepGoing :: Flag Bool
  , projectConfigOfflineMode :: Flag Bool
  , projectConfigKeepTempFiles :: Flag Bool
  , projectConfigHttpTransport :: Flag Text
  , projectConfigIgnoreExpiry :: Flag Bool
  , projectConfigCacheDir :: Flag FilePath
  , projectConfigLogsDir :: Flag FilePath
  , projectConfigClientInstallFlags :: ClientInstallFlags
  , projectConfigBuildTimings :: Flag Bool
  }
  deriving (Eq, Show, Generic)
  deriving (Semigroup, Monoid) via Generically ProjectConfigBuildOnly

-- | Project configuration that is shared between all packages in the project.
-- In particular this includes configuration that affects the solver.
data ProjectConfigShared = ProjectConfigShared
  { projectConfigDistDir :: Flag FilePath
  , projectConfigConfigFile :: Flag FilePath
  , projectConfigProjectDir :: Flag FilePath
  , projectConfigProjectFile :: Flag FilePath
  , projectConfigProjectFileParser :: Flag ProjectFileParser
  , projectConfigIgnoreProject :: Flag Bool
  , projectConfigHcFlavor :: Flag CompilerFlavor
  , projectConfigHcPath :: Flag FilePath
  , projectConfigHcPkg :: Flag FilePath
  , projectConfigHaddockIndex :: Flag PathTemplate
  , -- Only makes sense for manual mode, not --local mode
    -- too much control!
    -- projectConfigUserInstall       :: Flag Bool,

    projectConfigInstallDirs :: InstallDirs (Flag PathTemplate)
  , projectConfigPackageDBs :: [Maybe PackageDBCWD]
  , -- configuration used both by the solver and other phases
    projectConfigRemoteRepos :: NubList RemoteRepo
  -- ^ Available Hackage servers.
  , projectConfigLocalNoIndexRepos :: NubList LocalRepo
  , projectConfigActiveRepos :: Flag ActiveRepos
  , projectConfigIndexState :: Flag TotalIndexState
  , projectConfigIndexStateSources :: [(IndexStateSource, TotalIndexState)]
  -- ^ Every @index-state@ that was set, together with where it came from,
  -- in the order the configurations were merged. The last one wins (it is
  -- the one in 'projectConfigIndexState'). Kept so that we can warn when
  -- they disagree.
  , projectConfigStoreDir :: Flag FilePath
  , -- solver configuration
    projectConfigConstraints :: [(UserConstraint, ConstraintSource)]
  , projectConfigPreferences :: [PackageVersionConstraint]
  , projectConfigCabalVersion :: Flag Version -- TODO: [required eventually] unused
  , projectConfigSolver :: Flag PreSolver
  , projectConfigAllowOlder :: Maybe AllowOlder
  , projectConfigAllowNewer :: Maybe AllowNewer
  , projectConfigWriteGhcEnvironmentFilesPolicy
      :: Flag WriteGhcEnvironmentFilesPolicy
  , projectConfigMaxBackjumps :: Flag Int
  , projectConfigReorderGoals :: Flag ReorderGoals
  , projectConfigCountConflicts :: Flag CountConflicts
  , projectConfigFineGrainedConflicts :: Flag FineGrainedConflicts
  , projectConfigMinimizeConflictSet :: Flag MinimizeConflictSet
  , projectConfigStrongFlags :: Flag StrongFlags
  , projectConfigAllowBootLibInstalls :: Flag AllowBootLibInstalls
  , projectConfigOnlyConstrained :: Flag OnlyConstrained
  , projectConfigPerComponent :: Flag Bool
  , projectConfigIndependentGoals :: Flag IndependentGoals
  , projectConfigPreferVersion :: Flag PreferVersion
  , projectConfigProgPathExtra :: NubList FilePath
  , projectConfigMultiRepl :: Flag Bool
  -- More things that only make sense for manual mode, not --local mode
  -- too much control!
  -- projectConfigShadowPkgs        :: Flag Bool,
  -- projectConfigReinstall         :: Flag Bool,
  -- projectConfigAvoidReinstalls   :: Flag Bool,
  -- projectConfigOverrideReinstall :: Flag Bool,
  -- projectConfigUpgradeDeps       :: Flag Bool
  }
  deriving (Eq, Show, Generic)
  deriving (Semigroup, Monoid) via Generically ProjectConfigShared

data ProjectFileParser
  = LegacyParser
  | ParsecParser
  | FallbackParser
  | CompareParser
  deriving (Eq, Show, Generic)

instance NFData ProjectFileParser

defaultProjectFileParser :: ProjectFileParser
#ifdef LEGACY_COMPARISON
defaultProjectFileParser = CompareParser
#else
defaultProjectFileParser = FallbackParser
#endif

-- | Specifies the provenance of project configuration, whether defaults were
-- used or if the configuration was read from an explicit file path.
data ProjectConfigProvenance
  = -- | The configuration is implicit due to no explicit configuration
    -- being found. See 'Distribution.Client.ProjectConfig.readProjectConfig'
    -- for how implicit configuration is determined.
    Implicit
  | -- | The path the project configuration was explicitly read from.
    -- | The configuration was explicitly read from the specified 'ProjectConfigPath'.
    Explicit ProjectConfigPath
  deriving (Eq, Ord, Show, Generic)

-- | Where an @index-state@ value was set.
data IndexStateSource
  = -- | Given with @--index-state@ on the command line.
    IndexStateFromCommandLine
  | -- | Set in a project configuration file, possibly one that is imported.
    IndexStateFromProjectFile ProjectConfigPath
  deriving (Eq, Show, Generic)

-- | Record where the @index-state@ in this configuration (if there is one)
-- was set. Call this on the configuration read from a single source.
withIndexStateSource :: IndexStateSource -> ProjectConfigShared -> ProjectConfigShared
withIndexStateSource source shared =
  shared
    { projectConfigIndexStateSources =
        [ (source, indexState)
        | Just indexState <- [flagToMaybe (projectConfigIndexState shared)]
        ]
    }

-- | Project configuration that is specific to each package, that is where we
-- can in principle have different values for different packages in the same
-- project.
data PackageConfig = PackageConfig
  { packageConfigProgramPaths :: MapLast String FilePath
  , packageConfigProgramArgs :: MapMappend String [String]
  , packageConfigProgramPathExtra :: SearchDirs (NubList FilePath)
  , packageConfigFlagAssignment :: FlagAssignment
  , packageConfigVanillaLib :: Flag Bool
  , packageConfigSharedLib :: Flag Bool
  , packageConfigStaticLib :: Flag Bool
  , packageConfigBytecodeLib :: Flag Bool
  , packageConfigDynExe :: Flag Bool
  , packageConfigFullyStaticExe :: Flag Bool
  , packageConfigProf :: Flag Bool -- TODO: [code cleanup] sort out
  , packageConfigProfLib :: Flag Bool --      this duplication
  , packageConfigProfShared :: Flag Bool
  , packageConfigProfExe :: Flag Bool --      and consistency
  , packageConfigProfDetail :: Flag ProfDetailLevel
  , packageConfigProfLibDetail :: Flag ProfDetailLevel
  , packageConfigConfigureArgs :: [Text]
  , packageConfigOptimization :: Flag OptimisationLevel
  , packageConfigProgPrefix :: Flag PathTemplate
  , packageConfigProgSuffix :: Flag PathTemplate
  , packageConfigExtraLibDirs :: SearchDirs [FilePath]
  , packageConfigExtraLibDirsStatic :: SearchDirs [FilePath]
  , packageConfigExtraFrameworkDirs :: SearchDirs [FilePath]
  , packageConfigExtraIncludeDirs :: SearchDirs [FilePath]
  , packageConfigGHCiLib :: Flag Bool
  , packageConfigSplitSections :: Flag Bool
  , packageConfigSplitObjs :: Flag Bool
  , packageConfigStripExes :: Flag Bool
  , packageConfigStripLibs :: Flag Bool
  , packageConfigTests :: Flag Bool
  , packageConfigBenchmarks :: Flag Bool
  , packageConfigCoverage :: Flag Bool
  , packageConfigRelocatable :: Flag Bool
  , packageConfigDebugInfo :: Flag DebugInfoLevel
  , packageConfigDumpBuildInfo :: Flag DumpBuildInfo
  , packageConfigRunTests :: Flag Bool -- TODO: [required eventually] use this
  , packageConfigDocumentation :: Flag Bool -- TODO: [required eventually] use this
  -- Haddock options
  , packageConfigHaddockHoogle :: Flag Bool -- TODO: [required eventually] use this
  , packageConfigHaddockHtml :: Flag Bool -- TODO: [required eventually] use this
  , packageConfigHaddockHtmlLocation :: Flag Text -- TODO: [required eventually] use this
  , packageConfigHaddockForeignLibs :: Flag Bool -- TODO: [required eventually] use this
  , packageConfigHaddockExecutables :: Flag Bool -- TODO: [required eventually] use this
  , packageConfigHaddockTestSuites :: Flag Bool -- TODO: [required eventually] use this
  , packageConfigHaddockBenchmarks :: Flag Bool -- TODO: [required eventually] use this
  , packageConfigHaddockInternal :: Flag Bool -- TODO: [required eventually] use this
  , packageConfigHaddockCss :: Flag FilePath -- TODO: [required eventually] use this
  , packageConfigHaddockLinkedSource :: Flag Bool -- TODO: [required eventually] use this
  , packageConfigHaddockQuickJump :: Flag Bool -- TODO: [required eventually] use this
  , packageConfigHaddockHscolourCss :: Flag FilePath -- TODO: [required eventually] use this
  , packageConfigHaddockContents :: Flag PathTemplate -- TODO: [required eventually] use this
  , packageConfigHaddockIndex :: Flag PathTemplate -- TODO: [required eventually] use this
  , packageConfigHaddockBaseUrl :: Flag Text -- TODO: [required eventually] use this
  , packageConfigHaddockResourcesDir :: Flag Text -- TODO: [required eventually] use this
  , packageConfigHaddockOutputDir :: Flag FilePath -- TODO: [required eventually] use this
  , packageConfigHaddockUseUnicode :: Flag Bool -- TODO: [required eventually] use this
  , packageConfigHaddockForHackage :: Flag HaddockTarget
  , -- Test options
    packageConfigTestHumanLog :: Flag PathTemplate
  , packageConfigTestMachineLog :: Flag PathTemplate
  , packageConfigTestShowDetails :: Flag TestShowDetails
  , packageConfigTestKeepTix :: Flag Bool
  , packageConfigTestWrapper :: Flag FilePath
  , packageConfigTestFailWhenNoTestSuites :: Flag Bool
  , packageConfigTestTestOptions :: [PathTemplate]
  , -- Benchmark options
    packageConfigBenchmarkOptions :: [PathTemplate]
  }
  deriving (Eq, Show, Generic)
  deriving (Semigroup, Monoid) via Generically PackageConfig

instance Binary ProjectConfig
instance Binary ProjectConfigs
instance Binary ProjectConfigBuildOnly
instance Binary ProjectConfigShared
instance Binary ProjectConfigProvenance
instance Binary IndexStateSource
instance Binary PackageConfig
instance Binary ProjectFileParser

instance Structured ProjectConfig
instance Structured ProjectConfigs
instance Structured ProjectConfigBuildOnly
instance Structured ProjectConfigShared
instance Structured ProjectConfigProvenance
instance Structured IndexStateSource
instance Structured PackageConfig
instance Structured ProjectFileParser

instance NFData ProjectConfigToParse where
  rnf (ProjectConfigToParse bs) = rnf bs

instance NFData ProjectConfig
instance NFData ProjectConfigs
instance NFData ProjectConfigBuildOnly
instance NFData ProjectConfigShared
instance NFData IndexStateSource

instance NFData ProjectConfigProvenance where
  rnf Implicit = ()
  rnf (Explicit path) = rnf path

instance NFData PackageConfig

-- | Newtype wrapper for 'Map' that provides a 'Monoid' instance that takes
-- the last value rather than the first value for overlapping keys.
newtype MapLast k v = MapLast {getMapLast :: Map k v}
  deriving (Eq, Show, Functor, Generic, Binary)

instance (Structured k, Structured v) => Structured (MapLast k v)

instance (NFData k, NFData v) => NFData (MapLast k v)

instance Ord k => Monoid (MapLast k v) where
  mempty = MapLast Map.empty

instance Ord k => Semigroup (MapLast k v) where
  MapLast a <> MapLast b = MapLast $ Map.union b a

-- rather than Map.union which is the normal Map monoid instance

-- | Newtype wrapper for 'Map' that provides a 'Semigroup' instance that
-- combines values of overlapping keys with `(<>)` rather than taking the first.
newtype MapMappend k v = MapMappend {getMapMappend :: Map k v}
  deriving (Eq, Show, Functor, Generic, Binary)

instance (Structured k, Structured v) => Structured (MapMappend k v)

instance (NFData k, NFData v) => NFData (MapMappend k v)

instance (Semigroup v, Ord k) => Monoid (MapMappend k v) where
  mempty = MapMappend Map.empty

instance (Semigroup v, Ord k) => Semigroup (MapMappend k v) where
  MapMappend a <> MapMappend b = MapMappend (Map.unionWith (<>) a b)

-- | Directories to search, in the order in which they are searched.
--
-- '<>' puts the directories of its second argument first. The values given
-- for a per-package option are combined in order of increasing precedence
-- (see 'resolvePackageOption'), so the directories of the setting with the
-- highest precedence are searched first.
newtype SearchDirs dirs = SearchDirs {getSearchDirs :: dirs}
  deriving (Eq, Show, Functor, Generic, Binary)
  deriving (Semigroup, Monoid) via Dual dirs

instance Structured dirs => Structured (SearchDirs dirs)

instance NFData dirs => NFData (SearchDirs dirs)

-- rather than Map.union which is the normal Map monoid instance

----------------------------------------
-- Resolving configuration to settings
--

-- | Resolved configuration for the solver. The idea is that this is easier to
-- use than the raw configuration because in the raw configuration everything
-- is optional (monoidial). In the 'BuildTimeSettings' every field is filled
-- in, if only with the defaults.
--
-- Use 'resolveSolverSettings' to make one from the project config (by
-- applying defaults etc).
data SolverSettings = SolverSettings
  { solverSettingRemoteRepos :: [RemoteRepo]
  -- ^ Available Hackage servers.
  , solverSettingLocalNoIndexRepos :: [LocalRepo]
  , solverSettingConstraints :: [(UserConstraint, ConstraintSource)]
  , solverSettingPreferences :: [PackageVersionConstraint]
  , solverSettingFlagAssignments :: Map PackageName FlagAssignment
  -- ^ The flag assignment of each local package and of each package with a
  -- @package@ stanza (see 'resolvePackageOption').
  , solverSettingCabalVersion :: Maybe Version -- TODO: [required eventually] unused
  , solverSettingSolver :: PreSolver
  , solverSettingAllowOlder :: AllowOlder
  , solverSettingAllowNewer :: AllowNewer
  , solverSettingMaxBackjumps :: Maybe Int
  , solverSettingReorderGoals :: ReorderGoals
  , solverSettingCountConflicts :: CountConflicts
  , solverSettingFineGrainedConflicts :: FineGrainedConflicts
  , solverSettingMinimizeConflictSet :: MinimizeConflictSet
  , solverSettingStrongFlags :: StrongFlags
  , solverSettingAllowBootLibInstalls :: AllowBootLibInstalls
  , solverSettingOnlyConstrained :: OnlyConstrained
  , solverSettingIndexState :: Maybe TotalIndexState
  , solverSettingIndexStateSources :: [(IndexStateSource, TotalIndexState)]
  , solverSettingActiveRepos :: Maybe ActiveRepos
  , solverSettingIndependentGoals :: IndependentGoals
  , solverSettingPreferVersion :: PreferVersion
  -- Things that only make sense for manual mode, not --local mode
  -- too much control!
  -- solverSettingShadowPkgs        :: Bool,
  -- solverSettingReinstall         :: Bool,
  -- solverSettingAvoidReinstalls   :: Bool,
  -- solverSettingOverrideReinstall :: Bool,
  -- solverSettingUpgradeDeps       :: Bool
  }
  deriving (Eq, Show, Generic)

instance Binary SolverSettings
instance NFData SolverSettings
instance Structured SolverSettings

-- | Resolved configuration for things that affect how we build and not the
-- value of the things we build. The idea is that this is easier to use than
-- the raw configuration because in the raw configuration everything is
-- optional (monoidial). In the 'BuildTimeSettings' every field is filled in,
-- if only with the defaults.
--
-- Use 'resolveBuildTimeSettings' to make one from the project config (by
-- applying defaults etc).
data BuildTimeSettings = BuildTimeSettings
  { buildSettingDryRun :: Bool
  , buildSettingOnlyDeps :: Bool
  , buildSettingOnlyDownload :: Bool
  , buildSettingSummaryFile :: [PathTemplate]
  , buildSettingLogFile
      :: Maybe
          ( Compiler
            -> Platform
            -> PackageId
            -> UnitId
            -> FilePath
          )
  , buildSettingLogVerbosity :: Verbosity
  , buildSettingBuildReports :: ReportLevel
  , buildSettingReportPlanningFailure :: Bool
  , buildSettingSymlinkBinDir :: [FilePath]
  , buildSettingNumJobs :: ParStratInstall
  , buildSettingKeepGoing :: Bool
  , buildSettingOfflineMode :: Bool
  , buildSettingKeepTempFiles :: Bool
  , buildSettingRemoteRepos :: [RemoteRepo]
  , buildSettingLocalNoIndexRepos :: [LocalRepo]
  , buildSettingCacheDir :: FilePath
  , buildSettingHttpTransport :: Maybe Text
  , buildSettingIgnoreExpiry :: Bool
  , buildSettingProgPathExtra :: [FilePath]
  , buildSettingHaddockOpen :: Bool
  , buildSettingHaddockProgramPaths :: [(String, FilePath)]
  -- ^ Program locations for running @haddock@ on every package.
  , buildSettingHaddockProgramArgs :: [(String, [String])]
  -- ^ Program arguments for running @haddock@ on every package.
  , buildSettingBuildTimings :: Bool
  }
  deriving (Generic)

-- | This instance avoids the deepseq deprecation of @NFData (a -> b)@ triggered
-- by buildSettingLogFile the alternative @instance NFData BuildTimeSettings@.
instance NFData BuildTimeSettings where
  rnf
    BuildTimeSettings
      { buildSettingDryRun
      , buildSettingOnlyDeps
      , buildSettingOnlyDownload
      , buildSettingSummaryFile
      , buildSettingLogFile
      , buildSettingLogVerbosity
      , buildSettingBuildReports
      , buildSettingReportPlanningFailure
      , buildSettingSymlinkBinDir
      , buildSettingNumJobs
      , buildSettingKeepGoing
      , buildSettingOfflineMode
      , buildSettingKeepTempFiles
      , buildSettingRemoteRepos
      , buildSettingLocalNoIndexRepos
      , buildSettingCacheDir
      , buildSettingHttpTransport
      , buildSettingIgnoreExpiry
      , buildSettingProgPathExtra
      , buildSettingHaddockOpen
      , buildSettingHaddockProgramPaths
      , buildSettingHaddockProgramArgs
      , buildSettingBuildTimings
      } =
      rnf
        [ rnf buildSettingDryRun
        , rnf buildSettingOnlyDeps
        , rnf buildSettingOnlyDownload
        , rnf buildSettingSummaryFile
        , maybe () (`seq` ()) buildSettingLogFile
        , rnf buildSettingLogVerbosity
        , rnf buildSettingBuildReports
        , rnf buildSettingReportPlanningFailure
        , rnf buildSettingSymlinkBinDir
        , rnf buildSettingNumJobs
        , rnf buildSettingKeepGoing
        , rnf buildSettingOfflineMode
        , rnf buildSettingKeepTempFiles
        , rnf buildSettingRemoteRepos
        , rnf buildSettingLocalNoIndexRepos
        , rnf buildSettingCacheDir
        , rnf buildSettingHttpTransport
        , rnf buildSettingIgnoreExpiry
        , rnf buildSettingProgPathExtra
        , rnf buildSettingHaddockOpen
        , rnf buildSettingHaddockProgramPaths
        , rnf buildSettingHaddockProgramArgs
        , rnf buildSettingBuildTimings
        ]
