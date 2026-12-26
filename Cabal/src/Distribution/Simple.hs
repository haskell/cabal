{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}
{-
Work around this warning:
libraries/Cabal/Distribution/Simple.hs:78:0:
    Warning: In the use of `runTests'
             (imported from Distribution.Simple.UserHooks):
             Deprecated: "Please use the new testing interface instead!"
-}
{-# OPTIONS_GHC -Wno-deprecations #-}

-- |
-- Module      :  Distribution.Simple
-- Copyright   :  Isaac Jones 2003-2005
-- License     :  BSD3
--
-- Maintainer  :  cabal-devel@haskell.org
-- Portability :  portable
--
-- This is the command line front end to the Simple build system. When given
-- the parsed command-line args and package information, is able to perform
-- basic commands like configure, build, install, register, etc.
--
-- This module exports the main functions that Setup.hs scripts use. It
-- re-exports the 'UserHooks' type, the standard entry points like
-- 'defaultMain' and 'defaultMainWithHooks' and the predefined sets of
-- 'UserHooks' that custom @Setup.hs@ scripts can extend to add their own
-- behaviour.
--
-- This module isn't called \"Simple\" because it's simple.  Far from
-- it.  It's called \"Simple\" because it does complicated things to
-- simple software.
--
-- The original idea was that there could be different build systems that all
-- presented the same compatible command line interfaces.
module Distribution.Simple
  ( module Distribution.Package
  , module Distribution.Version
  , module Distribution.License
  , module Distribution.Simple.Compiler
  , module Language.Haskell.Extension

    -- * Simple interface
  , defaultMain
  , defaultMainNoRead
  , defaultMainArgs
  , defaultMainArgsWithHandles

    -- * Customization
  , UserHooks (..)
  , Args
  , defaultMainWithHooks
  , defaultMainWithSetupHooks
  , defaultMainWithSetupHooksArgs
  , defaultMainWithHooksArgs
  , defaultMainWithHooksNoRead
  , defaultMainWithHooksNoReadArgs

    -- ** Standard sets of hooks
  , simpleUserHooks
  , simpleUserHooksWithHandles
  , autoconfUserHooks
  , autoconfSetupHooks
  , emptyUserHooks

    -- ** Simple actions (library interface)
  , configureAction
  , buildAction
  , replAction
  , installAction
  , copyAction
  , haddockAction
  , cleanAction
  , sdistAction
  , hscolourAction
  , registerAction
  , unregisterAction
  , testAction
  , benchAction
  ) where

import Control.Exception (try)

import Distribution.Compat.Prelude
import Distribution.Compat.ResponseFile (expandResponse)
import Prelude ()

-- local

import Distribution.Package
import Distribution.PackageDescription
import Distribution.PackageDescription.Configuration
import Distribution.Simple.Command
import Distribution.Simple.Compiler
import Distribution.Simple.PackageDescription
import Distribution.Simple.PreProcess
import Distribution.Simple.Program
import Distribution.Simple.Setup
import qualified Distribution.Simple.SetupHooks.Internal as SetupHooks
import Distribution.Simple.UserHooks

import Distribution.Simple.Build
import Distribution.Simple.Register
import Distribution.Simple.SrcDist

import Distribution.Simple.Configure

import Distribution.License
import Distribution.Pretty
import Distribution.Simple.Bench
import Distribution.Simple.BuildPaths
import Distribution.Simple.ConfigureScript (runConfigureScript)
import Distribution.Simple.Errors
import Distribution.Simple.Haddock
import Distribution.Simple.Install
import Distribution.Simple.LocalBuildInfo
import Distribution.Simple.SetupHooks.Internal
  ( SetupHooks
  )
import Distribution.Simple.Test
import Distribution.Simple.Utils
import qualified Distribution.Types.ConfigFlags as CF
import qualified Distribution.Types.LocalBuildConfig as LBC
import Distribution.Utils.Path
import Distribution.Verbosity
import Distribution.Version
import Language.Haskell.Extension

-- Base
import Data.List (unionBy, (\\))
import Data.Semigroup (Last (..))
import System.Directory (removePathForcibly)
import System.Environment (getArgs, getProgName)
import System.IO (hPutStr, hPutStrLn)

-- | A simple implementation of @main@ for a Cabal setup script.
-- It reads the package description file using IO, and performs the
-- action specified on the command line.
defaultMain :: IO ()
defaultMain = getArgs >>= defaultMainHelper simpleUserHooks

-- | A version of 'defaultMain' that is passed the command line
-- arguments, rather than getting them from the environment.
defaultMainArgs :: [String] -> IO ()
defaultMainArgs = defaultMainHelper simpleUserHooks

-- | A version of 'defaultMainArgs' that allows passing explicit verbosity handles.
defaultMainArgsWithHandles :: VerbosityHandles -> [String] -> IO ()
defaultMainArgsWithHandles verbHandles =
  defaultMainHelperWithHandles verbHandles simpleUserHooks

defaultMainWithSetupHooks :: SetupHooks -> IO ()
defaultMainWithSetupHooks setupHooks =
  getArgs >>= defaultMainWithSetupHooksArgs setupHooks defaultVerbosityHandles

defaultMainWithSetupHooksArgs :: SetupHooks -> VerbosityHandles -> [String] -> IO ()
defaultMainWithSetupHooksArgs setupHooks verbHandles =
  defaultMainHelper $
    simpleUserHooks
      { confHook = setup_confHook
      , buildHook = setup_buildHook
      , copyHook = setup_copyHook
      , instHook = setup_installHook
      , replHook = setup_replHook
      , haddockHook = setup_haddockHook
      , hscolourHook = setup_hscolourHook
      }
  where
    preBuildHook =
      case SetupHooks.preBuildComponentRules (SetupHooks.buildHooks setupHooks) of
        Nothing -> const $ return []
        Just pbcRules -> \pbci -> runPreBuildHooks verbHandles pbci pbcRules
    postBuildHook =
      case SetupHooks.postBuildComponentHook (SetupHooks.buildHooks setupHooks) of
        Nothing -> const $ return ()
        Just hk -> hk

    setup_confHook
      :: (GenericPackageDescription, HookedBuildInfo)
      -> ConfigFlags
      -> IO LocalBuildInfo
    setup_confHook p =
      configure_setupHooks
        (SetupHooks.configureHooks setupHooks)
        p
        verbHandles

    setup_buildHook
      :: PackageDescription
      -> LocalBuildInfo
      -> UserHooks
      -> BuildFlags
      -> IO ()
    setup_buildHook pkg_descr lbi hooks flags =
      void $
        build_setupHooks
          (preBuildHook, postBuildHook)
          verbHandles
          pkg_descr
          lbi
          flags
          (allSuffixHandlers hooks)

    setup_copyHook
      :: PackageDescription
      -> LocalBuildInfo
      -> UserHooks
      -> CopyFlags
      -> IO ()
    setup_copyHook pkg_descr lbi _hooks flags =
      install_setupHooks
        (SetupHooks.installHooks setupHooks)
        verbHandles
        pkg_descr
        lbi
        flags

    setup_installHook
      :: PackageDescription
      -> LocalBuildInfo
      -> UserHooks
      -> InstallFlags
      -> IO ()
    setup_installHook =
      defaultInstallHook_setupHooks
        (SetupHooks.installHooks setupHooks)
        verbHandles

    setup_replHook
      :: PackageDescription
      -> LocalBuildInfo
      -> UserHooks
      -> ReplFlags
      -> [String]
      -> IO ()
    setup_replHook pkg_descr lbi hooks flags args =
      void $
        repl_setupHooks
          preBuildHook
          verbHandles
          pkg_descr
          lbi
          flags
          (allSuffixHandlers hooks)
          args

    setup_haddockHook
      :: PackageDescription
      -> LocalBuildInfo
      -> UserHooks
      -> HaddockFlags
      -> IO ()
    setup_haddockHook pkg_descr lbi hooks flags =
      void $
        haddock_setupHooks
          preBuildHook
          verbHandles
          pkg_descr
          lbi
          (allSuffixHandlers hooks)
          flags

    setup_hscolourHook
      :: PackageDescription
      -> LocalBuildInfo
      -> UserHooks
      -> HscolourFlags
      -> IO ()
    setup_hscolourHook pkg_descr lbi hooks flags =
      void $
        hscolour_setupHooks
          preBuildHook
          verbHandles
          pkg_descr
          lbi
          (allSuffixHandlers hooks)
          flags

-- | A customizable version of 'defaultMain'.
defaultMainWithHooks :: UserHooks -> IO ()
defaultMainWithHooks hooks = getArgs >>= defaultMainHelper hooks

-- | A customizable version of 'defaultMain' that also takes the command
-- line arguments.
defaultMainWithHooksArgs :: UserHooks -> [String] -> IO ()
defaultMainWithHooksArgs = defaultMainHelper

-- | Like 'defaultMain', but accepts the package description as input
-- rather than using IO to read it.
defaultMainNoRead :: GenericPackageDescription -> IO ()
defaultMainNoRead = defaultMainWithHooksNoRead simpleUserHooks

-- | A customizable version of 'defaultMainNoRead'.
defaultMainWithHooksNoRead :: UserHooks -> GenericPackageDescription -> IO ()
defaultMainWithHooksNoRead hooks pkg_descr =
  getArgs
    >>= defaultMainHelper hooks{readDesc = return (Just pkg_descr)}

-- | A customizable version of 'defaultMainNoRead' that also takes the
-- command line arguments.
--
-- @since 2.2.0.0
defaultMainWithHooksNoReadArgs :: UserHooks -> GenericPackageDescription -> [String] -> IO ()
defaultMainWithHooksNoReadArgs hooks pkg_descr =
  defaultMainHelper hooks{readDesc = return (Just pkg_descr)}

-- | The central command chooser of the Simple build system,
-- with other defaultMain functions acting as exposed callers,
-- and with 'topHandler' operating as an exceptions handler.
--
-- This uses 'expandResponse' to read response files, preprocessing
-- response files given by "@" prefixes.
--
-- Given hooks and args, this runs 'commandsRun' onto the args,
-- getting 'CommandParse' data back, which is then pattern-matched into
-- IO actions for execution, with arguments applied by the parser.
defaultMainHelper :: UserHooks -> Args -> IO ()
defaultMainHelper = defaultMainHelperWithHandles defaultVerbosityHandles

-- | A version of 'defaultMainHelper' that allows setting the logging handles.
defaultMainHelperWithHandles :: VerbosityHandles -> UserHooks -> Args -> IO ()
defaultMainHelperWithHandles verbHandles hooks args =
  topHandler (isUserException (Proxy @(VerboseException CabalException))) $ do
    args' <- expandResponse args
    command <- commandsRun (globalCommand commands) commands args'
    case command of
      CommandHelp help -> printHelp help
      CommandList opts -> printOptionsList opts
      CommandErrors errs -> printErrors errs
      CommandReadyToGo (globalFlags, commandParse) ->
        case commandParse of
          _
            | fromFlag (globalVersion globalFlags) -> printVersion
            | fromFlag (globalFullVersion globalFlags) -> printFullVersion
            | fromFlag (globalNumericVersion globalFlags) -> printNumericVersion
          CommandHelp help -> printHelp help
          CommandList opts -> printOptionsList opts
          CommandErrors errs -> printErrors errs
          CommandReadyToGo action -> action globalFlags
  where
    outHandle = vStdoutHandle verbHandles
    printHelp help = getProgName >>= hPutStr outHandle . help
    printOptionsList = hPutStr outHandle . unlines
    printErrors errs = do
      hPutStr outHandle (intercalate "\n" errs)
      exitWith (ExitFailure 1)
    printNumericVersion =
      hPutStrLn outHandle $ prettyShow cabalVersion
    printVersion =
      hPutStrLn outHandle $
        "Cabal library version "
          ++ prettyShow cabalVersion
    printFullVersion =
      hPutStrLn outHandle $
        "Cabal library version "
          ++ prettyShow cabalVersion
          ++ cabalGitInfo'
          ++ "\nwith "
          ++ cabalCompilerInfo
    cabalGitInfo'
      | null cabalGitInfo = []
      | otherwise = ' ' : cabalGitInfo
    progs = initialProgramDb hooks
    addAction
      :: CommandUI flags
      -> (VerbosityHandles -> GlobalFlags -> UserHooks -> flags -> [String] -> IO res)
      -> Command (GlobalFlags -> IO ())
    addAction cmd action =
      cmd `commandAddAction` \flags as globalFlags ->
        void $ action verbHandles globalFlags hooks flags as
    commands :: [Command (GlobalFlags -> IO ())]
    commands =
      [ configureCommand progs `addAction` configureAction
      , buildCommand progs `addAction` buildAction
      , replCommand progs `addAction` replAction
      , installCommand `addAction` installAction
      , copyCommand `addAction` copyAction
      , haddockCommand `addAction` haddockAction
      , cleanCommand `addAction` cleanAction
      , sdistCommand `addAction` sdistAction
      , hscolourCommand `addAction` hscolourAction
      , registerCommand `addAction` registerAction
      , unregisterCommand `addAction` unregisterAction
      , testCommand `addAction` testAction
      , benchmarkCommand `addAction` benchAction
      ]

-- | Combine the preprocessors in the given hooks with the
-- preprocessors built into cabal.
allSuffixHandlers
  :: UserHooks
  -> [PPSuffixHandler]
allSuffixHandlers hooks =
  overridesPP (hookedPreProcessors hooks) knownSuffixHandlers
  where
    overridesPP :: [PPSuffixHandler] -> [PPSuffixHandler] -> [PPSuffixHandler]
    overridesPP = unionBy (\x y -> fst x == fst y)

-- TODO: each action below stores its positional arguments, the targets of the
-- command, in the flags of the command, because the hooks of 'UserHooks'
-- receive these flags but not the arguments. The targets are not flags, and
-- should be passed to the hooks separately.

configureAction :: VerbosityHandles -> GlobalFlags -> UserHooks -> ConfigFlags -> Args -> IO LocalBuildInfo
configureAction verbHandles globalFlags hooks flags args = do
  distPref <- findDistPrefOrDefault (setupDistPref $ configCommonFlags flags)
  let commonFlags = configCommonFlags flags
      commonFlags' =
        commonFlags
          { setupDistPref = toFlag distPref
          , setupWorkingDir = globalWorkingDir globalFlags <> setupWorkingDir commonFlags
          }
      flags' =
        flags
          { configCommonFlags = commonFlags'
          , configTargets = args
          }
      mbWorkDir = flagToMaybe $ setupWorkingDir commonFlags'
      verbosity = mkVerbosity verbHandles (fromFlag $ setupVerbosity commonFlags')

  -- See docs for 'HookedBuildInfo'
  pbi <- preConf hooks args flags'

  (mb_pd_file, pkg_descr0) <-
    confPkgDescr
      hooks
      verbosity
      mbWorkDir
      (flagToMaybe (setupCabalFilePath commonFlags'))

  let epkg_descr = (pkg_descr0, pbi)

  lbi1 <- confHook hooks epkg_descr flags'

  -- remember the .cabal filename if we know it
  let localbuildinfo =
        lbi1
          { pkgDescrFile = mb_pd_file
          }
  writePersistBuildConfig localbuildinfo

  let pkg_descr = localPkgDescr localbuildinfo
  postConf hooks args flags' pkg_descr localbuildinfo
  return localbuildinfo

confPkgDescr
  :: UserHooks
  -> Verbosity
  -> Maybe (SymbolicPath CWD (Dir Pkg))
  -> Maybe (SymbolicPath Pkg File)
  -> IO (Maybe (SymbolicPath Pkg File), GenericPackageDescription)
confPkgDescr hooks verbosity cwd mb_path = do
  mdescr <- readDesc hooks
  case mdescr of
    Just descr -> return (Nothing, descr)
    Nothing -> do
      pdfile <- case mb_path of
        Nothing -> relativeSymbolicPath <$> tryFindPackageDesc verbosity cwd
        Just path -> return path
      info verbosity "Using Parsec parser"
      descr <- readGenericPackageDescription verbosity cwd pdfile
      return (Just pdfile, descr)

getCommonFlags
  :: VerbosityHandles
  -> GlobalFlags
  -> UserHooks
  -> CommonSetupFlags
  -> IO (LocalBuildInfo, CommonSetupFlags)
getCommonFlags verbHandles globalFlags hooks commonFlags = do
  distPref <- findDistPrefOrDefault (setupDistPref commonFlags)
  let verbosity = mkVerbosity verbHandles (fromFlag $ setupVerbosity commonFlags)
  lbi <- getBuildConfig globalFlags hooks verbosity distPref
  return
    ( lbi
    , commonFlags
        { setupDistPref = toFlag distPref
        , setupCabalFilePath = maybeToFlag (pkgDescrFile lbi) <> setupCabalFilePath commonFlags
        , setupWorkingDir = maybeToFlag (mbWorkDirLBI lbi) <> setupWorkingDir commonFlags
        }
    )

buildAction :: VerbosityHandles -> GlobalFlags -> UserHooks -> BuildFlags -> Args -> IO ()
buildAction verbHandles globalFlags hooks flags args = do
  let common = buildCommonFlags flags
      verbosity = mkVerbosity verbHandles (fromFlag $ setupVerbosity common)
  (lbi, common') <- getCommonFlags verbHandles globalFlags hooks common
  let flags' = flags{buildCommonFlags = common', buildTargets = args}

  progs <-
    reconfigurePrograms
      verbosity
      (buildProgramPaths flags')
      (buildProgramArgs flags')
      (withPrograms lbi)

  hookedAction
    verbosity
    preBuild
    buildHook
    postBuild
    (return lbi{withPrograms = progs})
    hooks
    flags'
    args

replAction :: VerbosityHandles -> GlobalFlags -> UserHooks -> ReplFlags -> Args -> IO ()
replAction verbHandles globalFlags hooks flags args = do
  let common = replCommonFlags flags
      verbosity = mkVerbosity verbHandles (fromFlag $ setupVerbosity common)
  (lbi, common') <- getCommonFlags verbHandles globalFlags hooks common
  let flags' = flags{replCommonFlags = common', replTargets = args}
  progs <-
    reconfigurePrograms
      verbosity
      (replProgramPaths flags')
      (replProgramArgs flags')
      (withPrograms lbi)

  -- As far as I can tell, the only reason this doesn't use
  -- 'hookedActionWithArgs' is because the arguments of 'replHook'
  -- takes the args explicitly.  UGH.   -- ezyang
  pbi <- preRepl hooks args flags'
  let pkg_descr0 = localPkgDescr lbi
  sanityCheckHookedBuildInfo verbosity pkg_descr0 pbi
  let pkg_descr = updatePackageDescription pbi pkg_descr0
      lbi' = (applyHookedBuildInfo pbi lbi){withPrograms = progs}
  replHook hooks pkg_descr lbi' hooks flags' args
  postRepl hooks args flags' pkg_descr lbi'

hscolourAction :: VerbosityHandles -> GlobalFlags -> UserHooks -> HscolourFlags -> Args -> IO ()
hscolourAction verbHandles globalFlags hooks flags args = do
  let common = hscolourCommonFlags flags
      verbosity = mkVerbosity verbHandles (fromFlag $ setupVerbosity common)
  (_lbi, common') <- getCommonFlags verbHandles globalFlags hooks common
  let flags' = flags{hscolourCommonFlags = common', hscolourTargets = args}
      distPref = fromFlag $ setupDistPref common'

  hookedAction
    verbosity
    preHscolour
    hscolourHook
    postHscolour
    (getBuildConfig globalFlags hooks verbosity distPref)
    hooks
    flags'
    args

haddockAction :: VerbosityHandles -> GlobalFlags -> UserHooks -> HaddockFlags -> Args -> IO ()
haddockAction verbHandles globalFlags hooks flags args = do
  let common = haddockCommonFlags flags
      verbosity = mkVerbosity verbHandles (fromFlag $ setupVerbosity common)
  (lbi, common') <- getCommonFlags verbHandles globalFlags hooks common
  let flags' = flags{haddockCommonFlags = common', haddockTargets = args}

  progs <-
    reconfigurePrograms
      verbosity
      (haddockProgramPaths flags')
      (haddockProgramArgs flags')
      (withPrograms lbi)

  hookedAction
    verbosity
    preHaddock
    haddockHook
    postHaddock
    (return lbi{withPrograms = progs})
    hooks
    flags'
    args

cleanAction :: VerbosityHandles -> GlobalFlags -> UserHooks -> CleanFlags -> Args -> IO ()
cleanAction verbHandles globalFlags hooks flags args = do
  let common = cleanCommonFlags flags
      verbosity = mkVerbosity verbHandles (fromFlag $ setupVerbosity common)
  distPref <- findDistPrefOrDefault (setupDistPref common)
  elbi <- tryGetBuildConfig globalFlags hooks verbosity distPref
  let common' =
        common
          { setupDistPref = toFlag distPref
          , setupWorkingDir = case elbi of
              Left _ ->
                globalWorkingDir globalFlags
                  <> setupWorkingDir common
              Right lbi ->
                maybeToFlag (mbWorkDirLBI lbi)
                  <> setupWorkingDir common
          , setupCabalFilePath = case elbi of
              Left _ -> setupCabalFilePath common
              Right lbi ->
                setupCabalFilePath common
                  <> maybeToFlag (pkgDescrFile lbi)
          }
      flags' =
        flags{cleanCommonFlags = common', cleanTargets = args}

      mbWorkDirFlag = cleanWorkingDir flags'
      mbWorkDir = flagToMaybe mbWorkDirFlag

  pbi <- preClean hooks args flags'

  (_, ppd) <- confPkgDescr hooks verbosity mbWorkDir Nothing
  -- It might seem like we are doing something clever here
  -- but we're really not: if you look at the implementation
  -- of 'clean' in the end all the package description is
  -- used for is to clear out @extra-tmp-files@.  IMO,
  -- the configure script goo should go into @dist@ too!
  --          -- ezyang
  let pkg_descr0 = flattenPackageDescription ppd
  -- We don't sanity check for clean as an error
  -- here would prevent cleaning:
  -- sanityCheckHookedBuildInfo verbosity pkg_descr0 pbi
  let pkg_descr = updatePackageDescription pbi pkg_descr0

  cleanHook hooks pkg_descr () hooks flags'
  postClean hooks args flags' pkg_descr ()

copyAction :: VerbosityHandles -> GlobalFlags -> UserHooks -> CopyFlags -> Args -> IO ()
copyAction verbHandles globalFlags hooks flags args = do
  let common = copyCommonFlags flags
      verbosity = mkVerbosity verbHandles (fromFlag $ setupVerbosity common)
  (_lbi, common') <- getCommonFlags verbHandles globalFlags hooks common
  let flags' = flags{copyCommonFlags = common', copyTargets = args}
      distPref = fromFlag $ setupDistPref common'
  hookedAction
    verbosity
    preCopy
    copyHook
    postCopy
    (getBuildConfig globalFlags hooks verbosity distPref)
    hooks
    flags'
    args

installAction :: VerbosityHandles -> GlobalFlags -> UserHooks -> InstallFlags -> Args -> IO ()
installAction verbHandles globalFlags hooks flags args = do
  let common = installCommonFlags flags
      verbosity = mkVerbosity verbHandles (fromFlag $ setupVerbosity common)
  (_lbi, common') <- getCommonFlags verbHandles globalFlags hooks common
  let flags' = flags{installCommonFlags = common', installTargets = args}
      distPref = fromFlag $ setupDistPref common'
  hookedAction
    verbosity
    preInst
    instHook
    postInst
    (getBuildConfig globalFlags hooks verbosity distPref)
    hooks
    flags'
    args

-- Since Cabal-3.4 UserHooks are completely ignored
sdistAction :: VerbosityHandles -> GlobalFlags -> UserHooks -> SDistFlags -> Args -> IO ()
sdistAction verbHandles _globalFlags _hooks flags _args = do
  let mbWorkDir = flagToMaybe $ sDistWorkingDir flags
  (_, ppd) <- confPkgDescr emptyUserHooks verbosity mbWorkDir Nothing
  let pkg_descr = flattenPackageDescription ppd
  sdist verbHandles pkg_descr flags srcPref knownSuffixHandlers
  where
    verbosity = mkVerbosity verbHandles $ fromFlag (setupVerbosity $ sDistCommonFlags flags)

testAction :: VerbosityHandles -> GlobalFlags -> UserHooks -> TestFlags -> Args -> IO ()
testAction verbHandles globalFlags hooks flags args = do
  let common = testCommonFlags flags
      verbosity = mkVerbosity verbHandles (fromFlag $ setupVerbosity common)
  (_lbi, common') <- getCommonFlags verbHandles globalFlags hooks common
  let flags' = flags{testCommonFlags = common', testTargets = args}
      distPref = fromFlag $ setupDistPref common'
  hookedActionWithArgs
    verbosity
    preTest
    testHook
    postTest
    (getBuildConfig globalFlags hooks verbosity distPref)
    hooks
    flags'
    args

benchAction :: VerbosityHandles -> GlobalFlags -> UserHooks -> BenchmarkFlags -> Args -> IO ()
benchAction verbHandles globalFlags hooks flags args = do
  let common = benchmarkCommonFlags flags
      verbosity = mkVerbosity verbHandles (fromFlag $ setupVerbosity common)
  (_lbi, common') <- getCommonFlags verbHandles globalFlags hooks common
  let flags' = flags{benchmarkCommonFlags = common', benchmarkTargets = args}
      distPref = fromFlag $ setupDistPref common'
  hookedActionWithArgs
    verbosity
    preBench
    benchHook
    postBench
    (getBuildConfig globalFlags hooks verbosity distPref)
    hooks
    flags'
    args

registerAction :: VerbosityHandles -> GlobalFlags -> UserHooks -> RegisterFlags -> Args -> IO ()
registerAction verbHandles globalFlags hooks flags args = do
  let common = registerCommonFlags flags
      verbosity = mkVerbosity verbHandles (fromFlag $ setupVerbosity common)
  (_lbi, common') <- getCommonFlags verbHandles globalFlags hooks common
  let flags' = flags{registerCommonFlags = common', registerTargets = args}
      distPref = fromFlag $ setupDistPref common'
  hookedAction
    verbosity
    preReg
    regHook
    postReg
    (getBuildConfig globalFlags hooks verbosity distPref)
    hooks
    flags'
    args

unregisterAction :: VerbosityHandles -> GlobalFlags -> UserHooks -> RegisterFlags -> Args -> IO ()
unregisterAction verbHandles globalFlags hooks flags args = do
  let common = registerCommonFlags flags
      verbosity = mkVerbosity verbHandles (fromFlag $ setupVerbosity common)
  (_lbi, common') <- getCommonFlags verbHandles globalFlags hooks common
  let flags' = flags{registerCommonFlags = common', registerTargets = args}
      distPref = fromFlag $ setupDistPref common'
  hookedAction
    verbosity
    preUnreg
    unregHook
    postUnreg
    (getBuildConfig globalFlags hooks verbosity distPref)
    hooks
    flags'
    args

hookedAction
  :: Verbosity
  -> (UserHooks -> Args -> flags -> IO HookedBuildInfo)
  -> ( UserHooks
       -> PackageDescription
       -> LocalBuildInfo
       -> UserHooks
       -> flags
       -> IO ()
     )
  -> ( UserHooks
       -> Args
       -> flags
       -> PackageDescription
       -> LocalBuildInfo
       -> IO ()
     )
  -> IO LocalBuildInfo
  -> UserHooks
  -> flags
  -> Args
  -> IO ()
hookedAction verbosity pre_hook cmd_hook =
  hookedActionWithArgs
    verbosity
    pre_hook
    ( \h _ pd lbi uh flags ->
        cmd_hook h pd lbi uh flags
    )

hookedActionWithArgs
  :: Verbosity
  -> (UserHooks -> Args -> flags -> IO HookedBuildInfo)
  -> ( UserHooks
       -> Args
       -> PackageDescription
       -> LocalBuildInfo
       -> UserHooks
       -> flags
       -> IO ()
     )
  -> ( UserHooks
       -> Args
       -> flags
       -> PackageDescription
       -> LocalBuildInfo
       -> IO ()
     )
  -> IO LocalBuildInfo
  -> UserHooks
  -> flags
  -> Args
  -> IO ()
hookedActionWithArgs
  verbosity
  pre_hook
  cmd_hook
  post_hook
  get_build_config
  hooks
  flags
  args = do
    pbi <- pre_hook hooks args flags
    lbi0 <- get_build_config
    let pkg_descr0 = localPkgDescr lbi0
    sanityCheckHookedBuildInfo verbosity pkg_descr0 pbi
    let pkg_descr = updatePackageDescription pbi pkg_descr0
        lbi = applyHookedBuildInfo pbi lbi0
    cmd_hook hooks args pkg_descr lbi hooks flags
    post_hook hooks args flags pkg_descr lbi

-- | Apply a 'HookedBuildInfo' to the package description of a 'LocalBuildInfo'.
applyHookedBuildInfo :: HookedBuildInfo -> LocalBuildInfo -> LocalBuildInfo
applyHookedBuildInfo hbi lbi =
  lbi{packageLevelPkgDescr = updatePackageDescription hbi (packageLevelPkgDescr lbi)}

sanityCheckHookedBuildInfo
  :: Verbosity -> PackageDescription -> HookedBuildInfo -> IO ()
sanityCheckHookedBuildInfo
  verbosity
  (PackageDescription{library = Nothing})
  (Just _, _) =
    dieWithException verbosity NoLibraryForPackage
sanityCheckHookedBuildInfo verbosity pkg_descr (_, hookExes)
  | exe1 : _ <- nonExistent =
      dieWithException verbosity $ SanityCheckHookedBuildInfo exe1
  where
    pkgExeNames = ordNub (map exeName (executables pkg_descr))
    hookExeNames = ordNub (map fst hookExes)
    nonExistent = hookExeNames \\ pkgExeNames
sanityCheckHookedBuildInfo _ _ _ = return ()

-- | The programs known at the start of a @configure@ run, none of them
-- configured.
initialProgramDb :: UserHooks -> ProgramDb
initialProgramDb hooks = addKnownPrograms (hookedPrograms hooks) defaultProgramDb

-- | Try to read the 'localBuildInfoFile'
tryGetBuildConfig
  :: GlobalFlags
  -> UserHooks
  -> Verbosity
  -> SymbolicPath Pkg (Dir Dist)
  -> IO (Either ConfigStateFileError LocalBuildInfo)
tryGetBuildConfig g u v = try . getBuildConfig g u v

-- | Read the 'localBuildInfoFile' or throw an exception.
getBuildConfig
  :: GlobalFlags
  -> UserHooks
  -> Verbosity
  -> SymbolicPath Pkg (Dir Dist)
  -> IO LocalBuildInfo
getBuildConfig globalFlags hooks verbosity distPref = do
  lbi_wo_programs <- getPersistBuildConfig mbWorkDir distPref
  -- Restore info about unconfigured programs, since it is not serialized
  let lbi =
        lbi_wo_programs
          { withPrograms =
              restoreCompilerProgDb
                (compiler lbi_wo_programs)
                (builtinPrograms ++ hookedPrograms hooks)
                (withPrograms lbi_wo_programs)
          }

  case pkgDescrFile lbi of
    Nothing -> return lbi
    Just pkg_descr_file -> do
      outdated <- checkPersistBuildConfigOutdated mbWorkDir distPref pkg_descr_file
      if outdated
        then reconfigure pkg_descr_file lbi
        else return lbi
  where
    mbWorkDir = flagToMaybe $ globalWorkingDir globalFlags
    reconfigure :: SymbolicPath Pkg File -> LocalBuildInfo -> IO LocalBuildInfo
    reconfigure pkg_descr_file lbi = do
      notice verbosity $
        getSymbolicPath pkg_descr_file
          ++ " has been changed. "
          ++ "Re-configuring with most recently used options. "
          ++ "If this fails, please run configure manually.\n"
      let common =
            defaultCommonSetupFlags
              { -- Use the current, not saved verbosity level:
                setupVerbosity = Flag $ verbosityFlags verbosity
              , setupWorkingDir = maybeToFlag $ mbWorkDirLBI lbi
              , setupDistPref = Flag distPref
              , setupCabalFilePath = maybeToFlag $ pkgDescrFile lbi
              }
          cFlags' =
            (CF.mkConfigFlags common (packageConfigFlags lbi) (componentConfigFlags lbi))
              { CF.initialPrograms = Just $ Last $ initialProgramDb hooks
              }
      configureAction (verbosityHandles verbosity) globalFlags hooks cFlags' (configTargets cFlags')

-- --------------------------------------------------------------------------
-- Cleaning

clean :: VerbosityHandles -> PackageDescription -> CleanFlags -> IO ()
clean verbHandles pkg_descr flags = do
  let common = cleanCommonFlags flags
      verbosity = mkVerbosity verbHandles (fromFlag (setupVerbosity common))
      distPref = fromFlagOrDefault defaultDistPref $ setupDistPref common
      mbWorkDir = flagToMaybe $ setupWorkingDir common
      i = interpretSymbolicPath mbWorkDir -- See Note [Symbolic paths] in Distribution.Utils.Path
      distPath = i distPref
  notice verbosity "cleaning..."

  maybeConfig <-
    if fromFlag (cleanSaveConf flags)
      then maybeGetPersistBuildConfig mbWorkDir distPref
      else return Nothing

  -- remove the whole dist/ directory rather than tracking exactly what files
  -- we created in there.
  chattyTry verbosity "removing dist/" $ do
    removePathForcibly distPath

  -- Any extra files the user wants to remove
  traverse_ (removePathForcibly . i) (extraTmpFiles pkg_descr)

  -- If the user wanted to save the config, write it back
  traverse_ writePersistBuildConfig maybeConfig

-- --------------------------------------------------------------------------
-- Default hooks

-- | Hooks that correspond to a plain instantiation of the
-- \"simple\" build system
simpleUserHooks :: UserHooks
simpleUserHooks = simpleUserHooksWithHandles defaultVerbosityHandles

-- | A version of 'simpleUserHooks' that allows setting custom logging handles.
simpleUserHooksWithHandles :: VerbosityHandles -> UserHooks
simpleUserHooksWithHandles verbHandles =
  emptyUserHooks
    { confHook = \p -> configure_setupHooks SetupHooks.noConfigureHooks p verbHandles
    , postConf = finalChecks
    , buildHook = defaultBuildHook verbHandles
    , replHook = defaultReplHook verbHandles
    , copyHook = \desc lbi _ f -> install_setupHooks SetupHooks.noInstallHooks verbHandles desc lbi f
    , -- 'install' has correct 'copy' behavior with params
      instHook = defaultInstallHook verbHandles
    , testHook = defaultTestHook verbHandles
    , benchHook = defaultBenchHook verbHandles
    , cleanHook = \p _ _ f -> clean verbHandles p f
    , hscolourHook = \p l h f -> void $ hscolour_setupHooks noBuildHooks verbHandles p l (allSuffixHandlers h) f
    , haddockHook = \p l h f -> void $ haddock_setupHooks noBuildHooks verbHandles p l (allSuffixHandlers h) f
    , regHook = defaultRegHook verbHandles
    , unregHook = \p l _ f -> unregisterWithHandles verbHandles p l f
    }
  where
    noBuildHooks pbci@(SetupHooks.PreBuildComponentInputs{SetupHooks.localBuildInfo = lbi}) =
      builtinPreBuildHooks
        (buildType (localPkgDescr lbi))
        pbci
    finalChecks _args flags pkg_descr lbi =
      checkForeignDeps pkg_descr lbi (modifyVerbosityFlags lessVerbose verbosity)
      where
        verbosity =
          mkVerbosity verbHandles $
            fromFlag (setupVerbosity $ configCommonFlags flags)

-- | Basic autoconf 'UserHooks':
--
-- * 'postConf' runs @.\/configure@, if present.
--
-- * the pre-hooks, except for pre-conf, read additional build information from
--   /package/@.buildinfo@, if present.
--
-- Thus @configure@ can use local system information to generate
-- /package/@.buildinfo@ and possibly other files.
autoconfUserHooks :: UserHooks
autoconfUserHooks =
  simpleUserHooks
    { postConf = defaultPostConf
    , preBuild = readHookWithArgs buildCommonFlags
    , preRepl = readHookWithArgs replCommonFlags
    , preCopy = readHookWithArgs copyCommonFlags
    , preClean = readHook cleanCommonFlags
    , preInst = readHook installCommonFlags
    , preHscolour = readHook hscolourCommonFlags
    , preHaddock = readHookWithArgs haddockCommonFlags
    , preReg = readHook registerCommonFlags
    , preUnreg = readHook registerCommonFlags
    , preTest = readHookWithArgs testCommonFlags
    , preBench = readHookWithArgs benchmarkCommonFlags
    }
  where
    defaultPostConf
      :: Args
      -> ConfigFlags
      -> PackageDescription
      -> LocalBuildInfo
      -> IO ()
    defaultPostConf args flags pkg_descr lbi =
      do
        let common = configCommonFlags flags
            verbosity = mkVerbosity defaultVerbosityHandles (fromFlag $ setupVerbosity common)
            mbWorkDir = flagToMaybe $ setupWorkingDir common
        runConfigureScript
          defaultVerbosityHandles
          common
          (CF.packageFlags flags)
          (flagAssignment lbi)
          (compiler lbi)
          (withPrograms lbi)
          (hostPlatform lbi)
        pbi <- getHookedBuildInfo verbosity mbWorkDir (buildDir lbi)
        sanityCheckHookedBuildInfo verbosity pkg_descr pbi
        let pkg_descr' = updatePackageDescription pbi pkg_descr
            lbi' = applyHookedBuildInfo pbi lbi
        postConf simpleUserHooks args flags pkg_descr' lbi'

    readHookWithArgs
      :: (flags -> CommonSetupFlags)
      -> Args
      -> flags
      -> IO HookedBuildInfo
    readHookWithArgs get_common_flags _args flags = do
      let common = get_common_flags flags
          verbosity = mkVerbosity defaultVerbosityHandles (fromFlag (setupVerbosity common))
          mbWorkDir = flagToMaybe $ setupWorkingDir common
          distPref = setupDistPref common
      dist_dir <- findDistPrefOrDefault distPref
      getHookedBuildInfo verbosity mbWorkDir (dist_dir </> makeRelativePathEx "build")

    readHook
      :: (flags -> CommonSetupFlags)
      -> Args
      -> flags
      -> IO HookedBuildInfo
    readHook get_common_flags args flags = do
      let common = get_common_flags flags
          verbosity = mkVerbosity defaultVerbosityHandles (fromFlag (setupVerbosity common))
          mbWorkDir = flagToMaybe $ setupWorkingDir common
          distPref = setupDistPref common
      noExtraFlags args
      dist_dir <- findDistPrefOrDefault distPref
      getHookedBuildInfo verbosity mbWorkDir (dist_dir </> makeRelativePathEx "build")

getHookedBuildInfo
  :: Verbosity
  -> Maybe (SymbolicPath CWD (Dir Pkg))
  -> SymbolicPath Pkg (Dir Build)
  -> IO HookedBuildInfo
getHookedBuildInfo verbosity mbWorkDir build_dir = do
  maybe_infoFile <- findHookedPackageDesc verbosity mbWorkDir build_dir
  case maybe_infoFile of
    Nothing -> return emptyHookedBuildInfo
    Just infoFile -> do
      info verbosity $ "Reading parameters from " ++ getSymbolicPath infoFile
      readHookedBuildInfo verbosity mbWorkDir infoFile

autoconfSetupHooks :: SetupHooks
autoconfSetupHooks =
  SetupHooks.noSetupHooks
    { SetupHooks.configureHooks =
        SetupHooks.noConfigureHooks
          { SetupHooks.postConfPackageHook = Just post_conf_pkg
          , SetupHooks.preConfComponentHook = Just pre_conf_comp
          }
    }
  where
    post_conf_pkg
      :: SetupHooks.PostConfPackageInputs
      -> IO ()
    post_conf_pkg
      ( SetupHooks.PostConfPackageInputs
          { SetupHooks.commonFlags = common
          , SetupHooks.localBuildConfig =
            LBC.LocalBuildConfig{LBC.withPrograms = progs}
          , SetupHooks.packageBuildDescr =
            LBC.PackageBuildDescr
              { LBC.packageConfigFlags = pkgFlags
              , LBC.flagAssignment = flags
              , LBC.compiler = comp
              , LBC.hostPlatform = plat
              }
          }
        ) =
        runConfigureScript
          defaultVerbosityHandles
          common
          pkgFlags
          flags
          comp
          progs
          plat

    pre_conf_comp
      :: SetupHooks.PreConfComponentInputs
      -> IO SetupHooks.PreConfComponentOutputs
    pre_conf_comp
      ( SetupHooks.PreConfComponentInputs
          { SetupHooks.packageBuildDescr =
            LBC.PackageBuildDescr
              { localPkgDescr = pkg_descr
              }
          , SetupHooks.commonFlags = common
          , SetupHooks.component = component
          }
        ) = do
        let verbosity = mkVerbosity defaultVerbosityHandles (fromFlag $ setupVerbosity common)
            mbWorkDir = flagToMaybe $ setupWorkingDir common
        dist_dir <- findDistPrefOrDefault (setupDistPref common)
        -- Read the ".buildinfo" file and use that to update
        -- the components (main library + executables only).
        hbi <- getHookedBuildInfo verbosity mbWorkDir (dist_dir </> makeRelativePathEx "build")
        sanityCheckHookedBuildInfo verbosity pkg_descr hbi
        -- SetupHooks TODO: we are reading getHookedBuildInfo once
        -- for each component. I think this is inherent to the SetupHooks
        -- approach.
        let comp_name = componentName component
        diff <- case SetupHooks.hookedBuildInfoComponentDiff_maybe hbi comp_name of
          Nothing -> return $ SetupHooks.emptyComponentDiff comp_name
          Just do_diff -> do_diff
        return $
          SetupHooks.PreConfComponentOutputs
            { SetupHooks.componentDiff = diff
            }

defaultTestHook
  :: VerbosityHandles
  -> Args
  -> PackageDescription
  -> LocalBuildInfo
  -> UserHooks
  -> TestFlags
  -> IO ()
defaultTestHook verbHandles args pkg_descr localbuildinfo _ flags =
  test args verbHandles pkg_descr localbuildinfo flags

defaultBenchHook
  :: VerbosityHandles
  -> Args
  -> PackageDescription
  -> LocalBuildInfo
  -> UserHooks
  -> BenchmarkFlags
  -> IO ()
defaultBenchHook verbHandles args pkg_descr localbuildinfo _ flags =
  bench args verbHandles pkg_descr localbuildinfo flags

defaultInstallHook
  :: VerbosityHandles
  -> PackageDescription
  -> LocalBuildInfo
  -> UserHooks
  -> InstallFlags
  -> IO ()
defaultInstallHook verbHandles =
  defaultInstallHook_setupHooks SetupHooks.noInstallHooks verbHandles

defaultInstallHook_setupHooks
  :: SetupHooks.InstallHooks
  -> VerbosityHandles
  -> PackageDescription
  -> LocalBuildInfo
  -> UserHooks
  -> InstallFlags
  -> IO ()
defaultInstallHook_setupHooks inst_hooks verbHandles pkg_descr localbuildinfo _ flags = do
  let copyFlags =
        defaultCopyFlags
          { copyDest = installDest flags
          , copyCommonFlags = installCommonFlags flags
          , copyTargets = installTargets flags
          }
  install_setupHooks inst_hooks verbHandles pkg_descr localbuildinfo copyFlags
  let registerFlags =
        defaultRegisterFlags
          { regInPlace = installInPlace flags
          , regPackageDB = installPackageDB flags
          , registerCommonFlags = installCommonFlags flags
          , registerTargets = installTargets flags
          }
  when (hasLibs pkg_descr) $
    registerWithHandles verbHandles pkg_descr localbuildinfo registerFlags

defaultBuildHook
  :: VerbosityHandles
  -> PackageDescription
  -> LocalBuildInfo
  -> UserHooks
  -> BuildFlags
  -> IO ()
defaultBuildHook verbHandles pkg_descr localbuildinfo hooks flags =
  void $
    build_setupHooks
      (builtinPreBuildHooks (buildType pkg_descr), const $ pure ())
      verbHandles
      pkg_descr
      localbuildinfo
      flags
      (allSuffixHandlers hooks)

defaultReplHook
  :: VerbosityHandles
  -> PackageDescription
  -> LocalBuildInfo
  -> UserHooks
  -> ReplFlags
  -> [String]
  -> IO ()
defaultReplHook verbHandles pkg_descr localbuildinfo hooks flags args =
  void $
    repl_setupHooks
      (builtinPreBuildHooks (buildType pkg_descr))
      verbHandles
      pkg_descr
      localbuildinfo
      flags
      (allSuffixHandlers hooks)
      args

defaultRegHook
  :: VerbosityHandles
  -> PackageDescription
  -> LocalBuildInfo
  -> UserHooks
  -> RegisterFlags
  -> IO ()
defaultRegHook verbHandles pkg_descr localbuildinfo _ flags
  | hasLibs pkg_descr =
      registerWithHandles verbHandles pkg_descr localbuildinfo flags
  | otherwise =
      setupMessage
        verbosity
        "Package contains no library to register:"
        (packageId pkg_descr)
  where
    verbosity =
      mkVerbosity verbHandles $
        fromFlag (setupVerbosity $ registerCommonFlags flags)
