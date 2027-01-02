{-# LANGUAGE CPP #-}
{-# LANGUAGE NondecreasingIndentation #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wno-duplicate-exports #-}
{-# OPTIONS_GHC -Wno-redundant-constraints #-}

-- | Generally useful definitions that we expect most test scripts
-- to use.
module Test.Cabal.Prelude
  ( -- * Assertions

    -- ** Assert Marked Output
    -- $marked-output
    assertOutputContains
  , assertOutputDoesNotContain
  , assertOutputMatches
  , assertOutputDoesNotMatch
  , assertOn

    -- ** Assert File
  , assertFileDoesContain
  , assertFileDoesNotContain
  , assertFindInFile
  , assertAnyFileContains
  , assertNoFileContains

    -- ** Assert Glob
  , assertGlobMatches
  , assertGlobDoesNotMatch
  , assertGlobMatchesTestDir
  , assertGlobDoesNotMatchTestDir

    -- ** Other Assertions
  , assertBool
  , assertEqual
  , assertExitCode
  , assertFailure
  , assertNotEqual
  , assertRegex

    -- * Re-exports
  , module Test.Cabal.Prelude
  , module Test.Cabal.Monad
  , module Test.Cabal.NeedleHaystack
  , module Test.Cabal.Run
  , module System.FilePath
  , module Distribution.Utils.Path
  , module Control.Monad
  , module Control.Monad.IO.Class
  , module Distribution.Version
  , module Distribution.Simple.Program
  ) where

import Test.Cabal.Monad
import Test.Cabal.NeedleHaystack
import Test.Cabal.Plan
import Test.Cabal.Run
import Test.Cabal.Script
import Test.Cabal.TestCode

import Distribution.Package
import Distribution.PackageDescription
import Distribution.Parsec (eitherParsec, simpleParsec)
import Distribution.Simple.Compiler (PackageDBCWD, PackageDBStackCWD, PackageDBX (..))
import Distribution.Simple.Configure
  ( getPersistBuildConfig
  )
import Distribution.Simple.PackageDescription (readGenericPackageDescription)
import Distribution.Simple.Program
import Distribution.Simple.Utils
import Distribution.System (Arch (JavaScript), OS (Linux, OSX, Windows), buildArch, buildOS)
import Distribution.Types.LocalBuildInfo
import Distribution.Utils.Path
  ( interpretSymbolicPathCWD
  , makeSymbolicPath
  , relativeSymbolicPath
  )
import Distribution.Version

import Distribution.Compat.Stack

import Text.Regex.TDFA ((=~))

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Monad (foldM, forM_, liftM2, liftM4, unless, void, when)
import Control.Monad.Catch (bracket_)
import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Trans.Reader (asks, runReaderT, withReaderT)
import Control.Retry (exponentialBackoff, limitRetriesByCumulativeDelay)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.Aeson qualified as JSON
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.ByteString.Lazy qualified as BSL
import Data.Char qualified as Char
import Data.List (isPrefixOf, stripPrefix)
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Network.URI (escapeURIString, isAllowedInURI)
import Network.Wait (waitTcpVerbose)
import System.Directory
import System.Environment
import System.Exit (ExitCode (..))
import System.FilePath
import System.FilePath.Glob qualified as Glob (compile, globDir1)
import System.FilePath.Posix qualified as Posix
import System.FilePath.Windows qualified as Windows
import System.IO
import System.OsRelease qualified as OSR
import System.Process

#ifndef mingw32_HOST_OS
import System.Posix.Resource
#endif

-- $marked-output
-- When asserting on the output of a command we only have access to the marked
-- output. That is the output between these markers:
--
-- @
-- -----BEGIN CABAL OUTPUT-----
-- -----END CABAL OUTPUT-----
-- @
--
-- This is the output from 'notice' and `warn` messages. It does not include the
-- output from `debug` or `info` messages. This is mostly because the output
-- from `debug` and `info` messages is not expected to be deterministic.

------------------------------------------------------------------------

-- * Utilities

runM :: FilePath -> [String] -> Maybe String -> TestM Result
runM path args input = do
  env <- getTestEnv
  runM' (Just $ testCurrentDir env) path args input

runM' :: Maybe FilePath -> FilePath -> [String] -> Maybe String -> TestM Result
runM' run_dir path args input = do
  env <- getTestEnv
  r <-
    liftIO $
      run
        run_dir
        (testEnvironment env)
        path
        args
        input
  recordLog r
  requireSuccess r

runProgramM :: Program -> [String] -> Maybe String -> TestM Result
runProgramM prog args input = do
  env <- getTestEnv
  runProgramM' (Just $ testCurrentDir env) prog args input

runProgramM' :: Maybe FilePath -> Program -> [String] -> Maybe String -> TestM Result
runProgramM' run_dir prog args input = do
  configured_prog <- requireProgramM prog
  -- TODO: Consider also using other information from
  -- ConfiguredProgram, e.g., env and args
  runM' run_dir (programPath configured_prog) args input

getLocalBuildInfoM :: TestM LocalBuildInfo
getLocalBuildInfoM = do
  env <- getTestEnv
  liftIO $ getPersistBuildConfig Nothing (makeSymbolicPath $ testDistDir env)

------------------------------------------------------------------------

-- * Changing parameters

withDirectory :: FilePath -> TestM a -> TestM a
withDirectory f =
  withReaderT
    (\env -> env{testRelativeCurrentDir = testRelativeCurrentDir env </> f})

withStoreDir :: TestM a -> TestM a
withStoreDir =
  withReaderT (\env -> env{testMaybeStoreDir = Just (testGeneratedStoreDir env)})

-- We append to the environment list, as per 'getEffectiveEnvironment'
-- which prefers the latest override.
withEnv :: [(String, Maybe String)] -> TestM a -> TestM a
withEnv e = withReaderT (\env -> env{testEnvironment = testEnvironment env ++ e})

-- | Prepend a directory to the PATH
addToPath :: FilePath -> TestM a -> TestM a
addToPath exe_dir action = do
  env <- getTestEnv
  path <- liftIO $ getEnv "PATH"
  let newpath = exe_dir ++ [searchPathSeparator] ++ path
  let new_env = ("PATH", Just newpath) : testEnvironment env
  withEnv new_env action

-- | Write an executable shell script that runs the given program with the
-- arguments it is passed.
writeProgramWrapper
  :: FilePath
  -- ^ path of the script
  -> FilePath
  -- ^ program to run
  -> IO ()
writeProgramWrapper wrapper prog = do
  writeFile wrapper $
    unlines
      [ "#!/bin/sh"
      , "exec " ++ shellQuote prog ++ " \"$@\""
      ]
  perms <- getPermissions wrapper
  setPermissions wrapper (setOwnerExecutable True perms)

-- | Quote a string for a POSIX shell.
shellQuote :: String -> String
shellQuote s = "'" ++ concatMap (\c -> if c == '\'' then "'\\''" else [c]) s ++ "'"

-- HACK please don't use me
withEnvFilter :: (String -> Bool) -> TestM a -> TestM a
withEnvFilter p = withReaderT (\env -> env{testEnvironment = filter (p . fst) (testEnvironment env)})

------------------------------------------------------------------------

-- * Running Setup

marked_verbose :: String
marked_verbose = "-vverbose +markoutput +nowrap"

setup :: String -> [String] -> TestM ()
setup cmd args = void (setup' cmd args)

setup' :: String -> [String] -> TestM Result
setup' = setup'' "."

setup''
  :: FilePath
  -- ^ Subdirectory to find the @.cabal@ file in.
  -> String
  -- ^ Command name
  -> [String]
  -- ^ Arguments
  -> TestM Result
setup'' prefix cmd args = do
  env <- getTestEnv
  let
    verbosity = testVerbosity env
    work_dir = if testRelativeCurrentDir env == "." then Nothing else Just (testRelativeCurrentDir env)
  when ((cmd == "register" || cmd == "copy") && not (testHavePackageDb env)) $
    error "Cannot register/copy without using 'withPackageDb'"
  ghc_path <- programPathM ghcProgram
  haddock_path <- programPathM haddockProgram
  let args' = case cmd of
        "configure" ->
          -- If the package database is empty, setting --global
          -- here will make us error loudly if we try to install
          -- into a bad place.
          [ "--global"
          , -- NB: technically unnecessary with Cabal, but
            -- definitely needed for Setup, which doesn't
            -- respect cabal.config
            "--with-ghc"
          , ghc_path
          , "--with-haddock"
          , haddock_path
          , -- This avoids generating hashes in our package IDs,
            -- which helps the test suite's expect tests.
            "--enable-deterministic"
          , -- These flags make the test suite run faster
            -- Can't do this unless we LD_LIBRARY_PATH correctly
            -- , "--enable-executable-dynamic"
            -- , "--disable-optimization"
            -- Specify where we want our installed packages to go
            "--prefix=" ++ testPrefixDir env
          ]
            ++ packageDBParams (testPackageDBStack env)
            ++ args
        _ -> args
  let rel_dist_dir = definitelyMakeRelative (testCurrentDir env) (testDistDir env)
      work_dir_arg = case work_dir of
        Nothing -> []
        Just wd -> ["--working-dir", wd]
      full_args = work_dir_arg ++ (cmd : [marked_verbose, "--distdir", rel_dist_dir] ++ args')
  defaultRecordMode RecordMarked $ do
    recordHeader ["Setup", cmd]

    -- We test `cabal act-as-setup` when running cabal-tests.
    --
    -- `cabal` and `Setup.hs` do have different interface.
    --
    let pkgDir = makeSymbolicPath $ testTmpDir env </> testRelativeCurrentDir env </> prefix
    pdfile <- liftIO $ tryFindPackageDesc verbosity (Just pkgDir)
    pdesc <- liftIO $ readGenericPackageDescription verbosity (Just pkgDir) $ relativeSymbolicPath pdfile
    if testCabalInstallAsSetup env
      then
        if buildType (packageDescription pdesc) == Simple
          then runProgramM' (Just (testTmpDir env)) cabalProgram ("act-as-setup" : "--" : full_args) Nothing
          else fail "Using act-as-setup for not 'build-type: Simple' package"
      else do
        if buildType (packageDescription pdesc) == Simple
          then runM' (Just $ testTmpDir env) (testSetupPath env) full_args Nothing
          else -- Run the Custom script!
          do
            r <-
              liftIO $
                runghc
                  (testScriptEnv env)
                  (Just $ testTmpDir env)
                  (testEnvironment env)
                  (testRelativeCurrentDir env </> prefix </> "Setup.hs")
                  full_args
            recordLog r
            requireSuccess r

-- This code is very tempting (and in principle should be quick:
-- after all we are loading the built version of Cabal), but
-- actually it costs quite a bit in wallclock time (e.g. 54sec to
-- 68sec on AllowNewer, working with un-optimized Cabal.)
{-
r <- liftIO $ runghc (testScriptEnv env)
                     (Just (testCurrentDir env))
                     (testEnvironment env)
                     "Setup.hs"
                     (cmd : ["-v", "--distdir", testDistDir env] ++ args')
-- don't forget to check results...
-}

definitelyMakeRelative :: FilePath -> FilePath -> FilePath
definitelyMakeRelative base0 path0 =
  let go [] path = joinPath path
      go base [] = joinPath (replicate (length base) "..")
      go (x : xs) (y : ys)
        | x == y = go xs ys
        | otherwise = go (x : xs) [] </> go [] (y : ys)
   in -- NB: It's important to normalize, as otherwise if
      -- we see "foo/./bar" we'll incorrectly conclude that we need
      -- to go "../../.." to get out of it.
      go (splitPath (normalise base0)) (splitPath (normalise path0))

-- | This abstracts the common pattern of configuring and then building.
setup_build :: [String] -> TestM ()
setup_build args = do
  setup "configure" args
  setup "build" []
  return ()

-- | This abstracts the common pattern of "installing" a package.
setup_install :: [String] -> TestM ()
setup_install args = do
  setup "configure" args
  setup "build" []
  setup "copy" []
  setup "register" []
  return ()

-- | This abstracts the common pattern of "installing" a package,
-- with haddock documentation.
setup_install_with_docs :: [String] -> TestM ()
setup_install_with_docs args = do
  setup "configure" args
  setup "build" []
  setup "haddock" []
  setup "copy" []
  setup "register" []
  return ()

packageDBParams :: PackageDBStackCWD -> [String]
packageDBParams dbs =
  "--package-db=clear"
    : map (("--package-db=" ++) . convert) dbs
  where
    convert :: PackageDBCWD -> String
    convert GlobalPackageDB = "global"
    convert UserPackageDB = "user"
    convert (SpecificPackageDB path) = path

------------------------------------------------------------------------

-- * Running cabal

-- cabal cmd args
cabal :: String -> [String] -> TestM ()
cabal cmd args = void (cabal' cmd args)

-- cabal cmd args
cabal' :: String -> [String] -> TestM Result
cabal' = cabalG' []

cabalWithStdin :: String -> [String] -> String -> TestM Result
cabalWithStdin cmd args input = cabalGArgs [] cmd args (Just input)

cabalG :: [String] -> String -> [String] -> TestM ()
cabalG global_args cmd args = void (cabalG' global_args cmd args)

cabalG' :: [String] -> String -> [String] -> TestM Result
cabalG' global_args cmd args = cabalGArgs global_args cmd args Nothing

cabalGArgs :: [String] -> String -> [String] -> Maybe String -> TestM Result
cabalGArgs global_args cmd args input = do
  env <- getTestEnv
  let extra_args
        | cmd
            `elem` [ "v1-update"
                   , "outdated"
                   , "user-config"
                   , "man"
                   , "v1-freeze"
                   , "check"
                   , "gen-bounds"
                   , "get"
                   , "unpack"
                   , "info"
                   , "init"
                   , "haddock-project"
                   ] =
            []
        -- new-build commands are affected by testCabalProjectFile
        | cmd `elem` ["v2-sdist", "path"] =
            ["--project-file=" ++ fp | Just fp <- [testCabalProjectFile env]]
        | cmd == "v2-clean" || cmd == "clean" =
            ["--builddir", testDistDir env]
              ++ ["--project-file=" ++ fp | Just fp <- [testCabalProjectFile env]]
        | "v2-" `isPrefixOf` cmd =
            [ "--builddir"
            , testDistDir env
            , "-j1"
            ]
              ++ ["--project-file=" ++ fp | Just fp <- [testCabalProjectFile env]]
              ++ ["--package-db=" ++ db | Just dbs <- [testPackageDbPath env], db <- dbs]
        | "v1-" `isPrefixOf` cmd =
            ["--builddir", testDistDir env]
              ++ install_args
        | otherwise =
            ["--builddir", testDistDir env]
              ++ ["--package-db=" ++ db | Just dbs <- [testPackageDbPath env], db <- dbs]
              ++ install_args

      install_args
        | cmd == "v1-install" || cmd == "v1-build" = ["-j1"]
        | otherwise = []

      global_args' =
        ["--store-dir=" ++ storeDir | Just storeDir <- [testMaybeStoreDir env]]
          ++ global_args

      cabal_args =
        global_args'
          ++ [cmd, marked_verbose]
          ++ extra_args
          ++ args
  defaultRecordMode RecordMarked $ do
    recordHeader ["cabal", cmd]
    cabal_raw' cabal_args input

cabal_raw' :: [String] -> Maybe String -> TestM Result
cabal_raw' cabal_args input = runProgramM cabalProgram cabal_args input

withProjectFile :: FilePath -> TestM a -> TestM a
withProjectFile fp m =
  withReaderT (\env -> env{testCabalProjectFile = Just fp}) m

-- | Assuming we've successfully configured a new-build project,
-- read out the plan metadata so that we can use it to do other
-- operations.
withPlan :: TestM a -> TestM a
withPlan m = do
  env0 <- getTestEnv
  let filepath = testDistDir env0 </> "cache" </> "plan.json"
  mplan <- JSON.eitherDecode `fmap` liftIO (BSL.readFile filepath)
  case mplan of
    Left err -> fail $ "withPlan: cannot decode plan " ++ err
    Right plan -> withReaderT (\env -> env{testPlan = Just plan}) m

-- | Run an executable from a package.  Requires 'withPlan' to have
-- been run so that we can find the dist dir.
runPlanExe
  :: String {- package name -}
  -> String {- component name -}
  -> [String]
  -> TestM ()
runPlanExe pkg_name cname args = void $ runPlanExe' pkg_name cname args

-- | Run an executable from a package.  Requires 'withPlan' to have
-- been run so that we can find the dist dir.  Also returns 'Result'.
runPlanExe'
  :: String {- package name -}
  -> String {- component name -}
  -> [String]
  -> TestM Result
runPlanExe' pkg_name cname args = do
  exePath <- planExePath pkg_name cname
  defaultRecordMode RecordAll $ do
    recordHeader [pkg_name, cname]
    runM exePath args Nothing

planExePath
  :: String {- package name -}
  -> String {- component name -}
  -> TestM FilePath
planExePath pkg_name cname = do
  Just plan <- testPlan `fmap` getTestEnv
  let distDirOrBinFile =
        planDistDir
          plan
          (mkPackageName pkg_name)
          (CExeName (mkUnqualComponentName cname))
      exePath = case distDirOrBinFile of
        DistDir dist_dir -> dist_dir </> "build" </> cname </> cname
        BinFile bin_file -> bin_file
  return exePath

-- | Read the 'LocalBuildInfo' of the main library of a package.  Requires
-- 'withPlan' to have been run so that we can find the dist dir.
getPlanLocalBuildInfoM
  :: String {- package name -}
  -> TestM LocalBuildInfo
getPlanLocalBuildInfoM pkg_name = do
  Just plan <- testPlan `fmap` getTestEnv
  case planDistDir plan (mkPackageName pkg_name) (CLibName LMainLibName) of
    DistDir dist_dir ->
      liftIO $ getPersistBuildConfig Nothing (makeSymbolicPath dist_dir)
    BinFile _ ->
      error $ "getPlanLocalBuildInfoM: " ++ pkg_name ++ " has no dist dir"

------------------------------------------------------------------------

-- * Running ghc-pkg

withPackageDb :: TestM a -> TestM a
withPackageDb m = do
  env <- getTestEnv
  let db_path = testPackageDbDir env
  if testHavePackageDb env
    then m
    else withReaderT
      ( \nenv ->
          nenv
            { testPackageDBStack =
                testPackageDBStack env
                  ++ [SpecificPackageDB db_path]
            , testHavePackageDb = True
            }
      )
      $ do
        ghcPkg "init" [db_path]
        m

-- | Don't pass `--package-db` to cabal-install, so it won't find the specific version of
-- `Cabal` which you have configured the testsuite to run with. You probably don't want to use
-- this unless you are testing the `--package-db` flag itself.
noCabalPackageDb :: TestM a -> TestM a
noCabalPackageDb m = withReaderT (\nenv -> nenv{testPackageDbPath = Nothing}) m

ghcPkg :: String -> [String] -> TestM ()
ghcPkg cmd args = void (ghcPkg' cmd args)

ghcPkg' :: String -> [String] -> TestM Result
ghcPkg' cmd args = do
  env <- getTestEnv
  unless (testHavePackageDb env) $
    error "Must initialize package database using withPackageDb"
  -- NB: testDBStack already has the local database
  ghcConfProg <- requireProgramM ghcProgram
  let db_stack = testPackageDBStack env
      extraArgs =
        ghcPkgPackageDBParams
          ( fromMaybe
              (error "ghc-pkg: cannot detect version")
              (programVersion ghcConfProg)
          )
          db_stack
  recordHeader ["ghc-pkg", cmd]
  runProgramM ghcPkgProgram (cmd : extraArgs ++ args) Nothing

ghcPkgPackageDBParams :: Version -> PackageDBStackCWD -> [String]
ghcPkgPackageDBParams version dbs = concatMap convert dbs
  where
    convert :: PackageDBCWD -> [String]
    -- Ignoring global/user is dodgy but there's no way good
    -- way to give ghc-pkg the correct flags in this case.
    convert GlobalPackageDB = []
    convert UserPackageDB = []
    convert (SpecificPackageDB path)
      | version >= mkVersion [7, 6] =
          ["--package-db=" ++ path]
      | otherwise =
          ["--package-conf=" ++ path]

------------------------------------------------------------------------

-- * Running other things

-- | Run an executable that was produced by cabal.  The @exe_name@
-- is precisely the name of the executable section in the file.
runExe :: String -> [String] -> TestM ()
runExe exe_name args = void (runExe' exe_name args)

runExe' :: String -> [String] -> TestM Result
runExe' exe_name args = do
  env <- getTestEnv
  defaultRecordMode RecordAll $ do
    recordHeader [exe_name]
    runM (testDistDir env </> "build" </> exe_name </> exe_name) args Nothing

-- | Run an executable that was installed by cabal.  The @exe_name@
-- is precisely the name of the executable.
runInstalledExe :: String -> [String] -> TestM ()
runInstalledExe exe_name args = void (runInstalledExe' exe_name args)

-- | Run an executable that was installed by cabal.  Use this
-- instead of 'runInstalledExe' if you need to inspect the
-- stdout/stderr output.
runInstalledExe' :: String -> [String] -> TestM Result
runInstalledExe' exe_name args = do
  env <- getTestEnv
  defaultRecordMode RecordAll $ do
    recordHeader [exe_name]
    runM (testPrefixDir env </> "bin" </> exe_name) args Nothing

-- | Run a shell command in the current directory.
shell :: String -> [String] -> TestM Result
shell exe args = runM exe args Nothing

------------------------------------------------------------------------

-- * Repository manipulation

-- Workflows we support:
--  1. Test comes with some packages (directories in repository) which
--  should be in the repository and available for depsolving/installing
--  into global store.
--
-- Workflows we might want to support in the future
--  * Regression tests may want to test on Hackage index.  They will
--  operate deterministically as they will be pinned to a timestamp.
--  (But should we allow this? Have to download the tarballs in that
--  case. Perhaps dep solver only!)
--  * We might sdist a local package, and then upload it to the
--  repository
--  * Some of our tests involve old versions of Cabal.  This might
--  be one of the rare cases where we're willing to grab the entire
--  tarball.
--
-- Properties we want to hold:
--  1. Tests can be run offline.  No dependence on hackage.haskell.org
--  beyond what we needed to actually get the build of Cabal working
--  itself
--  2. Tests are deterministic.  Updates to Hackage should not cause
--  tests to fail.  (OTOH, it's good to run tests on most recent
--  Hackage index; some sort of canary test which is run nightly.
--  Point is it should NOT be tied to cabal source code.)
--
-- Technical notes:
--  * We depend on hackage-repo-tool binary.  It would better if it was
--  libified into hackage-security but this has not been done yet.
--

hackageRepoTool :: String -> [String] -> TestM ()
hackageRepoTool cmd args = void $ hackageRepoTool' cmd args

hackageRepoTool' :: String -> [String] -> TestM Result
hackageRepoTool' cmd args = do
  recordHeader ["hackage-repo-tool", cmd]
  runProgramM hackageRepoToolProgram (cmd : args) Nothing

tar :: [String] -> TestM ()
tar args = void $ tar' args

tar' :: [String] -> TestM Result
tar' args = do
  recordHeader ["tar"]
  runProgramM tarProgram args Nothing

-- | Creates a tarball of a directory, such that if you
-- archive the directory "/foo/bar/baz" to "mine.tgz", @tar tf@ reports
-- @baz/file1@, @baz/file2@, etc.
archiveTo :: FilePath -> FilePath -> TestM ()
src `archiveTo` dst = do
  -- TODO: Consider using the @tar@ library?
  let (src_parent, src_dir) = splitFileName src
  -- TODO: --format ustar, like createArchive?
  -- --force-local is necessary for handling colons in Windows paths.
  tar $
    ["-czf", dst]
      ++ ["-C", src_parent, src_dir]

infixr 4 `archiveTo`

-- | Like 'withRepo', but doesn't run @cabal update@.
withRepoNoUpdate :: FilePath -> TestM a -> TestM a
withRepoNoUpdate repo_dir m = do
  env <- getTestEnv

  -- 1. Initialize repo directory
  let package_dir = testRepoDir env
  liftIO $ createDirectoryIfMissing True package_dir

  -- 2. Create tarballs
  pkgs <- liftIO $ listDirectory (testCurrentDir env </> repo_dir)
  forM_ pkgs $ \pkg -> do
    let srcPath = testCurrentDir env </> repo_dir </> pkg
    let destPath = package_dir </> pkg
    isPreferredVersionsFile <-
      liftIO $
        -- validate this is the "magic" 'preferred-versions' file
        -- and perform a sanity-check whether this is actually a file
        -- and not a package that happens to have the same name.
        if pkg == "preferred-versions"
          then doesFileExist srcPath
          else return False
    case pkg of
      '.' : _ -> return ()
      _
        | isPreferredVersionsFile ->
            liftIO $ copyFile srcPath destPath
        | otherwise ->
            archiveTo
              srcPath
              (destPath <.> "tar.gz")

  -- 3. Wire it up in .cabal/config
  -- TODO: libify this
  let package_cache = testCabalDir env </> "packages"
  liftIO $
    BSL.appendFile (testUserCabalConfigFile env) $
      toUTF8LBS $
        unlines
          [ "repository test-local-repo"
          , "  url: " ++ repoUri env
          , "remote-repo-cache: " ++ package_cache
          ]
  liftIO $ print $ testUserCabalConfigFile env
  liftIO $ print =<< readFile (testUserCabalConfigFile env)

  -- 4. Profit
  withReaderT (\env' -> env'{testHaveRepo = True}) m
  where
    -- TODO: Arguably should undo everything when we're done...

    repoUri env =
      "file+noindex:"
        ++ ( if isWindows
              then
                map
                  ( \x ->
                      if x == Windows.pathSeparator
                        then Posix.pathSeparator
                        else x
                  )
              else ("//" ++)
           )
          (escapeURIString isAllowedInURI $ testRepoDir env)

-- | Generate an external repository.
withRepo
  :: FilePath
  -- ^ A directory of package directories, relative to 'testCurrentDir'.
  -> TestM a
  -> TestM a
withRepo repo_dir m = do
  withRepoNoUpdate repo_dir $ do
    -- Update our local index
    -- Note: this doesn't do anything for file+noindex repositories.
    cabal "v2-update" ["-z"]
    m

-- | Generate a secure repository in 'testRepoDir' with @hackage-repo-tool@.
createSecureRepo
  :: FilePath
  -- ^ A directory of package directories, relative to 'testCurrentDir'.
  -> TestM FilePath
  -- ^ The directory of the repository.
createSecureRepo repoDir = do
  env <- getTestEnv

  let workDir = testRepoDir env

  -- 1. Initialize repo and repo_keys directory
  let keysDir = workDir </> "keys"
  let packageDir = workDir </> "package"

  liftIO $ createDirectoryIfMissing True packageDir
  liftIO $ createDirectoryIfMissing True keysDir

  -- 2. Create tarballs
  entries <- liftIO $ listDirectory (testCurrentDir env </> repoDir)
  forM_ entries $ \entry -> do
    let srcPath = testCurrentDir env </> repoDir </> entry
    let destPath = packageDir </> entry
    isPreferredVersionsFile <-
      liftIO $
        -- validate this is the "magic" 'preferred-versions' file
        -- and perform a sanity-check whether this is actually a file
        -- and not a package that happens to have the same name.
        if entry == "preferred-versions"
          then doesFileExist srcPath
          else return False
    case entry of
      '.' : _ -> return ()
      _
        | isPreferredVersionsFile ->
            liftIO $ copyFile srcPath destPath
        | otherwise ->
            archiveTo srcPath (destPath <.> "tar.gz")

  -- 3. Create keys and bootstrap repository
  hackageRepoTool "create-keys" ["--keys", keysDir]
  hackageRepoTool "bootstrap" ["--keys", keysDir, "--repo", workDir]

  return workDir

-- | Generate a secure repository that cabal reads from the file system, with
-- a @file:@ URL. The path in the URL is percent-encoded. This needs POSIX
-- paths.
withSecureFileRepo
  :: FilePath
  -- ^ A directory of package directories, relative to 'testCurrentDir'.
  -> TestM a
  -> TestM a
withSecureFileRepo repoDir m = do
  -- we rely on hackage-repo-tool to set up the secure repository
  skipUnless "no hackage-repo-tool" =<< isAvailableProgram hackageRepoToolProgram

  env <- getTestEnv
  workDir <- createSecureRepo repoDir

  -- Wire it up in .cabal/config
  let package_cache = testCabalDir env </> "packages"
  liftIO $ do
    -- The cache directory of a repository with a file URL has to exist before
    -- the first update, see #4136.
    createDirectoryIfMissing True (package_cache </> "repository.localhost")
    appendFile (testUserCabalConfigFile env) $
      unlines
        [ "repository repository.localhost"
        , "  url: file:" ++ escapeURIString isAllowedInURI workDir
        , "  secure: True"
        , "  root-keys:"
        , "  key-threshold: 0"
        , "remote-repo-cache: " ++ package_cache
        ]
    putStrLn $ testUserCabalConfigFile env
    putStrLn =<< readFile (testUserCabalConfigFile env)

  withReaderT (\env' -> env'{testHaveRepo = True}) m

-- | Generate a remote repository.
withRemoteRepo
  :: FilePath
  -- ^ A directory of package directories, relative to 'testCurrentDir'.
  -> TestM a
  -> TestM a
withRemoteRepo repoDir m = do
  -- we rely on the presence of python3 for a simple http server
  skipUnless "no python3" =<< isAvailableProgram python3Program
  -- we rely on hackage-repo-tool to set up the secure repository
  skipUnless "no hackage-repo-tool" =<< isAvailableProgram hackageRepoToolProgram

  env <- getTestEnv

  -- 1-3. Create the tarballs and keys and bootstrap the repository
  workDir <- createSecureRepo repoDir

  -- 4. Wire it up in .cabal/config
  let package_cache = testCabalDir env </> "packages"
  -- In the following we launch a python http server to serve the remote
  -- repository. When the http server is ready we proceed with the tests.
  -- NOTE 1: it's important that both the http server and cabal use the
  -- same hostname ("localhost"), otherwise there could be a mismatch
  -- (depending on the details of the host networking settings).
  -- NOTE 2: here we use a fixed port (8000). This can cause problems in
  -- case multiple tests are running concurrently or other another
  -- process on the developer machine is using the same port.
  liftIO $ do
    appendFile (testUserCabalConfigFile env) $
      unlines
        [ "repository repository.localhost"
        , "  url: http://localhost:8000/"
        , "  secure: True"
        , "  root-keys:"
        , "  key-threshold: 0"
        , "remote-repo-cache: " ++ package_cache
        ]
    putStrLn $ testUserCabalConfigFile env
    putStrLn =<< readFile (testUserCabalConfigFile env)

    withAsync
      (flip runReaderT env $ python3 ["-m", "http.server", "-d", workDir, "--bind", "localhost", "8000"])
      ( \_ -> do
          -- wait for the python webserver to come up with a exponential
          -- backoff starting from 50ms, up to a maximum wait of 60s
          _ <- waitTcpVerbose putStrLn (limitRetriesByCumulativeDelay 60000000 $ exponentialBackoff 50000) "localhost" "8000"
          r <- runReaderT m (env{testHaveRepo = True})
          -- Windows fails to kill the python server when the function above
          -- is complete, so we kill it directly via CMD.
          when (buildOS == Windows) $ void $ createProcess_ "kill python" $ System.Process.shell "taskkill /F /IM python3.exe"
          pure r
      )

-- | Record a header to help identify the output to the expect
-- log.  Unlike the 'recordLog', we don't record all arguments;
-- just enough to give you an idea of what the command might have
-- been.  (This is because the arguments may not be deterministic,
-- so we don't want to spew them to the log.)
recordHeader :: [String] -> TestM ()
recordHeader args = do
  env <- getTestEnv
  let mode = testRecordMode env
      str_header = "# " ++ unwords args ++ "\n"
      rec_header = toUTF8BS str_header
  case mode of
    DoNotRecord -> return ()
    _ -> do
      initWorkDir
      liftIO $ putStr str_header
      liftIO $ BS.appendFile (testWorkDir env </> "test.log") rec_header
      liftIO $ BS.appendFile (testActualFile env) rec_header

------------------------------------------------------------------------

-- * Test helpers

------------------------------------------------------------------------

-- * Subprocess run results
assertFailure :: WithCallStack (String -> m a)
assertFailure msg = withFrozenCallStack $ error msg

assertExitCode :: MonadIO m => WithCallStack (ExitCode -> Result -> m ())
assertExitCode code result =
  when (code /= resultExitCode result) $
    assertFailure $
      "Expected exit code: "
        ++ show code
        ++ "\nActual: "
        ++ show (resultExitCode result)

assertEqual :: (Eq a, Show a, MonadIO m) => WithCallStack (String -> a -> a -> m ())
assertEqual s x y =
  withFrozenCallStack $
    when (x /= y) $
      error (s ++ ":\nExpected: " ++ show x ++ "\nActual: " ++ show y)

assertNotEqual :: (Eq a, Show a, MonadIO m) => WithCallStack (String -> a -> a -> m ())
assertNotEqual s x y =
  withFrozenCallStack $
    when (x == y) $
      error (s ++ ":\nGot both: " ++ show x)

assertBool :: MonadIO m => WithCallStack (String -> Bool -> m ())
assertBool s x =
  withFrozenCallStack $
    unless x $
      error s

shouldExist :: MonadIO m => WithCallStack (FilePath -> m ())
shouldExist path =
  withFrozenCallStack $
    liftIO $
      doesFileExist path >>= assertBool (path ++ " should exist")

shouldNotExist :: MonadIO m => WithCallStack (FilePath -> m ())
shouldNotExist path =
  withFrozenCallStack $
    liftIO $
      doesFileExist path >>= assertBool (path ++ " should exist") . not

shouldDirectoryExist :: MonadIO m => WithCallStack (FilePath -> m ())
shouldDirectoryExist path =
  withFrozenCallStack $
    liftIO $
      doesDirectoryExist path >>= assertBool (path ++ " should exist")

shouldDirectoryNotExist :: MonadIO m => WithCallStack (FilePath -> m ())
shouldDirectoryNotExist path =
  withFrozenCallStack $
    liftIO $
      doesDirectoryExist path >>= assertBool (path ++ " should not exist") . not

assertRegex :: MonadIO m => String -> String -> Result -> m ()
assertRegex msg regex r =
  withFrozenCallStack $
    let out = resultOutput r
     in assertBool
          (msg ++ ",\nactual output:\n" ++ out)
          (out =~ regex)

fails :: TestM a -> TestM a
fails = withReaderT (\env -> env{testShouldFail = not (testShouldFail env)})

defaultRecordMode :: RecordMode -> TestM a -> TestM a
defaultRecordMode mode =
  withReaderT
    ( \env ->
        env
          { testRecordDefaultMode = mode
          }
    )

recordMode :: RecordMode -> TestM a -> TestM a
recordMode mode =
  withReaderT
    ( \env ->
        env
          { testRecordUserMode = Just mode
          }
    )

-- See Note [Multiline Needles]
assertOutputContains :: MonadIO m => WithCallStack (String -> Result -> m ())
assertOutputContains =
  assertOn
    isInfixOf
    needleHaystack
      { txHaystack = TxFwdBwd{txBwd = delimitLines, txFwd = encodeLf}
      }

assertOutputDoesNotContain :: MonadIO m => WithCallStack (String -> Result -> m ())
assertOutputDoesNotContain =
  assertOn
    isInfixOf
    needleHaystack
      { expectNeedleInHaystack = False
      , txHaystack = TxFwdBwd{txBwd = delimitLines, txFwd = encodeLf}
      }

-- | Asserts that the output contains the expected text verbatim. The text can
-- be many lines, such as the contents of a file read with 'readFileVerbatim'.
-- Its lines have to be found together and in order, with nothing between them.
--
-- Carriage returns are dropped from the expected text and from the output
-- before they are compared, so a line break matches whether it is LF or CRLF.
-- Nothing else is changed. Spaces and line breaks have to match exactly.
--
-- When the text is not found, the failure message shows it with each line
-- between @^@ and @$@ markers, so that leading and trailing spaces can be seen.
--
-- > readFileVerbatim "msg.expect.txt" >>= (`assertOutputContainsVerbatim` res)
--
-- For expected text with file paths in it, apply 'normalizePathSeparators' to
-- it first so that the test also passes on Windows.
assertOutputContainsVerbatim :: MonadIO m => WithCallStack (String -> Result -> m ())
assertOutputContainsVerbatim =
  -- See Note [Multiline Needles]
  assertOn isInfixOf multilineNeedleHaystack

-- See Note [Multiline Needles]
assertOn :: MonadIO m => WithCallStack (NeedleHaystackCompare -> NeedleHaystack -> String -> Result -> m ())
assertOn isIn NeedleHaystack{..} (txFwd txNeedle -> needle) (txFwd txHaystack . resultOutput -> output) =
  withFrozenCallStack $
    if expectNeedleInHaystack
      then
        unless (needle `isIn` output) $
          assertFailure $
            "expected:\n"
              ++ txBwd txNeedle needle
              ++ if displayHaystack
                then "\nin output:\n" ++ txBwd txHaystack output
                else ""
      else
        when (needle `isIn` output) $
          assertFailure $
            "unexpected:\n"
              ++ txBwd txNeedle needle
              ++ if displayHaystack
                then "\nin output:\n" ++ txBwd txHaystack output
                else ""

assertOutputMatches :: MonadIO m => WithCallStack (String -> Result -> m ())
assertOutputMatches =
  assertOn
    (flip (=~))
    needleHaystack
      { txNeedle = TxFwdBwd{txBwd = ("regex match with '" ++) . (++ "'"), txFwd = id}
      , txHaystack = TxFwdBwd{txBwd = delimitLines, txFwd = encodeLf}
      }

assertOutputDoesNotMatch :: MonadIO m => WithCallStack (String -> Result -> m ())
assertOutputDoesNotMatch =
  assertOn
    (flip (=~))
    needleHaystack
      { expectNeedleInHaystack = False
      , txNeedle = TxFwdBwd{txBwd = ("regex match with '" ++) . (++ "'"), txFwd = id}
      , txHaystack = TxFwdBwd{txBwd = delimitLines, txFwd = encodeLf}
      }

assertFindInFile :: MonadIO m => WithCallStack (String -> FilePath -> m ())
assertFindInFile needle path =
  withFrozenCallStack $
    liftIO $
      withFileContents
        path
        ( \contents ->
            unless
              (needle `isInfixOf` contents)
              ( assertFailure
                  ( "expected: "
                      ++ needle
                      ++ "\n"
                      ++ " in file: "
                      ++ path
                  )
              )
        )

assertFileDoesContain :: MonadIO m => WithCallStack (FilePath -> String -> m ())
assertFileDoesContain path needle =
  withFrozenCallStack $
    liftIO $
      withFileContents
        path
        ( \contents ->
            unless
              (needle `isInfixOf` contents)
              ( assertFailure
                  ( "expected: "
                      ++ needle
                      ++ "\n"
                      ++ " in file: "
                      ++ path
                  )
              )
        )

assertFileDoesNotContain :: MonadIO m => WithCallStack (FilePath -> String -> m ())
assertFileDoesNotContain path needle =
  withFrozenCallStack $
    liftIO $
      withFileContents
        path
        ( \contents ->
            when
              (needle `isInfixOf` contents)
              ( assertFailure
                  ( "expected: "
                      ++ needle
                      ++ "\n"
                      ++ " in file: "
                      ++ path
                  )
              )
        )

-- | Assert that at least one of the given paths contains the given search string.
assertAnyFileContains :: MonadIO m => WithCallStack ([FilePath] -> String -> m ())
assertAnyFileContains paths needle = do
  let findOne found path =
        if found
          then pure found
          else withFileContents path $ \contents ->
            pure $! needle `isInfixOf` contents
  foundNeedle <- liftIO $ foldM findOne False paths
  withFrozenCallStack $
    unless foundNeedle $
      assertFailure $
        "expected: "
          <> needle
          <> "\nin one of:\n"
          <> unlines (map ("* " <>) paths)

-- | Assert that none of the given paths contains the given search string.
assertNoFileContains :: MonadIO m => WithCallStack ([FilePath] -> String -> m ())
assertNoFileContains paths needle =
  liftIO $
    forM_ paths $
      \path ->
        assertFileDoesNotContain path needle

-- | The directory where script build artifacts are expected to be cached
getScriptCacheDirectory :: FilePath -> TestM FilePath
getScriptCacheDirectory script = do
  cabalDir <- testCabalDir `fmap` getTestEnv
  hashinput <- liftIO $ canonicalizePath script
  let hash = fromUTF8BS . Base16.encode . BS.take 26 . SHA256.hash . toUTF8BS $ hashinput
  return $ cabalDir </> "script-builds" </> hash

------------------------------------------------------------------------

-- * Globs

-- | Match a glob from a root directory and return the results.
matchGlob :: MonadIO m => FilePath -> String -> m [FilePath]
matchGlob root glob = do
  liftIO $ Glob.globDir1 (Glob.compile glob) root

-- | Assert that a glob matches at least one path in the given root directory.
--
-- The matched paths are returned for further validation.
assertGlobMatches :: MonadIO m => WithCallStack (FilePath -> String -> m [FilePath])
assertGlobMatches root glob = do
  results <- matchGlob root glob
  withFrozenCallStack $
    when (null results) $
      assertFailure $
        "Expected glob " <> show glob <> " to match in " <> show root
  pure results

-- | Assert that a glob matches no paths in the given root directory.
assertGlobDoesNotMatch :: MonadIO m => WithCallStack (FilePath -> String -> m ())
assertGlobDoesNotMatch root glob = do
  results <- matchGlob root glob
  withFrozenCallStack $
    unless (null results) $
      assertFailure $
        "Expected glob "
          <> show glob
          <> " to not match any paths in "
          <> show root
          <> ", but the following matches were found:"
          <> unlines (map ("* " <>) results)

-- | Assert that a glob matches a path in the given root directory.
--
-- The root directory is determined from the `TestEnv` with a function like `testDistDir`.
--
-- The matched paths are returned for further validation.
assertGlobMatchesTestDir :: WithCallStack ((TestEnv -> FilePath) -> String -> TestM [FilePath])
assertGlobMatchesTestDir rootSelector glob = do
  root <- asks rootSelector
  assertGlobMatches root glob

-- | Assert that a glob matches a path in the given root directory.
--
-- The root directory is determined from the `TestEnv` with a function like `testDistDir`.
assertGlobDoesNotMatchTestDir :: WithCallStack ((TestEnv -> FilePath) -> String -> TestM ())
assertGlobDoesNotMatchTestDir rootSelector glob = do
  root <- asks rootSelector
  assertGlobDoesNotMatch root glob

------------------------------------------------------------------------

-- * Skipping tests

testCompilerWithArgs :: [String] -> TestM Bool
testCompilerWithArgs args = do
  env <- getTestEnv
  ghc_path <- programPathM ghcProgram
  let prof_test_hs = testWorkDir env </> "Prof.hs"
  liftIO $ writeFile prof_test_hs "module Prof where"
  r <-
    liftIO $
      run
        (Just $ testCurrentDir env)
        (testEnvironment env)
        ghc_path
        (["-c", prof_test_hs] ++ args)
        Nothing
  return (resultExitCode r == ExitSuccess)

hasProfiledLibraries, hasProfiledSharedLibraries, hasSharedLibraries :: TestM Bool
hasProfiledLibraries = testCompilerWithArgs ["-prof"]
hasProfiledSharedLibraries = testCompilerWithArgs ["-prof", "-dynamic"]
hasSharedLibraries = testCompilerWithArgs ["-dynamic"]

skipIfNoSharedLibraries :: TestM ()
skipIfNoSharedLibraries = skipUnless "no shared libraries" =<< hasSharedLibraries

skipIfNoProfiledLibraries :: TestM ()
skipIfNoProfiledLibraries = skipUnless "no profiled libraries" =<< hasProfiledLibraries

-- | Check if the GHC that is used for compiling package tests has
-- a shared library of the cabal library under test in its database.
--
-- An example where this is needed is if you want to dynamically link
-- detailed-0.9 test suites, since those depend on the Cabal library unde rtest.
hasCabalShared :: TestM Bool
hasCabalShared = testHaveCabalShared <$> getTestEnv

anyCabalVersion :: WithCallStack (String -> TestM Bool)
anyCabalVersion = isCabalVersion any

allCabalVersion :: WithCallStack (String -> TestM Bool)
allCabalVersion = isCabalVersion all

-- Used by cabal-install tests to determine which Cabal library versions are
-- available. Given a version range, and a predicate on version ranges,
-- are there any installed packages Cabal library
-- versions which satisfy these.
isCabalVersion :: WithCallStack (((Version -> Bool) -> [Version] -> Bool) -> String -> TestM Bool)
isCabalVersion decide range = do
  env <- getTestEnv
  cabal_pkgs <- ghcPkg_raw' $ ["--global", "list", "Cabal", "--simple"] ++ ["--package-db=" ++ db | Just dbs <- [testPackageDbPath env], db <- dbs]
  let pkg_versions :: [PackageIdentifier] = mapMaybe simpleParsec (words (resultOutput cabal_pkgs))
  vr <- case eitherParsec range of
    Left err -> fail err
    Right vr -> return vr
  return $ decide (`withinRange` vr) (map pkgVersion pkg_versions)

-- | Skip a test unless any available Cabal library version matches the predicate.
skipUnlessAnyCabalVersion :: String -> TestM ()
skipUnlessAnyCabalVersion range = skipUnless ("needs any Cabal " ++ range) =<< anyCabalVersion range

-- | Skip a test if any available Cabal library version matches the predicate.
skipIfAnyCabalVersion :: String -> TestM ()
skipIfAnyCabalVersion range = skipIf ("incompatible with Cabal " ++ range) =<< anyCabalVersion range

-- | Skip a test unless all Cabal library versions match the predicate.
skipUnlessAllCabalVersion :: String -> TestM ()
skipUnlessAllCabalVersion range = skipUnless ("needs all Cabal " ++ range) =<< allCabalVersion range

-- | Skip a test if all the Cabal library version matches a predicate.
skipIfAllCabalVersion :: String -> TestM ()
skipIfAllCabalVersion range = skipIf ("incompatible with Cabal " ++ range) =<< allCabalVersion range

isGhcVersion :: WithCallStack (String -> TestM Bool)
isGhcVersion range = do
  ghc_program <- requireProgramM ghcProgram
  v <- case programVersion ghc_program of
    Nothing ->
      error $
        "isGhcVersion: no ghc version for "
          ++ show (programLocation ghc_program)
    Just v -> return v
  vr <- case eitherParsec range of
    Left err -> fail err
    Right vr -> return vr
  return (v `withinRange` vr)

skipUnlessGhcVersion :: String -> TestM ()
skipUnlessGhcVersion range = skipUnless ("needs ghc " ++ range) =<< isGhcVersion range

-- | Skip a test unless there is a MicroHs that Cabal builds with.
skipUnlessMhs :: TestM ()
skipUnlessMhs = do
  env <- getTestEnv
  progdb <- liftIO $ configureProgram (testVerbosity env) mhsProgram (testProgramDb env)
  skipUnless "no mhs 0.18.8.0 or later" $
    maybe False (>= mkVersion [0, 18, 8, 0]) (programVersion =<< lookupProgram mhsProgram progdb)

skipIfGhcVersion :: String -> TestM ()
skipIfGhcVersion range = skipIf ("incompatible with ghc " ++ range) =<< isGhcVersion range

skipUnlessJavaScript :: IO ()
skipUnlessJavaScript = skipUnlessIO "needs the JavaScript backend" isJavaScript

skipIfJavaScript :: IO ()
skipIfJavaScript = skipIfIO "incompatible with the JavaScript backend" isJavaScript

requireGhcSupportsMultiRepl :: TestM ()
requireGhcSupportsMultiRepl =
  skipUnlessGhcVersion ">= 9.4"

isWindows :: Bool
isWindows = buildOS == Windows

isCI :: IO Bool
isCI = isJust <$> lookupEnv "CI"

isOSX :: Bool
isOSX = buildOS == OSX

isLinux :: Bool
isLinux = buildOS == Linux

isJavaScript :: Bool
isJavaScript = buildArch == JavaScript

-- should probably be `hostArch` but Cabal doesn't distinguish build platform
-- and host platform

skipIfWindows :: String -> IO ()
skipIfWindows why = skipIfIO ("Windows " <> why) isWindows

skipIfAlpine :: String -> IO ()
skipIfAlpine why = do
  mres <- OSR.parseOsRelease
  let b = case mres of
        Just (OSR.OsReleaseResult{OSR.osRelease = OSR.OsRelease{OSR.id = osId}})
          | isLinux -> osId == "alpine"
        _ -> False
  skipIfIO ("Alpine " <> why) b

skipUnlessWindows :: IO ()
skipUnlessWindows = skipIfIO "Only interesting in Windows" (not isWindows)

skipIfOSX :: String -> IO ()
skipIfOSX why = skipIfIO ("OSX " <> why) isOSX

skipIfCI :: IssueID -> IO ()
skipIfCI ticket = skipIfIO ("CI, see #" <> show ticket) =<< isCI

skipIfCIAndWindows :: MonadIO m => IssueID -> m ()
skipIfCIAndWindows ticket = liftIO $ skipIfIO ("Windows CI, see #" <> show ticket) . (isWindows &&) =<< isCI

skipIfCIAndOSX :: IssueID -> IO ()
skipIfCIAndOSX ticket = skipIfIO ("OSX CI, see #" <> show ticket) . (isOSX &&) =<< isCI

expectBrokenIfWindows :: IssueID -> TestM a -> TestM a
expectBrokenIfWindows ticket = expectBrokenIf isWindows ticket

expectBrokenIfWindowsCI :: IssueID -> TestM a -> TestM a
expectBrokenIfWindowsCI ticket m = do
  ci <- liftIO isCI
  expectBrokenIf (isWindows && ci) ticket m

expectBrokenIfWindowsCIAndGhc :: String -> IssueID -> TestM a -> TestM a
expectBrokenIfWindowsCIAndGhc range ticket m = do
  ghcVer <- isGhcVersion range
  ci <- liftIO isCI
  expectBrokenIf (isWindows && ghcVer && ci) ticket m

expectBrokenIfWindowsAndGhc :: String -> IssueID -> TestM a -> TestM a
expectBrokenIfWindowsAndGhc range ticket m = do
  ghcVer <- isGhcVersion range
  expectBrokenIf (isWindows && ghcVer) ticket m

expectBrokenIfOSXAndGhc :: String -> IssueID -> TestM a -> TestM a
expectBrokenIfOSXAndGhc range ticket m = do
  ghcVer <- isGhcVersion range
  expectBrokenIf (isOSX && ghcVer) ticket m

expectBrokenIfGhc :: String -> IssueID -> TestM a -> TestM a
expectBrokenIfGhc range ticket m = do
  ghcVer <- isGhcVersion range
  expectBrokenIf ghcVer ticket m

flakyIfCI :: IssueID -> TestM a -> TestM a
flakyIfCI ticket m = do
  ci <- liftIO isCI
  flakyIf ci ticket m

flakyIfWindows :: IssueID -> TestM a -> TestM a
flakyIfWindows ticket m = flakyIf isWindows ticket m

normalizeWindowsOutput :: String -> String
normalizeWindowsOutput = if isWindows then map (\x -> case x of '/' -> '\\'; _ -> x) else id

getOpenFilesLimit :: TestM (Maybe Integer)
#ifdef mingw32_HOST_OS
-- No MS-specified limit, was determined experimentally on Windows 10 Pro x64,
-- matches other online reports from other versions of Windows.
getOpenFilesLimit = return (Just 2048)
#else
getOpenFilesLimit = liftIO $ do
    ResourceLimits { softLimit } <- getResourceLimit ResourceOpenFiles
    case softLimit of
        ResourceLimit n | n >= 0 && n <= 4096 -> return (Just n)
        _                                     -> return Nothing
#endif

-- | Run a test action with a given limit on open files. The test's own
-- process and the processes the action starts run under the limit.
-- The previous limit is restored however the action finishes.
--
-- This is for lowering the limit. It fails the test if the given limit is
-- higher than the limit the test was started with.
--
-- It also fails the test on Windows, which has no such limit to lower. Skip
-- the test there.
withOpenFilesLimit :: Integer -> TestM a -> TestM a
#ifdef mingw32_HOST_OS
withOpenFilesLimit _ _ =
    assertFailure "withOpenFilesLimit: Windows has no limit on open files to lower"
#else
withOpenFilesLimit limit act = do
    limits@ResourceLimits { softLimit } <- liftIO $ getResourceLimit ResourceOpenFiles
    case softLimit of
        ResourceLimit n | n >= 0 && n < limit ->
            assertFailure $
                "withOpenFilesLimit: asked for a limit of " ++ show limit
                    ++ " open files but the limit is already lower, at " ++ show n
                    ++ ". This would raise the limit and it is only for lowering it."
        _ -> return ()
    let setLimits = liftIO . setResourceLimit ResourceOpenFiles
    bracket_
        (setLimits limits { softLimit = ResourceLimit limit })
        (setLimits limits)
        act
#endif

-- | If you want to use a Custom setup with new-build, it needs to
-- be 1.20 or later.  Ordinarily, Cabal can go off and build a
-- sufficiently recent Cabal if necessary, but in our test suite,
-- by default, we try to avoid doing so (since that involves a
-- rather lengthy build process), instead using the boot Cabal if
-- possible.  But some GHCs don't have a recent enough boot Cabal!
-- You'll want to exclude them in that case.
hasNewBuildCompatBootCabal :: TestM Bool
hasNewBuildCompatBootCabal = isGhcVersion ">= 7.9"

-- * Programs

git :: String -> [String] -> TestM ()
git cmd args = void $ git' cmd args

git' :: String -> [String] -> TestM Result
git' cmd args = do
  recordHeader ["git", cmd]
  runProgramM gitProgram (cmd : args) Nothing

-- | Make a directory, relative to the current directory of the test, a git
-- repository with one commit of all the files in it, and return the hash of
-- that commit. The git commands are not recorded.
-- See Note [Local source repositories in tests].
initGitRepo :: FilePath -> TestM String
initGitRepo dir = recordMode DoNotRecord $ withDirectory dir $ do
  git "init" []
  git "config" ["user.email", "testsuite@example.invalid"]
  git "config" ["user.name", "Cabal Testsuite"]
  -- The commit is throwaway, and a developer's global config may well turn
  -- signing on, which would need a key that is not available here.
  git "config" ["commit.gpgsign", "false"]
  git "add" ["."]
  git "commit" ["-m", "Initial commit"]
  result <- git' "rev-parse" ["HEAD"]
  case lines (resultOutput result) of
    (commit : _) -> pure commit
    [] -> error "git rev-parse HEAD produced no output"

-- | An absolute path in its @file://@ form.
-- See Note [Local source repositories in tests].
fileUri :: FilePath -> String
fileUri path = "file://" ++ root ++ map toPosixSeparator path
  where
    root = if isWindows then "/" else ""
    toPosixSeparator c
      | c == Windows.pathSeparator = Posix.pathSeparator
      | otherwise = c

{- Note [Local source repositories in tests]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A test that takes a package from a @source-repository-package@ can make the
repository itself, so that it needs no network. 'initGitRepo' turns a directory
of the test into a git repository with one commit and returns that commit, for
the stanza's @tag@, and 'fileUri' turns the directory's absolute path into the
stanza's @location@:

> commit <- initGitRepo "dep"
> env <- getTestEnv
> writeSourceFile "cabal.project" $
>   unlines
>     [ "packages: ."
>     , "source-repository-package"
>     , "  type: git"
>     , "  location: " ++ fileUri (testCurrentDir env </> "dep")
>     , "  tag: " ++ commit
>     ]

The location is a @file://@ URI rather than a plain path because git ignores
@--depth@ when it clones from a plain path: with a URI the checkout is shallow,
as it is from a remote repository.
-}

gcc :: [String] -> TestM ()
gcc args = void $ gcc' args

gcc' :: [String] -> TestM Result
gcc' args = do
  recordHeader ["gcc"]
  runProgramM gccProgram args Nothing

ghc :: [String] -> TestM ()
ghc args = void $ ghc' args

ghc' :: [String] -> TestM Result
ghc' args = do
  recordHeader ["ghc"]
  runProgramM ghcProgram args Nothing

ghcPkg_raw' :: [String] -> TestM Result
ghcPkg_raw' args = do
  recordHeader ["ghc-pkg"]
  runProgramM ghcPkgProgram args Nothing

python3 :: [String] -> TestM ()
python3 args = void $ python3' args

python3' :: [String] -> TestM Result
python3' args = do
  recordHeader ["python3"]
  runProgramM python3Program args Nothing

-- | Look up the 'InstalledPackageId' of a package name.
getIPID :: String -> TestM String
getIPID pn = do
  r <- ghcPkg' "field" ["--global", pn, "id"]
  -- Don't choke on warnings from ghc-pkg
  case mapMaybe (stripPrefix "id: ") (lines (resultOutput r)) of
    -- ~/.cabal/store may contain multiple versions of single package
    -- we pick first one. It should work
    (x : _) -> return (takeWhile (not . Char.isSpace) x)
    _ -> error $ "could not determine id of " ++ pn

-- | Delay a sufficient period of time to permit file timestamp
-- to be updated.
delay :: TestM ()
delay = do
  env <- getTestEnv
  is_old_ghc <- isGhcVersion "< 7.7"
  -- For old versions of GHC, we only had second-level precision,
  -- so we need to sleep a full second.  Newer versions use
  -- millisecond level precision, so we only have to wait
  -- the granularity of the underlying filesystem.
  -- TODO: cite commit when GHC got better precision; this
  -- version bound was empirically generated.
  liftIO . threadDelay $
    if is_old_ghc
      then 1000000
      else testMtimeChangeDelay env

-- | Create a symlink for the duration of the provided action. If the symlink
-- already exists, it is deleted.
withSymlink :: FilePath -> FilePath -> TestM a -> TestM a
withSymlink oldpath newpath0 act = do
  liftIO $ hPutStrLn stderr $ "Symlinking " <> oldpath <> " <== " <> newpath0
  env <- getTestEnv
  let newpath = testCurrentDir env </> newpath0
  symlinkExists <- liftIO $ doesFileExist newpath
  when symlinkExists $ liftIO $ removeFile newpath
  bracket_
    (liftIO $ createFileLink oldpath newpath)
    (liftIO $ pure ())
    act

writeSourceFile :: FilePath -> String -> TestM ()
writeSourceFile fp s = do
  cwd <- fmap testCurrentDir getTestEnv
  liftIO $ writeFile (cwd </> fp) s

copySourceFileTo :: FilePath -> FilePath -> TestM ()
copySourceFileTo src dest = do
  cwd <- fmap testCurrentDir getTestEnv
  liftIO $ copyFile (cwd </> src) (cwd </> dest)

-- | Work around issue #4515 (store paths exceeding the Windows path length
-- limit) by creating a temporary directory for the new-build store. This
-- function creates a directory immediately under the current drive on Windows.
-- The directory must be passed to new- commands with --store-dir.
withShorterPathForNewBuildStore :: TestM a -> TestM a
withShorterPathForNewBuildStore = withStoreDir

-- | Find where a package locates in the store dir. This works only if there is exactly one 1 ghc version
-- and exactly 1 directory for the given package in the store dir.
findDependencyInStore
  :: String
  -- ^ package name prefix
  -> TestM FilePath
  -- ^ package dir
findDependencyInStore pkgName = do
  storeDir <- testStoreDir <$> getTestEnv
  liftIO $ do
    storeDirForGhcVersion : _ <- listDirectory storeDir
    packageDirs <- listDirectory (storeDir </> storeDirForGhcVersion)
    -- Ideally, we should call 'hashedInstalledPackageId' from 'Distribution.Client.PackageHash'.
    -- But 'PackageHashInputs', especially 'PackageHashConfigInputs', is too hard to construct.
    let pkgName' =
          if buildOS == OSX
            then filter (not . flip elem "aeiou") pkgName
            else -- simulates the way 'hashedInstalledPackageId' uses to compress package name
              pkgName
    let libDir = case filter (pkgName' `isPrefixOf`) packageDirs of
          [] -> error $ "Could not find " <> pkgName' <> " when searching for " <> pkgName' <> " in\n" <> show packageDirs
          (dir : _) -> dir
    pure (storeDir </> storeDirForGhcVersion </> libDir)

-- | It can be easier to paste expected output verbatim into a text file,
-- especially if it is a multiline string, rather than encoding it as a multiline
-- string in Haskell source code.
--
-- With `-XMultilineStrings` triple quoted strings with line breaks will be
-- easier to write in source code but then this will only work with ghc-9.12.1
-- and later, in which case we'd have to use CPP with test scripts to support
-- older GHC versions. CPP doesn't play nicely with multiline strings using
-- string gaps. None of our test script import other modules. That might be a
-- way to avoid CPP in a module that uses multiline strings.
--
-- In summary, it is easier to read multiline strings from a file. That is what
-- this function facilitates.
--
-- The contents of the file are read strictly to avoid problems seen on Windows
-- deleting the file:
--
-- > cabal.test.hs:
-- > C:\Users\<username>\AppData\Local\Temp\cabal-testsuite-8376\errors.expect.txt:
-- > removePathForcibly:DeleteFile
-- > "\\\\?\\C:\\Users\\<username>\\AppData\\Local\\Temp\\cabal-testsuite-8376\\errors.expect.txt":
-- > permission denied (The process cannot access the file because it is being
-- > used by another process.)
readFileVerbatim :: FilePath -> TestM String
readFileVerbatim filename = do
  testDir <- testCurrentDir <$> getTestEnv
  s <- liftIO . readFile $ testDir </> filename
  length s `seq` return s
