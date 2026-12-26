{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# OPTIONS_GHC -Wno-deprecations #-}

-- |
-- Module      :  Distribution.Simple.ConfigureScript
-- Copyright   :  Isaac Jones 2003-2005
-- License     :  BSD3
--
-- Maintainer  :  cabal-devel@haskell.org
-- Portability :  portable
module Distribution.Simple.ConfigureScript
  ( runConfigureScript
  ) where

import Distribution.Compat.Prelude
import Prelude ()

-- local
import Distribution.Compiler (CompilerFlavor (..))
import Distribution.PackageDescription
import Distribution.Pretty
import Distribution.Simple.Compiler (Compiler, compilerFlavor)
import Distribution.Simple.Configure (compilerPrograms, findDistPrefOrDefault)
import Distribution.Simple.Errors
import Distribution.Simple.Program
import Distribution.Simple.Program.Find (programSearchPathAsPATHVar)
import Distribution.Simple.Setup.Common
import Distribution.Simple.Utils
import Distribution.System (Platform, buildPlatform)
import Distribution.Types.ConfigFlags (PackageConfigFlags)
import qualified Distribution.Types.ConfigFlags as CF
import Distribution.Utils.Path
import Distribution.Verbosity

-- Base
import System.Directory (createDirectoryIfMissing, doesFileExist, makeAbsolute)
import qualified System.FilePath as FilePath
import qualified System.FilePath.Posix as Posix

import Distribution.Compat.Environment (getEnvironment)
import Distribution.Compat.GetShortPathName (getShortPathName)

import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map as Map

runConfigureScript
  :: VerbosityHandles
  -> CommonSetupFlags
  -> PackageConfigFlags
  -> FlagAssignment
  -> Compiler
  -> ProgramDb
  -- ^ the programs configured together with the 'Compiler'
  -> Platform
  -- ^ host platform
  -> IO ()
runConfigureScript verbHandles commonCfg pkgFlags flags comp programDb hp = do
  let verbosity = mkVerbosity verbHandles (fromFlag $ setupVerbosity commonCfg)
  dist_dir <- findDistPrefOrDefault $ setupDistPref commonCfg
  let build_dir = dist_dir </> makeRelativePathEx "build"
      mbWorkDir = flagToMaybe $ setupWorkingDir commonCfg
      configureScriptPath =
        interpretSymbolicPath mbWorkDir $
          makeRelativePathEx @Pkg "configure"
  confExists <- doesFileExist configureScriptPath
  unless confExists $
    dieWithException verbosity (ConfigureScriptNotFound configureScriptPath)
  configureFile <- makeAbsolute configureScriptPath
  -- The configure script runs with the same search path as the package's
  -- programs: see Note [Program search paths] in Distribution.Simple.Configure.
  let searchPath = getProgramSearchPath programDb
      shProg = simpleProgram "sh"
      progDb = setProgramSearchPath searchPath emptyProgramDb
  sh <-
    maybe (dieWithException verbosity NotFoundMsg) return . lookupProgram shProg
      =<< configureProgram verbosity shProg progDb
  configureDir <- shellDirectory verbosity sh (FilePath.takeDirectory configureFile)
  let configureFile' = configureDir Posix.</> FilePath.takeFileName configureFile
  env <- getEnvironment
  (ccProg, ccFlags) <- configureCCompiler verbosity programDb
  ccProgShort <- getShortPathName ccProg
  -- The C compiler's compilation and linker flags (e.g.
  -- "C compiler flags" and "Gcc Linker flags" from GHC) have already
  -- been merged into ccFlags, so we set both CFLAGS and LDFLAGS
  -- to ccFlags
  -- We don't try and tell configure which ld to use, as we don't have
  -- a way to pass its flags too

  -- Do not presume the CXX compiler is available, but it always will be after 9.4.
  (mcxxProgShort, mcxxFlags) <- do
    mprog <- needProgram verbosity gppProgram programDb
    case mprog of
      Just (p, _) -> do
        let pInv = programInvocation p []
        let cxxProg = progInvokePath pInv
        let cxxFlags = progInvokeArgs pInv
        cxxProgShort <- getShortPathName cxxProg
        return (Just cxxProgShort, Just cxxFlags)
      Nothing -> return (Nothing, Nothing)

  -- A configure script that asks for the compiler (autoconf's
  -- @AC_ARG_WITH([compiler])@ or @AC_ARG_VAR([GHC])@) must get the one this
  -- package is configured with, not whatever @ghc@ is on PATH.
  let (hcProg, hcPkgProg) = compilerPrograms comp programDb
  hcPath <- getShortPathName (programPath hcProg)
  hcPkgPath <- getShortPathName (programPath hcPkgProg)
  let hcArgs =
        ["--with-compiler=" ++ hcPath]
          ++ ["--with-hc-pkg=" ++ hcPkgPath]
          -- The standard autoconf spelling (#2947). It comes before the
          -- user's configure options so that they can override it.
          ++ ["HC=" ++ hcPath]
      hcEnv = case compilerFlavor comp of
        GHC -> [("GHC", Just hcPath), ("GHC_PKG", Just hcPkgPath)]
        _ -> []

  -- autoconf is fussy about filenames, and has a set of forbidden
  -- characters that can't appear in the build directory, etc:
  -- https://www.gnu.org/software/autoconf/manual/autoconf.html#File-System-Conventions
  --
  -- This has caused hard-to-debug failures in the past (#5368), so we
  -- detect some cases early and warn with a clear message. The path is
  -- the shell's own form, so it has no Windows backslashes, but we do
  -- still want to fail on backslashes in POSIX paths.
  --
  -- TODO: We don't check for colons, tildes or leading dashes. We
  -- also should check the builddir's path, destdir, and all other
  -- paths as well.
  for_ badAutoconfCharacters $ \(c, cname) ->
    when (c `elem` FilePath.dropDrive configureFile') $
      warn verbosity $
        concat
          [ "The path to the './configure' script, '"
          , configureFile'
          , "', contains the character '"
          , [c]
          , "' ("
          , cname
          , ")."
          , " This may cause the script to fail with an obscure error, or for"
          , " building the package to fail later."
          ]

  let
    -- Convert a flag name to name of environment variable to represent its
    -- value for the configure script.
    flagEnvVar :: FlagName -> String
    flagEnvVar flag = "CABAL_FLAG_" ++ map f (unFlagName flag)
      where
        f c
          | isAlphaNum c = c
          | otherwise = '_'
    -- A map from such env vars to every flag name and value where the name
    -- name maps to that that env var.
    cabalFlagMap :: Map String (NonEmpty (FlagName, Bool))
    cabalFlagMap =
      Map.fromListWith
        (<>)
        [ (flagEnvVar flag, (flag, bool) :| [])
        | (flag, bool) <- unFlagAssignment flags
        ]
  -- A map from env vars to flag names to the single flag we will go with
  cabalFlagMapDeconflicted :: Map String (FlagName, Bool) <-
    flip Map.traverseWithKey cabalFlagMap $ \envVar -> \case
      -- No conflict: no problem
      singleFlag :| [] -> pure singleFlag
      -- Conflict: warn and discard all but first
      collidingFlags@(firstFlag :| _ : _) -> do
        let quote s = "'" ++ s ++ "'"
            toName = quote . unFlagName . fst
            renderedList = intercalate ", " $ NonEmpty.toList $ toName <$> collidingFlags
        warn verbosity $
          unwords
            [ "Flags"
            , renderedList
            , "all map to the same environment variable"
            , quote envVar
            , "causing a collision."
            , "The value first flag"
            , toName firstFlag
            , "will be used."
            ]
        pure firstFlag

  let cabalFlagEnv =
        [ (envVar, Just val)
        | (envVar, (_, bool)) <- Map.toList cabalFlagMapDeconflicted
        , let val = if bool then "1" else "0"
        ]
          ++ [
               ( "CABAL_FLAGS"
               , Just $ unwords [showFlagValue fv | fv <- unFlagAssignment flags]
               )
             ]
  pathEnv <- programSearchPathAsPATHVar searchPath
  let mkFlagsEnv fs var = maybe (unwords fs) (++ (" " ++ unwords fs)) (lookup var env)
      overEnv =
        ("CFLAGS", Just (mkFlagsEnv ccFlags "CFLAGS"))
          : [("CXXFLAGS", Just (mkFlagsEnv cxxFlags "CXXFLAGS")) | Just cxxFlags <- [mcxxFlags]]
          ++ [("PATH", Just pathEnv)]
          ++ hcEnv
          ++ cabalFlagEnv
      maybeHostFlag = ["--host=" ++ show (pretty hp) | hp /= buildPlatform]
      args' =
        configureFile'
          : hcArgs
          ++ CF.configConfigureArgs pkgFlags
          ++ ["CC=" ++ ccProgShort]
          ++ ["CXX=" ++ cxxProgShort | Just cxxProgShort <- [mcxxProgShort]]
          ++ maybeHostFlag
      build_in = interpretSymbolicPath mbWorkDir build_dir
  createDirectoryIfMissing True build_in
  runProgramInvocation verbosity $
    (programInvocation (sh{programOverrideEnv = overEnv}) args')
      { progInvokeCwd = Just build_in
      }

-- | The shell's own name for a directory.
--
-- On Windows only the shell knows how its paths map to Windows ones (on
-- MSYS, @C:\\src\\pkg@ is @/c/src/pkg@), so we ask it rather than
-- rewrite the path ourselves. @configure@ is run by its path in that form,
-- so the @$srcdir@ it derives from @$0@ has no drive colon: autoconf splits
-- the directories it searches for @config.guess@ and @config.sub@ on
-- @$PATH_SEPARATOR@, which is @:@ under MSYS. On POSIX systems the directory
-- comes back as it went in.
--
-- The directory reaches the shell with @/@ separators. 'System.Process'
-- quotes every argument, and the MSYS2 runtime reads @\\\\@ inside double
-- quotes as an escaped backslash, so @\\\\host\\share@ would arrive as
-- @\\host\\share@. (Cygwin leaves Windows paths alone there; msys2-runtime
-- commit 46f90a7a removed that exception.)
-- Clearing @CDPATH@ stops @cd@ printing the directory it changes to.
shellDirectory :: Verbosity -> ConfiguredProgram -> FilePath -> IO FilePath
shellDirectory verbosity sh dir = do
  out <-
    getProgramInvocationOutput verbosity $
      programInvocation sh ["-c", "CDPATH= cd \"$1\" && pwd", "sh", dir']
  -- pwd ends its output with a newline
  case break (== '\n') out of
    (d@(_ : _), "\n") -> return d
    _ -> dieWithException verbosity (ShellDirectoryUnexpectedOutput dir out)
  where
    dir' = map toSlash dir
    toSlash c = if FilePath.isPathSeparator c then '/' else c

badAutoconfCharacters :: [(Char, String)]
badAutoconfCharacters =
  [ (' ', "space")
  , ('\t', "tab")
  , ('\n', "newline")
  , ('\0', "null")
  , ('"', "double quote")
  , ('#', "hash")
  , ('$', "dollar sign")
  , ('&', "ampersand")
  , ('\'', "single quote")
  , ('(', "left bracket")
  , (')', "right bracket")
  , ('*', "star")
  , (';', "semicolon")
  , ('<', "less-than sign")
  , ('=', "equals sign")
  , ('>', "greater-than sign")
  , ('?', "question mark")
  , ('[', "left square bracket")
  , ('\\', "backslash")
  , ('`', "backtick")
  , ('|', "pipe")
  ]
