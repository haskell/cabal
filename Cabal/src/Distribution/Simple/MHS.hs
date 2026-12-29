{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE RankNTypes #-}

-----------------------------------------------------------------------------

-- |
-- Module      :  Distribution.Simple.MHS
-- Copyright   :  Cabal Devs 2026
-- License     :  BSD3
--
-- Maintainer  :  cabal-devel@haskell.org
-- Portability :  portable
--
-- This module contains most of the MicroHs-specific code for configuring,
-- building and installing packages.
--
-- MicroHs (@mhs@, <https://github.com/augustss/MicroHs>) is a small Haskell
-- compiler that compiles to combinators. See Note [MicroHs package databases]
-- for how its packages are mapped onto the package databases of Cabal.
module Distribution.Simple.MHS
  ( configure
  , toolchainProgramNames
  , getInstalledPackages
  , getInstalledPackagesMonitorFiles
  , buildLib
  , buildExe
  , installLib
  , installExe
  , installInPackageDirectory
  , createPackageDB
  , registerPackage
  ) where

import Distribution.Compat.Environment (lookupEnv)
import Distribution.Compat.Prelude
import Prelude ()

import Distribution.InstalledPackageInfo
  ( ExposedModule (..)
  , InstalledPackageInfo
  , emptyInstalledPackageInfo
  , parseInstalledPackageInfo
  , showInstalledPackageInfo
  )
import qualified Distribution.InstalledPackageInfo as IPI
import Distribution.ModuleName (ModuleName)
import Distribution.Package hiding (installedUnitId)
import Distribution.PackageDescription
import Distribution.Parsec (simpleParsec)
import Distribution.Pretty
import Distribution.Simple.Build.Macros (generateCabalMacrosHeader)
import Distribution.Simple.BuildPaths
import Distribution.Simple.Compiler
import Distribution.Simple.Errors (WhatToFind (..))
import Distribution.Simple.LocalBuildInfo
import Distribution.Simple.PackageIndex (InstalledPackageIndex)
import qualified Distribution.Simple.PackageIndex as PackageIndex
import Distribution.Simple.Program
import Distribution.Simple.Program.HcPkg (mungePackagePaths)
import Distribution.Simple.Utils
import Distribution.System (Platform)
import Distribution.Types.MungedPackageId (computeCompatPackageId)
import Distribution.Types.MungedPackageName (MungedPackageName (..), decodeCompatPackageName)
import Distribution.Utils.Path
import Distribution.Verbosity
import Distribution.Version
import Language.Haskell.Extension

import qualified Data.ByteString as BS
import Data.List (stripPrefix)
import qualified Data.Set as Set (singleton)
import qualified Data.Text as Text
import System.Directory (canonicalizePath, doesDirectoryExist, getDirectoryContents, getHomeDirectory, makeAbsolute, removeDirectoryRecursive)
import System.FilePath (addTrailingPathSeparator, dropExtension, dropTrailingPathSeparator, equalFilePath, normalise, takeDirectory, takeExtension, takeFileName)

{- Note [MicroHs package databases]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
MicroHs compiles a library into a single package file, <name>-<version>.pkg,
which 'mhs -P<name>-<version>' writes. When compiling, mhs loads the package
files it is told to with -p<pkgfile>, and finds the ones it is not told about
through its package search path: directories of the layout that
'mhs -Q <pkgfile> <dir>' creates,

  <dir>/packages/<name>-<version>.pkg   the compiled package
  <dir>/<Module>/<Name>.txt             one index file per exposed module,
                                        naming the package that provides it

A package database of Cabal is a directory of registration files,
<dir>/<unit-id>.conf, each the InstalledPackageInfo of a library, whose
package file stays where the library was built or installed: in its
library-dirs. When building a component, every package in the dependency
closure of the component is preloaded from there and the search path of mhs
is cleared, so that the component sees exactly the packages it depends on, as
it would with GHC. A library rebuilt in place is thus picked up by its
dependents without being registered again.

GlobalPackageDB is the default search path of mhs, as 'mhs -L' reports it; it
holds the packages that come with mhs, such as base. UserPackageDB is
~/.mcabal/mhs-<version>, or $CABALDIR/mhs-<version>, where MicroCabal, the
package manager of MicroHs, installs packages for the user, and where 'cabal
install --lib' installs libraries for mhs to find by itself, see
'installInPackageDirectory'. When mhs is installed with 'make minstall', it is
the package directory of mhs itself, and so part of GlobalPackageDB too. The
packages of these directories have no registration file: they are described by
what 'mhs -L<pkgfile>' reports about them, with <name>-<version> as their unit
id. A directory given as SpecificPackageDB may hold such packages too.

The base of mhs is versioned like mhs itself (base-0.17.1.0, say), and it
bundles the modules of packages that are separate on Hackage: bytestring,
text, deepseq, stm, directory, process, hashable and integer-logarithms.
Packages from Hackage depend on base-4.x and on those packages by name. Since
0.17.1.0, the installer of mhs says so in registration files next to the
packages it installs: base at a GHC-era version, with the modules it does not
bundle, and the bundled packages as packages of their own that depend on base
and have no package file, so that base.pkg is what gets loaded. Cabal reads
them like any other registration. The unit id and the key of base stay
<name>-<version> as mhs knows it, which is also the name of its package file.
An older mhs has no such registrations: its base is described from its
package file, at the version of mhs, which packages from Hackage do not
accept, so Cabal warns about it.
-}

{- Note [MicroHs packages are not rewritten]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
MicroCabal rewrites the dependencies of the packages it builds with mhs: it
replaces random, which mhs cannot compile, by a fork that it can, random-mhs.

Cabal does not: which packages a package is built with is for the package and
the project to say, where one can read it. A project that needs a fork names
it as a source-repository-package, under the name of the original; see the
user guide on source-repository-package.

Up to mhs 0.18.5.0 there is more to rewrite. Modules that are part of base in
GHC, such as GHC.Stack and GHC.Exts, are in a package of their own there,
ghc-compat, which MicroCabal adds to every package: with Cabal, a package that
imports them has to depend on it under @impl(mhs)@. And before 0.18.5.0, array
is a fork as well, array-mhs.
-}

{- Note [MicroHs C files of libraries]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
mhs compiles no C when it builds a library: the C sources of a library are
compiled when a program that loads its package file is linked, along with the
C that mhs generates for the program. mhs takes them from beside the package
file <dir>/<name>-<version>.pkg, from <dir>/<name>-<version>/cbits/*.c. That
is where MicroCabal installs the c-sources of a library, and so does Cabal,
see 'layOutCSources': into the build directory, beside the package file that
'buildLib' writes, from where 'installLib' copies them with it. The headers
beside the C sources go with them, as the sources include them relative to
themselves, and the copies are what gets compiled.

The headers that the C sources and the foreign imports of a program include
are found as with GHC: the include-dirs of the libraries a component depends
on, as their registrations list them, are given to mhs with -I, which it
passes on to the C compiler. Those of a library built in place are its own
include-dirs; once it is installed, the directory where its install-includes
are installed for every compiler. (MicroCabal installs the install-includes
into <dir>/<name>-<version>/include, which mhs adds to the include path
itself.) The extra-libraries and ld-options of a library are given to mhs as
-optl when it builds the library, and the package file keeps them.

As the C sources are compiled with the options of the program, the cc-options
of the library do not apply to them.
-}

-- -----------------------------------------------------------------------------
-- Configuring

configure
  :: Verbosity
  -> Maybe FilePath
  -> ProgramDb
  -> IO (Compiler, Maybe Platform, ProgramDb)
configure verbosity hcPath progdb = do
  (_mhsProg, mhsVersion, progdb') <-
    requireProgramVersion
      verbosity
      mhsProgram
      (orLaterVersion (mkVersion [0, 15]))
      (userMaybeSpecifyPath "mhs" hcPath progdb)

  let comp =
        Compiler
          { compilerId = CompilerId MHS mhsVersion
          , compilerAbiTag = NoAbiTag
          , compilerCompat = []
          , compilerLanguages = mhsLanguages
          , compilerExtensions = mhsLanguageExtensions
          , compilerProperties = mempty
          , compilerWiredInUnitIds = Nothing
          }
      compPlatform = Nothing
  return (comp, compPlatform, progdb')

-- | Only @mhs@: it finds the C compiler by itself.
toolchainProgramNames :: ToolchainProgramNames
toolchainProgramNames = Set.singleton (programName mhsProgram)

-- | MicroHs has all the extensions it supports enabled at all times, so it
-- accepts every language.
mhsLanguages :: [(Language, CompilerFlag)]
mhsLanguages = [(lang, "") | lang <- knownLanguages]

-- | The extensions that MicroHs accepts: all of them. The extensions that mhs
-- implements are always on, except for CPP, and it ignores the LANGUAGE
-- pragmas of the others, so a package is not rejected for the extensions it
-- declares, which are often used only on the GHC side of a conditional. A
-- package that does need an extension that mhs does not implement fails when
-- mhs meets the syntax. The extensions that mhs implements are listed at
-- <https://github.com/augustss/MicroHs/wiki/Language>.
mhsLanguageExtensions :: [(Extension, Maybe CompilerFlag)]
mhsLanguageExtensions =
  (EnableExtension CPP, Just "-XCPP")
    : [(EnableExtension ext, Nothing) | ext <- knownExtensions, ext /= CPP]
    ++ [(DisableExtension ext, Nothing) | ext <- knownExtensions]
    ++ [(UnknownExtension ext, Nothing) | ext <- mhsSpecific]
  where
    -- Extensions of MicroHs that GHC does not have.
    mhsSpecific = ["ExtraInstanceBindings", "ImportShadowing", "TypeLits"]

-- -----------------------------------------------------------------------------
-- Installed packages

getInstalledPackages
  :: Verbosity
  -> Compiler
  -> Maybe (SymbolicPath CWD (Dir from))
  -> PackageDBStackX (SymbolicPath from (Dir PkgDB))
  -> ProgramDb
  -> IO InstalledPackageIndex
getInstalledPackages verbosity comp mbWorkDir packagedbs progdb = do
  dirs <- packageDbDirs verbosity comp progdb mbWorkDir packagedbs
  pkgs <- concat <$> traverse (readPackageDbDir verbosity progdb) dirs
  return (PackageIndex.fromList pkgs)

-- | What changes when the packages of the databases do: the directories of
-- the databases, where registration files and the packages subdirectory come
-- and go, the packages subdirectories, where package files come and go, and
-- the files themselves, which are rewritten in place when a package is
-- registered or installed again. See Note [MicroHs package databases].
getInstalledPackagesMonitorFiles
  :: Verbosity
  -> Compiler
  -> ProgramDb
  -> Maybe (SymbolicPath CWD (Dir from))
  -> PackageDBStackX (SymbolicPath from (Dir PkgDB))
  -> IO [FilePath]
getInstalledPackagesMonitorFiles verbosity comp progdb mbWorkDir packagedbs = do
  dirs <- packageDbDirs verbosity comp progdb mbWorkDir packagedbs
  fmap concat $ for dirs $ \dir -> do
    registrations <- filesWithExtension ".conf" dir
    pkgFiles <- filesWithExtension ".pkg" (dir </> "packages")
    return (dir : (dir </> "packages") : registrations ++ pkgFiles)

-- | The directories of the given package databases, in order.
-- See Note [MicroHs package databases].
packageDbDirs
  :: Verbosity
  -> Compiler
  -> ProgramDb
  -> Maybe (SymbolicPath CWD (Dir from))
  -> PackageDBStackX (SymbolicPath from (Dir PkgDB))
  -> IO [FilePath]
packageDbDirs verbosity comp progdb mbWorkDir packagedbs =
  ordNub . concat <$> traverse dirsOf packagedbs
  where
    dirsOf GlobalPackageDB = globalPackageDbDirs verbosity progdb
    dirsOf UserPackageDB = (: []) <$> userPackageDbDir comp
    dirsOf (SpecificPackageDB dir) = return [interpretSymbolicPath mbWorkDir dir]

-- | The default package search path of mhs, as @mhs -L@ lists it:
--
-- > /path/to/mhs-0.16.9.0/packages:
-- >   MicroHs-0.16.9.0
-- >   base-0.16.9.0
globalPackageDbDirs :: Verbosity -> ProgramDb -> IO [FilePath]
globalPackageDbDirs verbosity progdb = do
  output <- getDbProgramOutput verbosity mhsProgram progdb ["-L"]
  -- The listing shows the packages subdirectories.
  return
    [ takeDirectory (dropWhileEnd (== ':') line)
    | line@(c : _) <- lines output
    , not (isSpace c)
    , ":" `isSuffixOf` line
    ]

-- | Where MicroCabal installs packages for the user: ~/.mcabal/mhs-<version>,
-- or $CABALDIR/mhs-<version>.
userPackageDbDir :: Compiler -> IO FilePath
userPackageDbDir comp = do
  cabalDir <- maybe ((</> ".mcabal") <$> getHomeDirectory) return =<< lookupEnv "CABALDIR"
  return (cabalDir </> prettyShow (compilerId comp))

-- | The packages of a package database directory.
-- See Note [MicroHs package databases].
readPackageDbDir :: Verbosity -> ProgramDb -> FilePath -> IO [InstalledPackageInfo]
readPackageDbDir verbosity progdb dir = do
  let pkgroot = takeDirectory (dropTrailingPathSeparator dir)
  raw <-
    traverse (fmap (mungePackagePaths pkgroot) . readRegistrationFile verbosity)
      =<< filesWithExtension ".conf" dir
  let registeredPkgFiles = concatMap packageFileNames raw
  pkgFiles <- filesWithExtension ".pkg" (dir </> "packages")
  unregistered <-
    traverse (describePackageFile verbosity progdb) $
      [pkgFile | pkgFile <- pkgFiles, takeFileName pkgFile `notElem` registeredPkgFiles]
  return (raw ++ concat unregistered)

-- | The paths of the files with the given extension in a directory, if the
-- directory exists.
filesWithExtension :: String -> FilePath -> IO [FilePath]
filesWithExtension ext dir = do
  exists <- doesDirectoryExist dir
  if exists
    then do
      files <- getDirectoryContents dir
      return [dir </> file | file <- sort files, takeExtension file == ext]
    else return []

-- | Read a registration file written by 'registerPackage'.
readRegistrationFile :: Verbosity -> FilePath -> IO InstalledPackageInfo
readRegistrationFile verbosity file = do
  contents <- BS.readFile file
  case parseInstalledPackageInfo contents of
    Left errs -> dieWithException verbosity $ MhsRegistrationFileParseError file (toList errs)
    Right (warnings, ipi) -> do
      traverse_ (warn verbosity) warnings
      return ipi

-- | Describe a package that mhs or MicroCabal installed, from what
-- @mhs -L<pkgfile>@ reports about it:
--
-- > name: base
-- > version: 0.16.9.0
-- > compiler: mhs-0.16.9.0
-- > depends:
-- > linker opts: -lm
-- > exposed-modules:
-- >   Control.Applicative
-- >   ...
-- > other-modules:
-- >   ...
--
-- A base without a registration is that of an mhs older than 0.17.1.0, see
-- Note [MicroHs package databases].
describePackageFile :: Verbosity -> ProgramDb -> FilePath -> IO [InstalledPackageInfo]
describePackageFile verbosity progdb pkgFile = do
  output <- getDbProgramOutput verbosity mhsProgram progdb ["-L" ++ pkgFile]
  let fields = parseFields output
      field name = fromMaybe [] (lookup name fields)
      modules :: String -> [ModuleName]
      modules name = mapMaybe simpleParsec (field name)
  case (field "name", field "version") of
    ([name], [versionStr])
      | Just version <- simpleParsec versionStr -> do
          let MungedPackageName pname libname = decodeCompatPackageName (mkPackageName name)
              pkgId = PackageIdentifier pname version
              unitId = mkUnitId (mhsPackageId pkgId libname)
              pkg =
                emptyInstalledPackageInfo
                  { IPI.sourcePackageId = pkgId
                  , IPI.sourceLibName = libname
                  , IPI.installedUnitId = unitId
                  , IPI.installedComponentId_ = mkComponentId (unUnitId unitId)
                  , IPI.exposed = True
                  , IPI.exposedModules = [ExposedModule m Nothing | m <- modules "exposed-modules"]
                  , IPI.hiddenModules = modules "other-modules"
                  , IPI.depends = map mkUnitId (field "depends")
                  , IPI.libraryDirs = [takeDirectory pkgFile]
                  , IPI.ldOptions = map Text.pack (field "linker opts")
                  }
          when (pname == mkPackageName "base" && libname == LMainLibName) $
            warn verbosity $
              "The base of mhs in "
                ++ pkgFile
                ++ " has no registration, so packages that depend on base-4.x, or on the packages"
                ++ " that base bundles, will not be found. mhs writes one since 0.17.1.0."
          return [pkg]
    _ -> do
      warn verbosity $
        "Ignoring the MicroHs package file " ++ pkgFile ++ ", which mhs cannot describe."
      return []

-- | Parse the fields of what @mhs -L<pkgfile>@ reports: a @name: value@ line
-- starts a field, and the indented lines that follow continue it. The value
-- of a field is its words.
parseFields :: String -> [(String, [String])]
parseFields = go . lines
  where
    go [] = []
    go (line : rest)
      | (name, ':' : value) <- break (== ':') line
      , not (isIndented line) =
          let (continuation, rest') = span isIndented rest
           in (name, words value ++ concatMap words continuation) : go rest'
      | otherwise = go rest
    isIndented (c : _) = isSpace c
    isIndented [] = False

-- | The name under which mhs knows a library: @<name>-<version>@, with the
-- munged name of the library, so that the sub-libraries of a package get
-- distinct names.
mhsPackageId :: PackageId -> LibraryName -> String
mhsPackageId pkgId libname = prettyShow (computeCompatPackageId pkgId libname)

-- | The name of the package file of a library built by Cabal,
-- @<name>-<version>.pkg@.
mhsPackageFileName :: InstalledPackageInfo -> FilePath
mhsPackageFileName ipi = mhsPackageId (IPI.sourcePackageId ipi) (IPI.sourceLibName ipi) <.> "pkg"

-- | The package file of a library, in one of its library directories, see
-- 'packageFileNames'. A library without library directories has no package
-- file: it has no modules, or mhs provides it as part of base. A library
-- without modules is registered with its extra-lib-dirs as its library
-- directories, where its package file is not: its linker options are taken
-- from its registration instead, see 'runMhs'.
packageFile :: Verbosity -> InstalledPackageInfo -> IO (Maybe FilePath)
packageFile verbosity ipi
  | null dirs = return Nothing
  | otherwise = do
      mbFile <- findFirstFile id [dir </> file | dir <- dirs, file <- packageFileNames ipi]
      when (isNothing mbFile && not (null (IPI.exposedModules ipi) && null (IPI.hiddenModules ipi))) $
        dieWithException verbosity $
          MhsPackageFileNotFound (IPI.installedUnitId ipi) dirs
      return mbFile
  where
    dirs = IPI.libraryDirs ipi

-- | The names that the package file of a library may have: its unit id for a
-- package that comes with mhs, see 'describePackageFile', its key, which is
-- the name of the package file of the base that mhs registers, and its munged
-- package id, which is what Cabal names the package file of a library it
-- builds, see 'buildLib'.
packageFileNames :: InstalledPackageInfo -> [FilePath]
packageFileNames ipi =
  ordNub $
    [unUnitId (IPI.installedUnitId ipi) <.> "pkg", mhsPackageFileName ipi]
      ++ [Text.unpack (IPI.compatPackageKey ipi) <.> "pkg" | not (Text.null (IPI.compatPackageKey ipi))]

-- -----------------------------------------------------------------------------
-- Building

buildLib
  :: Verbosity
  -> PackageDescription
  -> LocalBuildInfo
  -> Library
  -> ComponentLocalBuildInfo
  -> IO ()
buildLib verbosity pkg_descr lbi lib clbi = do
  let bi = libBuildInfo lib
      pkgId = mhsPackageId (packageId pkg_descr) (libName lib)
      targetDir = componentBuildDir lbi clbi
      pkgFile = targetDir </> makeRelativePathEx (pkgId <.> "pkg")
      -- The modules given to mhs are the ones that the package exposes; it
      -- finds the other modules through the imports. A library without exposed
      -- modules has to expose its other modules to be of any use.
      modules
        | null (exposedModules lib) = otherModules bi
        | otherwise = exposedModules lib
      -- mhs provides the modules of a package under their own names only.
      renamed = [r | r <- reexportedModules lib, moduleReexportName r /= moduleReexportOriginalName r]
  unless (null renamed) $
    dieWithException verbosity $
      MhsRenamedReexports renamed
  createDirectoryIfMissingVerbose verbosity True (interpretSymbolicPathLBI lbi targetDir)
  unless (null (cxxSources bi ++ asmSources bi ++ cmmSources bi)) $
    warn verbosity "MicroHs compiles only the C sources of a library; ignoring its C++, assembler and Cmm sources."
  runMhs verbosity pkg_descr lbi bi clbi targetDir $
    ["-P" ++ pkgId, "-o", interpretSymbolicPathCWD pkgFile]
      ++ map prettyShow modules
  layOutCSources verbosity lbi bi (interpretSymbolicPathLBI lbi targetDir </> pkgId </> "cbits")

-- | Copy the C sources of a library, and the headers beside them, into the
-- directory beside its package file where mhs looks for them, which is
-- emptied first. See Note [MicroHs C files of libraries].
layOutCSources :: Verbosity -> LocalBuildInfo -> BuildInfo -> FilePath -> IO ()
layOutCSources verbosity lbi bi dir = do
  exists <- doesDirectoryExist dir
  when exists $ removeDirectoryRecursive dir
  let sources = ordNub (map (interpretSymbolicPathLBI lbi) (cSources bi))
      sameName a b = takeFileName a == takeFileName b
      clashing = [source | source <- sources, length (filter (sameName source) sources) > 1]
  unless (null clashing) $
    dieWithException verbosity $
      MhsCSourceNameClash clashing
  -- The headers beside the C sources, which include them relative to
  -- themselves, as cbits/foo.c includes "foo.h" for cbits/foo.h, go beside the
  -- copies. Two headers of the same name have to be the same header.
  headers <- concat <$> traverse (filesWithExtension ".h") (ordNub (map takeDirectory sources))
  differing <- flip filterM headers $ \header -> do
    contents <- BS.readFile header
    others <- traverse BS.readFile [other | other <- headers, other /= header, sameName other header]
    return (any (/= contents) others)
  unless (null differing) $
    dieWithException verbosity $
      MhsCSourceNameClash differing
  unless (null sources) $
    createDirectoryIfMissingVerbose verbosity True dir
  for_ (sources ++ headers) $ \file ->
    installOrdinaryFile verbosity file (dir </> takeFileName file)

buildExe
  :: Verbosity
  -> PackageDescription
  -> LocalBuildInfo
  -> Executable
  -> ComponentLocalBuildInfo
  -> IO ()
buildExe verbosity pkg_descr lbi exe clbi = do
  let bi = buildInfo exe
      exeName' = prettyShow (exeName exe)
      targetDir = buildDir lbi </> makeRelativePathEx exeName'
      exeFile = targetDir </> makeRelativePathEx (exeName' <.> exeExtension (hostPlatform lbi))
      u = interpretSymbolicPathCWD -- See Note [Symbolic paths] in Distribution.Utils.Path
      -- The main module is in the build directory of the executable when a
      -- preprocessor generated it.
      generatedDir = exeBuildDir lbi exe
  srcMainPath <-
    findFileCwd verbosity FindHaskellSourceFile (mbWorkDirLBI lbi) (coerceSymbolicPath generatedDir : sourceDirs bi) (modulePath exe)
  createDirectoryIfMissingVerbose verbosity True (interpretSymbolicPathLBI lbi targetDir)
  runMhs verbosity pkg_descr lbi bi clbi generatedDir $
    -- Compress the combinator code of the program, as MicroCabal does.
    ["-z"]
      ++ map u (cSources bi)
      ++ concat [["-optc", Text.unpack opt] | opt <- ccOptions bi]
      ++ ["-o", u exeFile, u srcMainPath]

-- | Run mhs with the arguments common to libraries and executables, followed
-- by the given ones.
runMhs
  :: Verbosity
  -> PackageDescription
  -> LocalBuildInfo
  -> BuildInfo
  -> ComponentLocalBuildInfo
  -> SymbolicPath Pkg (Dir Build)
  -- ^ where the preprocessors put the modules they generated
  -> [String]
  -> IO ()
runMhs verbosity pkg_descr lbi bi clbi generatedDir args = do
  let comp = compiler lbi
      mbWorkDir = mbWorkDirLBI lbi
      progdb = withPrograms lbi
      u = interpretSymbolicPathCWD -- See Note [Symbolic paths] in Distribution.Utils.Path
  closure <- dependencyClosure verbosity lbi clbi
  located <- for closure $ \ipi -> (,) ipi <$> packageFile verbosity ipi
  -- The extra-lib-dirs are made absolute, as the package file of a library
  -- keeps the linker options for the programs linked elsewhere.
  libDirs <- traverse (makeAbsolute . interpretSymbolicPathLBI lbi) (extraLibDirs bi)
  let pkgFiles = [pkgFile | (_, Just pkgFile) <- located]
      -- The dependencies with no package file to load, see 'packageFile',
      -- keep their linker options in their registration only.
      unloaded = [ipi | (ipi, Nothing) <- located]
      commonArgs =
        mhsVerbosityFlags verbosity
          -- The module search path: the source directories of the component
          -- instead of the default, the current directory.
          ++ ["-i"]
          ++ ["-i" ++ u dir | dir <- sourceDirs bi]
          -- The modules that preprocessors generated, from .hsc files say,
          -- are in the build directory of the component.
          ++ ["-i" ++ u generatedDir]
          ++ ["-i" ++ u (autogenComponentModulesDir lbi clbi)]
          ++ ["-i" ++ u (autogenPackageModulesDir lbi)]
          -- The packages: the dependencies of the component, preloaded, instead
          -- of whatever is on the package search path.
          -- See Note [MicroHs package databases].
          ++ ["-a"]
          ++ ["-p" ++ pkgFile | pkgFile <- pkgFiles]
          ++ languageToFlags comp (defaultLanguage bi)
          ++ extensionsToFlags comp (usedExtensions bi)
          -- mhs passes only -D and -I options on to cpphs, so the macros of
          -- cabal_macros.h are defined one by one rather than included. The
          -- header is found for the modules that include it themselves.
          ++ cabalMacrosOptions pkg_descr lbi clbi
          ++ ["-I" ++ u (autogenComponentModulesDir lbi clbi)]
          -- The headers that hsc2hs generates beside the modules, for the C
          -- it generates with them.
          ++ ["-I" ++ u generatedDir]
          ++ [opt | opt <- map Text.unpack (cppOptions bi), any (`isPrefixOf` opt) ["-D", "-I"]]
          ++ ["-I" ++ u dir | dir <- includeDirs bi]
          -- The headers of the dependencies, for the C that mhs compiles when
          -- it links a program. See Note [MicroHs C files of libraries].
          ++ ["-I" ++ dir | dir <- ordNub (concatMap IPI.includeDirs closure)]
          -- The headers beside the C sources of the dependencies, such as
          -- those that hsc2hs generated, for the C that mhs generates for
          -- their foreign imports. See 'layOutCSources'.
          ++ ["-I" ++ dropExtension pkgFile </> "cbits" | pkgFile <- pkgFiles]
          ++ map Text.unpack (hcOptions MHS bi)
          ++ concat [["-optl", opt] | opt <- linkerOptions]
      linkerOptions =
        ["-L" ++ dir | dir <- libDirs]
          ++ ["-l" ++ Text.unpack lib | lib <- extraLibs bi]
          ++ map Text.unpack (ldOptions bi)
          ++ concat
            [ ["-L" ++ dir | dir <- IPI.libraryDirs ipi]
              ++ ["-l" ++ Text.unpack lib | lib <- IPI.extraLibraries ipi]
              ++ map Text.unpack (IPI.ldOptions ipi)
            | ipi <- unloaded
            ]
  runDbProgramCwd verbosity mbWorkDir mhsProgram progdb (commonArgs ++ args)

-- | The dependencies of a component, closed under the dependencies of the
-- dependencies.
dependencyClosure :: Verbosity -> LocalBuildInfo -> ComponentLocalBuildInfo -> IO [InstalledPackageInfo]
dependencyClosure verbosity lbi clbi =
  -- The index of configure, with the libraries built since threaded in by
  -- build, has the dependencies, unless they were registered since the package
  -- was configured: then the package databases are read again.
  case PackageIndex.dependencyClosure (installedPkgs lbi) deps of
    Left closure -> return (PackageIndex.reverseTopologicalOrder closure)
    Right _ -> do
      index <-
        getInstalledPackages verbosity (compiler lbi) (mbWorkDirLBI lbi) (withPackageDB lbi) (withPrograms lbi)
      closureIn verbosity index deps
  where
    deps = map fst (componentPackageDeps clbi)

-- | Units of a package index, with the units they depend on. Dependencies come
-- first, as mhs needs them loaded before the packages that use them.
closureIn :: Verbosity -> InstalledPackageIndex -> [UnitId] -> IO [InstalledPackageInfo]
closureIn verbosity index unitIds =
  case PackageIndex.dependencyClosure index unitIds of
    Left closure -> return (PackageIndex.reverseTopologicalOrder closure)
    Right broken ->
      dieWithException verbosity $
        MhsMissingDependencies $
          ordNub $
            [unitId | unitId <- unitIds, isNothing (PackageIndex.lookupUnitId index unitId)]
              ++ concatMap snd broken

-- | The macros of @cabal_macros.h@ as @-D@ options of cpphs, to which mhs passes
-- on only the @-D@ and @-I@ options it is given, so that it cannot be told to
-- include the header: every @#define@ of the header, with its continuation
-- lines joined, becomes an option, and the first definition of a macro wins,
-- as the @#ifndef@ guards of the header make it.
cabalMacrosOptions :: PackageDescription -> LocalBuildInfo -> ComponentLocalBuildInfo -> [String]
cabalMacrosOptions pkg_descr lbi clbi =
  [ "-D" ++ lhs ++ "=" ++ rhs
  | (_, lhs, rhs) <- ordNubBy (\(name, _, _) -> name) defines
  ]
  where
    header = generateCabalMacrosHeader pkg_descr lbi clbi
    defines =
      [ (takeWhile (/= '(') lhs, lhs, dropWhile isSpace rhs)
      | line <- joinContinuations (lines header)
      , Just definition <- [stripPrefix "#define " line]
      , let (lhs, rhs) = break isSpace definition
      ]
    joinContinuations (line : rest)
      | '\\' : reversedLine <- reverse line =
          case joinContinuations rest of
            next : rest' -> (reverse reversedLine ++ next) : rest'
            [] -> [reverse reversedLine]
      | otherwise = line : joinContinuations rest
    joinContinuations [] = []

-- | The source directories of a component; the package directory if none are
-- given.
sourceDirs :: BuildInfo -> [SymbolicPath Pkg (Dir Source)]
sourceDirs bi
  | null (hsSourceDirs bi) = [sameDirectory]
  | otherwise = ordNub (hsSourceDirs bi)

mhsVerbosityFlags :: Verbosity -> [String]
mhsVerbosityFlags verbosity
  | verbosityLevel verbosity >= Deafening = ["-v", "-v"]
  | verbosityLevel verbosity >= Verbose = ["-v"]
  | verbosityLevel verbosity < Normal = ["-q"]
  | otherwise = []

-- -----------------------------------------------------------------------------
-- Installation

installLib
  :: Verbosity
  -> LocalBuildInfo
  -> FilePath
  -- ^ install location
  -> FilePath
  -- ^ install location for dynamic libraries (unused)
  -> FilePath
  -- ^ build location
  -> PackageDescription
  -> Library
  -> ComponentLocalBuildInfo
  -> IO ()
installLib verbosity _lbi targetDir _dynlibTargetDir builtDir pkg lib _clbi = do
  let pkgId = mhsPackageId (packageId pkg) (libName lib)
  createDirectoryIfMissingVerbose verbosity True targetDir
  installOrdinaryFile verbosity (builtDir </> pkgId <.> "pkg") (targetDir </> pkgId <.> "pkg")
  -- The C files of the library, see Note [MicroHs C files of libraries];
  -- what an earlier installation of the library left there goes first.
  stale <- doesDirectoryExist (targetDir </> pkgId)
  when stale $ removeDirectoryRecursive (targetDir </> pkgId)
  hasCFiles <- doesDirectoryExist (builtDir </> pkgId)
  when hasCFiles $
    installDirectoryContents verbosity (builtDir </> pkgId) (targetDir </> pkgId)

installExe
  :: Verbosity
  -> LocalBuildInfo
  -> FilePath
  -- ^ install location
  -> FilePath
  -- ^ build location
  -> (FilePath, FilePath)
  -- ^ executable (prefix, suffix)
  -> PackageDescription
  -> Executable
  -> IO ()
installExe verbosity lbi binDir buildPref (progprefix, progsuffix) _pkg exe = do
  let exeName' = prettyShow (exeName exe)
      ext = exeExtension (hostPlatform lbi)
  createDirectoryIfMissingVerbose verbosity True binDir
  installExecutableFile
    verbosity
    (buildPref </> exeName' </> exeName' <.> ext)
    (binDir </> progprefix ++ exeName' ++ progsuffix <.> ext)

-- | Install libraries, with the libraries they depend on, into a package
-- directory of mhs, as @mhs -Q@ does, so that mhs finds them by itself, as
-- @cabal install --lib@ makes GHC find libraries through an environment file.
-- The directory is UserPackageDB, where MicroCabal installs, unless another
-- one is given. The libraries that mhs finds already, in its default search
-- path or in the directory, are left alone. The message says whether mhs
-- searches the directory, or has to be given it with -a. See Note [MicroHs
-- package databases].
installInPackageDirectory
  :: Verbosity
  -> Compiler
  -> ProgramDb
  -> PackageDBStackCWD
  -- ^ the package databases that hold the libraries, once they are built
  -> [UnitId]
  -- ^ the libraries to install
  -> Maybe FilePath
  -- ^ the package directory, if not the one where MicroCabal installs
  -> IO ()
installInPackageDirectory verbosity comp progdb packageDbs unitIds mbDir = do
  index <- getInstalledPackages verbosity comp Nothing (coercePackageDBStack packageDbs) progdb
  dir <- maybe (userPackageDbDir comp) makeAbsolute mbDir
  -- mhs lists the directories of its search path as it reaches them, such as
  -- /path/to/bin/../mhs-0.16.9.0, so directories are compared canonicalized.
  let searchedDirs = traverse canonicalizePath =<< globalPackageDbDirs verbosity progdb
  searched <- searchedDirs
  canonicalDir <- canonicalizePath dir
  closure <- closureIn verbosity index unitIds
  installed <- fmap catMaybes $ for closure $ \ipi -> do
    mbPkgFile <- packageFile verbosity ipi
    case mbPkgFile of
      Just pkgFile -> do
        pkgDir <- canonicalizePath (takeDirectory pkgFile)
        if any (\d -> equalFilePath pkgDir (d </> "packages")) (canonicalDir : searched)
          then return Nothing
          else do
            installPackageFile verbosity progdb ipi pkgFile dir
            -- Named as mhs knows it, whatever version it is registered at.
            return (Just (dropExtension (takeFileName pkgFile)))
      Nothing -> return Nothing
  -- mhs lists the directories of its search path that hold packages, as the
  -- directory does now.
  searchedNow <- searchedDirs
  notice verbosity $
    if null installed
      then "The libraries are where mhs finds them already."
      else
        "Installed "
          ++ intercalate ", " installed
          ++ " in "
          ++ dir
          ++ if any (equalFilePath canonicalDir) searchedNow
            then ", where mhs finds them."
            else ", where mhs finds them when given -a" ++ dir ++ "."

-- | Install the package file of a library into a package directory with
-- @mhs -Q@, and beside it, where mhs looks for them, its C sources and the
-- headers installed with it. See Note [MicroHs C files of libraries].
installPackageFile :: Verbosity -> ProgramDb -> InstalledPackageInfo -> FilePath -> FilePath -> IO ()
installPackageFile verbosity progdb ipi pkgFile dir = do
  runDbProgram verbosity mhsProgram progdb ["-Q", pkgFile, dir]
  -- The directory of the C files is named after the package file, as mhs
  -- looks for it, whatever version the library is registered at.
  let cDir = dir </> "packages" </> dropExtension (takeFileName pkgFile)
      cSourcesDir = dropExtension pkgFile </> "cbits"
      -- The include-dirs within the installation of the library, rather than
      -- those of the system.
      ownIncludeDirs =
        [ includeDir
        | includeDir <- IPI.includeDirs ipi
        , libDir <- IPI.libraryDirs ipi
        , addTrailingPathSeparator (normalise libDir) `isPrefixOf` normalise includeDir
        ]
  -- What an earlier installation of the library left there goes first.
  for_ [cDir </> "cbits", cDir </> "include"] $ \stale -> do
    exists <- doesDirectoryExist stale
    when exists $ removeDirectoryRecursive stale
  hasCSources <- doesDirectoryExist cSourcesDir
  when hasCSources $
    installDirectoryContents verbosity cSourcesDir (cDir </> "cbits")
  includeDirs' <- filterM doesDirectoryExist (ordNub ownIncludeDirs)
  for_ includeDirs' $ \includeDir ->
    installDirectoryContents verbosity includeDir (cDir </> "include")

-- -----------------------------------------------------------------------------
-- Registering

-- | An empty package database is an empty directory.
-- See Note [MicroHs package databases].
createPackageDB :: Verbosity -> FilePath -> IO ()
createPackageDB verbosity dbPath =
  createDirectoryIfMissingVerbose verbosity True dbPath

-- | Register a library by writing its registration file into the database.
-- See Note [MicroHs package databases].
registerPackage
  :: Verbosity
  -> Maybe (SymbolicPath CWD (Dir from))
  -> Compiler
  -> ProgramDb
  -> PackageDBStackS from
  -> InstalledPackageInfo
  -> IO ()
registerPackage verbosity mbWorkDir comp progdb packageDbs installedPkgInfo = do
  dbDir <- case registrationPackageDB packageDbs of
    GlobalPackageDB -> do
      dirs <- globalPackageDbDirs verbosity progdb
      case dirs of
        dir : _ -> return dir
        [] -> dieWithException verbosity MhsNoGlobalPackageDb
    UserPackageDB -> userPackageDbDir comp
    SpecificPackageDB dir -> return (interpretSymbolicPath mbWorkDir dir)
  createDirectoryIfMissingVerbose verbosity True dbDir
  writeUTF8File
    (dbDir </> prettyShow (IPI.installedUnitId installedPkgInfo) <.> "conf")
    (showInstalledPackageInfo installedPkgInfo)

-- -----------------------------------------------------------------------------
-- Errors

-- | The errors of building with MicroHs.
data MhsException
  = MhsNoGlobalPackageDb
  | MhsPackageFileNotFound UnitId [FilePath]
  | MhsRegistrationFileParseError FilePath [String]
  | MhsMissingDependencies [UnitId]
  | MhsRenamedReexports [ModuleReexport]
  | MhsCSourceNameClash [FilePath]
  deriving (Show)

instance Exception (VerboseException MhsException) where
  displayException (VerboseException stack timestamp verb err) =
    withOutputMarker verb ("Error: [Cabal-" ++ show (mhsExceptionCode err) ++ "]\n")
      ++ exceptionWithMetadata stack timestamp verb (mhsExceptionMessage err)

mhsExceptionCode :: MhsException -> Int
mhsExceptionCode err = case err of
  MhsNoGlobalPackageDb{} -> 3201
  MhsPackageFileNotFound{} -> 3202
  MhsRegistrationFileParseError{} -> 3203
  MhsMissingDependencies{} -> 3204
  MhsRenamedReexports{} -> 3205
  MhsCSourceNameClash{} -> 3206

mhsExceptionMessage :: MhsException -> String
mhsExceptionMessage err = case err of
  MhsNoGlobalPackageDb ->
    "mhs does not report a package directory to register the package in (see 'mhs -L')."
  MhsPackageFileNotFound unitId dirs ->
    "Cannot find the MicroHs package file of " ++ prettyShow unitId ++ " in " ++ intercalate ", " dirs
  MhsRegistrationFileParseError file errs ->
    "Failed to parse the package registration file " ++ file ++ ":\n" ++ unlines errs
  MhsMissingDependencies unitIds ->
    "Failed to find the installed units "
      ++ intercalate ", " (map prettyShow unitIds)
      ++ " in the package database stack."
  MhsRenamedReexports reexports ->
    "MicroHs provides the modules of a package under their own names only, so a library cannot re-export modules under other names: "
      ++ intercalate ", " (map prettyShow reexports)
  MhsCSourceNameClash files ->
    "MicroHs compiles the C sources of a library, and the headers beside them, from one directory, so they need distinct file names: "
      ++ intercalate ", " files
