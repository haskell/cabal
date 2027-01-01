{-# LANGUAGE DataKinds #-}
{-# LANGUAGE RecordWildCards #-}

-- | What a unit built in place exposes to its dependents, and what it took
-- from its own dependencies when it was last built.
module Distribution.Client.ProjectBuilding.UnitStamp
  ( UnitStamp (..)
  , UnitOutputs (..)
  , DepUse (..)
  , readUnitStamp
  , hasUnitStamp
  , invalidateUnitStamp
  , newUnitStamp
  , unitDependencies
  , dependsOnStoreUnitToBuild
  , readDependencyOutputs
  , dependenciesUnchanged
  ) where

import Distribution.Client.Compat.Prelude
import Prelude ()

import Distribution.Client.DistDirLayout
import Distribution.Client.FileMonitor
import Distribution.Client.HashValue
import qualified Distribution.Client.InstallPlan as InstallPlan
import Distribution.Client.ProjectPlanning.Types

import Distribution.Compat.Graph (nodeKey)
import Distribution.Compat.Time (ModTime, getCurTime, getModTime)
import Distribution.InstalledPackageInfo (InstalledPackageInfo, showInstalledPackageInfo)
import qualified Distribution.InstalledPackageInfo as Installed
import Distribution.ModuleName (ModuleName, toFilePath)
import Distribution.Package
import Distribution.PackageDescription
import Distribution.Simple.BuildWay (BuildWay (..))
import Distribution.Simple.Compiler (CompilerFlavor (..), compilerCompatVersion, compilerFlavor, compilerProperties)
import qualified Distribution.Simple.Configure as Cabal
import qualified Distribution.Simple.GHC as GHC
import Distribution.Simple.LocalBuildInfo hiding (Component)
import Distribution.Simple.PreProcess (builtinHaskellBootSuffixes, builtinHaskellSuffixes, knownSuffixHandlers, ppSuffixes)
import Distribution.Simple.Program (builtinPrograms)
import Distribution.Simple.Utils
import Distribution.Types.ComponentLocalBuildInfo (componentIsIndefinite)
import qualified Distribution.Types.LocalBuildConfig as LBC
import Distribution.Utils.Path hiding ((<.>), (</>))
import Distribution.Utils.Structured (structuredDecodeOrFailIO, structuredEncode)
import Distribution.Version (mkVersion)

import Control.Exception (Handler (..), SomeAsyncException, catches)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS.Char8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Lazy.Char8 as LBS.Char8
import Data.Char (isAscii)
import Data.List (tails)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath (addTrailingPathSeparator, dropExtension, joinPath, makeRelative, normalise, splitDirectories, takeDirectory, takeExtension, takeFileName, (</>))

-- | How much of its dependencies the result of building a unit depends on.
data DepUse
  = -- | The interfaces, and everything else the compiler reads.
    UseInterface
  | -- | Also the code: it is linked in, or run by the compiler.
    UseCode
  | -- | Unknown, so any build of a dependency counts.
    UseUnknown
  deriving (Eq, Show, Generic)

data UnitOutputs = UnitOutputs
  { outputsBuilt :: !ModTime
  -- ^ When the build step last ran.
  , outputsInterface :: !(Maybe HashValue)
  , outputsCode :: !(Maybe HashValue)
  , outputsIncludeDirs :: ![FilePath]
  -- ^ Where the compiler looks for the headers of the unit.
  }
  deriving (Eq, Show, Generic)

data UnitStamp = UnitStamp
  { stampOutputs :: !UnitOutputs
  , stampDepUse :: !DepUse
  , stampDeps :: !(Map UnitId UnitOutputs)
  }
  deriving (Show, Generic)

-- | Hashes from the last build, reused for the files that it did not write.
data HashCache = HashCache
  { cachedInterfaces :: Map FilePath ModTime
  , cachedAbi :: HashValue
  , cachedCode :: Map FilePath (ModTime, HashValue)
  }
  deriving (Show, Generic)

instance Binary DepUse
instance Structured DepUse
instance Binary UnitOutputs
instance Structured UnitOutputs
instance Binary UnitStamp
instance Structured UnitStamp
instance Binary HashCache
instance Structured HashCache

stampFile, hashCacheFile :: DistDirLayout -> DistDirParams -> FilePath
stampFile layout dparams = distPackageCacheFile layout dparams "stamp"
hashCacheFile layout dparams = distPackageCacheFile layout dparams "output-hashes"

readCache :: (Binary a, Structured a) => FilePath -> IO (Maybe a)
readCache file =
  handleDoesNotExist Nothing $
    either (const Nothing) Just
      <$> (structuredDecodeOrFailIO . LBS.fromStrict =<< BS.readFile file)

readUnitStamp :: DistDirLayout -> DistDirParams -> IO (Maybe UnitStamp)
readUnitStamp layout = readCache . stampFile layout

hasUnitStamp :: DistDirLayout -> DistDirParams -> IO Bool
hasUnitStamp layout = doesFileExist . stampFile layout

invalidateUnitStamp :: DistDirLayout -> DistDirParams -> IO ()
invalidateUnitStamp layout = removeFileForcibly . stampFile layout

-- | The units built in place that a unit depends on, directly or not.
unitDependencies
  :: ElaboratedInstallPlan
  -> ElaboratedConfiguredPackage
  -> [ElaboratedConfiguredPackage]
unitDependencies plan pkg =
  [ elab
  | dep <- InstallPlan.dependencyClosure plan [nodeKey pkg]
  , elab <- InstallPlan.foldPlanPackage (const []) pure dep
  , isInplaceBuildStyle (elabBuildStyle elab)
  , nodeKey elab /= nodeKey pkg
  ]

-- | Does the unit depend, directly or not, on a unit that is yet to be built
-- into the store?
dependsOnStoreUnitToBuild
  :: ElaboratedInstallPlan
  -> ElaboratedConfiguredPackage
  -> Bool
dependsOnStoreUnitToBuild plan pkg =
  or
    [ not (isInplaceBuildStyle (elabBuildStyle elab))
    | InstallPlan.Configured elab <- InstallPlan.dependencyClosure plan [nodeKey pkg]
    ]

readDependencyOutputs
  :: DistDirLayout
  -> ElaboratedSharedConfig
  -> ElaboratedInstallPlan
  -> ElaboratedConfiguredPackage
  -> IO (Map UnitId (Maybe UnitOutputs))
readDependencyOutputs layout shared plan pkg =
  fmap Map.fromList . for (unitDependencies plan pkg) $ \dep -> do
    stamp <- readUnitStamp layout (elabDistDirParams shared dep)
    return (nodeKey dep, stampOutputs <$> stamp)

-- | Would building the unit again see the same dependencies as last time?
dependenciesUnchanged
  :: Bool
  -- ^ Is documentation built as well? It uses the documentation of the
  -- dependencies, which no hash covers.
  -> UnitStamp
  -> Map UnitId (Maybe UnitOutputs)
  -> Bool
dependenciesUnchanged withDocs UnitStamp{..} =
  and . Map.mapWithKey unchanged
  where
    unchanged uid now =
      fromMaybe False $ same <$> Map.lookup uid stampDeps <*> now

    same old new =
      outputsBuilt old == outputsBuilt new
        || case if withDocs then UseUnknown else stampDepUse of
          UseUnknown -> False
          UseInterface -> sameHash outputsInterface
          UseCode -> sameHash outputsInterface && sameHash outputsCode
      where
        sameHash f = isJust (f old) && f old == f new

-- | Take stock of a unit after a successful build.
newUnitStamp
  :: Verbosity
  -> DistDirLayout
  -> ElaboratedSharedConfig
  -> ElaboratedConfiguredPackage
  -> SymbolicPath CWD (Dir Pkg)
  -> SymbolicPath Pkg (Dir Dist)
  -> [MonitorFilePath]
  -- ^ The source files of the unit
  -> Maybe InstalledPackageInfo
  -> Map UnitId (Maybe UnitOutputs)
  -- ^ The dependencies, as they were when the build started
  -> IO ()
newUnitStamp verbosity layout shared pkg srcdir builddir sources mipkg deps = do
  now <- getCurTime
  (interface, code, depUse) <-
    case elabPkgOrComp pkg of
      ElabComponent component
        | Just (CLibName name) <- compComponentName component
        , Just ipkg <- mipkg
        , understood
        , compilerFlavor comp == GHC ->
            handleAny unknownOutputs $ libraryOutputs name ipkg
      _ -> return unknownOutputs
  opaque <-
    handleAny True $
      or <$> sequenceA [pure searchPathInOptions, hasUndeclaredModules, readsDependencyHeaders]
  writeFileAtomic (stampFile layout dparams) . structuredEncode $
    UnitStamp
      { stampOutputs =
          UnitOutputs now interface code $
            maybe [] (map inside . Installed.includeDirs) mipkg
      , stampDepUse = if opaque then UseUnknown else depUse
      , stampDeps = Map.mapMaybe id deps
      }
  where
    dparams = elabDistDirParams shared pkg
    pkg_descr = elabPkgDescription pkg
    comp = pkgConfigCompiler shared
    root = getSymbolicPath srcdir
    outputDir = distBuildDirectory layout dparams </> "build"

    understood = buildType pkg_descr == Simple

    unknownOutputs =
      (Nothing, Nothing, if understood then UseCode else UseUnknown)

    components = case elabPkgOrComp pkg of
      ElabComponent component -> maybeToList (compComponentName component)
      ElabPackage _ -> map componentName (pkgComponents pkg_descr)

    buildInfos = map (componentBuildInfo . getComponent pkg_descr) components

    -- With @-i@ GHC finds modules in directories that the package does not name.
    searchPathInOptions =
      any ("-i" `isPrefixOf`) $
        map Text.unpack (concatMap (hcOptions GHC) buildInfos)
          ++ Map.findWithDefault [] "ghc" (elabProgramArgs pkg)

    interfacesIn dir = do
      exists <- doesDirectoryExist dir
      if exists then filter isInterface <$> listFilesRecursive dir else return []

    -- A module that is not declared is not watched either. Interface files
    -- can be some directories deep, so every tail of their path is tried.
    hasUndeclaredModules = do
      interfaces <- interfacesIn outputDir
      let monitored = Set.fromList [normalise f | Just f <- map plainFile sources]
          sourceDirs =
            ordNub (map getSymbolicPath (concatMap hsSourceDirs buildInfos))
          modulePaths =
            Set.fromList
              [ joinPath path
              | f <- interfaces
              , path@(_ : _) <- tails (splitDirectories (dropExtension (makeRelative outputDir f)))
              ]
      anyM
        (doesFileExist . (root </>))
        [ source
        | m <- Set.toList modulePaths
        , sourceDir <- sourceDirs
        , ext <- [".hs", ".lhs"]
        , let source = normalise (sourceDir </> (m ++ ext))
        , source `Set.notMember` monitored
        ]

    -- GHC notes the headers that a module includes in its interface file.
    readsDependencyHeaders
      | null headerDirs = return False
      | not ghcNotesUsedFiles || not (all (all isAscii) headerDirs) = return True
      | otherwise =
          interfacesIn outputDir
            >>= anyM (fmap (\content -> any (`BS.isInfixOf` content) needles) . BS.readFile)
      where
        headerDirs = ordNub (concatMap outputsIncludeDirs (catMaybes (Map.elems deps)))
        needles = map BS.Char8.pack headerDirs

    inside = addTrailingPathSeparator . normalise

    handleAny :: a -> IO a -> IO a
    handleAny unknown action =
      action
        `catches` [ Handler $ \(e :: SomeAsyncException) -> throwIO e
                  , Handler $ \(e :: SomeException) -> do
                      info verbosity $
                        "Cannot tell what "
                          ++ prettyShow (nodeKey pkg)
                          ++ " exposes: "
                          ++ displayException e
                      return unknown
                  ]

    libraryOutputs name ipkg = do
      lbi0 <-
        either throwIO return
          =<< Cabal.tryGetPersistBuildConfig (Just srcdir) builddir
      let lbi =
            lbi0
              { withPrograms =
                  Cabal.restoreCompilerProgDb
                    (compiler lbi0)
                    builtinPrograms
                    (withPrograms lbi0)
              }
      case [ (lib, clbi)
           | clbi <- Map.findWithDefault [] (CLibName name) (componentNameMap lbi)
           , CLib lib <- [getComponent (localPkgDescr lbi) (CLibName name)]
           ] of
        [(lib, clbi)] -> libraryOutputs' lbi lib clbi ipkg
        _ -> return unknownOutputs

    libraryOutputs' lbi lib clbi ipkg = do
      let dir = root </> getSymbolicPath (componentBuildDir lbi clbi)
          modules = allLibModules lib clbi
          knownInterfaces = Set.fromList (map toFilePath modules)
          isKnown f = dropExtension (makeRelative dir f) `Set.member` knownInterfaces
      files <- listFilesRecursive dir
      oldCache <- readCache (hashCacheFile layout dparams)

      interfaces <-
        Map.fromList <$> traverse (\f -> (,) f <$> getModTime f) (filter isInterface files)
      abi <- case oldCache of
        Just c | cachedInterfaces c == interfaces -> return (cachedAbi c)
        _ -> do
          known <-
            if null modules
              then return []
              else for (interfaceWays lbi lib clbi) $ \lbi' ->
                GHC.libAbiHash verbosity pkg_descr lbi' (withModules modules lib) clbi
          unknown <- hashFiles (filter (not . isKnown) (Map.keys interfaces))
          return . hashValue . LBS.Char8.pack $ show (known, unknown)

      code <-
        fmap Map.fromList . for (filter (isCode dir) files) $ \f -> do
          mtime <- getModTime f
          hash <- case Map.lookup f . cachedCode =<< oldCache of
            Just (mtime', hash) | mtime' == mtime -> return hash
            _ -> readFileHashValue f
          return (f, (mtime, hash))

      let bi = libBuildInfo lib
          compiled =
            Set.fromList
              [ normalise (getSymbolicPath sourceDir </> toFilePath m)
              | sourceDir <- hsSourceDirs bi
              , m <- modules
              ]
          isCompiled f =
            isModuleSource f && dropExtension (normalise f) `Set.member` compiled
      otherSources <- case traverse plainFile sources of
        Nothing -> return Nothing
        Just paths ->
          Just <$> hashFiles [root </> f | f <- paths, not (isCompiled f)]
      let declaredHeaders =
            [ (root </> includeDir) </> file
            | includeDir <- Installed.includeDirs ipkg
            , file <- map getSymbolicPath (installIncludes bi) ++ map getSymbolicPath (autogenIncludes bi)
            ]
      headers <- hashFiles declaredHeaders

      runsDependencies <-
        if ghcNotesUsedFiles
          then anyM (mentionsLibraryOf (Map.keys deps)) (Map.keys interfaces)
          else return (not (null deps))

      writeFileAtomic (hashCacheFile layout dparams) . structuredEncode $
        HashCache interfaces abi code
      return
        ( do
            srcs <- otherSources
            Just . hashValue . LBS.Char8.pack $
              show (abi, srcs, headers, showInstalledPackageInfo ipkg)
        , Just . hashValue . LBS.Char8.pack $ show (Map.toList (snd <$> code))
        , if runsDependencies || LBC.withStaticLib (elabBuildOptions pkg)
            then UseCode
            else UseInterface
        )

    -- The libraries that GHC loads are in the interface files since 9.8. The
    -- paths of included headers are checked from that version on.
    ghcNotesUsedFiles =
      maybe False (>= mkVersion [9, 8]) (compilerCompatVersion GHC comp)

    -- One per way that is compiled on its own. A way that comes out of
    -- @-dynamic-too@ has the hash of the way it is compiled with; the test
    -- for that is the one of "Distribution.Simple.GHC.Build.Modules".
    interfaceWays lbi lib clbi =
      [ lbi
        { withVanillaLib = way == StaticWay
        , withSharedLib = way == DynWay
        , withProfLib = way == ProfWay
        , withProfLibShared = way == ProfDynWay
        }
      | way <- ways
      , not (dynamicToo && way == DynWay && StaticWay `elem` ways)
      , not (dynamicToo && way == ProfDynWay && ProfWay `elem` ways)
      ]
      where
        (libWays, _, _) = buildWays lbi
        ways = libWays (componentIsIndefinite clbi)
        dynamicToo =
          Map.lookup "Support dynamic-too" (compilerProperties (compiler lbi)) == Just "YES"
            && null (hcSharedOptions GHC (libBuildInfo lib))

    plainFile (MonitorFile _ _ f) = Just f
    plainFile MonitorFileGlob{} = Nothing

withModules :: [ModuleName] -> Library -> Library
withModules modules lib = lib{exposedModules = modules}

isInterface :: FilePath -> Bool
isInterface f = any (`isSuffixOf` takeExtension f) ["hi", "hi-boot"]

isModuleSource :: FilePath -> Bool
isModuleSource f =
  any
    (\(Suffix s) -> takeExtension f == '.' : s)
    (builtinHaskellSuffixes ++ builtinHaskellBootSuffixes ++ ppSuffixes knownSuffixHandlers)

-- | Is this one of the libraries that the build step links?
isCode :: FilePath -> FilePath -> Bool
isCode dir f =
  takeDirectory f == dir
    && ("lib" `isPrefixOf` takeFileName f || "HS" `isPrefixOf` takeFileName f)

hashFiles :: [FilePath] -> IO [(FilePath, HashValue)]
hashFiles files = do
  existing <- filterM doesFileExist (ordNub files)
  for existing $ \f -> (,) f <$> readFileHashValue f

mentionsLibraryOf :: [UnitId] -> FilePath -> IO Bool
mentionsLibraryOf uids file = go <$> BS.readFile file
  where
    names = map (BS.Char8.pack . prettyShow) uids
    go content =
      case BS.breakSubstring (BS.Char8.pack "HS") content of
        (_, rest)
          | BS.null rest -> False
          | otherwise ->
              let rest' = BS.drop 2 rest
               in any (`BS.isPrefixOf` rest') names || go rest'

anyM :: (a -> IO Bool) -> [a] -> IO Bool
anyM _ [] = return False
anyM p (x : xs) = do
  b <- p x
  if b then return True else anyM p xs

listFilesRecursive :: FilePath -> IO [FilePath]
listFilesRecursive dir = do
  entries <- map (dir </>) . sort <$> listDirectory dir
  fmap concat . for entries $ \f -> do
    isDir <- doesDirectoryExist f
    if isDir then listFilesRecursive f else return [f]
