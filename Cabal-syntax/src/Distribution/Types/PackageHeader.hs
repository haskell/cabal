{-# LANGUAGE DataKinds #-}

-- | The package-level fields of a @.cabal@ file: the ones above its
-- component stanzas. Unlike a component's fields, these can't be
-- conditional, so they are the same before and after configuring, and both
-- 'Distribution.Types.GenericPackageDescription.GenericPackageDescription'
-- and 'Distribution.Types.PackageDescription.PackageDescription' have one.
module Distribution.Types.PackageHeader
  ( PackageHeader (..)
  , license
  , license'
  , buildType
  , emptyPackageHeader
  ) where

import Distribution.Compat.Prelude
import Prelude ()

import Data.Text (Text)

import Distribution.CabalSpecVersion
import Distribution.Compiler
import Distribution.License
import Distribution.Package
import Distribution.Types.BuildType
import Distribution.Types.SetupBuildInfo
import Distribution.Types.SourceRepo
import Distribution.Utils.Path
import Distribution.Version

import qualified Distribution.SPDX as SPDX

-- | The package-level fields of a package description.
data PackageHeader = PackageHeader
  { specVersion :: CabalSpecVersion
  -- ^ The version of the Cabal spec that this package description uses.
  , package :: PackageIdentifier
  , licenseRaw :: Either SPDX.License License
  , licenseFiles :: [RelativePath Pkg File]
  , copyright :: !Text
  , maintainer :: !Text
  , author :: !Text
  , stability :: !Text
  , testedWith :: [(CompilerFlavor, VersionRange)]
  , homepage :: !Text
  , pkgUrl :: !Text
  , bugReports :: !Text
  , sourceRepos :: [SourceRepo]
  , synopsis :: !Text
  -- ^ A one-line summary of this package
  , description :: !Text
  -- ^ A more verbose description of this package
  , category :: !Text
  , customFieldsPD :: [(String, String)]
  -- ^ Custom fields starting
  --  with x-, stored in a
  --  simple assoc-list.
  , buildTypeRaw :: Maybe BuildType
  -- ^ The original @build-type@ value as parsed from the
  -- @.cabal@ file without defaulting. See also 'buildType'.
  --
  -- @since 2.2
  , setupBuildInfo :: Maybe SetupBuildInfo
  , -- files
    dataFiles :: [RelativePath DataDir File]
  -- ^ data file globs, relative to data directory
  , dataDir :: SymbolicPath Pkg (Dir DataDir)
  -- ^ data directory (may be absolute, or relative to package)
  , extraSrcFiles :: [RelativePath Pkg File]
  , extraTmpFiles :: [RelativePath Pkg File]
  , extraDocFiles :: [RelativePath Pkg File]
  , extraFiles :: [RelativePath Pkg File]
  }
  deriving (Generic, Show, Read, Eq, Ord, Data)

instance Binary PackageHeader
instance Structured PackageHeader

instance NFData PackageHeader

instance Package PackageHeader where
  packageId = package

-- | The SPDX 'LicenseExpression' of the package.
--
-- @since 2.2.0.0
license :: PackageHeader -> SPDX.License
license = license' . licenseRaw

-- | See 'license'.
--
-- @since 2.2.0.0
license' :: Either SPDX.License License -> SPDX.License
license' = either id licenseToSPDX

-- | The effective @build-type@ after applying defaulting rules.
--
-- The original @build-type@ value parsed is stored in the
-- 'buildTypeRaw' field.  However, the @build-type@ field is optional
-- and can therefore be empty in which case we need to compute the
-- /effective/ @build-type@. This function implements the following
-- defaulting rules:
--
--  * For @cabal-version:2.0@ and below, default to the @Custom@
--    build-type unconditionally.
--
--  * Otherwise, if a @custom-setup@ stanza is defined, default to
--    the @Custom@ build-type; else default to @Simple@ build-type.
--
-- @since 2.2
buildType :: PackageHeader -> BuildType
buildType pkg
  | specVersion pkg >= CabalSpecV2_2 =
      fromMaybe newDefault (buildTypeRaw pkg)
  | otherwise -- cabal-version < 2.1
    =
      fromMaybe Custom (buildTypeRaw pkg)
  where
    newDefault
      | isNothing (setupBuildInfo pkg) = Simple
      | otherwise = Custom

emptyPackageHeader :: PackageHeader
emptyPackageHeader =
  PackageHeader
    { package =
        PackageIdentifier
          (mkPackageName "")
          nullVersion
    , licenseRaw = Right UnspecifiedLicense -- TODO:
    , licenseFiles = []
    , specVersion = CabalSpecV1_0
    , buildTypeRaw = Nothing
    , copyright = mempty
    , maintainer = mempty
    , author = mempty
    , stability = mempty
    , testedWith = []
    , homepage = mempty
    , pkgUrl = mempty
    , bugReports = mempty
    , sourceRepos = []
    , synopsis = mempty
    , description = mempty
    , category = mempty
    , customFieldsPD = []
    , setupBuildInfo = Nothing
    , dataFiles = []
    , dataDir = sameDirectory
    , extraSrcFiles = []
    , extraTmpFiles = []
    , extraDocFiles = []
    , extraFiles = []
    }
