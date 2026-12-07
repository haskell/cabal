{-# LANGUAGE DataKinds #-}

module Distribution.Types.PackageHeader.Lens
  ( PackageHeader
  , module Distribution.Types.PackageHeader.Lens
  ) where

import Data.Bifunctor
import Distribution.Compat.Lens
import Distribution.Compat.Prelude
import Prelude ()

import Distribution.CabalSpecVersion (CabalSpecVersion)
import Distribution.Compiler (CompilerFlavor)
import Distribution.License (License)
import Distribution.Types.BuildType (BuildType)
import Distribution.Types.PackageHeader (PackageHeader)
import Distribution.Types.PackageId (PackageIdentifier)
import Distribution.Types.SetupBuildInfo (SetupBuildInfo)
import Distribution.Types.SourceRepo (SourceRepo)
import Distribution.Utils.Path
import Distribution.Version (VersionRange)

import Data.Text (Text)
import qualified Data.Text as T
import qualified Distribution.SPDX as SPDX
import qualified Distribution.Types.PackageHeader as T

package :: Lens' PackageHeader PackageIdentifier
package f s = fmap (\x -> s{T.package = x}) (f (T.package s))
{-# INLINE package #-}

licenseRaw :: Lens' PackageHeader (Either SPDX.License License)
licenseRaw f s = fmap (\x -> s{T.licenseRaw = x}) (f (T.licenseRaw s))
{-# INLINE licenseRaw #-}

licenseFiles :: Lens' PackageHeader [RelativePath Pkg File]
licenseFiles f s = fmap (\x -> s{T.licenseFiles = x}) (f (T.licenseFiles s))
{-# INLINE licenseFiles #-}

copyright :: Lens' PackageHeader Text
copyright f s = fmap (\x -> s{T.copyright = x}) (f (T.copyright s))
{-# INLINE copyright #-}

maintainer :: Lens' PackageHeader Text
maintainer f s = fmap (\x -> s{T.maintainer = x}) (f (T.maintainer s))
{-# INLINE maintainer #-}

author :: Lens' PackageHeader Text
author f s = fmap (\x -> s{T.author = x}) (f (T.author s))
{-# INLINE author #-}

stability :: Lens' PackageHeader Text
stability f s = fmap (\x -> s{T.stability = x}) (f (T.stability s))
{-# INLINE stability #-}

testedWith :: Lens' PackageHeader [(CompilerFlavor, VersionRange)]
testedWith f s = fmap (\x -> s{T.testedWith = x}) (f (T.testedWith s))
{-# INLINE testedWith #-}

homepage :: Lens' PackageHeader Text
homepage f s = fmap (\x -> s{T.homepage = x}) (f (T.homepage s))
{-# INLINE homepage #-}

pkgUrl :: Lens' PackageHeader Text
pkgUrl f s = fmap (\x -> s{T.pkgUrl = x}) (f (T.pkgUrl s))
{-# INLINE pkgUrl #-}

bugReports :: Lens' PackageHeader Text
bugReports f s = fmap (\x -> s{T.bugReports = x}) (f (T.bugReports s))
{-# INLINE bugReports #-}

sourceRepos :: Lens' PackageHeader [SourceRepo]
sourceRepos f s = fmap (\x -> s{T.sourceRepos = x}) (f (T.sourceRepos s))
{-# INLINE sourceRepos #-}

synopsis :: Lens' PackageHeader Text
synopsis f s = fmap (\x -> s{T.synopsis = x}) (f (T.synopsis s))
{-# INLINE synopsis #-}

description :: Lens' PackageHeader Text
description f s = fmap (\x -> s{T.description = x}) (f (T.description s))
{-# INLINE description #-}

category :: Lens' PackageHeader Text
category f s = fmap (\x -> s{T.category = x}) (f (T.category s))
{-# INLINE category #-}

customFieldsPD :: Lens' PackageHeader [(String, String)]
customFieldsPD f s = fmap (\x -> s{T.customFieldsPD = x}) (f (T.customFieldsPD s))
{-# INLINE customFieldsPD #-}

customFieldsPDText :: Lens' PackageHeader [(T.Text, T.Text)]
customFieldsPDText = customFieldsPD . textLens
  where
    textLens :: Lens' [(String, String)] [(T.Text, T.Text)]
    textLens f = fmap (map (bimap T.unpack T.unpack)) . f . map (bimap T.pack T.pack)
{-# INLINE customFieldsPDText #-}

specVersion :: Lens' PackageHeader CabalSpecVersion
specVersion f s = fmap (\x -> s{T.specVersion = x}) (f (T.specVersion s))
{-# INLINE specVersion #-}

buildTypeRaw :: Lens' PackageHeader (Maybe BuildType)
buildTypeRaw f s = fmap (\x -> s{T.buildTypeRaw = x}) (f (T.buildTypeRaw s))
{-# INLINE buildTypeRaw #-}

setupBuildInfo :: Lens' PackageHeader (Maybe SetupBuildInfo)
setupBuildInfo f s = fmap (\x -> s{T.setupBuildInfo = x}) (f (T.setupBuildInfo s))
{-# INLINE setupBuildInfo #-}

dataFiles :: Lens' PackageHeader [RelativePath DataDir File]
dataFiles f s = fmap (\x -> s{T.dataFiles = x}) (f (T.dataFiles s))
{-# INLINE dataFiles #-}

dataDir :: Lens' PackageHeader (SymbolicPath Pkg (Dir DataDir))
dataDir f s = fmap (\x -> s{T.dataDir = x}) (f (T.dataDir s))
{-# INLINE dataDir #-}

extraSrcFiles :: Lens' PackageHeader [RelativePath Pkg File]
extraSrcFiles f s = fmap (\x -> s{T.extraSrcFiles = x}) (f (T.extraSrcFiles s))
{-# INLINE extraSrcFiles #-}

extraTmpFiles :: Lens' PackageHeader [RelativePath Pkg File]
extraTmpFiles f s = fmap (\x -> s{T.extraTmpFiles = x}) (f (T.extraTmpFiles s))
{-# INLINE extraTmpFiles #-}

extraDocFiles :: Lens' PackageHeader [RelativePath Pkg File]
extraDocFiles f s = fmap (\x -> s{T.extraDocFiles = x}) (f (T.extraDocFiles s))
{-# INLINE extraDocFiles #-}

extraFiles :: Lens' PackageHeader [RelativePath Pkg File]
extraFiles f s = fmap (\x -> s{T.extraFiles = x}) (f (T.extraFiles s))
{-# INLINE extraFiles #-}

-- | Package descriptions with package-level fields: both a
-- 'Distribution.Types.GenericPackageDescription.GenericPackageDescription' and
-- a 'Distribution.Types.PackageDescription.PackageDescription'.
class HasPackageHeader a where
  packageHeader :: Lens' a PackageHeader

instance HasPackageHeader PackageHeader where
  packageHeader = id
