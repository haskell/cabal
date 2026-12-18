module Distribution.Solver.Types.InstalledPackages
    ( InstalledPackages (..)
    ) where

import Distribution.Solver.Compat.Prelude
import Prelude ()

import Distribution.InstalledPackageInfo (InstalledPackageInfo)
import Distribution.Package (PackageId, UnitId)
import Distribution.Types.LibraryName (LibraryName)

-- | The installed packages that the solver can choose from.
data InstalledPackages = InstalledPackages
    { installedPackagesByUnitId :: Map UnitId InstalledPackageInfo
    , installedPackagesBySourcePackageIdAndLibName :: Map PackageId (Map LibraryName (NonEmpty InstalledPackageInfo))
      -- ^ The instances of each library of each package. The first instance
      -- is preferred: with 'Distribution.Solver.Types.Settings.ShadowPkgs',
      -- it shadows the others.
    }
