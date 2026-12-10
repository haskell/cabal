import System.FilePath (searchPathSeparator)
import Test.Cabal.Prelude

-- GHC splits its source directories on the search path separator, so it
-- cannot find the modules in a build directory whose path contains one, such as
-- Paths_pkg. Cabal warns about such directories (#12620), but builds that need
-- no module from them still work.
main = cabalTest $ recordMode DoNotRecord $ do
  let builddir = "--builddir=dist" ++ [searchPathSeparator] ++ "sep"
      warning = "which GHC takes as a separator between source directories"
  withDirectory "paths" $ do
    r <- fails $ cabal' "v2-build" [builddir]
    assertOutputContains warning r
  withDirectory "nopaths" $ do
    r <- cabal' "v2-build" [builddir]
    assertOutputContains warning r
