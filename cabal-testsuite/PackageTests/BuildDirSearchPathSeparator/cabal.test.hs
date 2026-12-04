import System.FilePath (searchPathSeparator)
import Test.Cabal.Prelude

-- GHC splits its source directories on the search path separator, so it
-- cannot find the modules in a build directory whose path contains one, such as
-- Paths_pkg. Cabal reports that instead of leaving GHC to fail (#12620).
main = cabalTest $ recordMode DoNotRecord $ do
  r <- fails $ cabal' "v2-build" ["--builddir=dist" ++ [searchPathSeparator] ++ "sep"]
  assertOutputContains "Cabal-9357" r
