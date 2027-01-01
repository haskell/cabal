import System.FilePath ( joinPath )

import Test.Cabal.Prelude

-- https://github.com/haskell/cabal/issues/9714
-- With no target, list-bin prefers the single executable over the test suite,
-- like 'cabal run'.
main = cabalTest $ do
    res <- cabal' "list-bin" ["--enable-tests"]
    assertOutputContains (joinPath ["pkg-1.0", "x", "foo", "build", "foo", "foo"]) res
