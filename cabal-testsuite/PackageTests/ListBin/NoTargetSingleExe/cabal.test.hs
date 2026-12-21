import System.FilePath ( joinPath )

import Test.Cabal.Prelude

-- https://github.com/haskell/cabal/issues/9714
-- With no target, list-bin uses the only executable of the package in the
-- current directory, like 'cabal run'.
main = cabalTest $ do
    res <- cabal' "list-bin" []
    assertOutputContains (joinPath ["pkg-1.0", "x", "foo", "build", "foo", "foo"]) res
