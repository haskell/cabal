import Test.Cabal.Prelude

-- https://github.com/haskell/cabal/issues/9714
-- With no target and no executables, list-bin and run name the package in
-- the current directory instead of "the target ''".
main = cabalTest $ do
    res <- fails $ cabal' "list-bin" []
    assertOutputContains "Cannot list-bin the package pkg-1.0 in the current directory" res
    res' <- fails $ cabal' "v2-run" []
    assertOutputContains "Cannot run the package pkg-1.0 in the current directory" res'
