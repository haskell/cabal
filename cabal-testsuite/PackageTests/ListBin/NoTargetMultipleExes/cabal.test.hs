import Test.Cabal.Prelude

-- https://github.com/haskell/cabal/issues/9714
-- With no target and several executables, list-bin fails like 'cabal run',
-- and an explicit target still works.
main = cabalTest $ do
    res <- fails $ cabal' "list-bin" []
    assertOutputContains "for finding a single binary at once" res
    -- a target with a component kind filter is still a given target
    res' <- fails $ cabal' "list-bin" ["exes"]
    assertOutputContains "the target 'exes'" res'
    cabal' "list-bin" ["exe:bar"] >>= assertOutputContains "bar"
