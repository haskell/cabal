import Test.Cabal.Prelude

-- The same package as cabal.test.hs, configured as a whole with ./Setup. Then
-- the code generator is built in the same build directory as the test suite,
-- and 'addInternalBuildTools' adds it (#8421).
main = setupTest $ recordMode DoNotRecord $ do
  setup_build ["--enable-tests"]
  setup "test" []
