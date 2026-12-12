import Test.Cabal.Prelude

-- A code generator can be an executable of the same package as the test suite
-- that uses it (#8421).
main = cabalTest $ recordMode DoNotRecord $ do
  cabal "v2-test" []
