import Test.Cabal.Prelude

-- | #8421: the code generator is in the same package.
main = cabalTest . recordMode DoNotRecord $ do
    cabal "v2-test" []
