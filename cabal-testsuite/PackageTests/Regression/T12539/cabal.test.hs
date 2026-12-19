import Test.Cabal.Prelude

-- #12539
main = cabalTest $ recordMode DoNotRecord $
  cabal "v1-install" ["./pkg"]
