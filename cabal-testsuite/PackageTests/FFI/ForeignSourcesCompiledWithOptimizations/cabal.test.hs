import Test.Cabal.Prelude

main = do
  skipIfWindows "requires a POSIX shell script as the C compiler wrapper"
  cabalTest $ do
    cabal "v2-build"
      [ "foreign-sources-optimizations"
      ]
    withPlan $ runPlanExe "foreign-sources-optimizations" "foo" []
