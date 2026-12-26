import Test.Cabal.Prelude

main = cabalTest $ do
    -- the hint suggests executables first, then test suites, then benchmarks
    fails (cabal' "v2-run" []) >>= assertOutputContains "Try one of those"
    fails (cabal' "v2-run" ["MixedExeLikes"]) >>= assertOutputContains "Try one of those"
