import Test.Cabal.Prelude

-- A package with only a test suite has nothing to build by default. The error
-- says how to build the test suite (#4088).
main = cabalTest $ recordMode DoNotRecord $ do
  res <- fails $ cabal' "v2-build" ["pkg"]
  assertOutputContains "the test suite 'pkg-test' will not be built" res
  assertOutputContains
    "naming them as targets, for example 'pkg:test:pkg-test', or enable them with '--enable-tests'"
    res
  -- Both suggestions work.
  cabal "v2-build" ["pkg:test:pkg-test"]
  cabal "v2-build" ["--enable-tests", "pkg"]
