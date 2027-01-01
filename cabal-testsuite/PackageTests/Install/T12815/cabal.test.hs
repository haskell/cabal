import Test.Cabal.Prelude

-- Issue #12815: 'install' does not install test suites or benchmarks and
-- should say so.
main = cabalTest $ do
  forM_ ["test:t", "bench:b", "fx:tests", "all:benchmarks"] $ \target ->
    fails $ cabal "v2-install" [target]
  fails $ cabal "v2-install" ["--project-file=plain.project", "test:t"]
  fails $ cabal "v2-install" ["--enable-tests", "exe:e"]
  fails $ cabal "v2-install" ["--enable-benchmarks", "exe:e"]
  -- Other commands keep the general guidance.
  fails $ cabal "v2-build" ["--disable-tests", "test:t"]
