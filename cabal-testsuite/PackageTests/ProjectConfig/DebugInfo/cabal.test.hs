import Test.Cabal.Prelude

main = cabalTest . recordMode RecordMarked $ do
  let errMsg = "Can't parse debug info level"

  numeric <- cabal' "build" ["--project-file=cabal.numeric.project", "--dry-run"]
  assertOutputDoesNotContain errMsg numeric

  boolean <- cabal' "build" ["--project-file=cabal.boolean.project", "--dry-run"]
  assertOutputDoesNotContain errMsg boolean

  -- Stripping would remove the debug info.
  stripping <- cabal' "build" ["--project-file=cabal.stripping.project", "--dry-run"]
  assertOutputContains "Setting debug-info implies library-stripping: False" stripping
  assertOutputContains "Setting debug-info implies executable-stripping: False" stripping
