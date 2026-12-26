import Test.Cabal.Prelude

-- #9252: when a package is listed both as a local directory and from a
-- non-local source, @--enable-tests@ used to crash with
-- "componentAvailableTargetStatus: impossible", because the solver took the
-- stanza settings of the non-local copy (tests off) while the elaborated
-- plan used the ones of the local copy (tests on).
main = cabalTest $ recordMode DoNotRecord $ do
  res <- cabal' "v2-build" ["all", "--enable-tests", "--dry-run"]
  assertOutputDoesNotContain "componentAvailableTargetStatus" res
  assertOutputContains "pkg-0.1.0.0 (test:spec)" res
