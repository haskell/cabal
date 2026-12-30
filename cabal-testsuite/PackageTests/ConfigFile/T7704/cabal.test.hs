-- 2021-10-06, issue #7704
--
-- A global option given after the command (e.g. @cabal get --config-file=foo@)
-- is rejected by the command parser as an unrecognized option. The error
-- message should point out that global options have to be given before the
-- command.

import Test.Cabal.Prelude

main = cabalTest $ do
  res <- fails $ cabalG' [] "get" ["--config-file=foo"]
  assertOutputContains "unrecognized 'get' option `--config-file=foo'" res
  assertOutputContains "the option `--config-file=foo' is global" res
  assertOutputContains "must be specified before" res
  -- Several rejected options are reported as a single message, and the note
  -- is part of it.
  resMany <- fails $ cabalG' [] "get" ["--config-file=foo", "--bogus"]
  assertOutputContains "unrecognized 'get' options:" resMany
  assertOutputContains "  `--config-file=foo'" resMany
  assertOutputContains "  `--bogus'" resMany
  assertOutputContains "Note: the option `--config-file=foo' is global" resMany
  -- An option unknown to the global command too does not get the note.
  resBogus <- fails $ cabalG' [] "get" ["--bogus"]
  assertOutputContains "unrecognized 'get' option `--bogus'" resBogus
  assertOutputDoesNotContain "is global" resBogus
