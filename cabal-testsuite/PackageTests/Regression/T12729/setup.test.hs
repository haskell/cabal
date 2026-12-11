import Test.Cabal.Prelude

import Data.List (isInfixOf)

-- When configuring, Cabal links a small C program against the includes and
-- extra-libraries of the package to report the ones that are missing. With
-- neither of them there is nothing to report, so the C compiler should not be
-- run at all (#12729).
main = setupTest . recordMode DoNotRecord $ do
  -- At -v3 the C compiler runs of the check are logged.
  r <- withDirectory "nodeps" $ setup' "configure" ["-v3"]
  assertBool "the C compiler should not be run" (not (runsCCheck r))

  -- A missing library is still found and reported.
  r <- fails . withDirectory "missing" $ setup' "configure" ["-v3"]
  assertBool "the C compiler should be run" (runsCCheck r)
  assertOutputContains "Missing (or bad) C library: doesnotexist" r
  where
    -- The test program is compiled with "<tmp>.c -o <tmp>", quoted on Windows
    -- and not quoted elsewhere. With older GHCs, configure also has GHC compile
    -- a C file to check the toolchain; those runs have -package-env and are
    -- not part of this check.
    runsCCheck r = any isCCheck (lines (resultOutput r))
    isCCheck l =
      any (`isInfixOf` l) [".c\" \"-o\" ", ".c -o "]
        && not ("-package-env" `isInfixOf` l)
