import Test.Cabal.Prelude

-- A package file that mhs cannot read, in a package database that the
-- project uses, is ignored with a warning that names it.
main = cabalTest $ do
    skipUnlessMhs
    recordMode DoNotRecord $ do
        out <- cabal' "v2-run" ["mhs-unreadable"]
        assertOutputContains "Ignoring the MicroHs package file" out
        assertOutputContains "broken-1.0.pkg" out
        assertOutputContains "built beside a broken package file" out
