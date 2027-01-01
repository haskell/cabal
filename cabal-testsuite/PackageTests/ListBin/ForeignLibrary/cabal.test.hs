import Test.Cabal.Prelude

-- list-bin shares its target selection with 'cabal run', but unlike run it
-- also accepts foreign libraries.
-- The library's file extension depends on the platform, so do not record
-- the output.
main = cabalTest . recordMode DoNotRecord $ do
    cabal' "list-bin" ["flib:myflib"] >>= assertOutputContains "libmyflib"
