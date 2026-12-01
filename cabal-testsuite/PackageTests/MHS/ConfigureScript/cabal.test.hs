import Test.Cabal.Prelude

-- The configure script of a package gets the path of mhs, if it is installed.
main = do
    skipIfWindows "relies on a POSIX shell script"
    cabalTest $ do
        skipUnless "no mhs" =<< isAvailableProgram mhsProgram
        recordMode DoNotRecord $ cabal "v2-build" ["all"]
