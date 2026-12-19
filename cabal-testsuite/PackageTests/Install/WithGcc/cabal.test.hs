import Test.Cabal.Prelude

-- The location of a compiler program given on the command line applies to the
-- whole project, including the targets of `cabal install`.
main = cabalTest $ recordMode DoNotRecord $ do
  env <- getTestEnv
  gcc <- programPathM gccProgram
  cabal "install" ["--with-gcc=" ++ gcc, "--installdir=" ++ testPrefixDir env </> "bin", "p"]
