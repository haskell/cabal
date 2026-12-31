import Test.Cabal.Prelude

-- The install command does not build the test suites or the benchmarks of
-- a package of the project, whatever the project says, and it cannot
-- install either. The project here has "tests: True" and "benchmarks: True"
-- and a test suite and a benchmark that cannot be solved for.
main = cabalTest . recordMode DoNotRecord $ do
  env <- getTestEnv

  -- The build command takes the project's settings, so solving fails.
  fails (cabal' "build" ["--dry-run", "all"])
    >>= assertOutputContains "no-such-package-for-"

  -- The install command ignores them. The executable is installed where
  -- 'runInstalledExe' looks for it.
  let installdir = ["--installdir", testPrefixDir env </> "bin", "--overwrite-policy=always"]
  cabal "install" (installdir ++ ["exe:p"])
  runInstalledExe' "p" [] >>= assertOutputContains "p"

  -- So do the targets for every package of the project.
  cabal "install" (installdir ++ ["all:exes"])
  cabal "install" (installdir ++ ["all"])

  -- It refuses to have them enabled.
  fails (cabal' "install" ["--enable-tests", "exe:p"])
    >>= assertOutputContains "--enable-tests was specified, but tests can't be enabled in a remote package"
  fails (cabal' "install" ["--enable-benchmarks", "exe:p"])
    >>= assertOutputContains "--enable-benchmarks was specified, but benchmarks can't be enabled in a remote package"

  -- A test suite or a benchmark cannot be installed.
  fails (cabal' "install" ["test:t"])
    >>= assertOutputContains "Cannot build the test suite 't'"
  fails (cabal' "install" ["bench:b"])
    >>= assertOutputContains "Cannot build the benchmark 'b'"
  fails (cabal' "install" ["all:tests"])
    >>= assertOutputContains "Cannot build all the test suites in the project"
  fails (cabal' "install" ["all:benches"])
    >>= assertOutputContains "Cannot build all the benchmarks in the project"
