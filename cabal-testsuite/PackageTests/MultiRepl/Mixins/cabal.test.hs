import Test.Cabal.Prelude

-- See https://github.com/haskell/cabal/issues/11317
main = do
  -- The mixins name modules of libraries that are only loaded in the repl.
  multiReplTest "mixins" $ do
    res <- cabalWithStdin "v2-repl" ["package-b", "package-a"] "PackageB.b"
    assertOutputContains "3735928574" res
  -- package-c has a custom Setup.hs, so it gets the modules of package-d on the
  -- command line. package-d reexports a renamed module of base.
  -- package-f gets PackageA from package-a, which is not in the session, and also
  -- from package-d. This is the same module, so it is not ambiguous.
  multiReplTest "reexports" $ do
    skipUnlessAnyCabalVersion ">= 3.19"
    res <- cabalWithStdin "v2-repl" ["--project-file=cabal.reexports.project", "package-c", "package-d", "package-f"] "PackageC.c"
    assertOutputContains "[1,3735928559]" res
  multiReplTest "missing" $ do
    res <- fails $ cabalWithStdin "v2-repl" ["--project-file=cabal.missing.project", "all"] ""
    assertOutputContains "does not expose the module 'NoSuchModule'" res
  -- This needs https://gitlab.haskell.org/ghc/ghc/-/issues/20888
  multiReplTest "renaming" $ do
    res <- fails $ cabalWithStdin "v2-repl" ["package-e", "package-a"] ""
    assertOutputContains "a mixin renames the module 'PackageA' to 'Renamed'" res
  where
    multiReplTest name test = cabalTest' name . recordMode DoNotRecord $ do
      skipIfCIAndWindows 11933
      skipUnlessGhcVersion ">= 9.4"
      test
