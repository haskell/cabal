import Test.Cabal.Prelude

-- Check which executables 'cabal exec' brings into scope.
main = cabalTest $ recordMode DoNotRecord $ withRepo "repo" $ do
  cabal "build" ["all", "extra-tool"]

  -- 'main' and 'dep-tool' both have an executable named 'tool':
  -- use the one from the local package.
  cabal' "exec" ["tool"] >>= assertOutputContains "run from main"

  -- A build tool that a local package declares.
  cabal' "exec" ["declared-tool"] >>= assertOutputContains "run from declared-tool"

  -- An executable from 'extra-packages'.
  cabal' "exec" ["extra-tool"] >>= assertOutputContains "run from extra-tool"

  -- A build tool that is only used to build a dependency.
  fails (cabal' "exec" ["dep-only-tool"])
    >>= assertOutputContains "The program 'dep-only-tool' is required but it could not be found"
