import Test.Cabal.Prelude

-- Only build and install act on --only-dependencies. Every other command with
-- the option in its help either rejects it or ignores it.
main = do
  -- Each of these commands rejects the option with its own error.
  cabalTest' "rejected" $ do
    fails $ cabal "v2-repl" ["only-deps", "--only-dependencies"]
    fails $ cabal "v2-run" ["app", "--only-dependencies"]
    fails $ cabal "v2-test" ["only-deps", "--only-dependencies"]
    fails $ cabal "v2-bench" ["only-deps", "--only-dependencies"]
    fails $ cabal "v2-haddock" ["only-deps", "--only-dependencies"]

  -- Each of these commands takes the option and ignores it.
  cabalTest' "ignored" $ do
    cabal "v2-target" ["all", "--only-dependencies"]
    cabal "v2-freeze" ["--only-dependencies"]
    cabal "v2-gen-bounds" ["all", "--only-dependencies"]
    cabal "v2-outdated" ["all", "--only-dependencies"]
    cabal "v2-update" ["--only-dependencies"]
    -- The output of these three has paths and versions that differ between
    -- machines, so check only that they succeed.
    recordMode DoNotRecord $ do
      cabal "v2-exec" ["--only-dependencies", "--", "ghc", "--numeric-version"]
      cabal "list-bin" ["app", "--only-dependencies"]
      cabal "path" ["--only-dependencies"]
    -- Last, as it writes a cabal.project.local.
    cabal "v2-configure" ["--only-dependencies"]
