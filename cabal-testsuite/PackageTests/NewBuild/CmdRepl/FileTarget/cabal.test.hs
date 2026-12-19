import Test.Cabal.Prelude

-- #9688: hie-bios selects a component by passing a source file to repl.
main = cabalTest $ recordMode DoNotRecord $ do
  let checkExecutable path = do
        res <- cabalWithStdin "v2-repl" [path] ":main"
        assertOutputContains "(exe:demo)" res
        assertOutputContains "Loaded the demo app" res

  lib <- cabalWithStdin "v2-repl" ["src/Demo.hs"] "putStrLn Demo.message"
  assertOutputContains "Loaded the Demo library" lib

  checkExecutable "app/Main.hs"
  -- On Windows hie-bios uses relative paths to avoid drive letters.
  unless isWindows $ do
    dir <- testCurrentDir <$> getTestEnv
    checkExecutable (dir </> "app" </> "Main.hs")
