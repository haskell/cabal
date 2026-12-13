import Test.Cabal.Prelude

-- #9688: hie-bios uses a source file path to select its enclosing component.
main = cabalTest $ recordMode DoNotRecord $ do
    res <- cabalWithStdin "v2-repl" ["src/Demo.hs"] "putStrLn Demo.message"
    assertOutputContains "Loaded the Demo library" res
