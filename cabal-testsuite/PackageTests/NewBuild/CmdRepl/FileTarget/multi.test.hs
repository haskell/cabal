import Test.Cabal.Prelude

-- #9688: HLS can combine file targets with other files or component targets.
main = cabalTest $ recordMode DoNotRecord $ do
  skipIfCIAndWindows 11933
  skipUnlessGhcVersion ">= 9.4"

  let checkTargets target component = do
        res <- cabalWithStdin "v2-repl" ["--enable-multi-repl", "src/Demo.hs", target] ""
        assertOutputContains "(interactive) (lib)" res
        assertOutputContains ("(interactive) (" ++ component ++ ")") res
        assertOutputContains "Ok, two modules loaded." res

  checkTargets "app/Main.hs" "exe:demo"
  checkTargets "all:tests" "test:demo-test"
