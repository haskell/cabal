import Control.Monad (forM)
import System.Directory (getModificationTime)
import Test.Cabal.Prelude

-- #11981: a second REPL session should reuse unchanged home-module bytecode.
main = do
    cabalTest' "single" $ do
        checkReuse ["--disable-multi-repl", "pkg-a"] "Foo.foo" ["Foo"]
    cabalTest' "multi" $ do
        skipIfCIAndWindows 11933
        checkReuse ["--enable-multi-repl", "pkg-a", "pkg-b"] "Bar.foo" ["Foo", "Bar"]

checkReuse :: [String] -> String -> [String] -> TestM ()
checkReuse args expr modules = recordMode DoNotRecord $ do
    skipUnlessGhcVersion ">= 9.15"
    let runRepl = do
            res <- cabalWithStdin "v2-repl" ("--enable-library-bytecode" : args)
                       ("putStrLn (show " ++ expr ++ " ++ \" is the answer\")")
            assertOutputContains "42 is the answer" res
        timestamps = forM modules $ \name -> do
            files <- assertGlobMatchesTestDir testDistDir ("**/" ++ name ++ ".gbc")
            liftIO $ mapM getModificationTime files
    runRepl
    before <- timestamps
    delay
    runRepl
    after <- timestamps
    assertEqual "REPL rewrote unchanged bytecode" before after
