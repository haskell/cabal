import Control.Monad (forM, forM_)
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
    let runRepl expected = do
            res <- cabalWithStdin "v2-repl" ("--enable-library-bytecode" : args)
                       ("putStrLn (show " ++ expr ++ " ++ \" is the answer\")")
            assertOutputContains (expected ++ " is the answer") res
        timestamps = forM modules $ \name -> do
            files <- assertGlobMatchesTestDir testDistDir ("**/" ++ name ++ ".gbc")
            liftIO $ mapM getModificationTime files
    runRepl "42"
    before <- timestamps
    delay
    runRepl "42"
    after <- timestamps
    assertEqual "REPL rewrote unchanged bytecode" before after

    -- Loading an edit in GHCi updates the interface, but the native
    -- objects are still stale and must be rebuilt by the next build.
    let build = cabal "v2-build" ["--enable-library-bytecode", "pkg-a"]
    build
    files <- assertGlobMatchesTestDir testDistDir "**/Foo.*"
    let objects = filter (\f -> takeExtension f `elem` [".o", ".dyn_o"]) files
        objectTimes = liftIO $ mapM getModificationTime objects
    assertBool "Expected native object files for Foo" (not (null objects))
    built <- objectTimes
    delay
    writeSourceFile ("pkg-a" </> "Foo.hs") "module Foo where\nfoo :: Int\nfoo = 99\n"
    runRepl "99"
    loaded <- objectTimes
    assertEqual "REPL rewrote native objects" built loaded
    build
    rebuilt <- objectTimes
    forM_ (zip3 objects loaded rebuilt) $ \(file, old, new) ->
        assertBool ("Expected cabal build to recompile " ++ file) (new > old)
    delay
    build
    unchanged <- objectTimes
    assertEqual "Unchanged build rewrote native objects" rebuilt unchanged
