{-# LANGUAGE OverloadedStrings #-}

import Data.String (fromString)
import Distribution.Pretty (prettyShow)
import Distribution.Simple.Compiler (PackageDBX (GlobalPackageDB), compilerVersion)
import Distribution.Simple.Program.GHC
import Distribution.Simple.Utils (defaultTempFileOptions)
import System.Directory (createDirectory, doesFileExist)
import System.IO (latin1)
import Test.Cabal.Prelude

-- #12769: simulate a Windows code page that cannot encode the project path,
-- even when the test runner's locale is UTF-8.
main = cabalTest $ recordMode DoNotRecord $ do
    skipUnlessGhcVersion ">= 9.4"
    env <- getTestEnv
    configured <- requireProgramM ghcProgram
    -- The Windows ghc.exe wrapper can replace Unicode arguments with
    -- question marks (#12764). Prefer the sibling compiler for this test.
    ghc <- if isWindows && takeFileName (programPath configured) == "ghc.exe"
        then do
            let version = prettyShow (compilerVersion (testCompiler env))
                exe = replaceFileName (programPath configured) ("ghc-" ++ version ++ ".exe")
            exists <- liftIO $ doesFileExist exe
            pure $ if exists then configured { programLocation = FoundOnSystem exe } else configured
        else pure configured
    let dir = testWorkDir env </> "proj-文档"
        src = dir </> "Lib.hs"
        opts = mempty
            { ghcOptPackageDBs = [GlobalPackageDB]
            , ghcOptExtra = ["-fno-code", "-package", "base", fromString src]
            }
    liftIO $ do
        createDirectory dir
        writeFile src "module Lib where\n"
        runGHCWithResponseFile "ghc.rsp" (Just latin1) defaultTempFileOptions
            (testVerbosity env) ghc (testCompiler env) (testPlatform env) Nothing opts
