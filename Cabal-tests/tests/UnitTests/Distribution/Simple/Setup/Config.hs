{-# LANGUAGE OverloadedStrings #-}

module UnitTests.Distribution.Simple.Setup.Config
  ( tests
  ) where

import Data.Map qualified as Map
import Data.Set qualified as Set
import Distribution.Backpack (OpenModule (..), OpenUnitId (..), mkDefUnitId)
import Distribution.Backpack.ModuleShape (ModuleShape (..), emptyModuleShape)
import Distribution.Compiler (CompilerFlavor (..))
import Distribution.Simple.Command (CommandParse (..), commandParseArgs, commandShowOptions)
import Distribution.Simple.Compiler (DebugInfoLevel (..))
import Distribution.Simple.Flag qualified as Flag
import Distribution.Simple.Program.Db (emptyProgramDb)
import Distribution.Simple.Setup
  ( ConfigFlags (..)
  , configureCommand
  , emptyConfigFlags
  )
import Distribution.Types.GivenComponent (PromisedComponent (..))

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "Distribution.Simple.Setup.Config"
    [ testGroup
        "--ghc / -g compiler selection"
        [ testCase "--ghc selects GHC" $
            configHcFlavor (parse ["--ghc"]) @?= Flag.Flag GHC
        , testCase "-g no longer selects GHC" $
            configHcFlavor (parse ["-g"]) @?= Flag.NoFlag
        , testCase "--ghc -g selects GHC and does not conflict" $
            configHcFlavor (parse ["--ghc", "-g"]) @?= Flag.Flag GHC
        ]
    , testGroup
        "--enable-debug-info / -g debug info"
        [ testCase "-g sets NormalDebugInfo" $
            configDebugInfo (parse ["-g"]) @?= Flag.Flag NormalDebugInfo
        , testCase "--enable-debug-info sets NormalDebugInfo" $
            configDebugInfo (parse ["--enable-debug-info"]) @?= Flag.Flag NormalDebugInfo
        , testCase "-g1 sets MinimalDebugInfo" $
            configDebugInfo (parse ["-g1"]) @?= Flag.Flag MinimalDebugInfo
        , testCase "-g3 sets MaximalDebugInfo" $
            configDebugInfo (parse ["-g3"]) @?= Flag.Flag MaximalDebugInfo
        , testCase "--enable-debug-info=2 sets NormalDebugInfo" $
            configDebugInfo (parse ["--enable-debug-info=2"]) @?= Flag.Flag NormalDebugInfo
        , testCase "--disable-debug-info sets NoDebugInfo" $
            configDebugInfo (parse ["--disable-debug-info"]) @?= Flag.Flag NoDebugInfo
        ]
    , testGroup
        "--promised-dependency"
        [ testCase "without modules" $
            promisedShape "foo-0.1=foo-0.1-inplace" @?= emptyModuleShape
        , testCase "with modules" $
            promisedShape "foo-0.1=foo-0.1-inplace (Foo, Bar from bar-0.2:Bar.Internal) requires (Sig)"
              @?= ModuleShape
                { modShapeProvides =
                    Map.fromList
                      [ ("Foo", moduleFrom "foo-0.1-inplace" "Foo")
                      , ("Bar", moduleFrom "bar-0.2" "Bar.Internal")
                      ]
                , modShapeRequires = Set.fromList ["Sig"]
                }
        , testCase "prints what it parses" $
            let arg = "--promised-dependency=foo-0.1:sub=foo-0.1-inplace-sub (Bar from bar-0.2:Bar, Foo) requires (Sig)"
             in commandShowOptions (configureCommand emptyProgramDb) (parse [arg]) @?= [arg]
        ]
    ]
  where
    promisedShape arg =
      case configPromisedDependencies (parse ["--promised-dependency=" ++ arg]) of
        [pc] -> promisedComponentShape pc
        pcs -> error $ "unexpected promised dependencies: " ++ show pcs
    moduleFrom cid = OpenModule (DefiniteUnitId (mkDefUnitId cid Map.empty))

-- | Parse the given @configure@ command line arguments starting from
-- 'emptyConfigFlags', so that only the options actually given are set.
-- Parsing failures are reported as test failures.
parse :: [String] -> ConfigFlags
parse args =
  case commandParseArgs (configureCommand emptyProgramDb) False args of
    CommandReadyToGo (f, _) -> f emptyConfigFlags
    CommandErrors errs ->
      error $ "unexpected parse errors: " ++ show errs
    CommandHelp _ ->
      error "unexpected help"
    CommandList _ ->
      error "unexpected list"
