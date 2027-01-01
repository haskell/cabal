{-# LANGUAGE OverloadedStrings #-}

module UnitTests.Distribution.Client.MakeDepend
  ( tests
  ) where

import qualified Data.Text as Text

import Test.Tasty
import Test.Tasty.HUnit

import Distribution.Client.Utils.MakeDepend

tests :: [TestTree]
tests =
  [ testCase "lists sources, boot files and interfaces" $
      parseMakeDepend
        ( Text.unlines
            [ "# DO NOT DELETE: Beginning of Haskell dependencies"
            , "setup/B.o-boot : B.hs-boot"
            , "setup/A.o : A.lhs"
            , "setup/A.o : setup/B.hi-boot"
            , "# DO NOT DELETE: End of Haskell dependencies"
            ]
        )
        @?= ["B.hs-boot", "A.lhs", "setup/B.hi-boot"]
  , testCase "unescapes spaces" $
      parseMakeDepend "my\\ dist/A.o : C:/my\\ dir/a\\ :\\ b/A.hs\n"
        @?= ["C:/my dir/a : b/A.hs"]
  ]
