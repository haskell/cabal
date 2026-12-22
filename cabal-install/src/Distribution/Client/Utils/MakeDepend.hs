{-# LANGUAGE OverloadedStrings #-}

module Distribution.Client.Utils.MakeDepend
  ( parseMakeDepend
  ) where

import Distribution.Client.Compat.Prelude
import Prelude ()

import Data.Text (Text)
import qualified Data.Text as Text

-- | The prerequisites in a makefile written by @ghc -M@, in the order of its
-- rules, which look like @Main.o : Main.hs@.
parseMakeDepend :: Text -> [FilePath]
parseMakeDepend makefile =
  [ Text.unpack (Text.replace "\\ " " " prerequisite)
  | rule <- Text.lines makefile
  , Just prerequisite <- [Text.stripPrefix " : " (snd (Text.breakOn " : " rule))]
  ]
