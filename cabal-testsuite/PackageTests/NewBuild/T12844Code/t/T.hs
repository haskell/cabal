{-# LANGUAGE TemplateHaskell #-}
module T where

import Language.Haskell.TH.Syntax (lift)
import P

t :: Int
t = $(lift p)
