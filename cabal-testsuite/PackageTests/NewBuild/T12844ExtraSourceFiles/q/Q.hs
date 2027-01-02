{-# LANGUAGE CPP #-}
module Q where

import P

#include "../p/fragment.hs"

q :: Int
q = p + FRAGMENT
