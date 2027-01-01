module PackageB where

import Internal
import PackageA

b :: Integer
b = a + internal
