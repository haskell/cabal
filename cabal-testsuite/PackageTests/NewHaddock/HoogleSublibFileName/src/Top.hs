-- | The main library.
module Top (top) where

import Internal (internal)

-- | Uses the sublibrary.
top :: Int
top = internal + 1
