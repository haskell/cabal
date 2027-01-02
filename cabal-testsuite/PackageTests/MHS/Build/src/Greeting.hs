module Greeting (greeting) where

import Greeting.Internal (compilerName)
import Punctuation (exclaim)

greeting :: String
greeting = exclaim ("Hello from " ++ compilerName)
