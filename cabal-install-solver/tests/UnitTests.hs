module Main (main) where


import Test.Tasty

import qualified UnitTests.Distribution.Solver.Modular.MessageUtils
import qualified UnitTests.Distribution.Solver.Types.ComponentPlan

main :: IO ()
main = defaultMain $ testGroup "Unit Tests"
    [ testGroup "UnitTests.Distribution.Solver.Modular.MessageUtils"
          UnitTests.Distribution.Solver.Modular.MessageUtils.tests
    , testGroup "UnitTests.Distribution.Solver.Types.ComponentPlan"
          UnitTests.Distribution.Solver.Types.ComponentPlan.tests
    ]
