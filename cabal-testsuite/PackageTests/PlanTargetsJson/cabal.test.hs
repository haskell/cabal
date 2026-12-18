import Test.Cabal.Plan
import Test.Cabal.Prelude

import Data.List (isPrefixOf, sort)

-- plan-targets.json says which units of plan.json the most recent command
-- needs: its targets, and every unit that they need.
main = cabalTest . recordMode DoNotRecord $ do
  cabal "build" ["--dry-run", "lib:p"]
  (targets, units) <- planTargets
  assertEqual "the targets of lib:p" ["p-1.0-inplace"] targets
  assertEqual "the units of p that lib:p needs" ["p-1.0-inplace"] (unitsOfP units)
  assertBool "base is one of the units" (any ("base-" `isPrefixOf`) units)

  cabal "build" ["--dry-run", "all"]
  (_, units) <- planTargets
  assertEqual "the units of p that all needs" ["p-1.0-inplace", "p-1.0-inplace-p-exe"] (unitsOfP units)

  cabal "build" ["--dry-run", "--enable-tests", "all"]
  (_, units) <- planTargets
  assertEqual
    "the units of p that all needs, with tests"
    ["p-1.0-inplace", "p-1.0-inplace-p-exe", "p-1.0-inplace-p-test"]
    (unitsOfP units)
  where
    unitsOfP = sort . filter ("p-1.0-" `isPrefixOf`)

planTargets :: TestM ([String], [String])
planTargets = do
  env <- getTestEnv
  let file = testDistDir env </> "cache" </> "plan-targets.json"
  shouldExist file
  res <- liftIO (readPlanTargets file)
  case res of
    Left err -> assertFailure ("can't read plan-targets.json: " ++ err) >> return ([], [])
    Right t -> return (planTargetsTargets t, planTargetsUnits t)
