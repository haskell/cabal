import Test.Cabal.Plan
import Test.Cabal.Prelude

import Data.Maybe (isJust)
import System.FilePath (normalise, takeFileName)

-- plan.json lists the package dbs that the project's dependencies come from.
-- The test runner may add dbs of its own, so the test doesn't expect an exact
-- list.
main = cabalTest . recordMode DoNotRecord $ do
  env <- getTestEnv
  -- The project file gives this db as a relative path, but plan.json has its
  -- absolute path.
  let extraDb = normalise (testCurrentDir env </> "extra-db")
  void $ ghcPkg_raw' ["init", extraDb]
  cabal "v2-build" ["--dry-run", "all"]
  withPlan $ do
    Just plan <- testPlan <$> getTestEnv
    let dbs = planPackageDbs plan
    assertEqual "the type of the first db" "global" (packageDbType (head dbs))
    assertBool "the global db has a path" (isJust (packageDbPath (head dbs)))
    assertBool "the other dbs are specific" (all ((== "specific") . packageDbType) (tail dbs))
    assertBool "the db that the project adds is listed" (Just extraDb `elem` map packageDbPath dbs)
    -- The store's db comes last.
    assertEqual "the last db" (Just "package.db") (takeFileName <$> packageDbPath (last dbs))
