import Test.Cabal.Plan
import Test.Cabal.Prelude

import System.FilePath (normalise, takeFileName)

-- plan.json lists the package dbs that the project's dependencies come from.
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
    assertEqual "the types of the dbs" ["global", "specific", "specific"] (map packageDbType dbs)
    assertBool "the global db has a path" (packageDbPath (head dbs) /= Nothing)
    assertEqual "the db that the project adds" (Just extraDb) (packageDbPath (dbs !! 1))
    -- The store's db comes last.
    assertEqual "the store's db" (Just "package.db") (takeFileName <$> packageDbPath (dbs !! 2))
