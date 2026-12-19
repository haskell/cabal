import Test.Cabal.Plan
import Test.Cabal.Prelude

import qualified Data.Map as Map
import Distribution.Simple.Compiler (compilerVersion)
import System.FilePath (isAbsolute)

-- plan.json lists the programs that cabal has configured for the project.
main = cabalTest . recordMode DoNotRecord $ do
  cabal "v2-build" ["--dry-run", "all"]
  withPlan $ do
    env <- getTestEnv
    let Just plan = testPlan env
        ghcVersion = compilerVersion (testCompiler env)
    forM_ ["ghc", "ghc-pkg"] $ \name ->
      case Map.lookup name (planPrograms plan) of
        Nothing -> assertFailure ("plan.json has no " ++ name)
        Just prog -> do
          assertBool (name ++ " has an absolute path") (isAbsolute (planProgramPath prog))
          assertEqual ("the version of " ++ name) (Just ghcVersion) (planProgramVersion prog)
