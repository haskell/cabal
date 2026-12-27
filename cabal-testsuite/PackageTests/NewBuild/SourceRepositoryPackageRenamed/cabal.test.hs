import Distribution.System (OS (Windows), buildOS)
import System.FilePath ((</>))
import qualified System.FilePath.Posix as Posix
import qualified System.FilePath.Windows as Windows
import Test.Cabal.Prelude

-- | A project that takes a fork of a package from a git repository, where the
-- fork has a name of its own, dep-fork, and gives it the name of the
-- original, dep, as it is checked out, with a @post-checkout-command@. This
-- is how a project builds with the forks that MicroHs has of the packages it
-- cannot compile, such as random-mhs for random: see the user guide on
-- @source-repository-package@.
--
-- The package from the repository has to take the place of the package of
-- that name in the package index, here a newer dep-3.0, for the packages
-- that depend on it.
main :: IO ()
main = cabalTest $ recordMode DoNotRecord $ withRepo "repo" $ do
  env <- getTestEnv

  commit <- withDirectory "upstream" $ do
    git "init" []
    git "config" ["user.email", "testsuite@example.invalid"]
    git "config" ["user.name", "Cabal Testsuite"]
    -- The commit is throwaway, and a developer's global config may well turn
    -- signing on, which would need a key that is not available here.
    git "config" ["commit.gpgsign", "false"]
    git "add" ["."]
    git "commit" ["-m", "Add dep-fork"]
    headCommit

  writeSourceFile "cabal.project" $
    unlines
      [ "packages: app"
      , ""
      , "source-repository-package"
      , "  type: git"
      , "  location: " ++ fileUri (testCurrentDir env </> "upstream")
      , "  tag: " ++ commit
      , "  post-checkout-command: sh -c \"sed 's/^name:.*/name: dep/' dep-fork.cabal > dep.cabal && rm dep-fork.cabal\""
      ]

  -- Planning is enough: the checkout and its command happen while the
  -- project is read, and the plan names the version of dep it chose.
  result <- cabal' "v2-build" ["all", "--dry-run"]
  assertOutputContains "dep-2.0" result
  assertOutputDoesNotContain "dep-3.0" result
  where
    headCommit = do
      result <- git' "rev-parse" ["HEAD"]
      case lines (resultOutput result) of
        (commit : _) -> pure commit
        [] -> error "git rev-parse HEAD produced no output"

    fileUri path = "file://" ++ root ++ map toPosixSeparator path
      where
        root = case buildOS of
          Windows -> "/"
          _ -> ""

    toPosixSeparator c
      | c == Windows.pathSeparator = Posix.pathSeparator
      | otherwise = c
