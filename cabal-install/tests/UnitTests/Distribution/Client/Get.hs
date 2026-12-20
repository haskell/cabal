module UnitTests.Distribution.Client.Get (tests) where

import Distribution.Client.Get

import Distribution.Client.Types.SourceRepo (SourceRepositoryPackage (..))
import Distribution.Simple.Utils (rawSystemExit)
import Distribution.Types.PackageId
import Distribution.Types.PackageName
import Distribution.Types.SourceRepo (KnownRepoType (..), RepoKind (..), RepoType (..), SourceRepo (..), emptySourceRepo)
import Distribution.Verbosity as Verbosity
import Distribution.Version

import Control.Exception
import Control.Monad
import qualified Data.Text as T
import Data.Typeable
import System.Directory
import System.Exit
import System.FilePath
import System.IO.Error

import Test.Tasty
import Test.Tasty.HUnit
import Test.Utils.TempTestDir (withTestDir)

tests :: [TestTree]
tests =
  [ testGroup
      "forkPackages"
      [ testCase "no repos" testNoRepos
      , testCase "no repos of requested kind" testNoReposOfKind
      , testCase "no repo type specified" testNoRepoType
      , testCase "unsupported repo type" testUnsupportedRepoType
      , testCase "no repo location specified" testNoRepoLocation
      , testCase "correct repo kind selection" testSelectRepoKind
      , testCase "repo destination exists" testRepoDestinationExists
      , testCase "git fetch failure" testGitFetchFailed
      , testCase "git clone" testGitClone
      ]
  ]

verbosity :: Verbosity
verbosity = Verbosity.mkVerbosity Verbosity.defaultVerbosityHandles Verbosity.silent -- for debugging try verbose

pkgidfoo :: PackageId
pkgidfoo = PackageIdentifier (mkPackageName "foo") (mkVersion [1, 0])

-- ------------------------------------------------------------

-- * Unit tests

-- ------------------------------------------------------------

testNoRepos :: Assertion
testNoRepos = do
  e <-
    assertException $
      clonePackagesFromSourceRepo verbosity "." Nothing [] pkgrepos
  e @?= ClonePackageNoSourceRepos pkgidfoo
  where
    pkgrepos = [(pkgidfoo, [])]

testNoReposOfKind :: Assertion
testNoReposOfKind = do
  e <-
    assertException $
      clonePackagesFromSourceRepo verbosity "." repokind [] pkgrepos
  e @?= ClonePackageNoSourceReposOfKind pkgidfoo repokind
  where
    pkgrepos = [(pkgidfoo, [repo])]
    repo = emptySourceRepo RepoHead
    repokind = Just RepoThis

testNoRepoType :: Assertion
testNoRepoType = do
  e <-
    assertException $
      clonePackagesFromSourceRepo verbosity "." Nothing [] pkgrepos
  e @?= ClonePackageNoRepoType pkgidfoo repo
  where
    pkgrepos = [(pkgidfoo, [repo])]
    repo = emptySourceRepo RepoHead

testUnsupportedRepoType :: Assertion
testUnsupportedRepoType = do
  e <-
    assertException $
      clonePackagesFromSourceRepo verbosity "." Nothing [] pkgrepos
  e @?= ClonePackageUnsupportedRepoType pkgidfoo repo' repotype
  where
    pkgrepos = [(pkgidfoo, [repo])]
    repo =
      (emptySourceRepo RepoHead)
        { repoType = Just repotype
        , repoLocation = Just (T.pack "loc")
        }
    repo' =
      SourceRepositoryPackage
        { srpType = repotype
        , srpLocation = T.pack "loc"
        , srpTag = Nothing
        , srpBranch = Nothing
        , srpSubdir = Proxy
        , srpCommand = []
        }
    repotype = OtherRepoType "baz"

testNoRepoLocation :: Assertion
testNoRepoLocation = do
  e <-
    assertException $
      clonePackagesFromSourceRepo verbosity "." Nothing [] pkgrepos
  e @?= ClonePackageNoRepoLocation pkgidfoo repo
  where
    pkgrepos = [(pkgidfoo, [repo])]
    repo =
      (emptySourceRepo RepoHead)
        { repoType = Just repotype
        }
    repotype = KnownRepoType Darcs

testSelectRepoKind :: Assertion
testSelectRepoKind =
  sequence_
    [ do
      e <- test requestedRepoType pkgrepos
      e @?= ClonePackageNoRepoType pkgidfoo expectedRepo

      e' <- test requestedRepoType (reverse pkgrepos)
      e' @?= ClonePackageNoRepoType pkgidfoo expectedRepo
    | let test rt rs =
            assertException $
              clonePackagesFromSourceRepo verbosity "." rt [] rs
    , (requestedRepoType, expectedRepo) <- cases
    ]
  where
    pkgrepos = [(pkgidfoo, [repo1, repo2, repo3])]
    repo1 = emptySourceRepo RepoThis
    repo2 = emptySourceRepo RepoHead
    repo3 = emptySourceRepo (RepoKindUnknown "bar")
    cases =
      [ (Nothing, repo1)
      , (Just RepoThis, repo1)
      , (Just RepoHead, repo2)
      , (Just (RepoKindUnknown "bar"), repo3)
      ]

testRepoDestinationExists :: Assertion
testRepoDestinationExists =
  withTestDir verbosity "repos" $ \tmpdir -> do
    let pkgdir = tmpdir </> "foo"
    createDirectory pkgdir
    e1 <-
      assertException $
        clonePackagesFromSourceRepo verbosity tmpdir Nothing [] pkgrepos
    e1 @?= ClonePackageDestinationExists pkgidfoo pkgdir True {- isdir -}
    removeDirectory pkgdir

    writeFile pkgdir ""
    e2 <-
      assertException $
        clonePackagesFromSourceRepo verbosity tmpdir Nothing [] pkgrepos
    e2 @?= ClonePackageDestinationExists pkgidfoo pkgdir False {- isfile -}
  where
    pkgrepos = [(pkgidfoo, [repo])]
    repo =
      (emptySourceRepo RepoHead)
        { repoType = Just (KnownRepoType Darcs)
        , repoLocation = Just mempty
        }

testGitFetchFailed :: Assertion
testGitFetchFailed =
  withTestDir verbosity "repos" $ \tmpdir -> do
    let srcdir = T.pack $ tmpdir </> "src"
        repo =
          (emptySourceRepo RepoHead)
            { repoType = Just (KnownRepoType Git)
            , repoLocation = Just srcdir
            }
        repo' =
          SourceRepositoryPackage
            { srpType = KnownRepoType Git
            , srpLocation = srcdir
            , srpTag = Nothing
            , srpBranch = Nothing
            , srpSubdir = Proxy
            , srpCommand = []
            }
        pkgrepos = [(pkgidfoo, [repo])]
    e1 <-
      assertException $
        clonePackagesFromSourceRepo verbosity tmpdir Nothing [] pkgrepos
    e1 @?= ClonePackageFailedWithExitCode pkgidfoo repo' "git" (ExitFailure 128)

-- | Make a git repository in the given directory. The test clones it, so that
-- it needs no network. A GitHub repository made the test fail when GitHub
-- refused the connection of the CI runner.
--
-- The repository has two commits:
--
-- * The tag @0.5.0.0@ has the package @zlib@ in the top directory.
-- * The head has the package in the directory @zlib@.
createZlibRepo :: FilePath -> IO ()
createZlibRepo dir = do
  createDirectoryIfMissing True dir
  git ["-c", "init.defaultBranch=main", "init", "--quiet"]
  git ["config", "user.email", "test@example.invalid"]
  git ["config", "user.name", "Cabal unit tests"]
  -- A global git configuration can ask for signed commits and tags.
  -- The test has no key for this.
  git ["config", "commit.gpgsign", "false"]
  git ["config", "tag.gpgsign", "false"]

  writeFile (dir </> "zlib.cabal") (zlibCabal "0.5.0.0")
  git ["add", "--all"]
  git ["commit", "--quiet", "--message=Version 0.5.0.0"]
  git ["tag", "0.5.0.0"]

  git ["rm", "--quiet", "zlib.cabal"]
  createDirectoryIfMissing True (dir </> "zlib")
  writeFile (dir </> "zlib" </> "zlib.cabal") (zlibCabal "0.7.0.0")
  git ["add", "--all"]
  git ["commit", "--quiet", "--message=Move the package to a subdirectory"]
  where
    git args = rawSystemExit verbosity Nothing "git" (["-C", dir] ++ args)
    zlibCabal version = unlines ["name: zlib", "version: " ++ version]

testGitClone :: Assertion
testGitClone =
  withTestDir verbosity "repos" $ \tmpdir -> do
    let origin = tmpdir </> "origin"
    createZlibRepo origin

    let repo1 =
          (emptySourceRepo RepoHead)
            { repoType = Just (KnownRepoType Git)
            , repoLocation = Just (T.pack origin)
            }
    clonePackagesFromSourceRepo
      verbosity
      tmpdir
      Nothing
      []
      [(mkpkgid "zlib1", [repo1])]
    assertFileContains (tmpdir </> "zlib1/zlib/zlib.cabal") ["name:", "zlib"]

    let repo2 =
          (emptySourceRepo RepoHead)
            { repoType = Just (KnownRepoType Git)
            , repoLocation = Just (T.pack $ tmpdir </> "zlib1")
            }
    clonePackagesFromSourceRepo
      verbosity
      tmpdir
      Nothing
      []
      [(mkpkgid "zlib2", [repo2])]
    assertFileContains (tmpdir </> "zlib2/zlib/zlib.cabal") ["name:", "zlib"]

    let repo3 =
          (emptySourceRepo RepoHead)
            { repoType = Just (KnownRepoType Git)
            , repoLocation = Just (T.pack $ tmpdir </> "zlib1")
            , repoTag = Just (T.pack "0.5.0.0")
            }
    clonePackagesFromSourceRepo
      verbosity
      tmpdir
      Nothing
      []
      [(mkpkgid "zlib3", [repo3])]
    assertFileContains (tmpdir </> "zlib3/zlib.cabal") ["version:", "0.5.0.0"]
  where
    mkpkgid nm = PackageIdentifier (mkPackageName nm) (mkVersion [])

-- ------------------------------------------------------------

-- * HUnit utils

-- ------------------------------------------------------------

assertException :: forall e a. (Exception e, HasCallStack) => IO a -> IO e
assertException action = do
  r <- try action
  case r of
    Left e -> return e
    Right _ ->
      assertFailure $
        "expected exception of type "
          ++ show (typeRep (Proxy :: Proxy e))

-- | Expect that one line in a file matches exactly the given words (i.e. at
-- least insensitive to whitespace)
assertFileContains :: HasCallStack => FilePath -> [String] -> Assertion
assertFileContains file expected = do
  c <-
    readFile file `catch` \e ->
      if isDoesNotExistError e
        then assertFailure $ "expected a file to exist: " ++ file
        else throwIO e
  unless (expected `elem` map words (lines c)) $
    assertFailure $
      "expected the file "
        ++ file
        ++ " to contain "
        ++ show (take 100 expected)
