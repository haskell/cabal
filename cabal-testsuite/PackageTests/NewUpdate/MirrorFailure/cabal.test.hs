import Test.Cabal.Prelude

import System.Directory (copyFile, createDirectoryIfMissing)

-- A secure repository with a mirror, where neither the server nor the mirror
-- can be reached. The update fails with the error of the mirror, as that is
-- the last one tried. The error of the server is shown as a warning (#9516).
main = cabalTest . recordMode DoNotRecord $ do
  skipUnless "no hackage-repo-tool" =<< isAvailableProgram hackageRepoToolProgram

  env <- getTestEnv
  repoDir <- createSecureRepo "repo"

  -- Nothing listens on the discard port of the loopback interface.
  let server = "http://127.0.0.1:9/server/"
      mirror = "http://127.0.0.1:9/mirror/"

  hackageRepoTool
    "create-mirrors"
    ["--keys", repoDir </> "keys", "-o", repoDir </> "mirrors.json", mirror]

  -- Cabal reads the mirrors of a repository from the mirrors.json in its
  -- cache. With a root.json there too, the repository looks like one that
  -- has been updated before, so cabal goes on to download the timestamp.
  let packageCache = testCabalDir env </> "packages"
      repoCache = packageCache </> "repository.localhost"
  liftIO $ do
    createDirectoryIfMissing True repoCache
    forM_ ["root.json", "mirrors.json"] $ \f ->
      copyFile (repoDir </> f) (repoCache </> f)
    appendFile (testUserCabalConfigFile env) $
      unlines
        [ "repository repository.localhost"
        , "  url: " ++ server
        , "  secure: True"
        , "  root-keys:"
        , "  key-threshold: 0"
        , "remote-repo-cache: " ++ packageCache
        ]

  res <- fails $ cabal' "v2-update" []
  assertOutputContains ("Failed to use mirror " ++ server) res
  assertOutputContains ("Failed to download " ++ server ++ "timestamp.json") res
  -- The error of the last mirror is not a warning. It is the error that
  -- cabal fails with.
  assertOutputDoesNotContain ("Failed to use mirror " ++ mirror) res
  assertOutputContains ("Failed to download " ++ mirror ++ "timestamp.json") res
