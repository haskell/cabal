import Test.Cabal.Prelude

-- A secure repository with a file URL. The path in the URL is percent-encoded
-- as the test directory may have non-ASCII characters in its name.
main = cabalTest . recordMode DoNotRecord $ do
  skipIf "Windows: uses a file URL" isWindows
  withProjectFile "cabal.project" . withSecureFileRepo "repo" $ do
    cabal "v2-update" []
    -- The dependency of q is only in the repository.
    cabal "v2-build" ["q"]
