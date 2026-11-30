-- | Golden tests for the lint-notes checks. Each file in @tests/lint-notes@
-- with the suffix @.hs.txt@ is checked on its own, with suggestions, and the
-- report is compared with the @.golden@ file of the same name. The suffix
-- keeps the fixtures out of the scan of the tracked Haskell sources, since
-- most of them hold Notes that are wrong on purpose. Run with @--accept@ to
-- rewrite the golden files after an intended change.
module Main (main) where

import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import LintNotes.Notes
import System.FilePath (dropExtension, replaceExtension, takeBaseName)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.Golden (findByExtension, goldenVsStringDiff)

main :: IO ()
main = do
  fixtures <- findByExtension [".txt"] "tests/lint-notes"
  defaultMain $ testGroup "lint-notes" (map goldenTest fixtures)

goldenTest :: FilePath -> TestTree
goldenTest fixture =
  goldenVsStringDiff (takeBaseName (dropExtension fixture)) diffCmd golden $ do
    db <- fileNotes fixture
    return . LBS.fromStrict . T.encodeUtf8 . T.pack $ render (checkNotes True db)
  where
    -- The fixture is name.hs.txt and the golden file is name.golden.
    golden = replaceExtension (dropExtension fixture) "golden"
    diffCmd ref new = ["diff", "-u", ref, new]
    render (Passed report) = "passed\n" <> report
    render (Failed report) = "failed\n" <> report
