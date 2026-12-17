-- | Check the Notes in the source tree. This tool lists them, and reports
-- references to Notes that do not exist, references that leave out the word
-- Note, and Notes defined more than once. See "LintNotes.Notes" for what a
-- Note is.
--
-- Adapted from the @lint-notes@ linter in the GHC repository, (c) 2022 Ben
-- Gamari, BSD-3-Clause.
module Main (main) where

import Data.Set qualified as S
import LintNotes.Notes
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.Process (readProcess)

usage :: IO a
usage = do
  putStrLn $
    unlines
      [ "usage:"
      , "    lint-notes <mode>"
      , "    lint-notes <mode> @<response-file>"
      , "    lint-notes <mode> @-"
      , ""
      , "With no file list, every Haskell source file tracked by git is read."
      , ""
      , "valid modes:"
      , "  dump             dump all Note definitions and references"
      , "  defs             dump all Note definitions"
      , "  refs             dump all Note references"
      , "  unreferenced     dump all unreferenced Note definitions"
      , "  broken-refs      check the Notes, failing on references to missing Notes,"
      , "                   references without the word Note and Notes defined twice"
      , "  broken-refs-suggest"
      , "                   as broken-refs, suggesting the nearest Note for each"
      , "                   missing one"
      ]
  fail "invalid usage"

main :: IO ()
main = do
  args <- getArgs
  (mode, files) <- case args of
    [mode, "@-"] -> do
      files <- lines <$> getContents
      return (parseMode mode, files)
    [mode, '@' : respFile] -> do
      files <- lines <$> readFile respFile
      return (parseMode mode, files)
    [mode] -> do
      files <- lines <$> readProcess "git" ("ls-files" : "--" : haskellSources) ""
      return (parseMode mode, files)
    _ -> usage
  case mode of
    Just run -> filesNotes files >>= run
    Nothing -> usage
  where
    printNoteDefs = putStr . unlines . map showNoteDef
    printNoteRefs = putStr . unlines . map showNoteRef

    runCheck :: Check -> IO ()
    runCheck (Passed report) = putStr report
    runCheck (Failed report) = putStr report >> exitFailure

    parseMode :: String -> Maybe (NoteDb -> IO ())
    parseMode "dump" = Just $ putStr . showNoteDb
    parseMode "unreferenced" = Just $ printNoteDefs . S.toList . unreferencedNotes
    parseMode "defs" = Just $ printNoteDefs . allNoteDefs
    parseMode "refs" = Just $ printNoteRefs . allNoteRefs
    parseMode "broken-refs" = Just $ runCheck . checkNotes False
    parseMode "broken-refs-suggest" = Just $ runCheck . checkNotes True
    parseMode _ = Nothing
