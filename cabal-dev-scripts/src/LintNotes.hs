{-# LANGUAGE OverloadedStrings #-}

-- | Check the Notes in the source tree. A Note is a block comment headed by
-- the word Note and a name in square brackets, with a rule of tildes under
-- the heading. The same heading anywhere else is a reference to it. This
-- tool lists them, and reports references to Notes that do not exist,
-- references that leave out the word Note, and Notes defined more than once.
--
-- Adapted from the @lint-notes@ linter in the GHC repository, (c) 2022 Ben
-- Gamari, BSD-3-Clause.
module Main (main) where

import Control.Monad (unless)
import Data.Array (array, listArray, (!))
import Data.ByteString qualified as BS
import Data.Foldable (fold)
import Data.List (minimumBy)
import Data.Map.Strict qualified as M
import Data.Ord (comparing)
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import System.Directory (doesFileExist)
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
    printNoteRefSuggestion (bad, suggestion) = do
      putStrLn (showNoteRef bad)
      mapM_ (putStrLn . ("  >" ++) . showNoteDef) suggestion

    check :: ((NoteRef, Maybe NoteDef) -> IO ()) -> NoteDb -> IO ()
    check printBroken db = do
      let broken = brokenNoteRefs db
          bare = bareNoteRefs db
          dups = duplicateNoteDefs db
      report "Broken note references (target note not found!):" printBroken broken
      report "References with the word Note missing:" (putStrLn . showBareRef) bare
      report "Notes defined more than once:" (putStrLn . showNoteDef) dups
      if null broken && null bare && null dups
        then putStrLn (summary db)
        else exitFailure

    report :: String -> (a -> IO ()) -> [a] -> IO ()
    report header printOne xs =
      unless (null xs) $ do
        putStrLn header
        mapM_ printOne xs

    summary db =
      "Checked "
        <> plural (M.size (noteRefs db)) "file"
        <> ", "
        <> plural (length (allNoteDefs db)) "Note"
        <> ", "
        <> plural (length (allNoteRefs db)) "reference"
        <> "."

    plural :: Int -> String -> String
    plural 1 word = "1 " <> word
    plural n word = show n <> " " <> word <> "s"

    parseMode :: String -> Maybe (NoteDb -> IO ())
    parseMode "dump" = Just $ putStr . showNoteDb
    parseMode "unreferenced" = Just $ printNoteDefs . S.toList . unreferencedNotes
    parseMode "defs" = Just $ printNoteDefs . allNoteDefs
    parseMode "refs" = Just $ printNoteRefs . allNoteRefs
    parseMode "broken-refs" = Just $ check (putStrLn . showNoteRef . fst)
    parseMode "broken-refs-suggest" = Just $ check printNoteRefSuggestion
    parseMode _ = Nothing

-- | The git pathspecs of the files read when no file list is given.
haskellSources :: [String]
haskellSources = ["*.hs", "*.lhs", "*.hs-boot", "*.hsc", "*.chs", "*.x", "*.y"]

data SrcLoc = SrcLoc
  { fileName :: FilePath
  , row :: !Int
  , column :: !Int
  }
  deriving (Eq, Ord, Show)

showSrcLoc :: SrcLoc -> String
showSrcLoc loc =
  concat [fileName loc, ":", show (row loc), ":", show (column loc), ":"]

newtype NoteName = NoteName T.Text
  deriving (Eq, Ord, Show)

-- | The start of a Note heading or reference. Kept out of every other line of
-- this file, which is linted too.
noteOpen :: T.Text
noteOpen = "Note ["

-- | The starts of a reference with the word Note missing, the word See and an
-- opening bracket. Built rather than written out, for the same reason.
seeOpens :: [T.Text]
seeOpens = map (<> " [") ["See", "see"]

showNoteName :: NoteName -> String
showNoteName (NoteName x) = T.unpack noteOpen <> T.unpack x <> "]"

data NoteDef = NoteDef
  { noteDefSrcLoc :: !SrcLoc
  , noteDefName :: !NoteName
  }
  deriving (Eq, Ord, Show)

showNoteDef :: NoteDef -> String
showNoteDef (NoteDef{noteDefSrcLoc = loc, noteDefName = name}) =
  "def    " <> showSrcLoc loc <> "     " <> showNoteName name

data NoteRef = NoteRef
  { noteRefSrcLoc :: !SrcLoc
  , noteRefName :: !NoteName
  }
  deriving (Eq, Ord, Show)

showNoteRef :: NoteRef -> String
showNoteRef (NoteRef{noteRefSrcLoc = loc, noteRefName = name}) =
  "ref    " <> showSrcLoc loc <> "     " <> showNoteName name

-- | A reference with the word Note missing, shown with the word put back.
showBareRef :: NoteRef -> String
showBareRef (NoteRef{noteRefSrcLoc = loc, noteRefName = name}) =
  "see    " <> showSrcLoc loc <> "     " <> showNoteName name

-- | What a scan of a file finds.
data Found
  = FoundDef NoteDef
  | FoundRef NoteRef
  | -- | A reference written with the word See and a bracketed name, but
    -- without the word Note.
    FoundBareRef NoteRef

findNotes :: FilePath -> T.Text -> [Found]
findNotes fname t =
  go 1 (T.lines t)
  where
    go :: Int -> [T.Text] -> [Found]
    -- Note definitions. A heading with a "~~~" rule beneath it.
    go !lineNo (l0 : l1 : ls)
      | hasRule = FoundDef (NoteDef srcLoc name) : go (lineNo + 2) ls
      where
        (prefix, rest) = T.breakOn noteOpen l0
        startCol = T.length prefix
        hasRule = T.take 3 (T.drop startCol l1) == "~~~"
        srcLoc = SrcLoc fname lineNo startCol
        name = NoteName $ T.takeWhile (/= ']') $ T.drop (T.length noteOpen) rest

    -- Note references. A heading whose name may run on to the next line,
    -- with that line's beginning-of-line comment symbols stripped.
    go lineNo (l0 : ls) =
      [ FoundRef (NoteRef srcLoc (NoteName name))
      | (prefix, rest) <- T.breakOnAll noteOpen l0
      , let startCol = T.length prefix
            srcLoc = SrcLoc fname lineNo startCol
            continuation = T.concat (map stripBeginningOfLineComment $ take 1 ls)
            (name, suffix) = T.breakOn "]" (T.drop (T.length noteOpen) rest <> " " <> continuation)
      , "]" `T.isPrefixOf` suffix
      ]
        ++ bareRefs lineNo l0
        ++ go (lineNo + 1) ls
    go _lineNo [] = []

    -- References with the word Note missing. The name must close on the same
    -- line, and a bracket followed by a parenthesis is a markdown link, not
    -- a reference.
    bareRefs :: Int -> T.Text -> [Found]
    bareRefs lineNo l0 =
      [ FoundBareRef (NoteRef (SrcLoc fname lineNo (T.length prefix)) (NoteName name))
      | open <- seeOpens
      , (prefix, rest) <- T.breakOnAll open l0
      , let (name, suffix) = T.breakOn "]" (T.drop (T.length open) rest)
      , "]" `T.isPrefixOf` suffix
      , not ("](" `T.isPrefixOf` suffix)
      ]

stripBeginningOfLineComment :: T.Text -> T.Text
stripBeginningOfLineComment = T.pack . go . T.unpack
  where
    -- The regular expression substitution s/$ *[(\-\- )\#( \* )] */ /
    go :: String -> String
    go ('#' : rest) = finish rest
    go ('-' : '-' : rest) = finish rest
    go (' ' : '*' : rest) = finish rest
    go ('/' : '/' : rest) = finish rest
    go (' ' : rest) = go rest
    go xs = finish xs

    finish :: String -> String
    finish = dropWhile (== ' ')

data NoteDb = NoteDb
  { noteRefs :: M.Map FilePath (S.Set NoteRef)
  , noteDefs :: M.Map NoteName (S.Set NoteDef)
  , noteBareRefs :: M.Map FilePath (S.Set NoteRef)
  -- ^ The references with the word Note missing.
  }

instance Monoid NoteDb where
  mempty = NoteDb M.empty M.empty M.empty

instance Semigroup NoteDb where
  NoteDb a b c <> NoteDb d e f =
    NoteDb (M.unionWith (<>) a d) (M.unionWith (<>) b e) (M.unionWith (<>) c f)

allNoteDefs :: NoteDb -> [NoteDef]
allNoteDefs db =
  [ def
  | defs <- M.elems (noteDefs db)
  , def <- S.toList defs
  ]

allNoteRefs :: NoteDb -> [NoteRef]
allNoteRefs db =
  [ ref
  | (_fname, refs) <- M.toList (noteRefs db)
  , ref <- S.toList refs
  ]

bareNoteRefs :: NoteDb -> [NoteRef]
bareNoteRefs db =
  [ ref
  | (_fname, refs) <- M.toList (noteBareRefs db)
  , ref <- S.toList refs
  ]

showNoteDb :: NoteDb -> String
showNoteDb db =
  unlines $
    map showNoteRef (allNoteRefs db)
      ++ map showBareRef (bareNoteRefs db)
      ++ map showNoteDef (allNoteDefs db)

filesNotes :: [FilePath] -> IO NoteDb
filesNotes = fmap mconcat . mapM fileNotes

fileNotes :: FilePath -> IO NoteDb
fileNotes fname = do
  isFile <- doesFileExist fname
  if isFile
    then do
      bs <- BS.readFile fname
      return $ case T.decodeUtf8' bs of
        Left _ -> mempty
        Right t -> foldMap toDb (findNotes fname t) <> emptyFile
    else return mempty
  where
    -- An entry for the file even when it has no Notes, so that it is counted.
    emptyFile = mempty{noteRefs = M.singleton fname S.empty}
    toDb (FoundDef def) = mempty{noteDefs = M.singleton (noteDefName def) (S.singleton def)}
    toDb (FoundRef ref) = mempty{noteRefs = M.singleton fname (S.singleton ref)}
    toDb (FoundBareRef ref) = mempty{noteBareRefs = M.singleton fname (S.singleton ref)}

-- | The references to Notes that do not exist, each with the existing Note
-- whose name is nearest by edit distance, if there are any Notes at all.
brokenNoteRefs :: NoteDb -> [(NoteRef, Maybe NoteDef)]
brokenNoteRefs db =
  [ (ref, bestMatch)
  | (_fname, refs) <- M.toList (noteRefs db)
  , ref <- S.toList refs
  , noteRefName ref `M.notMember` noteDefs db
  , let bestMatch = nearest (show (noteRefName ref)) (allNoteDefs db)
  ]

-- | The definitions of every Note name that is defined more than once.
duplicateNoteDefs :: NoteDb -> [NoteDef]
duplicateNoteDefs db =
  [ def
  | defs <- M.elems (noteDefs db)
  , S.size defs > 1
  , def <- S.toList defs
  ]

nearest :: String -> [NoteDef] -> Maybe NoteDef
nearest _ [] = Nothing
nearest x ds = Just $ minimumBy (comparing (\d -> levenshtein x (show (noteDefName d)))) ds

levenshtein :: Eq a => [a] -> [a] -> Int
levenshtein xs ys = memo ! (n, m)
  where
    memo = array ((0, 0), (n, m)) [((i, j), go i j) | i <- [0 .. n], j <- [0 .. m]]
    n = length xs
    m = length ys
    xa = listArray (1, n) xs
    ya = listArray (1, m) ys
    go 0 v = v
    go u 0 = u
    go u v
      | xa ! u == ya ! v = memo ! (u - 1, v - 1)
      | otherwise =
          1
            + minimum
              [ memo ! (u, v - 1)
              , memo ! (u - 1, v)
              , memo ! (u - 1, v - 1)
              ]

unreferencedNotes :: NoteDb -> S.Set NoteDef
unreferencedNotes db =
  fold $ noteDefs db `M.withoutKeys` referencedNotes
  where
    referencedNotes = S.fromList $ map noteRefName (allNoteRefs db)
