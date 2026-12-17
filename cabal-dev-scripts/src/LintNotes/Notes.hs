{-# LANGUAGE OverloadedStrings #-}

-- | Finding and checking the Notes in source files. A Note is a block
-- comment headed by the word Note and a name in square brackets, with a rule
-- of tildes under the heading. The same heading anywhere else is a reference
-- to it.
--
-- Adapted from the @lint-notes@ linter in the GHC repository, (c) 2022 Ben
-- Gamari, BSD-3-Clause.
module LintNotes.Notes
  ( -- * Finding Notes
    haskellSources
  , SrcLoc (..)
  , NoteName (..)
  , NoteDef (..)
  , NoteRef (..)
  , Found (..)
  , findNotes
  , NoteDb (..)
  , fileNotes
  , filesNotes
  , allNoteDefs
  , allNoteRefs
  , bareNoteRefs
  , unreferencedNotes

    -- * Checking Notes
  , brokenNoteRefs
  , duplicateNoteDefs
  , Check (..)
  , checkNotes

    -- * Showing Notes
  , showNoteDef
  , showNoteRef
  , showBareRef
  , showNoteDb
  ) where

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

-- | The outcome of checking the Notes, with the text to print. A pass prints
-- a count of what was checked. A failure prints the problems, each kind under
-- its own header.
data Check = Passed String | Failed String
  deriving (Eq, Show)

-- | Check for references to missing Notes, references with the word Note
-- missing, and Notes defined more than once. With the flag set, each missing
-- Note is followed by the nearest existing one.
checkNotes :: Bool -> NoteDb -> Check
checkNotes suggest db
  | null problems = Passed (summary <> "\n")
  | otherwise = Failed (unlines problems)
  where
    problems =
      section "Broken note references (target note not found!):" (concatMap showBroken (brokenNoteRefs db))
        <> section "References with the word Note missing:" (map showBareRef (bareNoteRefs db))
        <> section "Notes defined more than once:" (map showNoteDef (duplicateNoteDefs db))

    section :: String -> [String] -> [String]
    section _ [] = []
    section header ls = header : ls

    showBroken (bad, suggestion) =
      showNoteRef bad
        : [("  >" ++) . showNoteDef $ d | suggest, Just d <- [suggestion]]

    summary =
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
