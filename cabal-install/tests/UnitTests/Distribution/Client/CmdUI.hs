{-# LANGUAGE ScopedTypeVariables #-}

-- | Differential tests for "Distribution.Client.Cmd.UI": the
-- optparse-applicative parser must agree with "Distribution.Simple.Command",
-- the parser it replaces, on every command line generated from a command's
-- own option definitions.
module UnitTests.Distribution.Client.CmdUI (tests, sampleValues) where

import Distribution.Client.Cmd.UI (SomeCommand (..), parseCommand)
import Distribution.Client.Main (v2Commands)
import Distribution.ReadE (runReadE)
import Distribution.Simple.Command
  ( CommandParse (..)
  , CommandUI (..)
  , OptDescr (..)
  , OptionField (..)
  , ShowOrParseArgs (..)
  , commandParseArgs
  , commandShowOptions
  )
import Distribution.Utils.Generic (ordNub)

import Control.Monad (void)
import Data.Either (isRight)
import Data.List (inits, isPrefixOf)
import Data.Maybe (listToMaybe)
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

tests :: [TestTree]
tests =
  [ testGroup "optparse-applicative agrees with Distribution.Simple.Command" (map agreementTest v2Commands)
  , testGroup "each spelling on its own agrees" (map spellingsTest v2Commands)
  , testGroup "every option has a sample value" (map coverageTest v2Commands)
  ]

-- | What a parse produced, in a form that can be compared: the options
-- rendered back to their command-line spelling by 'commandShowOptions',
-- and the targets, or else which of the other results it was.
data Outcome = Ready [String] [String] | Help | ListOptions | Rejected
  deriving (Eq, Show)

legacyOutcome :: CommandUI flags -> [String] -> Outcome
legacyOutcome command args =
  case commandParseArgs command False args of
    CommandReadyToGo (setFlags, targets) ->
      Ready (commandShowOptions command (setFlags (commandDefaultFlags command))) targets
    CommandHelp _ -> Help
    CommandList _ -> ListOptions
    CommandErrors _ -> Rejected

-- | Apply this to a command once and use the result for every command
-- line, so that the parser is built once.
optparseOutcome :: CommandUI flags -> [String] -> Outcome
optparseOutcome command = \args ->
  case parse (,) (commandName command) args of
    CommandReadyToGo (flags, targets) -> Ready (commandShowOptions command flags) targets
    CommandHelp _ -> Help
    CommandList _ -> ListOptions
    CommandErrors _ -> Rejected
  where
    parse = parseCommand command

-- | One or more words of a generated command line that belong together:
-- an option with its argument, a target, or a request for help or for the
-- list of options.
data Item = Common [String] | Other [String]
  deriving (Show)

itemWords :: Item -> [String]
itemWords (Common ws) = ws
itemWords (Other ws) = ws

-- | The parsers agree, with one difference that is kept. When a command
-- line has an error, "Distribution.Simple.Command" still answers a request
-- for help or for the list of options, and the optparse-applicative parser
-- reports the error.
agreementTest :: SomeCommand action -> TestTree
agreementTest (SomeCommand command _) =
  testProperty (commandName command) $
    forAllShrink (genItems command) (shrinkList (const [])) $ \items ->
      let args = concatMap itemWords items
          expected
            | Rejected <- legacyOutcome command (concat [ws | Other ws <- items]) = Rejected
            | otherwise = legacyOutcome command args
       in counterexample (show args) $ expected === optparse args
  where
    optparse = optparseOutcome command

-- | The property draws only some of a command's spellings in a run, so
-- this checks each of them on its own, and each followed by a target.
spellingsTest :: SomeCommand action -> TestTree
spellingsTest (SomeCommand command _) =
  testCase (commandName command) $
    assertEqual "command lines the parsers disagree on" [] disagreements
  where
    disagreements =
      [ args
      | spelling <- optionSpellings command ++ commonSpellings
      , args <- [spelling, spelling ++ ["all"]]
      , legacyOutcome command args /= optparse args
      ]
    optparse = optparseOutcome command

-- | Every option with an argument needs at least one sample value its
-- reader accepts, or the agreement test would never exercise it.
coverageTest :: SomeCommand action -> TestTree
coverageTest (SomeCommand command _) =
  testCase (commandName command) $
    assertEqual "options without an accepted sample value" [] uncovered
  where
    uncovered =
      [ name
      | OptionField name descrs <- commandOptions command ParseArgs
      , descr <- descrs
      , Just reader <- [readerOf descr]
      , null (acceptedValues reader)
      ]
    readerOf (ReqArg _ _ _ reader _) = Just (void . runReadE reader)
    readerOf (OptArg _ _ _ reader _ _) = Just (void . runReadE reader)
    readerOf _ = Nothing

-- | Candidate argument values; each option uses the ones its reader accepts.
-- This is the smallest set that gives every option with an argument, across
-- all the commands, at least one accepted value. Each entry names the options
-- that accept no other value in the set.
sampleValues :: [String]
sampleValues =
  [ "1" -- --verbose, --jobs, --max-backjumps, --cabal-lib-version
  , "always" -- --test-show-details, --overwrite-policy, --write-ghc-environment-files
  , "foo ==1.0" -- --constraint
  , "HEAD" -- --index-state
  , "Sig=foo-1.0:Impl" -- --instantiate-with
  , "copy" -- --install-method
  , "latest" -- --prefer-version
  , "legacy" -- --project-file-parser
  , "modular" -- --solver
  , "none" -- --remote-build-reporting, --reject-unconstrained-dependencies
  ]

acceptedValues :: (String -> Either e a) -> [String]
acceptedValues reader = filter (isRight . reader) sampleValues

-- | Values that look like options. An option that takes any text as its
-- argument, such as @--ghc-options@, must take these as its argument too
-- when they follow it as a separate word.
optionLikeValues :: [String]
optionLikeValues = ["-v", "-j", "-O", "--verbose", "--jobs", "--verb", "--test", "--help", "-h", "--list-options"]

-- | The requests for help and for the list of options, which every command
-- has.
commonSpellings :: [[String]]
commonSpellings = [["--help"], ["-h"], ["-?"], ["--he"], ["--list-options"], ["--list"]]

-- | The command-line spellings of each option, from its definition: every
-- long and short name, with a sample value where one is taken, plus the
-- shortest unambiguous abbreviation of each long name, and each short name
-- in the same word as a short option that takes no argument.
optionSpellings :: CommandUI flags -> [[String]]
optionSpellings command = concatMap spellings descrs ++ abbreviations ++ clusters
  where
    descrs = [descr | OptionField _ ds <- commandOptions command ParseArgs, descr <- ds]

    spellings (ReqArg _ (shorts, longs) _ reader _) =
      [ form
      | value <- take 1 (acceptedValues (runReadE reader))
      , form <-
          [["--" ++ long ++ "=" ++ value] | long <- longs]
            ++ [["--" ++ long, value] | long <- longs]
            ++ [["-" ++ [short], value] | short <- shorts]
            ++ [["-" ++ [short] ++ value] | short <- shorts]
      ]
        ++ [ form
           | value <- filter (isRight . runReadE reader) optionLikeValues
           , form <-
              [["--" ++ long, value] | long <- take 1 longs]
                ++ [["-" ++ [short], value] | short <- take 1 shorts]
           ]
    spellings (OptArg _ (shorts, longs) _ reader _ _) =
      [["--" ++ long] | long <- longs]
        ++ [["-" ++ [short]] | short <- shorts]
        ++ [ form
           | value <- take 1 (acceptedValues (runReadE reader))
           , form <-
              [["--" ++ long ++ "=" ++ value] | long <- longs]
                ++ [["-" ++ [short] ++ value] | short <- shorts]
           ]
    spellings (ChoiceOpt choices) =
      [ form
      | (_, (shorts, longs), _, _) <- choices
      , form <- [["--" ++ long] | long <- longs] ++ [["-" ++ [short]] | short <- shorts]
      ]
    spellings (BoolOpt _ trueFlags falseFlags _ _) =
      [ form
      | (shorts, longs) <- [trueFlags, falseFlags]
      , form <- [["--" ++ long] | long <- longs] ++ [["-" ++ [short]] | short <- shorts]
      ]

    -- The long names of each option the legacy parser disambiguates
    -- between. A choice or a boolean is one option per spelling, and the
    -- common --help and --list-options are options too.
    optionLongNames = ["help"] : ["list-options"] : concatMap longNamesOf descrs
    allLongNames = ordNub (concat optionLongNames)
    longNamesOf (ReqArg _ (_, longs) _ _ _) = [longs]
    longNamesOf (OptArg _ (_, longs) _ _ _ _) = [longs]
    longNamesOf (ChoiceOpt choices) = [longs | (_, (_, longs), _, _) <- choices]
    longNamesOf (BoolOpt _ (_, trueLongs) (_, falseLongs) _ _) = [trueLongs, falseLongs]

    abbreviations =
      [ ["--" ++ prefix ++ suffix]
      | descr <- descrs
      , long <- concat (longNamesOf descr)
      , Just prefix <- [shortestUniquePrefix long]
      , suffix <- case descr of
          ReqArg _ _ _ reader _ -> ['=' : value | value <- take 1 (acceptedValues (runReadE reader))]
          _ -> [""]
      ]

    -- The shortest prefix that is not itself a name and that only one
    -- option has names starting with. Two names of the same option, such as
    -- --enable-optimisation and --enable-optimization, do not make a prefix
    -- ambiguous.
    shortestUniquePrefix long =
      listToMaybe
        [ prefix
        | prefix <- drop 1 (inits long)
        , prefix `notElem` allLongNames
        , [_] <- [filter (any (prefix `isPrefixOf`)) optionLongNames]
        ]

    -- A short option that takes no argument, followed in the same word by
    -- each short spelling.
    clusters =
      [ ("-" ++ [flag] ++ rest) : values
      | flag <- take 2 flagShorts
      , ('-' : rest@(_ : _)) : values <- concatMap spellings descrs
      , take 1 rest /= "-"
      ]
    flagShorts = concat [shorts | ChoiceOpt choices <- descrs, (_, (shorts, _), _, _) <- choices] ++ concat [trueShorts ++ falseShorts | BoolOpt _ (trueShorts, _) (falseShorts, _) _ _ <- descrs]

sampleTargets :: [String]
sampleTargets = ["pkg", "lib:foo", "exe:bar", "./dir", "all"]

genItems :: CommandUI flags -> Gen [Item]
genItems command = do
  items <- listOf item
  trailing <- frequency [(3, pure []), (1, (: []) . Other . ("--" :) <$> listOf (elements ("--bogus" : "-x" : sampleTargets)))]
  pure (items ++ trailing)
  where
    spellings = optionSpellings command
    item =
      frequency $
        [(24, Other <$> elements spellings) | not (null spellings)]
          ++ [ (12, Other . (: []) <$> elements sampleTargets)
             , (4, pure (Other ["--bogus"]))
             , (1, Common <$> elements commonSpellings)
             ]
