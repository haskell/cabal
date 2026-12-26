{-# LANGUAGE LambdaCase #-}

-- | Parsing the command line of a command with
-- <https://hackage.haskell.org/package/optparse-applicative optparse-applicative>, by
-- translating the command's 'OptionField's into @optparse-applicative@ parsers.
--
-- Only parsing is affected: help, the list of options and the command registry
-- keep using "Distribution.Simple.Command".
--
-- The same things go by different names in "Distribution.Simple.Command", in
-- @optparse-applicative@ and here:
--
-- +-----------------------------------+------------------------------------------------------+-------------------------------------------------------------------------+
-- | "Distribution.Simple.Command"     | @optparse-applicative@                               | this module                                                             |
-- +===================================+======================================================+=========================================================================+
-- | 'CommandUI'                       | 'ParserInfo'                                         | 'NamedCommandParser'                                                    |
-- +-----------------------------------+------------------------------------------------------+-------------------------------------------------------------------------+
-- | @Command@ in the command registry | subcommand                                           | 'NamedCommandParser', matched by 'commandNames'                         |
-- +-----------------------------------+------------------------------------------------------+-------------------------------------------------------------------------+
-- | @commandsRun@                     | @execParser@                                         | 'parseCommands'                                                         |
-- +-----------------------------------+------------------------------------------------------+-------------------------------------------------------------------------+
-- | 'commandParseArgs'                | 'execParserPure'                                     | 'parseCommand'                                                          |
-- +-----------------------------------+------------------------------------------------------+-------------------------------------------------------------------------+
-- | 'OptionField'                     | a group of parsers                                   | 'fieldParsers'                                                          |
-- +-----------------------------------+------------------------------------------------------+-------------------------------------------------------------------------+
-- | 'OptDescr'                        | 'O.Parser'                                           | 'descrParsers'                                                          |
-- +-----------------------------------+------------------------------------------------------+-------------------------------------------------------------------------+
-- | 'ReqArg'                          | 'O.option'                                           | 'descrParsers'                                                          |
-- +-----------------------------------+------------------------------------------------------+-------------------------------------------------------------------------+
-- | 'OptArg'                          | a @flag'@ and an 'O.option' of the same long name    | 'descrParsers', 'longForBareShorts'                                     |
-- +-----------------------------------+------------------------------------------------------+-------------------------------------------------------------------------+
-- | 'ChoiceOpt'                       | one @flag'@ per choice                               | 'descrParsers'                                                          |
-- +-----------------------------------+------------------------------------------------------+-------------------------------------------------------------------------+
-- | 'BoolOpt'                         | two @flag'@, one per spelling                        | 'descrParsers'                                                          |
-- +-----------------------------------+------------------------------------------------------+-------------------------------------------------------------------------+
-- | a setter, @flags -> flags@        | the parser's result                                  | 'Endo', 'CmdItemFlag'                                                   |
-- +-----------------------------------+------------------------------------------------------+-------------------------------------------------------------------------+
-- | a non-option argument             | 'strArgument'                                        | 'CmdItemTarget', 'parsedTargets'                                        |
-- +-----------------------------------+------------------------------------------------------+-------------------------------------------------------------------------+
-- | @--list-options@                  | @flag'@                                              | 'CmdItemListOptions', rendered by "Distribution.Simple.Command"         |
-- +-----------------------------------+------------------------------------------------------+-------------------------------------------------------------------------+
-- | @--help@, @-h@ and @-?@           | @flag'@, not 'O.helper'                              | 'CmdItemHelp', rendered by "Distribution.Simple.Command"                |
-- +-----------------------------------+------------------------------------------------------+-------------------------------------------------------------------------+
-- | an abbreviated long option        | more long names for the option                       | 'Abbreviations'                                                         |
-- +-----------------------------------+------------------------------------------------------+-------------------------------------------------------------------------+
module Distribution.Client.Cmd.UI
  ( -- * Parsing a command with @optparse-applicative@
    SomeCommand (..)
  , NamedCommandParser (..)
  , commandParserByName
  , parseCommands
  , parseCommand
  , commandNames

    -- * Converting CommandUI options to @optparse-applicative@ parsers
  , CmdItem (..)
  , ParsedCommand (..)
  , commandParser
  , itemParser
  , optionParsers
  , flagEditParsers
  , fieldParsers
  , descrParsers

    -- * Keeping what "Distribution.GetOpt" accepts
  , Abbreviations
  , abbreviations
  , abbreviated
  , longForBareShorts
  ) where

import Distribution.Client.Compat.Prelude
import Prelude ()

import Data.List (inits, isInfixOf, stripPrefix)
import qualified Data.Map.Strict as Map
import Data.Monoid (Endo (..))
import qualified Data.Set as Set

import Distribution.ReadE (runReadE)
import Distribution.Simple.Command
  ( CommandParse (..)
  , CommandUI (..)
  , OptDescr (..)
  , OptionField (..)
  , ShowOrParseArgs (..)
  , commandParseArgs
  )
import Distribution.Utils.Generic (ordNub)

import Options.Applicative
  ( ParserFailure (..)
  , ParserHelp (..)
  , ParserResult (..)
  , asum
  , defaultPrefs
  , execParserPure
  , flag'
  , info
  , metavar
  , strArgument
  )
import qualified Options.Applicative as O
import Options.Applicative.Help (renderHelp)

-- | A command with its action. The flags type is hidden, so that commands
-- with different flags can go in one list.
data SomeCommand action
  = forall flags. SomeCommand (CommandUI flags) (flags -> [String] -> action)

-- | A parser for a command under any of its names.
data NamedCommandParser action = NamedCommandParser
  { namedCommandNames :: [String]
  -- ^ The command name and its aliases.
  , namedCommandParser :: String -> [String] -> CommandParse action
  -- ^ Parse the arguments of the command, given the name it was invoked by.
  }

-- | Wrap a command's optparse parser together with the names it should match.
commandParserByName
  :: CommandUI flags
  -> (flags -> [String] -> action)
  -> NamedCommandParser action
commandParserByName command action =
  NamedCommandParser
    { namedCommandNames = commandNames command
    , namedCommandParser = parseCommand command action
    }

-- | Parse the global flags with "Distribution.Simple.Command", then the
-- command with the first parser whose names include the command name.
-- Returns 'Nothing' when no parser matches, so the caller can fall back to
-- the command registry.
parseCommands
  :: CommandUI globalFlags
  -> [NamedCommandParser action]
  -- ^ The commands parsed with @optparse-applicative@.
  -> [String]
  -> Maybe (CommandParse (globalFlags, CommandParse action))
parseCommands globalCommand parsers argv =
  case commandParseArgs globalCommand True argv of
    CommandReadyToGo (mkGlobalFlags, cmdArgs0) -> do
      cmdName : cmdArgs <- pure cmdArgs0
      parser <- find ((cmdName `elem`) . namedCommandNames) parsers
      let globalFlags = mkGlobalFlags (commandDefaultFlags globalCommand)
      pure $ CommandReadyToGo (globalFlags, namedCommandParser parser cmdName cmdArgs)
    _ -> Nothing

-- | Assuming a v2- prefix for the 'commandName' of the given command, the
-- bare name, the new- prefixed name and the v2- prefixed name, in that order.
commandNames :: CommandUI flags -> [String]
commandNames command = [stripVersionPrefix name, affixVersionPrefix "new-" name, name]
  where
    name = commandName command

-- | Puts a prefix before a bare command name.
affixVersionPrefix :: String -> String -> String
affixVersionPrefix = replaceText "v2-"

-- | Removes the v2- prefix from a command name, leaving the bare command name.
stripVersionPrefix :: String -> String
stripVersionPrefix = affixVersionPrefix ""

replaceText :: String -> String -> String -> String
replaceText needle replacement = go
  where
    go [] = []
    go input@(char : rest)
      | Just remainder <- stripPrefix needle input = replacement ++ go remainder
      | otherwise = char : go rest

-- | The command as it presents itself under the given name. As
-- "Distribution.Client.CmdLegacy" does, every @v2-@ prefix in its usage,
-- description and notes is rewritten to the prefix of that name, so that
-- references to other commands follow the invoked spelling too.
renameCommand :: String -> CommandUI flags -> CommandUI flags
renameCommand name command =
  command
    { commandName = name
    , commandUsage = rename . commandUsage command
    , commandDescription = (rename .) <$> commandDescription command
    , commandNotes = (rename .) <$> commandNotes command
    }
  where
    rename = replaceText "v2-" prefix
    prefix = take (length name - length (stripVersionPrefix (commandName command))) name

-- | Parse a command's arguments with @optparse-applicative@. Help and the list
-- of options come from "Distribution.Simple.Command", so they are the same as
-- for commands that are not parsed this way. A request for the list of
-- options wins over a request for help. An error wins over both, which
-- differs from "Distribution.Simple.Command", where help wins over an error.
--
-- The parser is built from the first argument alone, so applying this to a
-- command once and parsing several command lines builds it once.
parseCommand
  :: CommandUI flags
  -> (flags -> [String] -> action)
  -> String
  -- ^ The name the command was invoked by.
  -> [String]
  -> CommandParse action
parseCommand cmdui = \action invokedName cmdArgs ->
  case execParserPure defaultPrefs pInfo (bareShortsToLong cmdArgs) of
    Success parsed
      | parsedListOptions parsed -> legacy invokedName ["--list-options"]
      | parsedHelp parsed -> legacy invokedName ["--help"]
      | otherwise ->
          let flags = appEndo (parsedFlagEdits parsed) (commandDefaultFlags cmdui)
           in CommandReadyToGo (action flags (parsedTargets parsed))
    Failure failure -> CommandErrors [failureMessage invokedName failure]
    CompletionInvoked _ -> CommandErrors [unrecognised invokedName (completionOption cmdArgs)]
  where
    pInfo = info (commandParser abbrs (optionParsers abbrs optionFields)) mempty
    bareShortsToLong = longForBareShorts abbrs optionFields
    abbrs = abbreviations optionFields
    optionFields = commandOptions cmdui ParseArgs

    -- Only the error. The usage that @optparse-applicative@ would add lists
    -- every option of the command.
    failureMessage invokedName (ParserFailure mkHelp) =
      let (parserHelp, _, columns) = mkHelp ("cabal " ++ invokedName)
       in renderHelp columns mempty{helpError = helpError parserHelp}

    -- 'execParserPure' adds hidden options that print shell completion
    -- scripts. They are not options of the command.
    completionOption = fromMaybe "" . find ("-completion-" `isInfixOf`)
    unrecognised invokedName opt = "unrecognized '" ++ invokedName ++ "' option `" ++ opt ++ "'\n"

    -- Help and the options list, rendered by "Distribution.Simple.Command"
    -- for the command under the name it was invoked by.
    legacy invokedName args =
      case commandParseArgs (renameCommand invokedName cmdui) False args of
        CommandHelp helpText -> CommandHelp helpText
        CommandList options -> CommandList options
        _ -> CommandErrors ["Unexpected result from the command parser."]

-- | Which option each prefix of a long name belongs to. "Distribution.GetOpt"
-- accepts a long option cut short, such as @--dry@ for @--dry-run@, when an
-- exact name does not match and only one option has a name starting that way.
-- Here each such prefix is one more long name of its option, so
-- @optparse-applicative@ needs no setting to accept it. Its own
-- @disambiguate@ preference gives no precedence to an exact name, so @--lib@
-- would be ambiguous with @--libdir@. Upstream considers that correct and
-- will not change it, see
-- <https://github.com/pcapriotti/optparse-applicative/issues/419>.
newtype Abbreviations = Abbreviations (Map.Map [String] [String])

-- | The abbreviations of the long names of a command's options, and of the
-- common @--help@ and @--list-options@. An option is known by its long
-- names. A prefix is an abbreviation when only one option has it.
abbreviations :: [OptionField flags] -> Abbreviations
abbreviations fields =
  Abbreviations . Map.fromListWith (flip (++)) $
    [(longs, [prefix]) | (prefix, [longs]) <- Map.toList owners]
  where
    owners =
      Map.map ordNub . Map.fromListWith (++) $
        [ (prefix, [longs])
        | longs <- helpLongs : listOptionsLongs : [longs | (_, longs) <- concatMap fieldNames fields]
        , prefix <- concatMap prefixes longs
        ]
    fieldNames (OptionField _ descrs) = concatMap descrNames descrs
    descrNames = \case
      ReqArg _ optFlags _ _ _ -> [optFlags]
      OptArg _ optFlags _ _ _ _ -> [optFlags]
      ChoiceOpt choices -> [optFlags | (_, optFlags, _, _) <- choices]
      BoolOpt _ trueFlags falseFlags _ _ -> [trueFlags, falseFlags]

-- | The long names of an option followed by their abbreviations.
abbreviated :: Abbreviations -> [String] -> [String]
abbreviated (Abbreviations byOption) longs =
  ordNub (longs ++ Map.findWithDefault [] longs byOption)

-- | The beginnings of a name, up to the whole name.
prefixes :: String -> [String]
prefixes = drop 1 . inits

helpLongs, listOptionsLongs :: [String]
helpLongs = ["help"]
listOptionsLongs = ["list-options"]

-- | The short names that ask for help.
helpShorts :: [Char]
helpShorts = "h?"

-- | Replace each short optional-argument option that has no argument
-- attached, such as a bare @-j@, with its long name, @--jobs@.
-- @optparse-applicative@ has no optional-argument options. 'descrParsers'
-- gets the same effect for a long name, but a short name would take the next
-- word as its argument.
--
-- A word that is the argument of the option before it is left alone, so that
-- @--ghc-options -O@ still passes @-O@ to GHC. Everything after @--@ is left
-- alone too.
longForBareShorts :: Abbreviations -> [OptionField flags] -> [String] -> [String]
longForBareShorts abbrs fields = go
  where
    go [] = []
    go ("--" : rest) = "--" : rest
    go (word : rest)
      | takesNextWord word = word : take 1 rest ++ go (drop 1 rest)
      | Just (flags, short) <- lastShort word
      , Just long <- lookup short optArgLongs =
          ['-' : flags | not (null flags)] ++ ("--" ++ long) : go rest
      | otherwise = word : go rest

    takesNextWord ('-' : '-' : name) = name `Set.member` reqArgLongs
    takesNextWord word = maybe False ((`elem` reqArgShorts) . snd) (lastShort word)

    -- The last option in a word of short options, with the ones before it,
    -- when those take no argument. In @-gj@ that is @j@, after @g@.
    lastShort ('-' : shorts)
      | short : flagsReversed <- reverse shorts
      , short /= '-'
      , all (`elem` noArgShorts) flagsReversed =
          Just (reverse flagsReversed, short)
    lastShort _ = Nothing

    descrs = [descr | OptionField _ ds <- fields, descr <- ds]
    reqArgLongs = Set.fromList (concat [abbreviated abbrs longs | ReqArg _ (_, longs) _ _ _ <- descrs])
    reqArgShorts = concat [shorts | ReqArg _ (shorts, _) _ _ _ <- descrs]
    optArgLongs = [(short, long) | OptArg _ (shorts, long : _) _ _ _ _ <- descrs, short <- shorts]
    noArgShorts =
      helpShorts
        ++ concat [shorts | ChoiceOpt choices <- descrs, (_, (shorts, _), _, _) <- choices]
        ++ concat [trueShorts ++ falseShorts | BoolOpt _ (trueShorts, _) (falseShorts, _) _ _ <- descrs]

-- | One item of a command line: a flag, a target, or a request for help or
-- for the list of options.
data CmdItem flags
  = CmdItemFlag (Endo flags)
  | CmdItemTarget String
  | CmdItemHelp
  | CmdItemListOptions

-- | A command line's items, sorted by kind.
data ParsedCommand flags = ParsedCommand
  { parsedFlagEdits :: Endo flags
  -- ^ The edits from every option, combined in command-line order.
  , parsedTargets :: [String]
  -- ^ The targets, in command-line order.
  , parsedHelp :: Bool
  -- ^ Whether @--help@, @-h@ or @-?@ was given.
  , parsedListOptions :: Bool
  -- ^ Whether @--list-options@ was given.
  }

-- | Parse a whole command line as any number of items, in any order, and
-- sort them by kind.
commandParser :: Abbreviations -> [O.Parser (CmdItem flags)] -> O.Parser (ParsedCommand flags)
commandParser abbrs itemParsers = toParsed <$> many (itemParser abbrs itemParsers)
  where
    toParsed items =
      ParsedCommand
        { -- Apply edits in command-line order, first to last, so that a
          -- later option overrides an earlier one and list options
          -- accumulate in the order given. @Endo f <> Endo g@ applies
          -- @g@ first, so the list is reversed before being combined.
          -- This matches @accum@ in 'commandParseArgs'.
          parsedFlagEdits = mconcat (reverse [e | CmdItemFlag e <- items])
        , parsedTargets = [t | CmdItemTarget t <- items]
        , parsedHelp = not (null [() | CmdItemHelp <- items])
        , parsedListOptions = not (null [() | CmdItemListOptions <- items])
        }

-- | Parse one item: one of the given option parsers, a request for help or
-- for the list of options, or failing those a target.
itemParser :: Abbreviations -> [O.Parser (CmdItem flags)] -> O.Parser (CmdItem flags)
itemParser abbrs flags =
  asum
    ( flags
        ++ [ CmdItemHelp <$ flag' () (nameMods abbrs (helpShorts, helpLongs))
           , CmdItemListOptions <$ flag' () (nameMods abbrs ("", listOptionsLongs))
           , CmdItemTarget <$> strArgument (metavar "TARGET")
           ]
    )

-- | The parsers of a command's options, as items.
optionParsers :: Abbreviations -> [OptionField flags] -> [O.Parser (CmdItem flags)]
optionParsers abbrs fields = (fmap . fmap) CmdItemFlag (flagEditParsers abbrs fields)

-- | The parsers of a command's options, each producing an edit of the flags.
flagEditParsers :: Abbreviations -> [OptionField flags] -> [O.Parser (Endo flags)]
flagEditParsers abbrs = concatMap (fieldParsers abbrs)

-- | The parsers of one 'OptionField', one or more per 'OptDescr' it holds.
fieldParsers :: Abbreviations -> OptionField flags -> [O.Parser (Endo flags)]
fieldParsers abbrs (OptionField _ descrs) = concatMap (descrParsers abbrs) descrs

-- | The parsers of one 'OptDescr': one for a 'ReqArg', two for an 'OptArg',
-- one per choice of a 'ChoiceOpt', and one per spelling of a 'BoolOpt'.
descrParsers :: Abbreviations -> OptDescr flags -> [O.Parser (Endo flags)]
descrParsers abbrs = \case
  ReqArg desc optFlags placeHolder reader _show ->
    [ Endo
        <$> O.option
          (O.eitherReader (runReadE reader))
          (nameMods abbrs optFlags <> O.metavar placeHolder <> O.help desc)
    ]
  OptArg desc optFlags@(_, longs) placeHolder reader defaultFn _show ->
    -- optparse-applicative has no optional-argument options: an option
    -- either always takes an argument or never does. A flag and an option
    -- of the same long name, in that order, come to the same thing. The
    -- flag matches a bare @--jobs@ and leaves the next word alone, and does
    -- not match @--jobs=4@, which falls through to the option. That does
    -- not work for a short name, see 'longForBareShorts'.
    [ Endo defaultFn
      <$ O.flag' () (nameMods abbrs ("", longs) <> O.help desc)
    | not (null longs)
    ]
      ++ [ Endo
            <$> O.option
              (O.eitherReader (runReadE reader))
              (nameMods abbrs optFlags <> O.metavar placeHolder <> O.help desc)
         ]
  ChoiceOpt choices ->
    [ Endo setFn
      <$ O.flag' () (nameMods abbrs optFlags <> O.help desc)
    | (desc, optFlags, setFn, _get) <- choices
    ]
  BoolOpt desc trueFlags falseFlags setFn _get ->
    [ Endo (setFn True)
        <$ O.flag' () (nameMods abbrs trueFlags <> O.help desc)
    , Endo (setFn False)
        <$ O.flag' () (nameMods abbrs falseFlags <> O.help desc)
    ]

-- | The short names of an option, and its long names with their
-- abbreviations.
nameMods :: O.HasName f => Abbreviations -> (String, [String]) -> O.Mod f a
nameMods abbrs (shorts, longs) = foldMap O.short shorts <> foldMap O.long (abbreviated abbrs longs)
