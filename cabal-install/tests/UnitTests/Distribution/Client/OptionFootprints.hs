-- | The footprints of each global option, of each option shared by the
-- nix-style commands and of each option of the install command, and whether
-- the project file has a field of the same name with the same footprints.
--
-- An option leaves a 'Footprint' on each part of the project configuration,
-- 'ProjectConfig', that it sets. Between them the footprints cover every
-- field of that record.
--
-- Of the commands with options of their own, only @install@ has these
-- converted to the project configuration. The other commands read theirs
-- from the flags. A command can still change the project configuration as
-- it runs. With @--multi-repl@ the @repl@ command adds constraints to it,
-- and the @haddock@ command turns on documentation before the flags are
-- converted. Changes like these are not looked at.
--
-- = Updating this test
--
-- The footprints are kept in files in @tests/fixtures/option-footprints@,
-- one for each source of names, listed by option and again grouped by
-- footprints. When an option or a field is added or changed, the golden
-- tests fail and show the lines that differ. The files say how to update
-- them.
--
-- A new option that takes a value may fail the test "every shared option
-- has a sample value". Add a value that the option accepts to
-- 'sampleValues'.
module UnitTests.Distribution.Client.OptionFootprints (tests) where

import Distribution.Client.Compat.Prelude
import Prelude ()

import Control.Exception (try)
import Data.List (stripPrefix)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as Map
import qualified Data.Set as Set

import Distribution.Client.CmdInstall.ClientInstallFlags (ClientInstallFlags, clientInstallOptions)
import Distribution.Client.CmdRun (runCommand)
import Distribution.Client.GlobalFlags (GlobalFlags, defaultGlobalFlags)
import Distribution.Client.NixStyleOptions
  ( NixStyleFlags
  , defaultNixStyleFlags
  , nixStyleOptions
  )
import Distribution.Client.ProjectConfig (commandLineFlagsToProjectConfig)
import Distribution.Client.ProjectConfig.FieldGrammar
  ( packageConfigFieldGrammar
  , projectConfigBuildOnlyFieldGrammar
  , projectConfigFieldGrammar
  , projectConfigSharedFieldGrammar
  )
import Distribution.Client.ProjectConfig.Types (ProjectConfig (..))
import Distribution.Client.Setup (globalCommand)
import Distribution.FieldGrammar (fieldGrammarKnownFieldList)
import Distribution.ReadE (runReadE)
import Distribution.Simple.Command
  ( Command
  , CommandParse (..)
  , CommandUI (..)
  , OptDescr (..)
  , OptionField (..)
  , ShowOrParseArgs (..)
  , commandParseArgs
  )
import Distribution.Simple.Program.Db (defaultProgramDb, knownPrograms)
import Distribution.Simple.Program.Types (programName)
import Distribution.Solver.Types.ProjectConfigPath (ProjectConfigPath (..))

import Test.Tasty
import Test.Tasty.HUnit

import qualified Data.ByteString.Char8 as BS
import System.Directory (createDirectoryIfMissing)
import System.FilePath (dropExtension, takeDirectory, (<.>), (</>))
import Test.Tasty.Golden.Advanced (goldenTest)

tests :: [TestTree]
tests =
  [ testGroup
      "golden"
      [ testGroup
          "by option"
          $ [golden (sourceFile source) ("by-option" </> sourceFile source) (byOption source) | source <- sources]
            ++ [golden (onlyFile source) ("by-option" </> onlyFile source) (onlyHere source) | source <- sources]
            ++ [golden "differences.txt" ("by-option" </> "differences.txt") differences]
      , testGroup
          "by footprints"
          [golden (sourceFile source) ("by-footprints" </> sourceFile source) (byFootprints source) | source <- sources]
      ]
  , testCase "every shared option has a sample value" $ do
      found <- sharedFootprints
      assertEqual "" [] [name | (name, Nothing) <- Map.toList found]
  , testCase "every global option has a sample value" $ do
      found <- globalFootprints
      assertEqual "" [] [name | (name, Nothing) <- Map.toList found]
  , testCase "every install option has a sample value" $ do
      found <- installFootprints
      assertEqual "" [] [name | (name, Nothing) <- Map.toList found]
  , testGroup "examples" $
      [ testCase (if null args then "no options" else unwords args) $
        assertEqual "" expected (footprints args)
      | (args, expected) <-
          [ (["--jobs=2"], Just [BuildOnly])
          , (["--enable-tests"], Just [LocalPackages])
          , (["--project-file=x.project"], Just [Shared])
          , (["--enable-documentation"], Just [LocalPackages, AllPackages])
          , (["--jobs=2", "--enable-tests"], Just [LocalPackages, BuildOnly])
          , (["--enable-append"], Just [])
          , ([], Just [])
          , (["--no-such-option"], Nothing)
          ]
      ]
        ++ [ testCase ("field " ++ name) $ assertEqual "" expected (fieldFootprints name)
           | (name, expected) <-
              [ ("jobs", [BuildOnly])
              , ("tests", [LocalPackages])
              , ("documentation", [LocalPackages])
              , ("dry-run", [])
              , ("PROG-options", [LocalPackages])
              , ("PROG-option", [])
              , ("with-PROG", [])
              ]
           ]
        ++ [ testCase ("shape " ++ name) $ assertEqual "" expected (shape name)
           | (name, expected) <-
              [ ("with-ghc", "with-PROG")
              , ("ghc-options", "PROG-options")
              , ("ghc-location", "PROG-location")
              , ("with-compiler", "with-compiler")
              , ("test-options", "test-options")
              ]
           ]
  ]

-- | The mark an option leaves on the project configuration, named for the
-- part of it that the option sets. Every field of 'ProjectConfig' belongs to
-- one of these.
data Footprint
  = -- | 'projectConfigShared', the settings of the solver and of the plan.
    Shared
  | -- | 'projectConfigLocalPackages', the settings of the local packages.
    LocalPackages
  | -- | 'projectConfigAllPackages', the settings of every package.
    AllPackages
  | -- | 'projectConfigBuildOnly', the settings of a build that are not part
    -- of the plan.
    BuildOnly
  | -- | 'projectPackages', 'projectPackagesOptional', 'projectPackagesRepo'
    -- and 'projectPackagesNamed', the packages of the project.
    Packages
  | -- | 'projectConfigSpecificPackage', the settings of one package, by
    -- name.
    SpecificPackage
  | -- | 'projectConfigProvenance', where the configuration came from.
    Provenance
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Something that gives names their footprints. Each source has a golden
-- file of its own.
data Source = Source
  { sourceFile :: FilePath
  -- ^ The name of the golden file.
  , sourceNames :: String
  -- ^ What the names are, in the plural, for the top of the golden file.
  , sourceName :: String
  -- ^ What a name is, in the singular, for telling sources apart.
  , sourceNotes :: [String]
  -- ^ What a reader of the golden file should know about this source.
  , sourceFootprints :: IO (Map.Map String [Footprint])
  -- ^ The footprints of each name.
  }

-- | The sources, with the project file fields first.
sources :: [Source]
sources =
  [ Source
      { sourceFile = "project-fields.txt"
      , sourceNames = "the fields at the top level of a project file"
      , sourceName = "project field"
      , sourceNotes =
          [ "# The same field in a stanza of a project file can set another part."
          ]
      , sourceFootprints = pure (Map.map Set.toList fields)
      }
  , Source
      { sourceFile = "global-options.txt"
      , sourceNames = "the global options"
      , sourceName = "global option"
      , sourceNotes = []
      , sourceFootprints = found <$> globalFootprints
      }
  , Source
      { sourceFile = "shared-options.txt"
      , sourceNames = "the options shared by the nix-style commands"
      , sourceName = "shared option"
      , sourceNotes =
          [ "# The options that only one command has are not shared. Those of install"
          , "# are in a file of their own."
          ]
      , sourceFootprints = found <$> sharedFootprints
      }
  , Source
      { sourceFile = "install-options.txt"
      , sourceNames = "the options that only the install command has"
      , sourceName = "install option"
      , sourceNotes =
          [ "# The other commands with options of their own read them from the flags"
          , "# and do not convert them to the project configuration, so those options"
          , "# are not covered. A command can still change the configuration as it"
          , "# runs, as repl does for --multi-repl, and that is not covered either."
          ]
      , sourceFootprints = found <$> installFootprints
      }
  ]
  where
    found = Map.map (maybe [] Set.toList)

-- | A test that this text is what is in the golden file at this path. A
-- failure shows the lines that differ and where to find how to update the
-- file.
golden :: TestName -> FilePath -> IO String -> TestTree
golden name file text =
  goldenTest
    name
    (BS.unpack <$> BS.readFile path)
    text
    (\expected actual -> pure (changes (lines expected) (lines actual)))
    (\new -> createDirectoryIfMissing True (takeDirectory path) >> writeFile path new)
  where
    path = "tests" </> "fixtures" </> "option-footprints" </> file

    changes expected actual
      | expected == actual = Nothing
      | otherwise =
          Just . unlines $
            ["The footprints found (+) are not those in " ++ path ++ " (-)."]
              ++ map ("- " ++) (filter (`notElem` actual) expected)
              ++ map ("+ " ++) (filter (`notElem` expected) actual)
              ++ ["The file says how to update it."]

-- | The names of a source, one to a line, each with its footprints.
byOption :: Source -> IO String
byOption source = do
  named <- sourceFootprints source
  pure . unlines $
    ["# The footprints of " ++ sourceNames source ++ ".", "#"]
      ++ legend source
      ++ [""]
      ++ [name ++ ": " ++ showFootprints fs | (name, fs) <- Map.toList named]

-- | The names of a source that no other source has, one to a line, each
-- with its footprints.
onlyHere :: Source -> IO String
onlyHere source = do
  named <- sourceFootprints source
  elsewhere <- traverse sourceFootprints others
  pure . unlines $
    commentary
      ( "The footprints of "
          ++ sourceNames source
          ++ ", for the names that are theirs alone. A name that is also "
          ++ oneOf "or" (map sourceName others)
          ++ " is not listed."
      )
      ++ ["#"]
      ++ legend source
      ++ [""]
      ++ [name ++ ": " ++ showFootprints fs | (name, fs) <- Map.toList (foldl' Map.difference named elsewhere)]
  where
    others = filter ((/= sourceFile source) . sourceFile) sources

-- | The name of the golden file for the names that only this source has.
onlyFile :: Source -> FilePath
onlyFile source = (dropExtension (sourceFile source) ++ "-only") <.> "txt"

-- | These things, each with its article, as a list in a sentence.
--
-- >>> oneOf "or" ["project field", "install option"]
-- "a project field or an install option"
oneOf :: String -> [String] -> String
oneOf joiner things = case reverse (map withArticle things) of
  [] -> ""
  [one] -> one
  final : others -> intercalate ", " (reverse others) ++ " " ++ joiner ++ " " ++ final
  where
    withArticle thing@(c : _) | c `elem` "aeiou" = "an " ++ thing
    withArticle thing = "a " ++ thing

-- | A paragraph of commentary for a golden file, as lines of a width that
-- suits one.
commentary :: String -> [String]
commentary = map ("# " ++) . reverse . foldl' fit [] . words
  where
    fit (line : rest) word | length line + 1 + length word <= 74 = (line ++ " " ++ word) : rest
    fit rest word = word : rest

-- | The names of a source, grouped by their footprints. Every file has the
-- same groups in the same order, so that two of them can be compared. A
-- group is empty when the source has no name with those footprints.
byFootprints :: Source -> IO String
byFootprints source = do
  named <- sourceFootprints source
  groups <- Set.toList . Set.fromList . concatMap Map.elems <$> traverse sourceFootprints sources
  let grouped = Map.fromListWith (flip (++)) [(fs, [name]) | (name, fs) <- Map.toList named]
  pure . unlines $
    ["# The footprints of " ++ sourceNames source ++ ", with the", "# names grouped by their footprints.", "#"]
      ++ legend source
      ++ [ "#"
         , "# Each of these files has the same groups in the same order. A group is"
         , "# empty when there is no name with those footprints."
         ]
      ++ concat [["", showFootprints fs] ++ map ("  " ++) (Map.findWithDefault [] fs grouped) | fs <- groups]

-- | The names that more than one source has, where the sources do not give
-- the name the same footprints. There is a column for each source.
differences :: IO String
differences = do
  bySource <- traverse sourceFootprints sources
  let names = Set.toList (foldMap Map.keysSet bySource)
      columns name = map (Map.lookup name) bySource
      differ = (> 1) . length . nub . catMaybes
  pure . unlines $
    commentary
      ( "A name can be "
          ++ oneOf "and" (map sourceName sources)
          ++ ". These are the names that do not have the same footprints as each, one name to a line as"
      )
      ++ ["#", "#   name: " ++ intercalate " | " (map sourceName sources), "#"]
      ++ commentary
        "A \"-\" is for a name that is not one of these. A name that has the same footprints as each, or that is only one of them, is not listed."
      ++ ["#"]
      ++ howToUpdate
      ++ [""]
      ++ [ name ++ ": " ++ intercalate " | " (map (maybe "-" showFootprints) (columns name))
         | name <- names
         , differ (columns name)
         ]

-- | What the words in a golden file mean and how to update the file.
legend :: Source -> [String]
legend source =
  [ "# A footprint is a part of the project configuration, ProjectConfig, that"
  , "# a field or an option sets. A \"(none)\" is for an option that sets no"
  , "# part of it. PROG stands for the name of a program, such as ghc."
  , "#"
  ]
    ++ concat [sourceNotes source ++ ["#"] | not (null (sourceNotes source))]
    ++ howToUpdate

howToUpdate :: [String]
howToUpdate =
  [ "# This file is generated. If a test fails and the footprints it found are"
  , "# as intended, update this file with:"
  , "#"
  , "#   cabal test cabal-install:test:unit-tests --test-options='-p OptionFootprints --accept'"
  ]

showFootprints :: [Footprint] -> String
showFootprints [] = "(none)"
showFootprints fs = unwords (map show fs)

-- | The options and fields generated for each known program are kept under
-- one name, with @PROG@ standing for the name of the program. A name is only
-- changed when what is left of it is the name of a program.
--
-- >>> shape "with-ghc"
-- "with-PROG"
--
-- >>> shape "ghc-options"
-- "PROG-options"
--
-- >>> shape "ghc-location"
-- "PROG-location"
--
-- >>> shape "with-compiler"
-- "with-compiler"
--
-- >>> shape "test-options"
-- "test-options"
shape :: String -> String
shape name
  | Just prog <- stripPrefix "with-" name, known prog = "with-PROG"
  | Just prog <- stripSuffix "-options" name, known prog = "PROG-options"
  | Just prog <- stripSuffix "-option" name, known prog = "PROG-option"
  | Just prog <- stripSuffix "-location" name, known prog = "PROG-location"
  | otherwise = name
  where
    known = (`elem` programNames)
    stripSuffix suffix = fmap reverse . stripPrefix (reverse suffix) . reverse

-- | The footprints of the field of this name in a project file. There are
-- none when there is no such field. The names come from the field grammars
-- of the project file parser.
--
-- >>> fieldFootprints "jobs"
-- [BuildOnly]
--
-- >>> fieldFootprints "tests"
-- [LocalPackages]
--
-- The @--enable-documentation@ option sets the local packages and all
-- packages, but the field is one for the local packages.
--
-- >>> fieldFootprints "documentation"
-- [LocalPackages]
--
-- There is no field for @--dry-run@.
--
-- >>> fieldFootprints "dry-run"
-- []
--
-- The fields of the known programs are looked up by their 'shape'.
--
-- >>> fieldFootprints "PROG-options"
-- [LocalPackages]
fieldFootprints :: String -> [Footprint]
fieldFootprints name = maybe [] Set.toList (Map.lookup name fields)

fields :: Map.Map String (Set.Set Footprint)
fields =
  Map.fromListWith
    Set.union
    [ (name, Set.singleton d)
    | (d, names) <-
        [ (Shared, shared)
        , (LocalPackages, localPackages)
        , (BuildOnly, buildOnly)
        , (Packages, filter (`notElem` shared ++ localPackages ++ buildOnly) topLevel)
        ]
    , name <- names
    ]
  where
    shared = known (projectConfigSharedFieldGrammar source)
    localPackages = known (packageConfigFieldGrammar programNames)
    buildOnly = known projectConfigBuildOnlyFieldGrammar
    -- The top level of a project file has the fields of the three grammars
    -- above and fields of its own, which are those for packages.
    topLevel = known (projectConfigFieldGrammar source programNames)
    known = map (shape . BS.unpack) . fieldGrammarKnownFieldList
    source = ProjectConfigPath ("cabal.project" NE.:| [])

-- | The names of the known programs. Each has options and fields of its own.
programNames :: [String]
programNames = map (programName . fst) (knownPrograms defaultProgramDb)

-- | The footprints of these options when given to a nix-style command.
-- 'Nothing' is for options that do not parse.
--
-- The options are parsed to flags, the flags are converted to a project
-- configuration, and each part of it is compared with the same part when
-- no options are given.
--
-- >>> footprints ["--jobs=2"]
-- Just [BuildOnly]
--
-- >>> footprints ["--enable-tests"]
-- Just [LocalPackages]
--
-- >>> footprints ["--project-file=x.project"]
-- Just [Shared]
--
-- An option can leave more than one footprint.
--
-- >>> footprints ["--enable-documentation"]
-- Just [LocalPackages,AllPackages]
--
-- >>> footprints ["--jobs=2", "--enable-tests"]
-- Just [LocalPackages,BuildOnly]
--
-- The @--enable-append@ option is taken but leaves no footprint. It is read
-- from the flags by the configure command and is not converted.
--
-- >>> footprints ["--enable-append"]
-- Just []
--
-- >>> footprints []
-- Just []
--
-- >>> footprints ["--no-such-option"]
-- Nothing
footprints :: [String] -> Maybe [Footprint]
-- Any nix-style command would do here, as they all take the shared options.
footprints args = case commandParseArgs runCommand False args of
  CommandReadyToGo (setter, _) -> Just . Set.toList . flagsFootprints $ setter defaultFlags
  _ -> Nothing

-- | The footprints of these flags of a nix-style command, after the flags
-- are converted to a project configuration.
flagsFootprints :: NixStyleFlags () -> Set.Set Footprint
flagsFootprints = configFootprints . sharedConfig

-- | The footprints on this project configuration. There is one for each
-- part of it that differs from what it is when no options are given.
configFootprints :: ProjectConfig -> Set.Set Footprint
configFootprints config =
  Set.fromList $
    [Shared | differs projectConfigShared]
      ++ [LocalPackages | differs projectConfigLocalPackages]
      ++ [AllPackages | differs projectConfigAllPackages]
      ++ [BuildOnly | differs projectConfigBuildOnly]
      ++ [Packages | differs packages]
      ++ [SpecificPackage | differs projectConfigSpecificPackage]
      ++ [Provenance | differs projectConfigProvenance]
  where
    differs :: Eq a => (ProjectConfig -> a) -> Bool
    differs part = part config /= part base
    packages c = (projectPackages c, projectPackagesOptional c, projectPackagesRepo c, projectPackagesNamed c)
    base = sharedConfig defaultFlags

-- | The project configuration for these flags of a nix-style command and
-- no global options.
sharedConfig :: NixStyleFlags () -> ProjectConfig
sharedConfig flags = commandLineFlagsToProjectConfig defaultGlobalFlags flags mempty

-- | The project configuration for these global flags and no other options.
globalConfig :: GlobalFlags -> ProjectConfig
globalConfig flags = commandLineFlagsToProjectConfig flags defaultFlags mempty

-- | The project configuration for these flags of the install command and
-- no other options.
installConfig :: ClientInstallFlags -> ProjectConfig
installConfig = commandLineFlagsToProjectConfig defaultGlobalFlags defaultFlags

defaultFlags :: NixStyleFlags ()
defaultFlags = defaultNixStyleFlags ()

-- | The footprints of each shared option of the nix-style commands.
sharedFootprints :: IO (Map.Map String (Maybe (Set.Set Footprint)))
sharedFootprints = parsedFootprints sharedConfig defaultFlags (nixStyleOptions (const []) ParseArgs)

-- | The footprints of each global option.
globalFootprints :: IO (Map.Map String (Maybe (Set.Set Footprint)))
globalFootprints =
  parsedFootprints globalConfig defaultGlobalFlags $
    commandOptions (globalCommand ([] :: [Command ()])) ParseArgs

-- | The footprints of each option that only the install command has.
installFootprints :: IO (Map.Map String (Maybe (Set.Set Footprint)))
installFootprints = parsedFootprints installConfig mempty (clientInstallOptions ParseArgs)

-- | The footprints of each of these options as the parser has it, trying
-- each way of giving the option and each sample value it accepts. The flags
-- that an option sets are converted to a project configuration.
--
-- 'Nothing' is for an option that could not be tried, as its reader took
-- none of the sample values or the flags could not be converted after it.
parsedFootprints
  :: (flags -> ProjectConfig)
  -> flags
  -> [OptionField flags]
  -> IO (Map.Map String (Maybe (Set.Set Footprint)))
parsedFootprints convert defaults options =
  Map.fromListWith (<>) <$> traverse changed options
  where
    changed (OptionField name descrs) = do
      found <- catMaybes <$> traverse setterFootprints (concatMap setters descrs)
      pure (shape name, if null found then Nothing else Just (Set.unions found))

    setterFootprints setter =
      either (const Nothing :: SomeException -> Maybe a) Just
        <$> try (evaluate (configFootprints (convert (setter defaults))))

-- | What an option can do to the flags, for each way of giving it and each
-- sample value its reader accepts.
setters :: OptDescr flags -> [flags -> flags]
setters descr = case descr of
  ReqArg _ _ _ reader _ -> withValues reader
  OptArg _ _ _ reader def _ -> def : withValues reader
  ChoiceOpt choices -> [setter | (_, _, setter, _) <- choices]
  BoolOpt _ _ _ set _ -> [set True, set False]
  where
    withValues reader = [setter | value <- sampleValues, Right setter <- [runReadE reader value]]

-- | Values to try for the options that take one. An option accepts the
-- values that suit it and the rest are passed over.
sampleValues :: [String]
sampleValues =
  [ "a"
  , "b"
  , "1"
  , "2"
  , "always"
  , "never"
  , "foo ==1.0"
  , "HEAD"
  , "2020-01-01T00:00:00Z"
  , "Sig=foo-1.0:Impl"
  , "copy"
  , "latest"
  , "oldest"
  , "legacy"
  , "parsec"
  , "modular"
  , "none"
  , "all"
  , "anonymous"
  , "repo:http://example.org/"
  , "repo:/path/to/repo"
  ]
