-- | The footprints of each option shared by the nix-style commands, and
-- whether the project file has a field of the same name with the same
-- footprints.
--
-- An option leaves a 'Footprint' on each part of the project configuration,
-- 'ProjectConfig', that it sets. Between them the footprints cover every
-- field of that record.
--
-- Only the shared options are covered. The global options and the options
-- of one command, such as those of @install@, also set parts of the project
-- configuration and are not looked at.
--
-- = Updating this test
--
-- The footprints are kept in two files in @tests/fixtures/option-footprints@,
-- by option and by footprints. When an option or a field is added or
-- changed, the golden tests fail and show the lines that differ. The files
-- say how to update them.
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

import Distribution.Client.CmdRun (runCommand)
import Distribution.Client.GlobalFlags (defaultGlobalFlags)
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
import Distribution.FieldGrammar (fieldGrammarKnownFieldList)
import Distribution.ReadE (runReadE)
import Distribution.Simple.Command
  ( CommandParse (..)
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
import System.FilePath ((</>))
import Test.Tasty.Golden.Advanced (goldenTest)

tests :: [TestTree]
tests =
  [ testGroup
      "golden"
      [ golden "footprints by option" "by-option.txt" byOption
      , golden "options by footprints" "by-footprints.txt" byFootprints
      ]
  , testCase "every shared option has a sample value" $ do
      found <- parsedFootprints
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

-- | The footprints of an option and of the project file field of the same
-- name.
data Footprints = Footprints
  { onCommandLine :: Maybe [Footprint]
  -- ^ The footprints of the option when given on the command line. 'Nothing'
  -- when there is no shared option of this name.
  , inProjectFile :: Maybe [Footprint]
  -- ^ The footprints of the field of the same name at the top level of a
  -- project file. 'Nothing' when there is no field of this name.
  }
  deriving (Eq, Ord, Show)

-- | The footprints of each shared option and of each project file field, by
-- name.
allFootprints :: IO (Map.Map String Footprints)
allFootprints = do
  found <- parsedFootprints
  let ofOption name ds =
        Footprints
          { onCommandLine = Just (maybe [] Set.toList ds)
          , inProjectFile = Set.toList <$> Map.lookup name fields
          }
      ofField ds = Footprints{onCommandLine = Nothing, inProjectFile = Just (Set.toList ds)}
  pure $ Map.mapWithKey ofOption found <> Map.map ofField (fields `Map.difference` found)

-- | A test that the footprints, rendered this way, are those in the file of
-- this name. A failure shows the lines that differ and how to update the
-- file.
golden :: TestName -> FilePath -> (Map.Map String Footprints -> String) -> TestTree
golden name file render =
  goldenTest
    name
    (BS.unpack <$> BS.readFile path)
    (render <$> allFootprints)
    (\expected actual -> pure (differences (lines expected) (lines actual)))
    (writeFile path)
  where
    path = "tests" </> "fixtures" </> "option-footprints" </> file

    differences expected actual
      | expected == actual = Nothing
      | otherwise =
          Just . unlines $
            ["The footprints found (+) are not those in " ++ path ++ " (-)."]
              ++ map ("- " ++) (filter (`notElem` actual) expected)
              ++ map ("+ " ++) (filter (`notElem` expected) actual)
              ++ ["The file says how to update it."]

-- | One line for each name, with its footprints on the command line and in a
-- project file.
byOption :: Map.Map String Footprints -> String
byOption named =
  unlines $
    [ "# The footprints of each shared option of the nix-style commands and of"
    , "# each project file field, one to a line as"
    , "#"
    , "#   name: on the command line | in a project file"
    , "#"
    ]
      ++ legend
      ++ [""]
      ++ [ name ++ ": " ++ showFootprints c ++ " | " ++ showFootprints f
         | (name, Footprints{onCommandLine = c, inProjectFile = f}) <- Map.toList named
         ]

-- | The names that have each pair of footprints, on the command line and in
-- a project file.
byFootprints :: Map.Map String Footprints -> String
byFootprints named =
  unlines $
    [ "# The shared options of the nix-style commands and the project file"
    , "# fields, grouped by their footprints."
    , "#"
    ]
      ++ legend
      ++ concat
        [ ["", "on the command line: " ++ showFootprints c, "in a project file: " ++ showFootprints f]
          ++ map ("  " ++) names
        | (Footprints{onCommandLine = c, inProjectFile = f}, names) <- Map.toList grouped
        ]
  where
    grouped = Map.fromListWith (flip (++)) [(fps, [name]) | (name, fps) <- Map.toList named]

-- | What the words in the golden files mean and how to update the files.
legend :: [String]
legend =
  [ "# A footprint is a part of the project configuration, ProjectConfig, that"
  , "# the option or field sets. A \"none\" is for an option that sets no part"
  , "# of it and a \"-\" is for no shared option, or no field, of that name."
  , "# PROG stands for the name of a program, such as ghc."
  , "#"
  , "# Only the shared options are covered. A field with a \"-\" may be set by a"
  , "# global option, such as --http-transport, or by an option of one command,"
  , "# such as --installdir of install, or by a shared option of another name,"
  , "# as the constraints field is by --constraint."
  , "#"
  , "# The footprints of a field are those it has at the top level of a project"
  , "# file. The same field in a stanza can set another part."
  , "#"
  , "# This file is generated. If a test fails and the footprints it found are"
  , "# as intended, update this file with:"
  , "#"
  , "#   cabal test cabal-install:test:unit-tests --test-options='-p OptionFootprints --accept'"
  ]

showFootprints :: Maybe [Footprint] -> String
showFootprints Nothing = "-"
showFootprints (Just []) = "none"
showFootprints (Just fs) = unwords (map show fs)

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

-- | The footprints of these flags. There is one for each part of the
-- project configuration that differs from what it is for the default flags,
-- after the flags are converted.
flagsFootprints :: NixStyleFlags () -> Set.Set Footprint
flagsFootprints flags =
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
    config = convert flags
    base = convert defaultFlags
    convert fs = commandLineFlagsToProjectConfig defaultGlobalFlags fs mempty

defaultFlags :: NixStyleFlags ()
defaultFlags = defaultNixStyleFlags ()

-- | The footprints of each shared option as the parser has it, trying each
-- way of giving the option and each sample value it accepts.
--
-- 'Nothing' is for an option that could not be tried, as its reader took
-- none of the sample values or the flags could not be converted after it.
parsedFootprints :: IO (Map.Map String (Maybe (Set.Set Footprint)))
parsedFootprints =
  Map.fromListWith (<>) <$> traverse changed (nixStyleOptions (const []) ParseArgs)
  where
    changed (OptionField name descrs) = do
      found <- catMaybes <$> traverse setterFootprints (concatMap setters descrs)
      pure (shape name, if null found then Nothing else Just (Set.unions found))

    setterFootprints setter =
      either (const Nothing :: SomeException -> Maybe a) Just
        <$> try (evaluate (flagsFootprints (setter defaultFlags)))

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
  ]
