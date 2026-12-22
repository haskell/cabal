-- | The footprints of each option shared by the nix-style commands, and
-- whether the project file has a field of the same name with the same
-- footprints.
--
-- Four fields of the project configuration, 'ProjectConfig', are records of
-- settings. An option leaves a 'Footprint' on each of these that it sets.
-- The other fields are not looked at.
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

tests :: [TestTree]
tests =
  [ testCase "every shared option has the footprints expected" $ do
      found <- parsedFootprints
      let actual =
            [ (name, Footprints{onCommandLine = maybe [] Set.toList ds, inProjectFile = fieldFootprints name})
            | (name, ds) <- Map.toList found
            ]
          expected = sort [(name, fps) | (fps, names) <- expectedFootprints, name <- names]
      assertEqual "" expected actual
  , testCase "every shared option has a sample value" $ do
      found <- parsedFootprints
      assertEqual "" [] [name | (name, Nothing) <- Map.toList found]
  , testCase "every field of the project file has an option" $
      assertEqual "" fieldsWithoutOption . filter (`notElem` sharedOptionNames) $
        Map.keys fields
  , testGroup "examples" $
      [ testCase (unwords args) $ assertEqual "" expected (footprints args)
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
  where
    sharedOptionNames = map (shape . optionName) (nixStyleOptions (const []) ParseArgs)

-- | The mark an option leaves on the project configuration, named for the
-- one of its four fields of settings that the option sets.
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
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The footprints of an option and of the project file field of the same
-- name.
data Footprints = Footprints
  { onCommandLine :: [Footprint]
  -- ^ The footprints of the option when given on the command line.
  , inProjectFile :: [Footprint]
  -- ^ The footprints of the field of the same name in a project file. There
  -- are none when there is no such field.
  }
  deriving (Eq, Ord, Show)

-- | The shared options expected to have each pair of footprints.
expectedFootprints :: [(Footprints, [String])]
expectedFootprints =
  [
    ( Footprints{onCommandLine = [], inProjectFile = []}
    ,
      [ "append"
      , "backup"
      , "force-reinstalls"
      ]
    )
  ,
    ( Footprints{onCommandLine = [BuildOnly], inProjectFile = []}
    ,
      [ "dependencies-only"
      , "dry-run"
      , "keep-temp-files"
      , "only-dependencies"
      , "only-download"
      ]
    )
  ,
    ( Footprints{onCommandLine = [BuildOnly], inProjectFile = [BuildOnly]}
    ,
      [ "build-log"
      , "build-summary"
      , "build-timings"
      , "jobs"
      , "keep-going"
      , "offline"
      , "remote-build-reporting"
      , "report-planning-failure"
      , "semaphore"
      , "verbose"
      ]
    )
  ,
    ( Footprints{onCommandLine = [LocalPackages], inProjectFile = []}
    ,
      [ "PROG-option"
      , "benchmark-option"
      , "configure-option"
      , "test-option"
      ]
    )
  ,
    ( Footprints{onCommandLine = [LocalPackages], inProjectFile = [LocalPackages]}
    ,
      [ "PROG-options"
      , "benchmark-options"
      , "benchmarks"
      , "build-info"
      , "coverage"
      , "debug-info"
      , "executable-dynamic"
      , "executable-profiling"
      , "executable-static"
      , "executable-stripping"
      , "extra-framework-dirs"
      , "extra-include-dirs"
      , "extra-lib-dirs"
      , "extra-lib-dirs-static"
      , "flags"
      , "haddock-all"
      , "haddock-base-url"
      , "haddock-benchmarks"
      , "haddock-contents-location"
      , "haddock-css"
      , "haddock-executables"
      , "haddock-for-hackage"
      , "haddock-hscolour-css"
      , "haddock-html-location"
      , "haddock-output-dir"
      , "haddock-resources-dir"
      , "haddock-tests"
      , "library-bytecode"
      , "library-coverage"
      , "library-for-ghci"
      , "library-profiling"
      , "library-profiling-detail"
      , "library-stripping"
      , "library-vanilla"
      , "optimization"
      , "profiling"
      , "profiling-detail"
      , "profiling-shared"
      , "program-prefix"
      , "program-suffix"
      , "relocatable"
      , "run-tests"
      , "shared"
      , "split-objs"
      , "split-sections"
      , "static"
      , "test-fail-when-no-test-suites"
      , "test-keep-tix-files"
      , "test-log"
      , "test-machine-log"
      , "test-options"
      , "test-show-details"
      , "test-wrapper"
      , "tests"
      ]
    )
  ,
    ( Footprints{onCommandLine = [LocalPackages, AllPackages], inProjectFile = []}
    ,
      [ "with-PROG"
      ]
    )
  ,
    ( Footprints{onCommandLine = [LocalPackages, AllPackages], inProjectFile = [LocalPackages]}
    ,
      [ "documentation"
      , "extra-prog-path"
      , "haddock-hoogle"
      , "haddock-html"
      , "haddock-hyperlink-source"
      , "haddock-internal"
      , "haddock-quickjump"
      , "haddock-use-unicode"
      ]
    )
  ,
    ( Footprints{onCommandLine = [Shared], inProjectFile = []}
    ,
      [ "constraint"
      , "package-db"
      , "preference"
      , "project-file-parser"
      ]
    )
  ,
    ( Footprints{onCommandLine = [Shared], inProjectFile = [Shared]}
    ,
      [ "allow-boot-library-installs"
      , "allow-newer"
      , "allow-older"
      , "bindir"
      , "builddir"
      , "bytecodelibdir"
      , "cabal-lib-version"
      , "compiler"
      , "count-conflicts"
      , "datadir"
      , "datasubdir"
      , "doc-index-file"
      , "docdir"
      , "dynlibdir"
      , "fine-grained-conflicts"
      , "haddockdir"
      , "htmldir"
      , "ignore-project"
      , "independent-goals"
      , "index-state"
      , "libdir"
      , "libexecdir"
      , "libexecsubdir"
      , "libsubdir"
      , "max-backjumps"
      , "minimize-conflict-set"
      , "per-component"
      , "prefer-oldest"
      , "prefer-version"
      , "prefix"
      , "project-dir"
      , "project-file"
      , "reject-unconstrained-dependencies"
      , "reorder-goals"
      , "solver"
      , "strong-flags"
      , "sysconfdir"
      , "with-compiler"
      , "with-hc-pkg"
      , "write-ghc-environment-files"
      ]
    )
  ]

-- | The fields of the project file that are not the name of an option.
--
-- The @PROG-location@ field is the @--with-PROG@ option under another name.
fieldsWithoutOption :: [String]
fieldsWithoutOption =
  [ "PROG-location"
  , "active-repositories"
  , "configure-options"
  , "constraints"
  , "env"
  , "extra-prog-path-shared-only"
  , "haddock-foreign-libraries"
  , "haddock-index-location"
  , "haddock-keep-temp-files"
  , "http-transport"
  , "ignore-expiry"
  , "install-method"
  , "installdir"
  , "lib"
  , "logs-dir"
  , "multi-repl"
  , "overwrite-policy"
  , "package-dbs"
  , "package-env"
  , "preferences"
  , "remote-repo-cache"
  , "store-dir"
  , "symlink-bindir"
  ]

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
        [ (Shared, known (projectConfigSharedFieldGrammar source))
        , (LocalPackages, known (packageConfigFieldGrammar programNames))
        , (BuildOnly, known projectConfigBuildOnlyFieldGrammar)
        ]
    , name <- names
    ]
  where
    known = map (shape . BS.unpack) . fieldGrammarKnownFieldList
    source = ProjectConfigPath ("cabal.project" NE.:| [])

-- | The names of the known programs. Each has options and fields of its own.
programNames :: [String]
programNames = map (programName . fst) (knownPrograms defaultProgramDb)

-- | The footprints of these options when given to a nix-style command.
-- 'Nothing' is for options that do not parse.
--
-- The options are parsed to flags, the flags are converted to a project
-- configuration, and each of its four fields of settings is compared with
-- the same field when no options are given.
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
footprints args = case commandParseArgs runCommand False args of
  CommandReadyToGo (setter, _) -> Just . Set.toList . flagsFootprints $ setter defaultFlags
  _ -> Nothing

-- | The footprints of these flags. There is one for each of the four fields
-- of settings of the project configuration that differs from what it is for
-- the default flags, after the flags are converted.
flagsFootprints :: NixStyleFlags () -> Set.Set Footprint
flagsFootprints flags =
  Set.fromList $
    [Shared | projectConfigShared config /= projectConfigShared base]
      ++ [LocalPackages | projectConfigLocalPackages config /= projectConfigLocalPackages base]
      ++ [AllPackages | projectConfigAllPackages config /= projectConfigAllPackages base]
      ++ [BuildOnly | projectConfigBuildOnly config /= projectConfigBuildOnly base]
  where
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
        <$> try (evaluate (force' (flagsFootprints (setter defaultFlags))))

    force' ds = length (show ds) `seq` ds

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
