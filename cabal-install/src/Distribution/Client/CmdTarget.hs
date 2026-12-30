{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Distribution.Client.CmdTarget
  ( targetCommand
  , targetAction
  ) where

import Distribution.Client.Compat.Prelude
import Prelude ()

import qualified Data.Map as Map
import Distribution.Client.CmdBuild (selectComponentTarget, selectPackageTargets)
import Distribution.Client.CmdErrorMessages
import Distribution.Client.InstallPlan
import qualified Distribution.Client.InstallPlan as InstallPlan
import Distribution.Client.NixStyleOptions
  ( NixStyleFlags (..)
  , defaultNixStyleFlags
  , nixStyleOptions
  )
import Distribution.Client.ProjectOrchestration
import Distribution.Client.ProjectPlanning
import Distribution.Client.Setup
  ( ConfigFlags (..)
  , GlobalFlags
  )
import Distribution.Client.TargetProblem
  ( TargetProblem'
  )
import Distribution.Client.Utils.Json ((.=))
import qualified Distribution.Client.Utils.Json as Json
import Distribution.Client.Version (cabalInstallVersion)
import Distribution.Package
import Distribution.ReadE (ReadE (ReadE))
import Distribution.Simple.Command
  ( CommandUI (..)
  , OptionField
  , ShowOrParseArgs
  , option
  , reqArg
  , usageAlternatives
  )
import Distribution.Simple.Flag (Flag, flagToList, fromFlagOrDefault, toFlag)
import Distribution.Simple.Utils
  ( noticeDoc
  , safeHead
  , withOutputMarker
  , wrapText
  )
import Distribution.Verbosity
  ( defaultVerbosityHandles
  , mkVerbosity
  , normal
  , verboseStderr
  , verbosityFlags
  )
import Text.PrettyPrint
import qualified Text.PrettyPrint as Pretty

-------------------------------------------------------------------------------
-- Command
-------------------------------------------------------------------------------

targetCommand :: CommandUI (NixStyleFlags TargetFlags)
targetCommand =
  CommandUI
    { commandName = "v2-target"
    , commandSynopsis = "Target a subset of all targets."
    , commandUsage = usageAlternatives "v2-target" ["[TARGETS]"]
    , commandDescription =
        Just . const . render $
          vcat
            [ intro
            , vcat $ punctuate (text "\n") [targetForms, ctypes, Pretty.empty]
            , caution
            , unique
            ]
    , commandNotes = Just $ \pname -> render (examples pname) ++ "\n"
    , commandDefaultFlags = defaultNixStyleFlags defaultTargetFlags
    , commandOptions = nixStyleOptions targetOptions
    }
  where
    intro =
      text . wrapText $
        "Discover targets in a project for use with other commands taking [TARGETS].\n\n"
          ++ "This command, like many others, takes [TARGETS]. Taken together, these will"
          ++ " select for a set of targets in the project. When none are supplied, the"
          ++ " command acts as if 'all' was supplied."
          ++ " Targets in the returned subset are shown sorted and fully-qualified."

    targetForms =
      vcat
        [ text "A [TARGETS] item can be one of these target forms:"
        , nest 1 . vcat $
            (char '-' <+>)
              <$> [ text "a package target (e.g. [pkg:]package)"
                  , text "a component target (e.g. [package:][ctype:]component)"
                  , text "all packages (e.g. all)"
                  , text "components of a particular type (e.g. package:ctypes or all:ctypes)"
                  , text "a module target: (e.g. [package:][ctype:]module)"
                  , text "a filepath target: (e.g. [package:][ctype:]filepath)"
                  ]
        ]

    ctypes =
      vcat
        [ text "The ctypes, in short form and (long form), can be one of:"
        , nest 1 . vcat $
            (char '-' <+>)
              <$> [ "libs" <+> parens "libraries"
                  , "exes" <+> parens "executables"
                  , "tests"
                  , "benches" <+> parens "benchmarks"
                  , "flibs" <+> parens "foreign-libraries"
                  ]
        ]

    caution =
      text . wrapText $
        "WARNING: For a package, all, module or filepath target, cabal target [TARGETS] \
        \ will only show 'libs' and 'exes' of the [TARGETS] by default. To also show \
        \ tests and benchmarks, enable them with '--enable-tests' and \
        \ '--enable-benchmarks'."

    unique =
      text . wrapText $
        "NOTE: For commands expecting a unique TARGET, a fully-qualified target is the safe \
        \ way to go but it may be convenient to type out a shorter TARGET. For example, if the \
        \ set of 'cabal target all:exes' has one item then 'cabal list-bin all:exes' will \
        \ work too."

    examples pname =
      vcat
        [ text "Examples" Pretty.<> colon
        , nest 2 $
            vcat
              [ vcat
                  [ text pname <+> text "v2-target all"
                  , nest 2 $ text "Targets of the package in the current directory or all packages in the project"
                  ]
              , vcat
                  [ text pname <+> text "v2-target pkgname"
                  , nest 2 $ text "Targets of the package named pkgname in the project"
                  ]
              , vcat
                  [ text pname <+> text "v2-target ./pkgfoo"
                  , nest 2 $ text "Targets of the package in the ./pkgfoo directory"
                  ]
              , vcat
                  [ text pname <+> text "v2-target cname"
                  , nest 2 $ text "Targets of the component named cname in the project"
                  ]
              , vcat
                  [ text pname <+> text "v2-target all --output-format=json"
                  , nest 2 $ text "Targets as JSON, with the unit of plan.json that each one is in"
                  ]
              ]
        ]

-------------------------------------------------------------------------------
-- Flags
-------------------------------------------------------------------------------

data TargetOutputFormat
  = Text
  | JSON
  deriving (Eq, Show, Enum, Bounded)

newtype TargetFlags = TargetFlags
  { targetOutputFormat :: Flag TargetOutputFormat
  }

defaultTargetFlags :: TargetFlags
defaultTargetFlags = TargetFlags{targetOutputFormat = mempty}

targetOutputFormatString :: TargetOutputFormat -> String
targetOutputFormatString = \case
  Text -> "text"
  JSON -> "json"

targetOptions :: ShowOrParseArgs -> [OptionField TargetFlags]
targetOptions _ =
  [ option
      []
      ["output-format"]
      "Output format of the targets"
      targetOutputFormat
      (\v flags -> flags{targetOutputFormat = v})
      ( reqArg
          (intercalate "|" $ map targetOutputFormatString formats)
          (ReadE parseFormat)
          (map targetOutputFormatString . flagToList)
      )
  ]
  where
    formats = [minBound .. maxBound]
    parseFormat s =
      maybe (Left $ "Cannot parse the output format '" ++ s ++ "'") (Right . toFlag) $
        find ((== s) . targetOutputFormatString) formats

-------------------------------------------------------------------------------
-- Action
-------------------------------------------------------------------------------

targetAction :: NixStyleFlags TargetFlags -> [String] -> GlobalFlags -> IO ()
targetAction flags@NixStyleFlags{..} ts globalFlags = do
  ProjectBaseContext
    { distDirLayout
    , cabalDirLayout
    , projectConfig
    , localPackages
    , localConfigPackages
    } <-
    establishProjectBaseContext verbosity cliConfig OtherCommand

  (_, elaboratedPlan, _, _, _) <-
    rebuildInstallPlan
      verbosity
      distDirLayout
      cabalDirLayout
      projectConfig
      localPackages
      localConfigPackages
      Nothing

  targetSelectors <-
    either (reportTargetSelectorProblems verbosity) return
      =<< readTargetSelectors localPackages Nothing targetStrings

  targets :: TargetsMap <-
    either (reportBuildTargetProblems verbosity) return $
      resolveTargetsFromSolver
        selectPackageTargets
        selectComponentTarget
        elaboratedPlan
        Nothing
        targetSelectors

  let targetForms = fullyQualifiedTargets targets elaboratedPlan
  case outputFormat of
    Text -> printTargetForms verbosity targetStrings targets (map fst targetForms)
    JSON ->
      putStr . withOutputMarker (verbosityFlags verbosity) $
        Json.encodeToString (targetsToJson targetForms) ++ "\n"
  where
    outputFormat = fromFlagOrDefault Text (targetOutputFormat extraFlags)
    verbosity =
      mkVerbosity defaultVerbosityHandles . logTo $
        fromFlagOrDefault normal (configVerbosity configFlags)
    -- Messages such as "Resolving dependencies..." go to stderr, so that
    -- stdout has only the JSON.
    logTo = case outputFormat of
      Text -> id
      JSON -> verboseStderr
    targetStrings = if null ts then ["all"] else ts
    cliConfig =
      commandLineFlagsToProjectConfig
        globalFlags
        flags
        mempty

reportBuildTargetProblems :: Verbosity -> [TargetProblem'] -> IO a
reportBuildTargetProblems verbosity = reportTargetProblems verbosity "target"

-- | The fully-qualified form of each target, sorted, with the unit that it is
-- in. The components of a package that is built as a whole, such as one with
-- @build-type: Custom@, are all in the same unit.
fullyQualifiedTargets :: TargetsMap -> ElaboratedInstallPlan -> [(String, UnitId)]
fullyQualifiedTargets targets elaboratedPlan =
  sort $
    catMaybes
      [ (\x -> (targetForm ct x, u)) <$> pkg
      | (u, xs) <- Map.toAscList targets
      , let pkg = safeHead $ filter ((== u) . elabUnitId) localPkgs
      , (ct, _) <- xs
      ]
  where
    localPkgs =
      [x | Configured x@ElaboratedConfiguredPackage{elabLocalToProject = True} <- InstallPlan.toList elaboratedPlan]

    targetForm ct x =
      let pkgId@PackageIdentifier{pkgName = n} = elabPkgSourceId x
       in render $ pretty n Pretty.<> colon Pretty.<> text (showComponentTarget pkgId ct)

printTargetForms :: Verbosity -> [String] -> TargetsMap -> [String] -> IO ()
printTargetForms verbosity targetStrings targets targetForms =
  noticeDoc verbosity $
    vcat
      [ text "Fully qualified target forms" Pretty.<> colon
      , nest 1 $ vcat [text "-" <+> text tf | tf <- targetForms]
      , found
      ]
  where
    found =
      let n = length targets
          t = if n == 1 then "target" else "targets"
          query = intercalate ", " targetStrings
       in text "Found" <+> int n <+> text t <+> text "matching" <+> text query Pretty.<> char '.'

targetsToJson :: [(String, UnitId)] -> Json.Value
targetsToJson targetForms =
  Json.object
    [ "cabal-version" .= Json.String (prettyShow cabalInstallVersion)
    , "targets"
        .= Json.Array
          [ Json.object
            [ "target" .= Json.String target
            , "unit-id" .= Json.String (prettyShow unitId)
            ]
          | (target, unitId) <- targetForms
          ]
    ]
