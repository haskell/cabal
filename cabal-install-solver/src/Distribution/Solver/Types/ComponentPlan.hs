{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeFamilies #-}

-- | A plan of what to build, per component, that says nothing about how or
-- where anything is built.
--
-- It sits between the solver's plan, which is per package, and the
-- elaborated plan: it knows the components and the dependencies between them,
-- and nothing about the machine or the project's layout. No paths at all:
-- not where sources are, nor build directories such as -newstyle@,
-- install directories, the store, or program locations; and no unit ids,
-- which are hashed from those. Nodes are keyed by the solver's package ids,
-- so elaboration can find the rest from the solver's plan.
--
-- Packages that can't be built per component, such as those with a @Custom@
-- or @Hooks@ build type, stay whole: the graph mixes component nodes with
-- legacy whole-package nodes.
module Distribution.Solver.Types.ComponentPlan
  ( -- * The plan
    ComponentPlan
  , ComponentPlanNode (..)
  , PlanNodeKey (..)
  , PlannedComponent (..)
  , PlannedPackage (..)

    -- * Packages built whole
  , NotPerComponentReason (..)
  , NotPerComponentBuildType (..)
  , notPerComponentReasons
  , whyNotPerComponent

    -- * Making a plan
  , componentPlan
  , ComponentPlanProblem (..)
  ) where

import Distribution.Solver.Compat.Prelude
import Prelude ()

import Data.Either (fromRight, lefts)
import Data.Map qualified as Map
import Data.Set qualified as Set

import Distribution.CabalSpecVersion (CabalSpecVersion (..))
import Distribution.Compat.Graph (Graph, IsNode (..))
import Distribution.Compat.Graph qualified as Graph
import Distribution.Compat.NonEmptySet qualified as NES
import Distribution.Compiler (CompilerInfo)
import Distribution.Package
import Distribution.PackageDescription
import Distribution.PackageDescription.Configuration (finalizePD)
import Distribution.Solver.Types.ComponentDeps qualified as CD
import Distribution.Solver.Types.InstSolverPackage (InstSolverPackage (..))
import Distribution.Solver.Types.OptionalStanza (OptionalStanza (..), OptionalStanzaSet, optStanzaSetToList)
import Distribution.Solver.Types.ResolverPackage (ResolverPackage (..))
import Distribution.Solver.Types.SolverId (SolverId (..))
import Distribution.Solver.Types.SolverPackage (SolverPackage (..))
import Distribution.Solver.Types.SourcePackage (SourcePackage (..))
import Distribution.System (Platform)
import Distribution.Types.Component (Component (..), componentBuildInfo, componentName)
import Distribution.Types.ComponentRequestedSpec (ComponentRequestedSpec (..))
import Distribution.Types.DependencySatisfaction (DependencySatisfaction (..))
import Distribution.Types.MissingDependency (MissingDependency)
import Distribution.Utils.Generic (ordNub)

-- | The key of a node: the package the solver chose, and the component of it,
-- or 'Nothing' for a whole package (a legacy whole-package node, or an
-- installed unit, which the solver already identifies).
data PlanNodeKey = PlanNodeKey !SolverId !(Maybe ComponentName)
  deriving (Eq, Ord, Show, Generic)

-- | A plan of what to build, per component where possible.
type ComponentPlan = Graph ComponentPlanNode

data ComponentPlanNode
  = -- | An installed unit the plan uses.
    PlanPreExisting !SolverId !InstSolverPackage
  | -- | One component of a source package.
    PlanComponent !PlannedComponent
  | -- | A source package that can only be built whole.
    PlanWholePackage !PlannedPackage
  deriving (Eq, Show, Generic)

-- | One component of a source package, configured for the plan's flags and
-- stanzas.
data PlannedComponent = PlannedComponent
  { plannedComponentPackage :: !SolverId
  , plannedComponentHeader :: !PackageHeader
  , plannedComponent :: !Component
  -- ^ The component, which carries its name.
  , plannedComponentFlags :: !FlagAssignment
  , plannedComponentDeps :: ![PlanNodeKey]
  -- ^ The libraries and executables, of this package or others, that it
  -- needs.
  }
  deriving (Eq, Show, Generic)

-- | A source package that is built whole, with all its components.
data PlannedPackage = PlannedPackage
  { plannedPackageId :: !SolverId
  , plannedPackageDescription :: !PackageDescription
  , plannedPackageFlags :: !FlagAssignment
  , plannedPackageStanzas :: !OptionalStanzaSet
  , plannedPackageReasons :: !(NonEmpty NotPerComponentReason)
  -- ^ Why it can't be built per component.
  , plannedPackageDeps :: ![PlanNodeKey]
  }
  deriving (Eq, Show, Generic)

instance IsNode ComponentPlanNode where
  type Key ComponentPlanNode = PlanNodeKey
  nodeKey (PlanPreExisting sid _) = PlanNodeKey sid Nothing
  nodeKey (PlanComponent c) = PlanNodeKey (plannedComponentPackage c) (Just (componentName (plannedComponent c)))
  nodeKey (PlanWholePackage p) = PlanNodeKey (plannedPackageId p) Nothing
  nodeNeighbors (PlanPreExisting _ ipkg) =
    [ PlanNodeKey sid Nothing
    | sid <- concatMap snd (CD.toList (instSolverPkgLibDeps ipkg) ++ CD.toList (instSolverPkgExeDeps ipkg))
    ]
  nodeNeighbors (PlanComponent c) = plannedComponentDeps c
  nodeNeighbors (PlanWholePackage p) = plannedPackageDeps p

-- | Why did we fall-back to a per-package build, instead of using
-- a per-component build?
data NotPerComponentReason
  = -- | The build-type does not support per-component builds.
    CuzBuildType !NotPerComponentBuildType
  | -- | The Cabal spec version is too old for per-component builds.
    CuzCabalSpecVersion
  | -- | There are no buildable components, so we fall-back to a per-package
    -- build for error-reporting purposes.
    CuzNoBuildableComponents
  | -- | The user passed @--disable-per-component@.
    CuzDisablePerComponent
  deriving (Eq, Show, Generic)

data NotPerComponentBuildType
  = CuzConfigureBuildType
  | CuzCustomBuildType
  | CuzHooksBuildType
  deriving (Eq, Show, Generic)

instance Binary NotPerComponentBuildType
instance Structured NotPerComponentBuildType

instance Binary NotPerComponentReason
instance Structured NotPerComponentReason

-- | Display the reason we had to fall-back to a per-package build instead
-- of a per-component build.
whyNotPerComponent :: NotPerComponentReason -> String
whyNotPerComponent = \case
  CuzBuildType bt ->
    "build-type is " ++ case bt of
      CuzConfigureBuildType -> "Configure"
      CuzCustomBuildType -> "Custom"
      CuzHooksBuildType -> "Hooks"
  CuzCabalSpecVersion -> "cabal-version is less than 1.8"
  CuzNoBuildableComponents -> "there are no buildable components"
  CuzDisablePerComponent -> "you passed --disable-per-component"

-- | Why a package can't be built per component, if it can't.
notPerComponentReasons
  :: Bool
  -- ^ Whether per-component builds are enabled at all.
  -> PackageDescription
  -> [Component]
  -- ^ The components that would be built.
  -> [NotPerComponentReason]
notPerComponentReasons perComponent pd comps =
  cuzBuildType ++ cuzSpec ++ cuzLength ++ cuzFlag
  where
    -- Custom and Hooks setups configure and build the whole package at
    -- once; see #9986.
    cuzBuildType = case buildType (packageHeader pd) of
      Custom -> [CuzBuildType CuzCustomBuildType]
      Hooks -> [CuzBuildType CuzHooksBuildType]
      _ -> []
    -- cabal-format versions prior to 1.8 have different build-depends
    -- semantics (#4121).
    cuzSpec
      | specVersion (packageHeader pd) >= CabalSpecV1_8 = []
      | otherwise = [CuzCabalSpecVersion]
    -- A package with no components would vanish from the graph, so keep it
    -- whole, if only to report errors about it.
    cuzLength
      | null comps = [CuzNoBuildableComponents]
      | otherwise = []
    cuzFlag
      | perComponent = []
      | otherwise = [CuzDisablePerComponent]

-- | A source package of the solver's plan, finalized for its flags and
-- stanzas.
data ConfiguredPackage loc = ConfiguredPackage
  { cpSolverPackage :: SolverPackage loc
  , cpDescription :: PackageDescription
  , cpComponents :: [Component]
  , cpReasons :: Maybe (NonEmpty NotPerComponentReason)
  -- ^ Why it is built whole, if it is.
  }

-- | Why the solver's plan can't be made into a component plan.
data ComponentPlanProblem
  = -- | The solver's flags and stanzas leave the package with these
    -- dependencies unsatisfiable, so its conditionals can't be resolved.
    UnfinalizablePackage PackageId [MissingDependency]
  | -- | A component of a package depends on a package that the solver chose
    -- nothing for.
    NoSolverChoice PackageId ComponentName PackageName
  deriving (Show, Generic)

-- | Make a plan from the solver's plan.
componentPlan
  :: forall loc
   . Bool
  -- ^ Whether per-component builds are enabled at all.
  -> Platform
  -> CompilerInfo
  -> [ResolverPackage loc]
  -- ^ The packages of the solver's plan.
  -> Either (NonEmpty ComponentPlanProblem) ComponentPlan
componentPlan perComponent platform comp pkgs =
  case nonEmpty (finalizeProblems ++ depProblems) of
    Just problems -> Left problems
    Nothing ->
      Right . Graph.fromDistinctList $
        [PlanPreExisting (preExistingId ipkg) ipkg | PreExisting ipkg <- pkgs]
          ++ concatMap planPackage configured
  where
    (finalizeProblems, configured) =
      partitionEithers [configure spkg | Configured spkg <- pkgs]

    depProblems = lefts [depKeys cp c | cp <- configured, c <- cpComponents cp]

    -- Each source package, finalized once for the solver's flags and
    -- stanzas, with its components and whether it's built whole.
    configure :: SolverPackage loc -> Either ComponentPlanProblem (ConfiguredPackage loc)
    configure spkg =
      case finalizePD
        (solverPkgFlags spkg)
        (stanzasSpec (solverPkgStanzas spkg))
        (const Satisfied)
        platform
        comp
        []
        (srcpkgDescription (solverPkgSource spkg)) of
        Left missing -> Left (UnfinalizablePackage (packageId spkg) missing)
        Right (pd, _) ->
          let comps = enabledComponents (packageComponents pd) (stanzasSpec (solverPkgStanzas spkg))
           in Right
                ConfiguredPackage
                  { cpSolverPackage = spkg
                  , cpDescription = pd
                  , cpComponents = comps
                  , cpReasons = nonEmpty (notPerComponentReasons perComponent pd comps)
                  }

    wholePackages :: Set SolverId
    wholePackages =
      Set.fromList
        [ PlannedId (packageId (cpSolverPackage cp))
        | cp <- configured
        , isJust (cpReasons cp)
        ]

    -- Only called once 'depProblems' is empty, so 'depKeys' succeeds.
    deps :: ConfiguredPackage loc -> Component -> [PlanNodeKey]
    deps cp c = fromRight [] (depKeys cp c)

    planPackage :: ConfiguredPackage loc -> [ComponentPlanNode]
    planPackage cp =
      case cpReasons cp of
        Just reasons ->
          [ PlanWholePackage
              PlannedPackage
                { plannedPackageId = sid
                , plannedPackageDescription = pd
                , plannedPackageFlags = solverPkgFlags spkg
                , plannedPackageStanzas = solverPkgStanzas spkg
                , plannedPackageReasons = reasons
                , plannedPackageDeps = ordNub (concatMap (deps cp) (cpComponents cp))
                }
          ]
        Nothing ->
          [ PlanComponent
            PlannedComponent
              { plannedComponentPackage = sid
              , plannedComponentHeader = packageHeader pd
              , plannedComponent = c
              , plannedComponentFlags = solverPkgFlags spkg
              , plannedComponentDeps = deps cp c
              }
          | c <- cpComponents cp
          ]
      where
        spkg = cpSolverPackage cp
        pd = cpDescription cp
        sid = PlannedId (packageId spkg)

    -- The keys of what a component needs: the libraries it names in its
    -- build-depends and the executables in its build-tool-depends, of its
    -- own package or of the packages the solver chose for them.
    depKeys :: ConfiguredPackage loc -> Component -> Either ComponentPlanProblem [PlanNodeKey]
    depKeys cp c = traverse (uncurry key) (libDeps ++ exeDeps)
      where
        spkg = cpSolverPackage cp
        self = packageName spkg
        bi = componentBuildInfo c
        solverDeps sel = CD.select (== CD.componentNameToComponent (componentName c)) (sel spkg)
        byName = Map.fromList [(packageName sid', sid') | sid' <- solverDeps solverPkgLibDeps ++ solverDeps solverPkgExeDeps]
        libDeps =
          [ (pn, CLibName ln)
          | Dependency pn _ lns <- targetBuildDepends bi
          , ln <- NES.toList lns
          ]
        exeDeps =
          [ (pn, CExeName en)
          | ExeDependency pn en _ <- buildToolDepends bi
          ]
        key pn cn
          | pn == self = Right (componentKey (PlannedId (packageId spkg)) cn)
          | Just sid' <- Map.lookup pn byName = Right (componentKey sid' cn)
          | otherwise = Left (NoSolverChoice (packageId spkg) (componentName c) pn)

    -- A dependency on a component points at the component's node, or at
    -- its package's node if the package is installed or built whole.
    componentKey :: SolverId -> ComponentName -> PlanNodeKey
    componentKey sid@PreExistingId{} _ = PlanNodeKey sid Nothing
    componentKey sid cn
      | sid `Set.member` wholePackages = PlanNodeKey sid Nothing
      | otherwise = PlanNodeKey sid (Just cn)

    preExistingId :: InstSolverPackage -> SolverId
    preExistingId ipkg = PreExistingId (packageId ipkg) (installedUnitId ipkg)

    stanzasSpec :: OptionalStanzaSet -> ComponentRequestedSpec
    stanzasSpec stanzas =
      ComponentRequestedSpec
        { testsRequested = TestStanzas `elem` optStanzaSetToList stanzas
        , benchmarksRequested = BenchStanzas `elem` optStanzaSetToList stanzas
        }
