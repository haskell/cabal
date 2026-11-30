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
-- install directories, the store, or program locations; and no unit ids
-- hashed from those. Nodes are keyed by the solver's package ids,
-- so elaboration can find the rest from the solver's plan.
--
-- Packages that can't be built per component, such as those with a @Custom@
-- or @Hooks@ build type, stay whole: the graph mixes component nodes with
-- legacy whole-package nodes.
--
-- Backpack is planned here too, since which instantiations of which
-- components are built is a question of what is built, not of how or where.
-- Every component of a source package is mix-in linked (see
-- "Distribution.Backpack.LinkedComponent"), under a 'ComponentId' made from
-- just its package id and component name ('planComponentId'). A library
-- with holes is an /indefinite/ component, which is only typechecked; each
-- way the plan fills its holes is a separate 'PlanInstantiation' node, which
-- depends on the indefinite component and on the units filling the holes.
-- The components that use an instantiation depend on its node.
module Distribution.Solver.Types.ComponentPlan
  ( -- * The plan
    ComponentPlan
  , ComponentPlanNode (..)
  , PlanNodeKey (..)
  , PlannedComponent (..)
  , PlannedInstantiation (..)
  , PlannedPackage (..)
  , planComponentId
  , packageComponentsInOrder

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

import Control.Monad.State.Strict (State, evalState, gets, modify')
import Data.Bifunctor (bimap)
import Data.Either (fromRight, lefts)
import Data.Map qualified as Map
import Data.Set qualified as Set
import Text.PrettyPrint (Doc)

import Distribution.Backpack
import Distribution.Backpack.ConfiguredComponent
import Distribution.Backpack.FullUnitId (FullDb, FullUnitId (..))
import Distribution.Backpack.LinkedComponent
import Distribution.Backpack.ModuleShape (ModuleShape (..), shapeInstalledPackage)
import Distribution.CabalSpecVersion (CabalSpecVersion (..))
import Distribution.Compat.Graph (Graph, IsNode (..))
import Distribution.Compat.Graph qualified as Graph
import Distribution.Compat.NonEmptySet qualified as NES
import Distribution.Compiler (CompilerInfo)
import Distribution.InstalledPackageInfo qualified as IPI
import Distribution.ModuleName (ModuleName)
import Distribution.Package
import Distribution.PackageDescription
import Distribution.PackageDescription.BuildToolDepends (getAllInternalToolDependencies)
import Distribution.PackageDescription.Configuration (finalizePD)
import Distribution.Pretty (prettyShow)
import Distribution.Solver.Types.ComponentDeps qualified as CD
import Distribution.Solver.Types.InstSolverPackage (InstSolverPackage (..))
import Distribution.Solver.Types.OptionalStanza (OptionalStanza (..), OptionalStanzaSet, optStanzaSetToList)
import Distribution.Solver.Types.ResolverPackage (ResolverPackage (..))
import Distribution.Solver.Types.SolverId (SolverId (..))
import Distribution.Solver.Types.SolverPackage (SolverPackage (..))
import Distribution.Solver.Types.SourcePackage (SourcePackage (..))
import Distribution.System (Platform)
import Distribution.Types.AnnotatedId (AnnotatedId (..))
import Distribution.Types.Component (Component (..), componentBuildInfo, componentName)
import Distribution.Types.ComponentInclude (ci_id)
import Distribution.Types.ComponentRequestedSpec (ComponentRequestedSpec (..))
import Distribution.Types.DependencySatisfaction (DependencySatisfaction (..))
import Distribution.Types.MissingDependency (MissingDependency)
import Distribution.Utils.Generic (ordNub)

-- | The key of a node.
data PlanNodeKey
  = -- | The package the solver chose, and the component of it, or 'Nothing'
    -- for a whole package (a legacy whole-package node, or an installed
    -- unit, which the solver already identifies).
    PlanNodeKey !SolverId !(Maybe ComponentName)
  | -- | An instantiation of a component of a package the solver chose: what
    -- fills each of its holes. The modules are those of the plan's own units,
    -- named by 'planComponentId's (and by installed unit ids, for installed
    -- units), so this is as free of paths as the rest of the plan.
    PlanInstantiationKey !SolverId !ComponentName !(Map ModuleName Module)
  deriving (Eq, Ord, Show, Generic)

-- | A plan of what to build, per component where possible.
type ComponentPlan = Graph ComponentPlanNode

data ComponentPlanNode
  = -- | An installed unit the plan uses.
    PlanPreExisting !SolverId !InstSolverPackage
  | -- | One component of a source package. If it is a library with holes,
    -- this is the indefinite component, which is only typechecked.
    PlanComponent !PlannedComponent
  | -- | A library with holes, with them filled.
    PlanInstantiation !PlannedInstantiation
  | -- | A source package that can only be built whole (see
    -- 'NotPerComponentReason'). Custom and Hooks packages are always
    -- whole; building them per component needs
    -- <https://github.com/haskell/cabal/issues/9986 #9986> and
    -- <https://github.com/haskell/cabal/issues/12538 #12538>.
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
  , plannedComponentConfigured :: !(Maybe ConfiguredComponent)
  -- ^ The component, configured under its 'planComponentId': the units it
  -- includes, with their renamings, and the executables it needs.
  -- 'Nothing' exactly when 'plannedComponentLinked' is.
  , plannedComponentLinked :: !(Maybe LinkedComponent)
  -- ^ The component, mix-in linked, under its 'planComponentId'. Its
  -- includes say which units, instantiated how, it uses, and its shape which
  -- modules it provides and which holes it has. 'Nothing' only when the
  -- package's components depend on each other in a cycle, which is a
  -- 'ComponentCycle' problem.
  , plannedComponentDeps :: ![PlanNodeKey]
  -- ^ The libraries and executables, of this package or others, and the
  -- instantiations of libraries, that it needs.
  , plannedComponentPackageDeps :: ![ComponentName]
  -- ^ The components of its own package that it needs, by its
  -- -depends@, -tool-depends@ and -tools@, which order a
  -- package's components (see 'packageComponentsInOrder').
  }
  deriving (Eq, Show, Generic)

-- | An instantiation of an indefinite library: the library, and the modules
-- that fill its holes.
data PlannedInstantiation = PlannedInstantiation
  { plannedInstantiationPackage :: !SolverId
  , plannedInstantiationComponent :: !ComponentName
  , plannedInstantiationComponentId :: !ComponentId
  -- ^ The 'planComponentId' of the indefinite library.
  , plannedInstantiationWith :: !(Map ModuleName Module)
  -- ^ What fills each hole.
  , plannedInstantiationDeps :: ![PlanNodeKey]
  -- ^ The indefinite library, the units filling its holes, and its own
  -- dependencies, instantiated likewise.
  , plannedInstantiationIncludes :: ![DefUnitId]
  -- ^ The units the library includes, instantiated likewise, in order:
  -- named by the plan's ids, as 'plannedInstantiationWith' is.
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
  , plannedPackageLinked :: !(Map ComponentName (ConfiguredComponent, LinkedComponent))
  -- ^ Its components, configured and mix-in linked as for
  -- 'plannedComponentConfigured' and 'plannedComponentLinked', all but those in a
  -- cycle.
  , plannedPackageComponents :: ![(Component, [ComponentName])]
  -- ^ Its components, each with those of the package it needs, in
  -- dependency order.
  }
  deriving (Eq, Show, Generic)

instance IsNode ComponentPlanNode where
  type Key ComponentPlanNode = PlanNodeKey
  nodeKey (PlanPreExisting sid _) = PlanNodeKey sid Nothing
  nodeKey (PlanComponent c) = PlanNodeKey (plannedComponentPackage c) (Just (componentName (plannedComponent c)))
  nodeKey (PlanInstantiation i) =
    PlanInstantiationKey
      (plannedInstantiationPackage i)
      (plannedInstantiationComponent i)
      (plannedInstantiationWith i)
  nodeKey (PlanWholePackage p) = PlanNodeKey (plannedPackageId p) Nothing
  nodeNeighbors (PlanPreExisting _ ipkg) =
    [ PlanNodeKey sid Nothing
    | sid <- concatMap snd (CD.toList (instSolverPkgLibDeps ipkg) ++ CD.toList (instSolverPkgExeDeps ipkg))
    ]
  nodeNeighbors (PlanComponent c) = plannedComponentDeps c
  nodeNeighbors (PlanInstantiation i) = plannedInstantiationDeps i
  nodeNeighbors (PlanWholePackage p) = plannedPackageDeps p

-- | The 'ComponentId' of a component of a source package in the plan. It is
-- made from the package id and component name alone, so it says nothing
-- about how or where the component is built; elaboration gives each
-- component its real, hashed, id.
planComponentId :: PackageId -> ComponentName -> ComponentId
planComponentId pid cn = mkComponentId (prettyShow pid ++ suffix)
  where
    suffix = case cn of
      CLibName LMainLibName -> ""
      CLibName (LSubLibName n) -> "-lib-" ++ prettyShow n
      CFLibName n -> "-flib-" ++ prettyShow n
      CExeName n -> "-exe-" ++ prettyShow n
      CTestName n -> "-test-" ++ prettyShow n
      CBenchName n -> "-bench-" ++ prettyShow n

-- | The components of a source package of the plan, each with those of
-- the package it needs, in dependency order; 'Nothing' if the plan has no
-- such package.
packageComponentsInOrder :: ComponentPlan -> PackageId -> Maybe [(Component, [ComponentName])]
packageComponentsInOrder plan pid =
  case Graph.lookup (PlanNodeKey (PlannedId pid) Nothing) plan of
    Just (PlanWholePackage p) -> Just (plannedPackageComponents p)
    _ -> case comps of
      [] -> Nothing
      _ -> Just (map (\(Graph.N c _ ds) -> (c, ds)) (Graph.revTopSort (Graph.fromDistinctList comps)))
  where
    comps =
      [ Graph.N (plannedComponent c) (componentName (plannedComponent c)) (plannedComponentPackageDeps c)
      | PlanComponent c <- Graph.toList plan
      , plannedComponentPackage c == PlannedId pid
      ]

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
    -- once; see #9986 and #12538.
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
  | -- | A component of a package can't be configured or mix-in linked, for
    -- the reason given.
    LinkingProblem PackageId ComponentName Doc
  | -- | The components of a package depend on each other in a cycle: these
    -- are the components in cycles.
    ComponentCycle PackageId [ComponentName]
  deriving (Show, Generic)

-- | Make a plan from the solver's plan.
componentPlan
  :: forall loc
   . Bool
  -- ^ Whether per-component builds are enabled at all.
  -> Bool
  -- ^ Whether to explain problems with mix-in linking in detail.
  -> Platform
  -> CompilerInfo
  -> [ResolverPackage loc]
  -- ^ The packages of the solver's plan.
  -> Either (NonEmpty ComponentPlanProblem) ComponentPlan
componentPlan perComponent detailed platform comp pkgs =
  case nonEmpty (finalizeProblems ++ depProblems) of
    Just problems -> Left problems
    Nothing -> case nonEmpty (cycleProblems ++ linkProblems) of
      Just problems -> Left problems
      Nothing ->
        Right . Graph.fromDistinctList $
          [PlanPreExisting (preExistingId ipkg) ipkg | ipkg <- installed]
            ++ concat componentNodes
            ++ Map.elems instantiations
  where
    installed = [ipkg | PreExisting ipkg <- pkgs]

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

    configuredById :: Map PackageId (ConfiguredPackage loc)
    configuredById = Map.fromList [(packageId (cpSolverPackage cp), cp) | cp <- configured]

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

    (componentNodes, instantiations) =
      flip evalState (Map.empty, Map.empty) $ do
        nodes <- traverse planPackage configured
        insts <- gets fst
        return (nodes, insts)

    planPackage :: ConfiguredPackage loc -> InstM [ComponentPlanNode]
    planPackage cp =
      case cpReasons cp of
        Just reasons ->
          return
            [ PlanWholePackage
                PlannedPackage
                  { plannedPackageId = sid
                  , plannedPackageDescription = pd
                  , plannedPackageFlags = solverPkgFlags spkg
                  , plannedPackageStanzas = solverPkgStanzas spkg
                  , plannedPackageReasons = reasons
                  , plannedPackageDeps = ordNub (concatMap (deps cp) (cpComponents cp))
                  , plannedPackageComponents = componentsInOrder cp
                  , plannedPackageLinked =
                      Map.fromList
                        [ (componentName c, l)
                        | c <- cpComponents cp
                        , Just (Right l) <- [Map.lookup (packageId spkg, componentName c) linked]
                        ]
                  }
            ]
        Nothing ->
          for (cpComponents cp) $ \c -> do
            let l = either (const Nothing) Just =<< Map.lookup (packageId spkg, componentName c) linked
            libDeps <- maybe (return (libKeys cp c)) (linkedDeps . snd) l
            return $
              PlanComponent
                PlannedComponent
                  { plannedComponentPackage = sid
                  , plannedComponentHeader = packageHeader pd
                  , plannedComponent = c
                  , plannedComponentFlags = solverPkgFlags spkg
                  , plannedComponentConfigured = fst <$> l
                  , plannedComponentLinked = snd <$> l
                  , plannedComponentDeps = ordNub (libDeps ++ exeKeys cp c)
                  , plannedComponentPackageDeps = packageDeps cp c
                  }
      where
        spkg = cpSolverPackage cp
        pd = cpDescription cp
        sid = PlannedId (packageId spkg)

    -- The components of its own package that a component needs: the
    -- libraries it names in its build-depends, and the executables in its
    -- build-tool-depends and build-tools.
    packageDeps :: ConfiguredPackage loc -> Component -> [ComponentName]
    packageDeps cp c =
      (CExeName <$> getAllInternalToolDependencies pd bi)
        ++ [ CLibName ln
           | Dependency pn _ lns <- targetBuildDepends bi
           , pn == packageName pd
           , ln <- NES.toList lns
           ]
      where
        pd = cpDescription cp
        bi = componentBuildInfo c

    packageGraph :: ConfiguredPackage loc -> Graph (Graph.Node ComponentName Component)
    packageGraph cp = Graph.fromDistinctList [Graph.N c (componentName c) (packageDeps cp c) | c <- cpComponents cp]

    componentsInOrder :: ConfiguredPackage loc -> [(Component, [ComponentName])]
    componentsInOrder = map (\(Graph.N c _ ds) -> (c, ds)) . Graph.revTopSort . packageGraph

    cycleProblems :: [ComponentPlanProblem]
    cycleProblems =
      [ ComponentCycle (packageId (cpSolverPackage cp)) cns
      | cp <- configured
      , let cns = [cn | Graph.N _ cn _ <- concat (Graph.cycles (packageGraph cp))]
      , not (null cns)
      ]

    -- The keys of what a component needs: the libraries it names in its
    -- build-depends and the executables in its build-tool-depends, of its
    -- own package or of the packages the solver chose for them.
    depKeys :: ConfiguredPackage loc -> Component -> Either ComponentPlanProblem [PlanNodeKey]
    depKeys cp c = traverse (uncurry key) (depNames cp c)
      where
        spkg = cpSolverPackage cp
        key pn cn = case depSolverId cp c pn cn of
          Just sid' -> Right (componentKey sid' cn)
          Nothing -> Left (NoSolverChoice (packageId spkg) (componentName c) pn)

    -- The same, split into libraries and executables, once 'depProblems'
    -- is known to be empty.
    libKeys, exeKeys :: ConfiguredPackage loc -> Component -> [PlanNodeKey]
    libKeys cp c = [k | (pn, cn@CLibName{}) <- depNames cp c, Just sid' <- [depSolverId cp c pn cn], let k = componentKey sid' cn]
    exeKeys cp c = [k | (pn, cn@CExeName{}) <- depNames cp c, Just sid' <- [depSolverId cp c pn cn], let k = componentKey sid' cn]

    depNames :: ConfiguredPackage loc -> Component -> [(PackageName, ComponentName)]
    depNames _ c = libDeps ++ exeDeps
      where
        bi = componentBuildInfo c
        libDeps =
          [ (pn, CLibName ln)
          | Dependency pn _ lns <- targetBuildDepends bi
          , ln <- NES.toList lns
          ]
        exeDeps =
          [ (pn, CExeName en)
          | ExeDependency pn en _ <- buildToolDepends bi
          ]

    -- The package the solver chose for a dependency of a component on a
    -- library or executable of it, or the component's own package. The
    -- solver chooses for library and executable dependencies separately, and
    -- may choose different versions of one package for each (#5409).
    depSolverId :: ConfiguredPackage loc -> Component -> PackageName -> ComponentName -> Maybe SolverId
    depSolverId cp c pn cn
      | pn == packageName spkg = Just (PlannedId (packageId spkg))
      | otherwise = Map.lookup pn (byName (solverDeps cp c cn))
      where
        spkg = cpSolverPackage cp
        byName sids = Map.fromList [(packageName sid', sid') | sid' <- sids]

    -- The packages the solver chose for a component's dependencies on
    -- executables, or on libraries (and anything else).
    solverDeps :: ConfiguredPackage loc -> Component -> ComponentName -> [SolverId]
    solverDeps cp c = \case
      CExeName{} -> sel solverPkgExeDeps
      _ -> sel solverPkgLibDeps
      where
        sel f = CD.select (== CD.componentNameToComponent (componentName c)) (f (cpSolverPackage cp))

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

    ----------------------------------------------------------------------
    -- Mix-in linking

    -- Every component of every source package, mix-in linked, whether its
    -- package is built per component or whole (whose libraries' shapes its
    -- dependents need). 'Left' 'Nothing' is a component that wasn't linked
    -- because it depends, perhaps indirectly, on a cycle of components,
    -- which is reported as a 'ComponentCycle' instead.
    linked :: Map (PackageId, ComponentName) (Either (Maybe Doc) (ConfiguredComponent, LinkedComponent))
    linked = foldl' link Map.empty (Graph.revTopSort linkGraph)

    linkProblems :: [ComponentPlanProblem]
    linkProblems =
      [ LinkingProblem pid cn doc
      | ((pid, cn), Left (Just doc)) <- Map.toList linked
      ]

    -- The components of the source packages, with the components of source
    -- packages that they include, to link them in order.
    linkGraph :: Graph (Graph.Node (PackageId, ComponentName) (ConfiguredPackage loc, Component))
    linkGraph =
      Graph.fromDistinctList
        [ Graph.N
          (cp, c)
          (packageId (cpSolverPackage cp), componentName c)
          [ (pid, cn)
          | (pn, cn) <- depNames cp c
          , Just (PlannedId pid) <- [depSolverId cp c pn cn]
          ]
        | cp <- configured
        , c <- cpComponents cp
        ]

    inCycle :: Set (PackageId, ComponentName)
    inCycle = Set.fromList [nodeKey n | ns <- Graph.cycles linkGraph, n <- ns]

    link
      :: Map (PackageId, ComponentName) (Either (Maybe Doc) (ConfiguredComponent, LinkedComponent))
      -> Graph.Node (PackageId, ComponentName) (ConfiguredPackage loc, Component)
      -> Map (PackageId, ComponentName) (Either (Maybe Doc) (ConfiguredComponent, LinkedComponent))
    link done (Graph.N (cp, c) k _)
      | k `Set.member` inCycle = Map.insert k (Left Nothing) done
      | otherwise = Map.insert k (linkComponent done cp c) done

    linkComponent
      :: Map (PackageId, ComponentName) (Either (Maybe Doc) (ConfiguredComponent, LinkedComponent))
      -> ConfiguredPackage loc
      -> Component
      -> Either (Maybe Doc) (ConfiguredComponent, LinkedComponent)
    linkComponent done cp c = do
      cc <-
        first' Just $
          toConfiguredComponent pd (planComponentId pid (componentName c)) libMap exeMap c
      shapes <- fmap Map.fromList . for (cc_includes cc) $ \incl ->
        case Map.lookup (ci_id incl) installedShapes of
          Just s -> Right (ci_id incl, s)
          Nothing -> case Map.lookup (ci_id incl) sourceComponents of
            Just k -> case Map.lookup k done of
              Just (Right (_, lc)) -> Right (ci_id incl, (lc_uid lc, lc_shape lc))
              _ -> Left Nothing
            Nothing -> Left Nothing
      lc <- first' Just $ toLinkedComponent detailed False installedDb pid shapes cc
      return (cc, lc)
      where
        pd = cpDescription cp
        pid = packageId (cpSolverPackage cp)
        sel f = CD.select (== CD.componentNameToComponent (componentName c)) (f (cpSolverPackage cp))
        self = ccMapEntry (PlannedId pid)
        -- As in elaboration: libraries from the library dependencies, and
        -- executables from the executable dependencies or, failing those,
        -- the library dependencies (#5412).
        libMap = Map.unionsWith Map.union (self : map ccMapEntry (sel solverPkgLibDeps))
        exeMap = Map.unionsWith const (self : map ccMapEntry (sel solverPkgExeDeps ++ sel solverPkgLibDeps))

    -- What a package provides to 'toConfiguredComponent': its components'
    -- ids, by package and component name.
    ccMapEntry :: SolverId -> ConfiguredComponentMap
    ccMapEntry (PlannedId pid)
      | Just cp <- Map.lookup pid configuredById =
          Map.singleton
            (packageName pid)
            ( Map.fromList
                [ (cn, AnnotatedId{ann_id = planComponentId pid cn, ann_pid = pid, ann_cname = cn})
                | c <- cpComponents cp
                , let cn = componentName c
                ]
            )
    ccMapEntry (PreExistingId _ uid)
      | Just ipi <- Map.lookup uid installedByUnitId =
          Map.singleton
            (packageName ipi)
            ( Map.singleton
                (IPI.sourceComponentName ipi)
                AnnotatedId
                  { ann_id = IPI.installedComponentId ipi
                  , ann_pid = packageId ipi
                  , ann_cname = IPI.sourceComponentName ipi
                  }
            )
    ccMapEntry _ = Map.empty

    installedByUnitId :: Map UnitId IPI.InstalledPackageInfo
    installedByUnitId = Map.fromList [(installedUnitId ipkg, instSolverPkgIPI ipkg) | ipkg <- installed]

    -- The shapes of installed units, by component id.
    installedShapes :: Map ComponentId (OpenUnitId, ModuleShape)
    installedShapes =
      Map.fromList
        [ (cid, (IndefFullUnitId cid (Map.fromList [(r, OpenModuleVar r) | r <- Set.toList (modShapeRequires shape)]), shape))
        | ipkg <- installed
        , let ipi = instSolverPkgIPI ipkg
              cid = IPI.installedComponentId ipi
              shape = shapeInstalledPackage ipi
        ]

    -- What the installed instantiated units are instantiations of.
    installedDb :: FullDb
    installedDb def_uid =
      case Map.lookup (unDefUnitId def_uid) installedByUnitId of
        Just ipi -> FullUnitId (IPI.installedComponentId ipi) (Map.fromList (IPI.instantiatedWith ipi))
        Nothing -> error ("componentPlan: unknown installed unit " ++ prettyShow def_uid)

    -- The components of source packages, by their 'planComponentId'.
    sourceComponents :: Map ComponentId (PackageId, ComponentName)
    sourceComponents =
      Map.fromList
        [ (planComponentId pid cn, (pid, cn))
        | cp <- configured
        , let pid = packageId (cpSolverPackage cp)
        , c <- cpComponents cp
        , let cn = componentName c
        ]

    -- The node of the unit with a component id: an installed unit, a
    -- component, or the whole package a component is built in.
    cidKey :: ComponentId -> Maybe PlanNodeKey
    cidKey cid
      | Just (pid, cn) <- Map.lookup cid sourceComponents = Just (componentKey (PlannedId pid) cn)
      | otherwise = Map.lookup cid installedCidKeys

    installedCidKeys :: Map ComponentId PlanNodeKey
    installedCidKeys =
      Map.fromList
        [ (IPI.installedComponentId (instSolverPkgIPI ipkg), PlanNodeKey (preExistingId ipkg) Nothing)
        | ipkg <- installed
        ]

    installedUidKeys :: Map UnitId PlanNodeKey
    installedUidKeys =
      Map.fromList
        [ (installedUnitId ipkg, PlanNodeKey (preExistingId ipkg) Nothing)
        | ipkg <- installed
        ]

    ----------------------------------------------------------------------
    -- Instantiation
    --
    -- This follows what elaboration did (and, as of writing, still does)
    -- in 'instantiateInstallPlan', minus everything about paths.

    -- What a linked component needs, from the units it includes: for a
    -- definite component, its includes instantiated; for an indefinite
    -- one, the indefinite units it includes, and those of its includes that
    -- are definite even so (#5634).
    linkedDeps :: LinkedComponent -> InstM [PlanNodeKey]
    linkedDeps lc =
      fmap catMaybes . for (map ci_id (lc_includes lc ++ lc_sig_includes lc)) $ \case
        uid@(IndefFullUnitId cid _)
          | not (Set.null (openUnitIdFreeHoles uid)) -> return (cidKey cid)
        uid -> snd <$> substUnitId Map.empty uid

    -- Instantiate a unit, closing it with a substitution for its holes,
    -- and add the nodes of the instantiations this needs to the plan.
    substUnitId :: Map ModuleName Module -> OpenUnitId -> InstM (DefUnitId, Maybe PlanNodeKey)
    substUnitId _ (DefiniteUnitId uid) = (,) uid <$> uidKey uid
    substUnitId subst (IndefFullUnitId cid insts) = do
      insts' <- traverse (substModule subst) insts
      instantiate cid insts'

    substModule :: Map ModuleName Module -> OpenModule -> InstM Module
    substModule subst (OpenModuleVar m) =
      return (Map.findWithDefault (error "componentPlan: non-closing substitution") m subst)
    substModule subst (OpenModule uid m) = do
      (uid', _) <- substUnitId subst uid
      return (Module uid' m)

    instantiate :: ComponentId -> Map ModuleName Module -> InstM (DefUnitId, Maybe PlanNodeKey)
    instantiate cid insts
      | not (Map.null insts)
      , Just k@(pid, cn) <- Map.lookup cid sourceComponents
      , not (PlannedId pid `Set.member` wholePackages)
      , Just (Right (_, lc)) <- Map.lookup k linked = do
          let key = PlanInstantiationKey (PlannedId pid) cn insts
          seen <- gets (Map.member key . fst)
          unless seen $ do
            -- Recorded before its dependencies are worked out, which may
            -- refer to it; replaced once they are.
            record key (inst pid cn [] [])
            incs <- for (map ci_id (lc_includes lc)) (substUnitId insts)
            let incDeps = map snd incs
            fillers <- for [u | Module u _ <- Map.elems insts] uidKey
            let selfKey = componentKey (PlannedId pid) cn
                exes = maybe [] (\cp -> exeKeys cp (componentOf cp cn)) (Map.lookup pid configuredById)
            record key (inst pid cn (ordNub (selfKey : catMaybes incDeps ++ catMaybes fillers ++ exes)) (map fst incs))
          return (def_uid, Just key)
      | otherwise = return (def_uid, cidKey cid)
      where
        def_uid = mkDefUnitId cid insts
        record key i =
          modify' (bimap (Map.insert key (PlanInstantiation i)) (Map.insert (unDefUnitId def_uid) key))
        inst pid cn ds is =
          PlannedInstantiation
            { plannedInstantiationPackage = PlannedId pid
            , plannedInstantiationComponent = cn
            , plannedInstantiationComponentId = cid
            , plannedInstantiationWith = insts
            , plannedInstantiationDeps = ds
            , plannedInstantiationIncludes = is
            }

    -- The node of a definite unit: an installed unit, a component without
    -- holes, or an instantiation already made.
    uidKey :: DefUnitId -> InstM (Maybe PlanNodeKey)
    uidKey u
      | Just k <- Map.lookup uid installedUidKeys = return (Just k)
      | Just k <- Map.lookup uid sourceUidKeys = return (Just k)
      | otherwise = gets (Map.lookup uid . snd)
      where
        uid = unDefUnitId u

    -- The components of source packages, by the unit id they have when
    -- they have no holes.
    sourceUidKeys :: Map UnitId PlanNodeKey
    sourceUidKeys =
      Map.fromList
        [ (newSimpleUnitId cid, componentKey (PlannedId pid) cn)
        | (cid, (pid, cn)) <- Map.toList sourceComponents
        ]

    componentOf :: ConfiguredPackage loc -> ComponentName -> Component
    componentOf cp cn =
      fromMaybe (error "componentPlan: no such component") $
        find ((== cn) . componentName) (cpComponents cp)

    first' :: (a -> b) -> Either a c -> Either b c
    first' f = either (Left . f) Right

-- | Making instantiations: the nodes made so far, and the unit ids of the
-- instantiations among them.
type InstM = State (Map PlanNodeKey ComponentPlanNode, Map UnitId PlanNodeKey)
