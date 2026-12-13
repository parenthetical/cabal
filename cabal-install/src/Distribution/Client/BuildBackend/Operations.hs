{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

-- | What a build backend does once cabal has a plan. The toolchain stays
-- in "Distribution.Client.BuildBackend", since planning imports it and
-- can't depend on the building code.
module Distribution.Client.BuildBackend.Operations
  ( BuildBackendOperations (..)
  , BuildBackendResult
  , projectBuildBackendResultWithoutBuilding
  , buildBackendOperations
  , hostBuildBackend
  , programBuildBackend
  ) where

import Distribution.Client.Compat.Prelude
import Prelude ()

import Distribution.Client.BuildBackend.Types (BuildBackend (..))
import Distribution.Client.DistDirLayout (DistDirLayout (..), StoreDirLayout)
import Distribution.Client.Errors (CabalInstallException (BuildBackendMissingExecutable))
import qualified Distribution.Client.InstallPlan as InstallPlan
import qualified Distribution.Compat.Graph as Graph
import Distribution.Client.ProjectBuilding (rebuildTargets, rebuildTargetsDryRun, runBuildBackendTargets)
import Distribution.Client.ProjectBuilding.BuildBackend
  ( BuildBackendEnvironment
  , BuildBackendPurpose
  , PackageDatabaseAnswer (..)
  , buildUnitsWithBackend
  , noBuildBackendEnvironment
  , readBuildBackendPackageDatabase
  , readBuildBackendUnitEnvironment
  )
import Distribution.Client.ProjectBuilding.Types (BuildOutcomes, BuildStatus (..), BuildStatusMap)
import Distribution.Client.ProjectConfig.Types (BuildTimeSettings (..), ProjectConfig)
import Distribution.Client.ProjectPlanOutput
  ( GhcEnvironmentPackages (..)
  , PostBuildProjectStatus
  , ghcEnvironmentFileLibraryCandidates
  , hostGhcEnvironmentPackages
  )
import Distribution.Client.ProjectPlanning (ComponentPlan, binDirectoryFor, projectInstallDirTemplates)
import Distribution.Client.ProjectPlanning.Types (ComponentTarget (..), ElaboratedComponent (..), ElaboratedConfiguredPackage (..), ElaboratedInstallPlan, ElaboratedPackageOrComponent (..), ElaboratedSharedConfig (..), elabRequiresRegistration)
import Distribution.Package (UnitId, packageId)
import qualified Distribution.PackageDescription as PD
import Distribution.Simple.BuildPaths (exeExtension, stubName)
import Distribution.Simple.Compiler (PackageDBX (GlobalPackageDB, SpecificPackageDB))
import qualified Distribution.Simple.InstallDirs as InstallDirs
import Distribution.Simple.Utils (dieWithException, noticeNoWrap)
import Distribution.Types.ComponentName (ComponentName (..))
import Distribution.Types.ComponentNameOf (componentNameOfUnqual, mkComponentNameOf)
import Distribution.Types.UnqualComponentName (UnqualComponentName, unUnqualComponentName)

import qualified Data.Map as Map
import System.Directory (canonicalizePath, doesFileExist)
import System.FilePath ((<.>), (</>))

-- | What a build leaves for the other operations. cabal only passes it
-- back to them.
data BuildBackendResult
  = HostBuildBackendResult
  | -- | A directory with a link to each unit's installed files, by unit id.
    -- It's the result that @build-units@ returned, or the result link when
    -- nothing was built.
    ProgramBuildBackendResult FilePath

-- | The result of the backend's latest build, for a dry run.
projectBuildBackendResultWithoutBuilding :: BuildBackend -> DistDirLayout -> BuildBackendResult
projectBuildBackendResultWithoutBuilding HostBuildBackend _ = HostBuildBackendResult
projectBuildBackendResultWithoutBuilding (ProgramBuildBackend _) distDirLayout =
  ProgramBuildBackendResult (distBuildBackendResultLink distDirLayout)

data BuildBackendOperations = BuildBackendOperations
  { buildBackendStatus
      :: DistDirLayout
      -> StoreDirLayout
      -> InstallDirs.InstallDirTemplates
      -> ElaboratedSharedConfig
      -> ElaboratedInstallPlan
      -> IO BuildStatusMap
  -- ^ What building the plan would do, for the dry run and the list of
  -- units that cabal prints before building.
  , buildBackendBuild
      :: Verbosity
      -> ProjectConfig
      -> DistDirLayout
      -> StoreDirLayout
      -> ComponentPlan
      -> ElaboratedInstallPlan
      -> ElaboratedSharedConfig
      -> BuildStatusMap
      -> BuildTimeSettings
      -> IO (BuildOutcomes, BuildBackendResult)
  -- ^ Build the plan's units that aren't up to date, and run their tests,
  -- benchmarks, repl and haddock.
  , buildBackendEnvironment
      :: Verbosity
      -> BuildBackendResult
      -> DistDirLayout
      -> ComponentPlan
      -> ElaboratedInstallPlan
      -> ElaboratedSharedConfig
      -> BuildBackendPurpose
      -> UnitId
      -> IO BuildBackendEnvironment
  -- ^ The artifacts and environment in which cabal runs a unit's tests,
  -- benchmarks or repl on the host.
  , buildBackendGhcEnvironment
      :: Verbosity
      -> BuildBackendResult
      -> DistDirLayout
      -> StoreDirLayout
      -> ElaboratedInstallPlan
      -> ElaboratedSharedConfig
      -> PostBuildProjectStatus
      -> FilePath
      -> IO GhcEnvironmentPackages
  -- ^ The package databases and libraries of the project's GHC environment
  -- file. A database that the backend makes is kept alive by a link at the
  -- given path, next to the file.
  , buildBackendExecutable
      :: Verbosity
      -> BuildBackendResult
      -> DistDirLayout
      -> StoreDirLayout
      -> ElaboratedSharedConfig
      -> ElaboratedConfiguredPackage
      -> UnqualComponentName
      -> IO FilePath
  -- ^ The path of a unit's executable, test suite or benchmark.
  , buildBackendExecutablePathsNeedBuild :: Bool
  -- ^ Whether 'buildBackendExecutable' needs a build's result, so that
  -- @list-bin@ builds its target first.
  }

buildBackendOperations :: BuildBackend -> BuildBackendOperations
buildBackendOperations HostBuildBackend = hostBuildBackend
buildBackendOperations (ProgramBuildBackend backend) = programBuildBackend backend

-- | cabal's own per-unit phases.
hostBuildBackend :: BuildBackendOperations
hostBuildBackend =
  BuildBackendOperations
    { buildBackendStatus = rebuildTargetsDryRun
    , buildBackendBuild = \verbosity projectConfig distDirLayout storeDirLayout _ plan shared buildStatus buildSettings ->
        (,HostBuildBackendResult)
          <$> rebuildTargets verbosity projectConfig distDirLayout storeDirLayout plan shared buildStatus buildSettings
    , buildBackendEnvironment = \_ _ _ _ _ _ _ _ -> return noBuildBackendEnvironment
    , buildBackendGhcEnvironment = \_ _ distDirLayout storeDirLayout plan shared postBuildStatus _ ->
        return (hostGhcEnvironmentPackages distDirLayout (Just storeDirLayout) shared plan postBuildStatus)
    , buildBackendExecutable = \_ _ distDirLayout storeDirLayout shared elab component ->
        let executable = unUnqualComponentName component
         in return (binDirectoryFor distDirLayout (Just storeDirLayout) shared elab executable </> executable)
    , buildBackendExecutablePathsNeedBuild = False
    }

-- A detailed-0.9 test runs its generated stub, not an executable with the
-- suite's name.
buildBackendExecutableName :: ElaboratedConfiguredPackage -> UnqualComponentName -> FilePath
buildBackendExecutableName elab component =
  case Map.lookup testSuiteName (PD.testSuites (PD.packageComponents (elabPkgDescription elab))) of
    Just suite
      | PD.TestSuiteLibV09{} <- PD.testInterface suite -> stubName testSuiteName
    _ -> unUnqualComponentName component
  where
    testSuiteName = mkComponentNameOf (unUnqualComponentName component)

-- | The program that CABAL_BUILD_BACKEND names. See
-- "Distribution.Client.ProjectBuilding.BuildBackend". cabal doesn't
-- keep state about the program's builds, so every build runs the program.
programBuildBackend :: FilePath -> BuildBackendOperations
programBuildBackend backend = operations
  where
    operations =
      BuildBackendOperations
        { buildBackendStatus = \_ _ _ _ plan -> return (Map.fromList (map planUnitStatus (InstallPlan.toList plan)))
        , buildBackendBuild = \verbosity projectConfig distDirLayout _ componentPlan plan shared _ buildSettings -> do
            installDirTemplates <- projectInstallDirTemplates projectConfig
            let latestResult = ProgramBuildBackendResult (distBuildBackendResultLink distDirLayout)
            if buildSettingOnlyDownload buildSettings
              then return (Map.empty, latestResult)
              else do
                result <-
                  maybe latestResult ProgramBuildBackendResult
                    <$> buildUnitsWithBackend verbosity distDirLayout backend componentPlan plan shared
                noticeBuiltExecutables verbosity result shared plan
                outcomes <-
                  runBuildBackendTargets
                    verbosity
                    distDirLayout
                    installDirTemplates
                    plan
                    shared
                    buildSettings
                    (buildBackendEnvironment operations verbosity result distDirLayout componentPlan plan shared)
                    (programExecutable verbosity result shared)
                return (outcomes, result)
        , buildBackendEnvironment = \verbosity result distDirLayout componentPlan plan shared purpose unitId ->
            readBuildBackendUnitEnvironment verbosity distDirLayout backend (programResult result) componentPlan plan shared purpose unitId
        , buildBackendGhcEnvironment = \verbosity result distDirLayout _ plan shared postBuildStatus databaseLink -> do
            let candidates = ghcEnvironmentFileLibraryCandidates postBuildStatus
                globalUnits = [Graph.nodeKey planUnit | planUnit@(InstallPlan.PreExisting _) <- candidates]
                builtUnits =
                  [ elabUnitId elab
                  | planUnit <- candidates
                  , elab <- case planUnit of
                      InstallPlan.PreExisting _ -> []
                      InstallPlan.Installed elab -> [elab]
                      InstallPlan.Configured elab -> [elab]
                  , elabRequiresRegistration elab
                  ]
            if null builtUnits
              then return (GhcEnvironmentPackages [GlobalPackageDB] globalUnits)
              else do
                PackageDatabaseAnswer{packageDatabasePath, packageDatabaseUnits} <-
                  readBuildBackendPackageDatabase verbosity distDirLayout backend (programResult result) plan shared builtUnits databaseLink
                return
                  GhcEnvironmentPackages
                    { ghcEnvironmentPackageDbs = [GlobalPackageDB, SpecificPackageDB packageDatabasePath]
                    , ghcEnvironmentUnits = globalUnits ++ packageDatabaseUnits
                    }
        , buildBackendExecutable = \verbosity result _ _ shared elab component ->
            programExecutable verbosity result shared elab component
        , buildBackendExecutablePathsNeedBuild = True
        }
    programExecutable verbosity result shared elab component = do
      let executable =
            programResult result </> prettyShow (elabUnitId elab) </> "bin"
              </> buildBackendExecutableName elab component <.> exeExtension (pkgConfigPlatform shared)
      exists <- doesFileExist executable
      unless exists $ dieWithException verbosity $ BuildBackendMissingExecutable backend executable
      canonicalizePath executable
    planUnitStatus planUnit =
      ( Graph.nodeKey planUnit
      , case planUnit of
          InstallPlan.PreExisting _ -> BuildStatusPreExisting
          InstallPlan.Installed _ -> BuildStatusInstalled
          InstallPlan.Configured _ -> BuildStatusBuildBackend
      )
    -- The executables are only in the backend's result, not in the dist
    -- directory, so the output names where each target went.
    noticeBuiltExecutables verbosity result shared plan =
      for_
        [ (elab, componentName, component)
        | InstallPlan.Configured elab <- InstallPlan.toList plan
        , ComponentTarget componentName _ <- elabBuildTargets elab
        , buildsComponent elab componentName
        , Just component <- [executableComponent componentName]
        ]
        $ \(elab, componentName, component) -> do
          executable <- programExecutable verbosity result shared elab component
          noticeNoWrap verbosity $
            "Built " ++ prettyShow (packageId elab) ++ ":" ++ prettyShow componentName ++ " at " ++ executable
    -- Planning gives every unit of a package with reverse executable
    -- dependencies a target for the executable named after the package,
    -- and a component's build ignores targets of other components.
    buildsComponent elab componentName = case elabPkgOrComp elab of
      ElabPackage _ -> True
      ElabComponent component -> compComponentName component == Just componentName
    executableComponent = \case
      CExeName name -> Just (componentNameOfUnqual name)
      CTestName name -> Just (componentNameOfUnqual name)
      CBenchName name -> Just (componentNameOfUnqual name)
      _ -> Nothing
    programResult (ProgramBuildBackendResult path) = path
    programResult HostBuildBackendResult = error "programBuildBackend: the host backend's result"
