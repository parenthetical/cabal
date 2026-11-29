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
import Distribution.Client.ProjectBuilding (rebuildTargets)
import Distribution.Client.ProjectBuilding.BuildBackend (buildUnitsWithBackend)
import Distribution.Client.ProjectBuilding.Types (BuildOutcomes, BuildStatusMap)
import Distribution.Client.ProjectConfig.Types (BuildTimeSettings (..), ProjectConfig)
import Distribution.Client.ProjectPlanning (binDirectoryFor)
import Distribution.Client.ProjectPlanning.Types (ElaboratedConfiguredPackage (..), ElaboratedInstallPlan, ElaboratedSharedConfig (..))
import Distribution.Simple.BuildPaths (exeExtension)
import Distribution.Simple.Utils (dieWithException)
import Distribution.Client.Errors (CabalInstallException (BuildBackendMissingExecutable))
import Distribution.Types.UnqualComponentName (UnqualComponentName, unUnqualComponentName)

import qualified Data.Map as Map
import System.Directory (canonicalizePath, doesFileExist)
import System.FilePath ((<.>), (</>))

-- | What a build leaves for the other operations. cabal only passes it
-- back to them.
data BuildBackendResult
  = HostBuildBackendResult
  | -- | The link that keeps the outputs of the program's build. Its
    -- target has a link to each unit's installed files, by unit id.
    ProgramBuildBackendResult FilePath

-- | The result of the backend's latest build, for a dry run.
projectBuildBackendResultWithoutBuilding :: BuildBackend -> DistDirLayout -> BuildBackendResult
projectBuildBackendResultWithoutBuilding HostBuildBackend _ = HostBuildBackendResult
projectBuildBackendResultWithoutBuilding (ProgramBuildBackend _) distDirLayout =
  ProgramBuildBackendResult (distBuildBackendResultLink distDirLayout)

data BuildBackendOperations = BuildBackendOperations
  { buildBackendBuild
      :: Verbosity
      -> ProjectConfig
      -> DistDirLayout
      -> StoreDirLayout
      -> ElaboratedInstallPlan
      -> ElaboratedSharedConfig
      -> BuildStatusMap
      -> BuildTimeSettings
      -> IO (BuildOutcomes, BuildBackendResult)
  -- ^ Build the plan's units that aren't up to date.
  , buildBackendExecutable
      :: Verbosity
      -> BuildBackendResult
      -> DistDirLayout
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
    { buildBackendBuild = \verbosity projectConfig distDirLayout storeDirLayout plan shared buildStatus buildSettings ->
        (,HostBuildBackendResult)
          <$> rebuildTargets verbosity projectConfig distDirLayout storeDirLayout plan shared buildStatus Map.empty buildSettings
    , buildBackendExecutable = \_ _ distDirLayout shared elab component ->
        let executable = unUnqualComponentName component
         in return (binDirectoryFor distDirLayout shared elab executable </> executable)
    , buildBackendExecutablePathsNeedBuild = False
    }

-- | The program that CABAL_BUILD_BACKEND names. See
-- "Distribution.Client.ProjectBuilding.BuildBackend".
programBuildBackend :: FilePath -> BuildBackendOperations
programBuildBackend backend =
  BuildBackendOperations
    { buildBackendBuild = \verbosity projectConfig distDirLayout storeDirLayout plan shared buildStatus buildSettings -> do
        installedFilesByUnit <-
          if buildSettingOnlyDownload buildSettings
            then return Map.empty
            else buildUnitsWithBackend verbosity distDirLayout storeDirLayout backend plan shared
        outcomes <- rebuildTargets verbosity projectConfig distDirLayout storeDirLayout plan shared buildStatus installedFilesByUnit buildSettings
        return (outcomes, ProgramBuildBackendResult (distBuildBackendResultLink distDirLayout))
    , buildBackendExecutable = \verbosity result _ shared elab component -> do
        let resultLink = case result of
              ProgramBuildBackendResult link -> link
              HostBuildBackendResult -> error "programBuildBackend: the host backend's result"
            executable =
              resultLink </> prettyShow (elabUnitId elab) </> "bin"
                </> unUnqualComponentName component <.> exeExtension (pkgConfigPlatform shared)
        exists <- doesFileExist executable
        unless exists $ dieWithException verbosity $ BuildBackendMissingExecutable backend executable
        canonicalizePath executable
    , buildBackendExecutablePathsNeedBuild = True
    }
