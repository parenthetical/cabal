-- | What a build backend does once cabal has a plan. The toolchain stays
-- in "Distribution.Client.BuildBackend", since planning imports it and
-- can't depend on the building code.
module Distribution.Client.BuildBackend.Operations
  ( BuildBackendOperations (..)
  , buildBackendOperations
  , hostBuildBackend
  , programBuildBackend
  ) where

import Distribution.Client.Compat.Prelude
import Prelude ()

import Distribution.Client.BuildBackend.Types (BuildBackend (..))
import Distribution.Client.DistDirLayout (DistDirLayout, StoreDirLayout)
import Distribution.Client.ProjectBuilding (rebuildTargets)
import Distribution.Client.ProjectBuilding.BuildBackend (buildUnitsWithBackend)
import Distribution.Client.ProjectBuilding.Types (BuildOutcomes, BuildStatusMap)
import Distribution.Client.ProjectConfig.Types (BuildTimeSettings (..), ProjectConfig)
import Distribution.Client.ProjectPlanning.Types (ElaboratedInstallPlan, ElaboratedSharedConfig)

import qualified Data.Map as Map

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
      -> IO BuildOutcomes
  -- ^ Build the plan's units that aren't up to date.
  }

buildBackendOperations :: BuildBackend -> BuildBackendOperations
buildBackendOperations HostBuildBackend = hostBuildBackend
buildBackendOperations (ProgramBuildBackend backend) = programBuildBackend backend

-- | cabal's own per-unit phases.
hostBuildBackend :: BuildBackendOperations
hostBuildBackend =
  BuildBackendOperations
    { buildBackendBuild = \verbosity projectConfig distDirLayout storeDirLayout plan shared buildStatus buildSettings ->
        rebuildTargets verbosity projectConfig distDirLayout storeDirLayout plan shared buildStatus Map.empty buildSettings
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
        rebuildTargets verbosity projectConfig distDirLayout storeDirLayout plan shared buildStatus installedFilesByUnit buildSettings
    }
