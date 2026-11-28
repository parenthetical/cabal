-- | What each build backend does. A project always has one: the host
-- backend, which is cabal's own per-unit phases, or a program from
-- CABAL_BUILD_BACKEND ("Distribution.Client.ProjectBuilding.BuildBackend").
module Distribution.Client.BuildBackend
  ( module Distribution.Client.BuildBackend.Types
  , projectBuildBackend
  , buildBackendCompilerDescription
  , configureBuildBackendCompiler
  , buildBackendPkgConfigDb
  , buildBackendGlobalPackages
  , buildBackendStoreDirectory
  , buildBackendInplaceUnitsDirectory
  , buildUnitsWithBuildBackend
  , buildBackendUnitEnvironment
  ) where

import Distribution.Client.Compat.Prelude
import Prelude ()

import Distribution.Client.BuildBackend.Host (configureHostCompiler, getPkgConfigDb)
import Distribution.Client.BuildBackend.Types
import Distribution.Client.DistDirLayout (DistDirLayout (..), StoreDirLayout)
import Distribution.Client.ProjectBuilding.BuildBackend
  ( BuildBackendEnvironment
  , buildUnitsWithBackend
  , configureProgramBackendCompiler
  , noBuildBackendEnvironment
  , programBackendGlobalPackages
  , readBuildBackendCompilerDescriptionPath
  , readBuildBackendPkgConfigDb
  , readBuildBackendUnitEnvironment
  )
import Distribution.Client.ProjectConfig.Types (ProjectConfig, ProjectConfigShared (..))
import Distribution.Client.ProjectPlanning.Types (ElaboratedInstallPlan, ElaboratedSharedConfig)
import Distribution.Client.RebuildMonad (Rebuild)
import Distribution.Package (UnitId)
import Distribution.Simple.Compiler (Compiler)
import Distribution.Simple.Flag (fromFlagOrDefault)
import Distribution.Simple.PackageIndex (InstalledPackageIndex)
import Distribution.Simple.Program.Db (ProgramDb)
import Distribution.Solver.Types.PkgConfigDb (PkgConfigDb)
import Distribution.System (Platform)

import Control.Monad.IO.Class (liftIO)
import qualified Data.Map as Map

-- | The project's backend: the host backend unless CABAL_BUILD_BACKEND
-- names a program.
projectBuildBackend :: ProjectConfigShared -> BuildBackend
projectBuildBackend = fromFlagOrDefault HostBuildBackend . projectConfigBuildBackend

-- | The compiler description that a program prints, which cabal asks for
-- once per command. The host backend finds the compiler when cabal plans.
buildBackendCompilerDescription :: BuildBackend -> Verbosity -> DistDirLayout -> IO (Maybe FilePath)
buildBackendCompilerDescription HostBuildBackend _ _ = return Nothing
buildBackendCompilerDescription (ProgramBuildBackend backend) verbosity distDirLayout =
  Just <$> readBuildBackendCompilerDescriptionPath verbosity distDirLayout backend

-- | The compiler and the programs that cabal plans with.
configureBuildBackendCompiler :: BuildBackend -> Verbosity -> DistDirLayout -> ProjectConfig -> Rebuild (Compiler, Platform, ProgramDb)
configureBuildBackendCompiler HostBuildBackend verbosity distDirLayout projectConfig =
  configureHostCompiler verbosity distDirLayout projectConfig
configureBuildBackendCompiler (ProgramBuildBackend backend) verbosity distDirLayout projectConfig =
  liftIO $ configureProgramBackendCompiler verbosity distDirLayout backend projectConfig

-- | The pkg-config modules that the solver counts as present.
buildBackendPkgConfigDb :: BuildBackend -> Verbosity -> ProgramDb -> Rebuild (Maybe PkgConfigDb)
buildBackendPkgConfigDb HostBuildBackend verbosity programDb = getPkgConfigDb verbosity programDb
buildBackendPkgConfigDb (ProgramBuildBackend backend) verbosity _ = Just <$> readBuildBackendPkgConfigDb verbosity backend

-- | A program backend's compiler description has the global packages, so
-- planning doesn't run the compiler's ghc-pkg.
buildBackendGlobalPackages
  :: BuildBackend
  -> Verbosity
  -> DistDirLayout
  -> ProjectConfig
  -> Rebuild InstalledPackageIndex
  -> Rebuild InstalledPackageIndex
buildBackendGlobalPackages HostBuildBackend _ _ _ readHostPackageDbs = readHostPackageDbs
buildBackendGlobalPackages (ProgramBuildBackend backend) verbosity distDirLayout projectConfig _ =
  liftIO $ programBackendGlobalPackages verbosity distDirLayout backend projectConfig

-- | The store that installed units go in, given the configured one. A
-- program can't build on units that cabal built, so it gets a store of
-- the project's own.
buildBackendStoreDirectory :: BuildBackend -> DistDirLayout -> Maybe FilePath -> Maybe FilePath
buildBackendStoreDirectory HostBuildBackend _ configuredStore = configuredStore
buildBackendStoreDirectory (ProgramBuildBackend _) distDirLayout _ = Just (distBuildBackendStoreDirectory distDirLayout)

-- | Where a program links the installed files of the units that are built
-- in place, by unit id. The host backend leaves them in each unit's build
-- directory.
buildBackendInplaceUnitsDirectory :: BuildBackend -> DistDirLayout -> Maybe FilePath
buildBackendInplaceUnitsDirectory HostBuildBackend _ = Nothing
buildBackendInplaceUnitsDirectory (ProgramBuildBackend _) distDirLayout = Just (distBuildBackendInplaceUnitsDirectory distDirLayout)

-- | Build the units that the backend builds itself, and return the
-- directory of each one's installed files. cabal's own phases build the
-- rest and register the installed ones.
buildUnitsWithBuildBackend
  :: BuildBackend
  -> Verbosity
  -> DistDirLayout
  -> StoreDirLayout
  -> ElaboratedInstallPlan
  -> ElaboratedSharedConfig
  -> IO (Map UnitId FilePath)
buildUnitsWithBuildBackend HostBuildBackend _ _ _ _ _ = return Map.empty
buildUnitsWithBuildBackend (ProgramBuildBackend backend) verbosity distDirLayout storeDirLayout plan shared =
  buildUnitsWithBackend verbosity distDirLayout storeDirLayout backend plan shared

-- | The environment in which cabal configures a unit on the host, for its
-- tests, benchmarks or repl.
buildBackendUnitEnvironment
  :: BuildBackend
  -> Verbosity
  -> DistDirLayout
  -> ElaboratedInstallPlan
  -> ElaboratedSharedConfig
  -> UnitId
  -> IO BuildBackendEnvironment
buildBackendUnitEnvironment HostBuildBackend _ _ _ _ _ = return noBuildBackendEnvironment
buildBackendUnitEnvironment (ProgramBuildBackend backend) verbosity distDirLayout plan shared unitId =
  readBuildBackendUnitEnvironment verbosity distDirLayout backend plan shared unitId
