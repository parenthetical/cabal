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
  , buildBackendStore
  , buildBackendResultLink
  ) where

import Distribution.Client.Compat.Prelude
import Prelude ()

import Distribution.Client.BuildBackend.Host (configureHostCompiler, getPkgConfigDb)
import Distribution.Client.BuildBackend.Types
import Distribution.Client.DistDirLayout (DistDirLayout (..), StoreDirLayout)
import Distribution.Client.ProjectBuilding.BuildBackend
  ( configureProgramBackendCompiler
  , programBackendGlobalPackages
  , readBuildBackendCompilerDescriptionPath
  , readBuildBackendPkgConfigDb
  )
import Distribution.Client.ProjectConfig.Types (ProjectConfig, ProjectConfigShared (..))
import Distribution.Client.RebuildMonad (Rebuild)
import Distribution.Simple.Compiler (Compiler)
import Distribution.Simple.Flag (fromFlagOrDefault)
import Distribution.Simple.PackageIndex (InstalledPackageIndex)
import Distribution.Simple.Program.Db (ProgramDb)
import Distribution.Solver.Types.PkgConfigDb (PkgConfigDb)
import Distribution.System (Platform)

import Control.Monad.IO.Class (liftIO)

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

-- | The store that cabal installs units in and plans with. A program
-- backend keeps its builds itself, so its plans are made without one.
buildBackendStore :: BuildBackend -> StoreDirLayout -> Maybe StoreDirLayout
buildBackendStore HostBuildBackend store = Just store
buildBackendStore (ProgramBuildBackend _) _ = Nothing

-- | The link that keeps a program backend's latest build.
buildBackendResultLink :: BuildBackend -> DistDirLayout -> Maybe FilePath
buildBackendResultLink HostBuildBackend _ = Nothing
buildBackendResultLink (ProgramBuildBackend _) distDirLayout = Just (distBuildBackendResultLink distDirLayout)
