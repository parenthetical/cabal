-- | What each build backend does. A project always has one: the host
-- backend, which is cabal's own per-unit phases, or a program from
-- CABAL_BUILD_BACKEND ("Distribution.Client.ProjectBuilding.BuildBackend").
module Distribution.Client.BuildBackend
  ( module Distribution.Client.BuildBackend.Types
  , getBuildBackend
  , projectBuildBackend
  , buildBackendCompilerDescription
  , configureBuildBackendCompiler
  , buildBackendToolchain
  , buildBackendStore
  , buildBackendResultLink
  ) where

import Distribution.Client.Compat.Prelude
import Prelude ()

import Distribution.Client.BuildBackend.Host (configureHostCompiler, hostBuildBackendToolchain)
import Distribution.Client.BuildBackend.Types
import Distribution.Client.DistDirLayout (DistDirLayout (..), StoreDirLayout)
import Distribution.Client.ProjectBuilding.BuildBackend
  ( configureProgramBackendCompiler
  , programBackendCompilerDescriptionPath
  , readBuildBackendCompilerDescription
  , readBuildBackendCompilerDescriptionPath
  , readBuildBackendPkgConfigDb
  )
import Distribution.Client.ProjectConfig.Types (ProjectConfig, ProjectConfigShared (..))
import Distribution.Client.RebuildMonad (Rebuild, monitorFileHashed, monitorFiles)
import Distribution.Simple.Compiler (Compiler)
import Distribution.Simple.Flag (fromFlagOrDefault)
import Distribution.Simple.PackageIndex (InstalledPackageIndex)
import Distribution.Simple.Program.Db (ProgramDb)
import Distribution.System (Platform)

import Control.Monad (mfilter)
import Control.Monad.IO.Class (liftIO)
import System.Directory (getCurrentDirectory)
import System.Environment (lookupEnv)
import System.FilePath (isAbsolute, isPathSeparator, normalise, (</>))

-- | The backend selected by CABAL_BUILD_BACKEND.
getBuildBackend :: IO BuildBackend
getBuildBackend = do
  mbackend <- mfilter (not . null) <$> lookupEnv "CABAL_BUILD_BACKEND"
  maybe (return HostBuildBackend) (fmap ProgramBuildBackend . resolveBackendPath) mbackend

-- | A bare name is looked up on PATH, but a path is resolved once here
-- against cabal's initial working directory because later commands run
-- with the project root as their working directory.
resolveBackendPath :: FilePath -> IO FilePath
resolveBackendPath path
  | not (any isPathSeparator path) || isAbsolute path = return path
  | otherwise = do
      cwd <- getCurrentDirectory
      return (normalise (cwd </> path))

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

-- | The compiler, programs and package databases used for planning. A
-- program backend gets the compiler, the programs and the global packages
-- from its compiler description, and the pkg-config modules from its
-- @PROGRAM pkg-config-modules@ response.
buildBackendToolchain
  :: BuildBackend
  -> Verbosity
  -> DistDirLayout
  -> ProjectConfig
  -> Rebuild (Compiler, Platform, ProgramDb)
  -> ((Compiler, Platform, ProgramDb) -> Rebuild InstalledPackageIndex)
  -> Rebuild BuildBackendToolchain
buildBackendToolchain HostBuildBackend verbosity _ _ compilerTriple readHostPackageDbs = do
  triple <- compilerTriple
  globalPackages <- readHostPackageDbs triple
  hostBuildBackendToolchain verbosity triple (pure globalPackages)
buildBackendToolchain (ProgramBuildBackend backend) verbosity distDirLayout projectConfig _ _ = do
  descriptionPath <-
    liftIO $ programBackendCompilerDescriptionPath verbosity distDirLayout backend projectConfig
  -- The backend writes the description at this path. A rewrite in place is
  -- an input to planning, so monitor the contents, not only the path.
  monitorFiles [monitorFileHashed descriptionPath]
  (compiler, platform, programDb, globalPackages) <-
    liftIO $ readBuildBackendCompilerDescription verbosity distDirLayout backend projectConfig
  pkgConfigDb <- Just <$> readBuildBackendPkgConfigDb verbosity backend
  return
    BuildBackendToolchain
      { toolchainCompiler = compiler
      , toolchainPlatform = platform
      , toolchainProgramDb = programDb
      , toolchainGlobalPackages = globalPackages
      , toolchainPkgConfigDb = pkgConfigDb
      }

-- | The store that cabal installs units in and plans with. A program
-- backend keeps its builds itself, so its plans are made without one.
buildBackendStore :: BuildBackend -> StoreDirLayout -> Maybe StoreDirLayout
buildBackendStore HostBuildBackend store = Just store
buildBackendStore (ProgramBuildBackend _) _ = Nothing

-- | The link that keeps a program backend's latest build.
buildBackendResultLink :: BuildBackend -> DistDirLayout -> Maybe FilePath
buildBackendResultLink HostBuildBackend _ = Nothing
buildBackendResultLink (ProgramBuildBackend _) distDirLayout = Just (distBuildBackendResultLink distDirLayout)
