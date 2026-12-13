{-# LANGUAGE PatternSynonyms #-}

-- | Building a plan's units with another program, the build backend,
-- instead of with cabal's per-unit phases.
--
-- cabal runs the program named by @CABAL_BUILD_BACKEND@ as
-- @PROGRAM build-units@ and writes a 'BuildUnitsRequest' to its standard
-- input. Requests and answers have the 'Structured' encoding, so a cabal
-- and a backend built with different versions of the types fail to
-- decode them instead of reading garbage. The request's plan has its
-- paths in the project's directory relative to that directory, which
-- cabal runs the program in, so that two checkouts of a project give the
-- program the same plan. The program builds the requested units and makes
-- the request's result link a link to a directory that has a link to each
-- unit's installed files, by unit id: what @Setup copy@ installs under
-- the unit's prefix, with the library's package database entries in
-- @package.conf.d@, the executables in @bin@, and the unit's configured
-- build tree, including its documentation. What the result link points to
-- has to stay as long as the link does. The program writes its logs to
-- standard error.
--
-- cabal doesn't keep other state about a build: every @cabal build@ runs
-- the program, and the commands that look for a unit's files look in the
-- result.
--
-- The backend also provides the toolchain. cabal plans with the compiler
-- and the programs of the compiler description that
-- @PROGRAM compiler-description LINK@ names, instead of finding a compiler
-- and programs on the host, and with the 'BuildBackendPkgConfigModules'
-- that @PROGRAM pkg-config-modules@ prints, for the C libraries that units
-- find with pkg-config or list in @extra-libraries@. Tests, benchmarks,
-- repls and haddocks use the artifacts in the 'BuildBackendEnvironment'
-- that @PROGRAM unit-environment@ prints. A GHC environment file, which
-- @cabal exec@ and @--write-ghc-environment-files@ write, names the package
-- database that @PROGRAM package-database@ prints.
module Distribution.Client.ProjectBuilding.BuildBackend
  ( buildUnitsWithBackend
  , BuildUnitsRequest (..)
  , BuildUnitsAnswer (..)
  , installExecutableWithBackend
  , InstallExecutableRequest (..)
  , UnitEnvironmentRequest (..)
  , PackageDatabaseRequest (..)
  , PackageDatabaseAnswer (..)
  , readBuildBackendPackageDatabase
  , BuildBackendPurpose (..)
  , BuildBackendPkgConfigModules (..)
  , readBuildBackendPkgConfigDb
  , readBuildBackendCompilerDescriptionPath
  , readBuildBackendCompilerDescription
  , programBackendCompilerDescriptionPath
  , configureProgramBackendCompiler
  , writeCompilerDescription
  , readCompilerDescription
  , buildBackendProgramChoices
  , BuildBackendEnvironment (..)
  , noBuildBackendEnvironment
  , readBuildBackendUnitEnvironment
  , withBuildBackendDirectories
  ) where

import Distribution.Client.Compat.Prelude
import Prelude ()

import Distribution.Client.DistDirLayout
import Distribution.Client.Errors
import qualified Distribution.Client.InstallPlan as InstallPlan
import Distribution.Client.ProjectPlanning.Types
import Distribution.Client.RebuildMonad (Rebuild, monitorFileHashed, monitorFiles)

import Distribution.Client.ProjectConfig.Types (MapLast (..), MapMappend (..), PackageConfig (..), ProjectConfig (..), ProjectConfigShared (..))
import Distribution.Client.Types.InstallMethod (InstallMethod)
import Distribution.Client.Types.PackageLocation (PackageLocation (..))
import qualified Distribution.Compat.Graph as Graph
import Distribution.Package (UnitId)
import Distribution.Simple.Compiler (Compiler)
import Distribution.Simple.PackageIndex (InstalledPackageIndex)
import Distribution.Simple.Program.Builtin (builtinPrograms)
import Distribution.Simple.Program.Db (ProgramDb, restoreProgramDb, setProgramSearchPath)
import Distribution.Simple.Errors (CabalException (RawSystemStdout))
import Distribution.Simple.Flag (pattern Flag, pattern NoFlag)
import Distribution.Simple.GHC.ReplCall (ReplCall)
import Distribution.Simple.Setup (ConfigFlags (..))
import Distribution.Simple.Utils (createDirectoryIfMissingVerbose, dieWithException, info, rawSystemProcAction, rawSystemStdInOut, rawSystemStdout)
import Distribution.Solver.Types.ComponentPlan (ComponentPlan, ComponentPlanNode (..), PlanNodeKey, componentPlanRoots)
import Distribution.Solver.Types.PkgConfigDb (PkgConfigDb (..))
import Distribution.System (Platform)
import Distribution.Types.PkgconfigName (PkgconfigName)
import Distribution.Utils.IOData (IOData (IODataBinary), IODataMode (IODataModeBinary))
import Distribution.Utils.Structured (structuredDecodeFileOrFail, structuredDecodeOrFailIO, structuredEncode, structuredEncodeFile)
import Distribution.Utils.Path (makeSymbolicPath)

import Control.Monad.IO.Class (liftIO)
import Distribution.Compat.Process (proc)
import qualified System.Process as Process
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map as Map
import System.FilePath (makeRelative, takeDirectory, (</>))
import System.IO (hClose)

-- | Build the plan's units with the backend, and return the build's result,
-- or 'Nothing' when the plan has nothing to build.
buildUnitsWithBackend
  :: Verbosity
  -> DistDirLayout
  -> FilePath
  -- ^ The build backend.
  -> ComponentPlan
  -> ElaboratedInstallPlan
  -> ElaboratedSharedConfig
  -> IO (Maybe FilePath)
buildUnitsWithBackend verbosity distDirLayout backend componentPlan plan shared
  | null sourceNodes = return Nothing
  | otherwise = do
      createDirectoryIfMissingVerbose verbosity True (takeDirectory (distBuildBackendResultLink distDirLayout))
      let (requestPlan, requestShared) = projectRelativePlan distDirLayout plan shared
          request =
            BuildUnitsRequest
              { buildUnitsComponentPlan = componentPlan
              , buildUnitsPlan = requestPlan
              , buildUnitsSharedConfig = requestShared
              , buildUnitsRootNodes = componentPlanRoots componentPlan
              , buildUnitsResultLink = distBuildBackendResultLink distDirLayout
              }
          backendProcess =
            (proc backend ["build-units"])
              { Process.cwd = Just (distProjectRootDirectory distDirLayout)
              , Process.std_in = Process.CreatePipe
              , Process.std_out = Process.CreatePipe
              }
      info verbosity $
        "Building " ++ show (length sourceNodes) ++ " unit"
          ++ (if length sourceNodes == 1 then "" else "s")
          ++ " with the build backend "
          ++ backend
      (exitCode, answer) <- rawSystemProcAction verbosity backendProcess $ \maybeStdin maybeStdout _ -> do
        for_ maybeStdin $ \stdinHandle -> do
          LBS.hPut stdinHandle (structuredEncode request)
          hClose stdinHandle
        maybe (return LBS.empty) (fmap LBS.fromStrict . BS.hGetContents) maybeStdout
      case exitCode of
        ExitSuccess -> Just . buildUnitsResult <$> decodeBuildBackendAnswer verbosity backend answer
        ExitFailure code -> dieWithException verbosity $ BuildBackendFailed backend code
  where
    sourceNodes = [node | node <- Graph.toList componentPlan, not (isPreExisting node)]
    isPreExisting PlanPreExisting{} = True
    isPreExisting _ = False

-- | What cabal writes to the standard input of @PROGRAM install-executable@.
-- For a symlink installation, the destination becomes a persistent link to
-- the source. For a copy installation, cabal has already copied the source,
-- and the backend retains what the copy refers to.
data InstallExecutableRequest = InstallExecutableRequest
  { installExecutableSource :: FilePath
  , installExecutableDestination :: FilePath
  , installExecutableMethod :: InstallMethod
  }
  deriving (Generic)

instance Binary InstallExecutableRequest
instance Structured InstallExecutableRequest

-- | Publish a built executable through the backend so its output remains
-- available after the project's temporary build result is removed.
installExecutableWithBackend :: Verbosity -> FilePath -> FilePath -> FilePath -> InstallMethod -> IO ()
installExecutableWithBackend verbosity backend source destination installMethod = do
  let request =
        InstallExecutableRequest
          { installExecutableSource = source
          , installExecutableDestination = destination
          , installExecutableMethod = installMethod
          }
      backendProcess =
        (proc backend ["install-executable"])
          { Process.std_in = Process.CreatePipe
          }
  (exitCode, ()) <- rawSystemProcAction verbosity backendProcess $ \maybeStdin _ _ ->
    for_ maybeStdin $ \stdinHandle -> do
      LBS.hPut stdinHandle (structuredEncode request)
      hClose stdinHandle
  case exitCode of
    ExitSuccess -> return ()
    ExitFailure code -> dieWithException verbosity $ BuildBackendFailed backend code

-- | What @PROGRAM pkg-config-modules@ prints: the pkg-config modules
-- that the build backend provides, and the files whose change changes
-- them, which cabal monitors.
data BuildBackendPkgConfigModules = BuildBackendPkgConfigModules
  { buildBackendPkgConfigModuleNames :: [PkgconfigName]
  , buildBackendPkgConfigMonitoredFiles :: [FilePath]
  }
  deriving (Generic)

instance Binary BuildBackendPkgConfigModules
instance Structured BuildBackendPkgConfigModules

-- | The pkg-config modules that the build backend provides. The solver
-- counts each module as present, with an unknown version.
readBuildBackendPkgConfigDb :: Verbosity -> FilePath -> Rebuild PkgConfigDb
readBuildBackendPkgConfigDb verbosity backend = do
  BuildBackendPkgConfigModules moduleNames files <- liftIO $ do
    output <- rawSystemStdout verbosity backend ["pkg-config-modules"]
    decodeBuildBackendAnswer verbosity backend output
  monitorFiles (map monitorFileHashed files)
  return $ PkgConfigDb $ Map.fromList [(name, Nothing) | name <- moduleNames]

decodeBuildBackendAnswer :: (Binary answer, Structured answer) => Verbosity -> FilePath -> LBS.ByteString -> IO answer
decodeBuildBackendAnswer verbosity backend output =
  structuredDecodeOrFailIO output
    >>= either (dieWithException verbosity . BuildBackendUnreadableAnswer backend) return

-- | Ask the build backend for its compiler description. cabal runs
-- @PROGRAM compiler-description LINK@, which makes @LINK@ a link to the
-- description, so that it stays as long as the link does, and prints the
-- description's path.
readBuildBackendCompilerDescriptionPath :: Verbosity -> DistDirLayout -> FilePath -> IO FilePath
readBuildBackendCompilerDescriptionPath verbosity distDirLayout backend = do
  let link = distBuildBackendCompilerDescriptionLink distDirLayout
  createDirectoryIfMissingVerbose verbosity True (takeDirectory link)
  output <- rawSystemStdout verbosity backend ["compiler-description", link] :: IO String
  case lines output of
    [descriptionPath] -> return descriptionPath
    _ -> dieWithException verbosity $ BuildBackendUnreadableLine backend output

-- | The compiler, the programs and the global packages of the build
-- backend's compiler description. An option that chooses a program is an
-- error.
readBuildBackendCompilerDescription
  :: Verbosity
  -> DistDirLayout
  -> FilePath
  -> ProjectConfig
  -> IO (Compiler, Platform, ProgramDb, InstalledPackageIndex)
readBuildBackendCompilerDescription verbosity distDirLayout backend projectConfig = do
  case buildBackendProgramChoices projectConfig of
    [] -> return ()
    programChoices -> dieWithException verbosity $ BuildBackendChoosesPrograms backend programChoices
  readCompilerDescription
    =<< programBackendCompilerDescriptionPath verbosity distDirLayout backend projectConfig

-- | The compiler and the programs of the build backend's compiler
-- description, instead of a compiler that cabal finds on the host.
configureProgramBackendCompiler :: Verbosity -> DistDirLayout -> FilePath -> ProjectConfig -> IO (Compiler, Platform, ProgramDb)
configureProgramBackendCompiler verbosity distDirLayout backend projectConfig = do
  (compiler, platform, programDb, _globalPackages) <-
    readBuildBackendCompilerDescription verbosity distDirLayout backend projectConfig
  return (compiler, platform, programDb)

-- | The compiler description that cabal asked the backend for at the start
-- of the command, or the backend's answer now.
programBackendCompilerDescriptionPath :: Verbosity -> DistDirLayout -> FilePath -> ProjectConfig -> IO FilePath
programBackendCompilerDescriptionPath verbosity distDirLayout backend projectConfig =
  case projectConfigBuildBackendCompilerDescription (projectConfigShared projectConfig) of
    Flag descriptionPath -> return descriptionPath
    NoFlag -> readBuildBackendCompilerDescriptionPath verbosity distDirLayout backend

-- | Write a compiler description in its 'Structured' encoding.
writeCompilerDescription :: FilePath -> Compiler -> Platform -> ProgramDb -> InstalledPackageIndex -> IO ()
writeCompilerDescription descriptionPath compiler platform programDb globalPackages =
  structuredEncodeFile descriptionPath (compiler, platform, programDb, globalPackages)

-- | Read a compiler description. Its program database knows Cabal's
-- built-in programs and has an empty search path, so cabal doesn't look
-- on the host for a program that the description doesn't have.
readCompilerDescription :: FilePath -> IO (Compiler, Platform, ProgramDb, InstalledPackageIndex)
readCompilerDescription descriptionPath = do
  (compiler, platform, storedProgramDb, globalPackages) <-
    structuredDecodeFileOrFail descriptionPath
      >>= either (\problem -> fail ("cannot read the compiler description " ++ descriptionPath ++ ": " ++ problem)) return
  return (compiler, platform, setProgramSearchPath [] (restoreProgramDb builtinPrograms storedProgramDb), globalPackages)

-- | The options that choose a program, which a build backend chooses
-- instead. @extra-prog-path@ isn't one: cabal still uses it for the
-- programs it runs itself.
buildBackendProgramChoices :: ProjectConfig -> [String]
buildBackendProgramChoices projectConfig =
  ["with-compiler (-w)" | Flag _ <- [projectConfigHcPath shared]]
    ++ ["with-hc-pkg" | Flag _ <- [projectConfigHcPkg shared]]
    ++ nub
      [ "with-" ++ program
      | packageConfig <-
          projectConfigAllPackages projectConfig
            : projectConfigLocalPackages projectConfig
            : Map.elems (getMapMappend (projectConfigSpecificPackage projectConfig))
      , program <- Map.keys (getMapLast (packageConfigProgramPaths packageConfig))
      ]
  where
    shared = projectConfigShared projectConfig

-- | What cabal writes to the standard input of @PROGRAM build-units@: the
-- component graph pruned to the command's targets, its roots, the elaborated
-- plan, and the link that keeps the build's result. The backend builds the
-- roots and what they need.
data BuildUnitsRequest = BuildUnitsRequest
  { buildUnitsComponentPlan :: ComponentPlan
  , buildUnitsRootNodes :: [PlanNodeKey]
  , buildUnitsPlan :: ElaboratedInstallPlan
  , buildUnitsSharedConfig :: ElaboratedSharedConfig
  , buildUnitsResultLink :: FilePath
  }
  deriving (Generic)

instance Binary BuildUnitsRequest
instance Structured BuildUnitsRequest

-- | What @PROGRAM build-units@ writes to its standard output. The result
-- stays while the cabal command runs.
newtype BuildUnitsAnswer = BuildUnitsAnswer
  { buildUnitsResult :: FilePath
  }
  deriving (Generic)

instance Binary BuildUnitsAnswer
instance Structured BuildUnitsAnswer

-- | The host targets whose artifacts and environment cabal requests.
data BuildBackendPurpose
  = BuildBackendTestBenchmark
  | BuildBackendRepl
  deriving (Generic)

instance Binary BuildBackendPurpose
instance Structured BuildBackendPurpose

-- | What cabal writes to the standard input of @PROGRAM unit-environment@:
-- the component graph and the elaborated plan, the result of the build that
-- has the unit's dependencies, the unit whose targets cabal runs, the
-- targets' purpose, and the directory whose links keep the environment's
-- paths alive.
data UnitEnvironmentRequest = UnitEnvironmentRequest
  { unitEnvironmentComponentPlan :: ComponentPlan
  , unitEnvironmentPlan :: ElaboratedInstallPlan
  , unitEnvironmentSharedConfig :: ElaboratedSharedConfig
  , unitEnvironmentResult :: FilePath
  , unitEnvironmentUnit :: UnitId
  , unitEnvironmentLinksDirectory :: FilePath
  , unitEnvironmentPurpose :: BuildBackendPurpose
  }
  deriving (Generic)

instance Binary UnitEnvironmentRequest
instance Structured UnitEnvironmentRequest

-- | What cabal writes to the standard input of @PROGRAM package-database@:
-- the plan's shared config, a build's result, the library units that a GHC
-- environment file names, and the link that keeps the database alive.
data PackageDatabaseRequest = PackageDatabaseRequest
  { packageDatabaseSharedConfig :: ElaboratedSharedConfig
  , packageDatabaseResult :: FilePath
  , packageDatabaseRequestedUnits :: [UnitId]
  , packageDatabaseLink :: FilePath
  }
  deriving (Generic)

instance Binary PackageDatabaseRequest
instance Structured PackageDatabaseRequest

-- | What @PROGRAM package-database@ writes to its standard output: the
-- database and the requested units that it has entries for. A unit that the
-- result doesn't have isn't in the database.
data PackageDatabaseAnswer = PackageDatabaseAnswer
  { packageDatabasePath :: FilePath
  , packageDatabaseUnits :: [UnitId]
  }
  deriving (Generic)

instance Binary PackageDatabaseAnswer
instance Structured PackageDatabaseAnswer

-- | Ask the build backend for one package database with the entries of the
-- given units in a build's result. The link keeps it alive.
readBuildBackendPackageDatabase
  :: Verbosity
  -> DistDirLayout
  -> FilePath
  -- ^ The build backend.
  -> FilePath
  -- ^ The build's result.
  -> ElaboratedInstallPlan
  -> ElaboratedSharedConfig
  -> [UnitId]
  -> FilePath
  -> IO PackageDatabaseAnswer
readBuildBackendPackageDatabase verbosity distDirLayout backend buildResult plan shared units link = do
  let (_, requestShared) = projectRelativePlan distDirLayout plan shared
      request = PackageDatabaseRequest requestShared buildResult units link
  createDirectoryIfMissingVerbose verbosity True (takeDirectory link)
  (output, errors, exitCode) <-
    rawSystemStdInOut
      verbosity
      backend
      ["package-database"]
      (Just (distProjectRootDirectory distDirLayout))
      Nothing
      (Just (IODataBinary (structuredEncode request)))
      IODataModeBinary
  when (exitCode /= ExitSuccess) $ dieWithException verbosity $ RawSystemStdout errors
  decodeBuildBackendAnswer verbosity backend output

-- | The plan with the paths that cabal derives from the project's
-- directory made relative to it.
projectRelativePlan :: DistDirLayout -> ElaboratedInstallPlan -> ElaboratedSharedConfig -> (ElaboratedInstallPlan, ElaboratedSharedConfig)
projectRelativePlan distDirLayout plan shared =
  (projectRelativeInstallPlan, projectRelativeShared)
  where
    projectRelative = makeRelative (distProjectRootDirectory distDirLayout)
    projectRelativeInstallPlan =
      InstallPlan.new (InstallPlan.planIndepGoals plan) $
        Graph.fromDistinctList
          [ case planPackage of
            InstallPlan.Configured elab -> InstallPlan.Configured (projectRelativeElab elab)
            InstallPlan.Installed elab -> InstallPlan.Installed (projectRelativeElab elab)
            InstallPlan.PreExisting installed -> InstallPlan.PreExisting installed
          | planPackage <- InstallPlan.toList plan
          ]
    projectRelativeElab elab =
      elab
        { elabPkgSourceLocation = projectRelativeLocation (elabPkgSourceLocation elab)
        , elabPkgOrComp = case elabPkgOrComp elab of
            ElabPackage package ->
              ElabPackage package{pkgExeDependencyPaths = fmap projectRelativeToolPaths (pkgExeDependencyPaths package)}
            ElabComponent component ->
              ElabComponent component{compExeDependencyPaths = projectRelativeToolPaths (compExeDependencyPaths component)}
        }
    projectRelativeToolPaths toolPaths = [(tool, projectRelative path) | (tool, path) <- toolPaths]
    projectRelativeLocation location = case fmap (fmap projectRelative) location of
      LocalUnpackedPackage directory -> LocalUnpackedPackage (projectRelative directory)
      LocalTarballPackage tarball -> LocalTarballPackage (projectRelative tarball)
      remoteLocation -> remoteLocation
    projectRelativeShared =
      shared
        { pkgConfigBuildBackendResultLink = fmap projectRelative (pkgConfigBuildBackendResultLink shared)
        }

-- | What a unit needs when cabal runs its targets: directories to search
-- for programs first, environment variables, the include and lib directories
-- of its @extra-libraries@, the package database with its dependencies, and
-- the configuration that the backend used to build it. 'Nothing' for the
-- inherited path leaves it in place; 'Just' replaces it, so that the programs
-- cabal runs see the backend's programs rather than the host's.
--
-- For a repl of a unit whose Setup can write its GHCi call, the backend
-- returns the call instead of a configuration and a build tree, with the
-- store paths of what the call reads: the directory of the build products
-- in the dist layout, and the extra-source objects by their path in the call.
data BuildBackendEnvironment = BuildBackendEnvironment
  { buildBackendInheritedPath :: Maybe FilePath
  , buildBackendProgramDirectories :: [FilePath]
  , buildBackendVariables :: [(String, String)]
  , buildBackendExtraIncludeDirectories :: [FilePath]
  , buildBackendExtraLibDirectories :: [FilePath]
  , buildBackendPackageDatabase :: Maybe FilePath
  , buildBackendConfigurationFile :: Maybe FilePath
  , buildBackendConfiguredBuildTree :: Maybe FilePath
  , buildBackendHaddockDirectory :: Maybe FilePath
  , buildBackendReplCall :: Maybe ReplCall
  , buildBackendReplBuildProducts :: Maybe FilePath
  , buildBackendReplBuiltObjects :: [(FilePath, FilePath)]
  }
  deriving (Generic)

instance Binary BuildBackendEnvironment
instance Structured BuildBackendEnvironment

instance Semigroup BuildBackendEnvironment where
  earlier <> later =
    BuildBackendEnvironment
      { buildBackendInheritedPath = buildBackendInheritedPath earlier <|> buildBackendInheritedPath later
      , buildBackendProgramDirectories = buildBackendProgramDirectories earlier <> buildBackendProgramDirectories later
      , buildBackendVariables = buildBackendVariables earlier <> buildBackendVariables later
      , buildBackendExtraIncludeDirectories = buildBackendExtraIncludeDirectories earlier <> buildBackendExtraIncludeDirectories later
      , buildBackendExtraLibDirectories = buildBackendExtraLibDirectories earlier <> buildBackendExtraLibDirectories later
      , buildBackendPackageDatabase = buildBackendPackageDatabase earlier <|> buildBackendPackageDatabase later
      , buildBackendConfigurationFile = buildBackendConfigurationFile earlier <|> buildBackendConfigurationFile later
      , buildBackendConfiguredBuildTree = buildBackendConfiguredBuildTree earlier <|> buildBackendConfiguredBuildTree later
      , buildBackendHaddockDirectory = buildBackendHaddockDirectory earlier <|> buildBackendHaddockDirectory later
      , buildBackendReplCall = buildBackendReplCall earlier <|> buildBackendReplCall later
      , buildBackendReplBuildProducts = buildBackendReplBuildProducts earlier <|> buildBackendReplBuildProducts later
      , buildBackendReplBuiltObjects = buildBackendReplBuiltObjects earlier <> buildBackendReplBuiltObjects later
      }

instance Monoid BuildBackendEnvironment where
  mempty = noBuildBackendEnvironment

noBuildBackendEnvironment :: BuildBackendEnvironment
noBuildBackendEnvironment = BuildBackendEnvironment Nothing [] [] [] [] Nothing Nothing Nothing Nothing Nothing Nothing []

-- | The configure flags with the backend's include and lib directories
-- added, which Cabal also records in a library's registration.
withBuildBackendDirectories :: BuildBackendEnvironment -> ConfigFlags -> ConfigFlags
withBuildBackendDirectories environment flags =
  flags
    { configExtraIncludeDirs =
        configExtraIncludeDirs flags ++ map makeSymbolicPath (buildBackendExtraIncludeDirectories environment)
    , configExtraLibDirs =
        configExtraLibDirs flags ++ map makeSymbolicPath (buildBackendExtraLibDirectories environment)
    }

-- | The environment in which cabal configures a unit that the backend
-- built. cabal runs @PROGRAM unit-environment@ with an
-- 'UnitEnvironmentRequest' on its standard input, and it prints the
-- environment. What the environment refers to has to stay as long as the
-- request's directory does.
readBuildBackendUnitEnvironment
  :: Verbosity
  -> DistDirLayout
  -> FilePath
  -- ^ The build backend.
  -> FilePath
  -- ^ The result of the build that has the unit's dependencies.
  -> ComponentPlan
  -> ElaboratedInstallPlan
  -> ElaboratedSharedConfig
  -> BuildBackendPurpose
  -> UnitId
  -> IO BuildBackendEnvironment
readBuildBackendUnitEnvironment verbosity distDirLayout backend buildResult componentPlan plan shared purpose unitId = do
  createDirectoryIfMissingVerbose verbosity True (distBuildBackendUnitEnvironmentsDirectory distDirLayout)
  let (requestPlan, requestShared) = projectRelativePlan distDirLayout plan shared
      request = UnitEnvironmentRequest componentPlan requestPlan requestShared buildResult unitId environmentDirectory purpose
  (output, errors, exitCode) <-
    rawSystemStdInOut
      verbosity
      backend
      ["unit-environment"]
      (Just (distProjectRootDirectory distDirLayout))
      Nothing
      (Just (IODataBinary (structuredEncode request)))
      IODataModeBinary
  when (exitCode /= ExitSuccess) $ dieWithException verbosity $ RawSystemStdout errors
  decodeBuildBackendAnswer verbosity backend output
  where
    environmentDirectory = distBuildBackendUnitEnvironmentsDirectory distDirLayout </> prettyShow unitId
