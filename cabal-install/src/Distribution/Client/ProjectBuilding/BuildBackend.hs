{-# LANGUAGE PatternSynonyms #-}

-- | Building a plan's units with another program, the build backend,
-- instead of with cabal's per-unit phases.
--
-- cabal runs the program named by @CABAL_BUILD_BACKEND@ as
-- @PROGRAM build-units@ and writes a 'BuildUnitsRequest' to its standard
-- input. Requests and answers have the 'Structured' encoding, so a cabal
-- and a backend built with different versions of the types fail to
-- decode them instead of reading garbage. The request's plan has its paths in the project's directory
-- relative to that directory, which cabal runs the program in, so that
-- two checkouts of a project give the program the same plan. The program
-- builds the requested units and makes each one's path a link to the
-- unit's installed files: what @Setup copy@ installs under the unit's
-- prefix, with the library's package database entries in
-- @package.conf.d@, and the executables of test suites and benchmarks in
-- @bin@. What a link points to has to stay as long as the link does. The
-- program writes its logs to standard error.
--
-- cabal then registers the libraries and runs the tests from the links,
-- and the commands that look for a unit's files look there.
--
-- The backend also provides the toolchain. cabal plans with the compiler
-- and the programs of the compiler description that
-- @PROGRAM compiler-description LINK@ names, instead of finding a compiler
-- and programs on the host, and with the 'BuildBackendPkgConfigModules'
-- that @PROGRAM pkg-config-modules@ prints, for the C libraries that units
-- find with pkg-config or list in @extra-libraries@. When cabal configures
-- a unit itself, for its tests, benchmarks or repl, it does so in the
-- 'BuildBackendEnvironment' that @PROGRAM unit-environment@ prints.
module Distribution.Client.ProjectBuilding.BuildBackend
  ( buildUnitsWithBackend
  , BuildUnitsRequest (..)
  , UnitEnvironmentRequest (..)
  , BuildBackendPkgConfigModules (..)
  , buildBackendUnitDirectory
  , registerBuildBackendUnits
  , readBuildBackendRegistrations
  , readBuildBackendPkgConfigDb
  , readBuildBackendCompilerDescriptionPath
  , configureProgramBackendCompiler
  , programBackendGlobalPackages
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
import Distribution.Client.Types.PackageLocation (PackageLocation (..))
import qualified Distribution.Compat.Graph as Graph
import Distribution.Compiler (CompilerFlavor (GHC))
import Distribution.InstalledPackageInfo (InstalledPackageInfo, parseInstalledPackageInfo)
import Distribution.Package (UnitId)
import Distribution.Simple.Compiler (Compiler, coercePackageDBStack, compilerFlavor, registrationPackageDB)
import Distribution.Simple.PackageIndex (InstalledPackageIndex)
import Distribution.Simple.Program.Builtin (builtinPrograms)
import Distribution.Simple.Program.Db (ProgramDb, restoreProgramDb, setProgramSearchPath)
import Distribution.Simple.Errors (CabalException (RawSystemStdout, RegisMultiplePkgNotSupported))
import Distribution.Simple.Flag (pattern Flag, pattern NoFlag)
import Distribution.Simple.Setup (ConfigFlags (..))
import qualified Distribution.Simple.GHC as GHC
import qualified Distribution.Simple.Program.HcPkg as HcPkg
import Distribution.Simple.Utils (createDirectoryIfMissingVerbose, dieWithException, notice, rawSystemProcAction, rawSystemStdInOut, rawSystemStdout)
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
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath (makeRelative, takeDirectory, takeExtension, (</>))
import System.IO (hClose)

-- | Where the build backend links a unit's installed files: the unit's
-- entry in the store for a unit that is installed, and a directory of the
-- project's for a unit that is built in place.
buildBackendUnitDirectory
  :: DistDirLayout
  -> StoreDirLayout
  -> ElaboratedSharedConfig
  -> ElaboratedConfiguredPackage
  -> FilePath
buildBackendUnitDirectory distDirLayout storeDirLayout shared elab = case elabBuildStyle elab of
  BuildAndInstall -> storePackageDirectory storeDirLayout (pkgConfigCompiler shared) (elabUnitId elab)
  BuildInplaceOnly{} -> distBuildBackendInplaceUnitsDirectory distDirLayout </> prettyShow (elabUnitId elab)

-- | Build the plan's units that are ready to be built with the backend,
-- and return the directory of each unit's installed files. A unit with a
-- repl or haddock target isn't given to the backend: cabal runs those
-- itself.
buildUnitsWithBackend
  :: Verbosity
  -> DistDirLayout
  -> StoreDirLayout
  -> FilePath
  -- ^ The build backend.
  -> ElaboratedInstallPlan
  -> ElaboratedSharedConfig
  -> IO (Map UnitId FilePath)
buildUnitsWithBackend verbosity distDirLayout storeDirLayout backend plan shared
  | Map.null unitDirectories = return Map.empty
  | otherwise = do
      createDirectoryIfMissingVerbose verbosity True (takeDirectory (distBuildBackendResultLink distDirLayout))
      createDirectoryIfMissingVerbose verbosity True (distBuildBackendInplaceUnitsDirectory distDirLayout)
      createDirectoryIfMissingVerbose verbosity True (storeDirectory storeDirLayout (pkgConfigCompiler shared))
      let (requestPlan, requestShared) = projectRelativePlan distDirLayout plan shared
          request =
            BuildUnitsRequest
              { buildUnitsPlan = requestPlan
              , buildUnitsSharedConfig = requestShared
              , buildUnitsResultUnits = resultUnits
              , buildUnitsResultLink = distBuildBackendResultLink distDirLayout
              , buildUnitsInstalledFilesLinks = Map.toList unitDirectories
              }
          backendProcess =
            (proc backend ["build-units"])
              { Process.cwd = Just (distProjectRootDirectory distDirLayout)
              , Process.std_in = Process.CreatePipe
              }
      notice verbosity $
        "Building " ++ show (Map.size unitDirectories) ++ " unit"
          ++ (if Map.size unitDirectories == 1 then "" else "s")
          ++ " with the build backend "
          ++ backend
      (exitCode, ()) <- rawSystemProcAction verbosity backendProcess $ \maybeStdin _ _ ->
        for_ maybeStdin $ \stdinHandle -> do
          LBS.hPut stdinHandle (structuredEncode request)
          hClose stdinHandle
      case exitCode of
        ExitSuccess -> return unitDirectories
        ExitFailure code -> dieWithException verbosity $ BuildBackendFailed backend code
  where
    unitDirectories =
      Map.fromList
        [ (elabUnitId elab, buildBackendUnitDirectory distDirLayout storeDirLayout shared elab)
        | InstallPlan.Configured elab <- InstallPlan.toList plan
        , null (elabReplTarget elab)
        , null (elabHaddockTargets elab)
        ]
    -- The result has the units that are up to date too, so that it is
    -- the only place that a later command looks for them.
    resultUnits =
      [ elabUnitId elab
      | elab <- [elab | InstallPlan.Configured elab <- InstallPlan.toList plan] ++ [elab | InstallPlan.Installed elab <- InstallPlan.toList plan]
      , null (elabReplTarget elab)
      , null (elabHaddockTargets elab)
      ]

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

-- | The compiler and the programs of the build backend's compiler
-- description, instead of a compiler that cabal finds on the host. An
-- option that chooses a program is an error.
configureProgramBackendCompiler :: Verbosity -> DistDirLayout -> FilePath -> ProjectConfig -> IO (Compiler, Platform, ProgramDb)
configureProgramBackendCompiler verbosity distDirLayout backend projectConfig = do
  case buildBackendProgramChoices projectConfig of
    [] -> return ()
    programChoices -> dieWithException verbosity $ BuildBackendChoosesPrograms backend programChoices
  (compiler, platform, programDb, _globalPackages) <-
    readCompilerDescription =<< programBackendCompilerDescriptionPath verbosity distDirLayout backend projectConfig
  return (compiler, platform, programDb)

programBackendGlobalPackages :: Verbosity -> DistDirLayout -> FilePath -> ProjectConfig -> IO InstalledPackageIndex
programBackendGlobalPackages verbosity distDirLayout backend projectConfig = do
  (_compiler, _platform, _programDb, globalPackages) <-
    readCompilerDescription =<< programBackendCompilerDescriptionPath verbosity distDirLayout backend projectConfig
  return globalPackages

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
-- plan, the units that the build's result has, the link that keeps the
-- result, and the path at which to link each built unit's installed
-- files.
data BuildUnitsRequest = BuildUnitsRequest
  { buildUnitsPlan :: ElaboratedInstallPlan
  , buildUnitsSharedConfig :: ElaboratedSharedConfig
  , buildUnitsResultUnits :: [UnitId]
  , buildUnitsResultLink :: FilePath
  , buildUnitsInstalledFilesLinks :: [(UnitId, FilePath)]
  }
  deriving (Generic)

instance Binary BuildUnitsRequest
instance Structured BuildUnitsRequest

-- | What cabal writes to the standard input of @PROGRAM unit-environment@:
-- the plan, the unit that cabal configures, and the directory whose links
-- keep the environment's paths alive.
data UnitEnvironmentRequest = UnitEnvironmentRequest
  { unitEnvironmentPlan :: ElaboratedInstallPlan
  , unitEnvironmentSharedConfig :: ElaboratedSharedConfig
  , unitEnvironmentUnit :: UnitId
  , unitEnvironmentLinksDirectory :: FilePath
  }
  deriving (Generic)

instance Binary UnitEnvironmentRequest
instance Structured UnitEnvironmentRequest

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
        { pkgConfigStorePackageDB = fmap (fmap projectRelative) (pkgConfigStorePackageDB shared)
        , pkgConfigInplacePackageDB = fmap projectRelative (pkgConfigInplacePackageDB shared)
        , pkgConfigStoreDirectory = fmap projectRelative (pkgConfigStoreDirectory shared)
        , pkgConfigBuildBackendInplaceUnitsDirectory =
            fmap projectRelative (pkgConfigBuildBackendInplaceUnitsDirectory shared)
        }

-- | What a unit needs when cabal configures it itself: directories to
-- search for programs first, environment variables, and the include and
-- lib directories of its @extra-libraries@.
data BuildBackendEnvironment = BuildBackendEnvironment
  { buildBackendProgramDirectories :: [FilePath]
  , buildBackendVariables :: [(String, String)]
  , buildBackendExtraIncludeDirectories :: [FilePath]
  , buildBackendExtraLibDirectories :: [FilePath]
  }
  deriving (Generic)

instance Binary BuildBackendEnvironment
instance Structured BuildBackendEnvironment

instance Semigroup BuildBackendEnvironment where
  BuildBackendEnvironment programs variables includes libs <> BuildBackendEnvironment programs' variables' includes' libs' =
    BuildBackendEnvironment (programs <> programs') (variables <> variables') (includes <> includes') (libs <> libs')

instance Monoid BuildBackendEnvironment where
  mempty = noBuildBackendEnvironment

noBuildBackendEnvironment :: BuildBackendEnvironment
noBuildBackendEnvironment = BuildBackendEnvironment [] [] [] []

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
-- provides the C libraries for. cabal runs @PROGRAM unit-environment@
-- with an 'UnitEnvironmentRequest' on its standard input, and it prints
-- the environment. What the environment refers to has to stay as long as
-- the request's directory does.
readBuildBackendUnitEnvironment
  :: Verbosity
  -> DistDirLayout
  -> FilePath
  -- ^ The build backend.
  -> ElaboratedInstallPlan
  -> ElaboratedSharedConfig
  -> UnitId
  -> IO BuildBackendEnvironment
readBuildBackendUnitEnvironment verbosity distDirLayout backend plan shared unitId = do
  createDirectoryIfMissingVerbose verbosity True (distBuildBackendUnitEnvironmentsDirectory distDirLayout)
  let (requestPlan, requestShared) = projectRelativePlan distDirLayout plan shared
      request = UnitEnvironmentRequest requestPlan requestShared unitId environmentDirectory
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

-- | Register the libraries that the build backend installed in the store,
-- and return their package database entries. It writes all the entries
-- first, so each database is recached once instead of once per unit.
registerBuildBackendUnits
  :: Verbosity
  -> ElaboratedSharedConfig
  -> [(ElaboratedConfiguredPackage, FilePath)]
  -- ^ The units that the backend installed in the store, with their
  -- installed files.
  -> IO [InstalledPackageInfo]
registerBuildBackendUnits verbosity shared installedUnits = do
  registrationsByDatabase <-
    for [(elab, installedFiles) | (elab, installedFiles) <- installedUnits, elabRequiresRegistration elab] $
      \(elab, installedFiles) -> do
        registrations <- readBuildBackendRegistrations installedFiles
        return (registrationPackageDB (coercePackageDBStack (elabPackageDBStack shared elab)), registrations)
  unless (null registrationsByDatabase || compilerFlavor (pkgConfigCompiler shared) == GHC) $
    dieWithException verbosity RegisMultiplePkgNotSupported
  for_ registrationsByDatabase $ \(database, registrations) ->
    for_ registrations (HcPkg.writeRegistrationFileDirectly verbosity Nothing database)
  for_ (nub (map fst registrationsByDatabase)) $
    HcPkg.recache (GHC.hcPkgInfo (pkgConfigCompilerProgs shared)) verbosity Nothing
  return (concatMap snd registrationsByDatabase)

-- | The package database entries of a unit that the build backend
-- installed, from its @package.conf.d@.
readBuildBackendRegistrations :: FilePath -> IO [InstalledPackageInfo]
readBuildBackendRegistrations installedFiles = do
  let database = installedFiles </> "package.conf.d"
  exists <- doesDirectoryExist database
  entries <- if exists then filter ((== ".conf") . takeExtension) <$> listDirectory database else return []
  for entries $ \entry -> do
    contents <- BS.readFile (database </> entry)
    case parseInstalledPackageInfo contents of
      Right (_, registration) -> return registration
      Left problems -> fail $ "cannot read " ++ database </> entry ++ ": " ++ unwords (toList problems)
