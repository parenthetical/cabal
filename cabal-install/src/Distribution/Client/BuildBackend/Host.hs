{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The toolchain of the host build backend: the compiler and the programs
-- that cabal finds on the host, and the host's pkg-config modules.
module Distribution.Client.BuildBackend.Host
  ( configureHostCompiler
  , hostBuildBackendToolchain
  , programsMonitorFiles
  , getPkgConfigDb
  ) where

import Distribution.Client.Compat.Prelude
import Prelude ()

import Distribution.Client.BuildBackend.Types (BuildBackendToolchain (..))
import Distribution.Client.DistDirLayout (DistDirLayout (..))
import Distribution.Client.FileMonitor (MonitorFilePath, monitorFileSearchPath, newFileMonitor)
import Distribution.Client.PkgConfigDb (getPkgConfigDbDirs, readPkgConfigDb)
import Distribution.Client.ProjectConfig.Types (MapLast (..), PackageConfig (..), ProjectConfig (..), ProjectConfigShared (..))
import Distribution.Client.RebuildMonad (Rebuild, monitorDirectoryStatus, monitorFiles, rerunIfChanged)
import Distribution.Simple.Compiler (Compiler)
import qualified Distribution.Simple.Configure as Cabal
import Distribution.Simple.Flag (flagToMaybe)
import Distribution.Simple.PackageIndex (InstalledPackageIndex)
import Distribution.Simple.Program (ConfiguredProgram (..), programPath)
import Distribution.Simple.Program.Db (ProgramDb, clearUnconfiguredPrograms, configuredPrograms, defaultProgramDb, prependProgramSearchPath, userSpecifyPaths)
import Distribution.Simple.Program.Find (getSystemSearchPath)
import Distribution.Simple.Utils (info)
import Distribution.Solver.Types.PkgConfigDb (PkgConfigDb)
import Distribution.System (Platform)
import Distribution.Utils.NubList (fromNubList)

import Control.Monad.IO.Class (liftIO)
import Data.Functor ((<&>))
import qualified Data.Map as Map

-- | The compiler and the programs that cabal finds on the host. This is
-- run again when the compiler or @hc-pkg@ change, and when the program
-- search path or @extra-prog-path@ or @program-locations@ change.
--
-- In the case of @GHC@, we configure @ghc@ and @ghc-pkg@, and provide
-- unconfigured attendant programs such as @hsc2hs@, @haddock@ and toolchain
-- programs such as @ar@, @ld@. See 'Distribution.Simple.GHC.configure'.
configureHostCompiler
  :: Verbosity
  -> DistDirLayout
  -> ProjectConfig
  -> Rebuild (Compiler, Platform, ProgramDb)
configureHostCompiler
  verbosity
  DistDirLayout
    { distProjectCacheFile
    }
  ProjectConfig
    { projectConfigShared =
      ProjectConfigShared
        { projectConfigHcFlavor
        , projectConfigHcPath
        , projectConfigHcPkg
        , projectConfigProgPathExtra
        }
    , projectConfigAllPackages =
      PackageConfig
        { packageConfigProgramPaths = packageConfigProgramPathsGlobal
        }
    , projectConfigLocalPackages =
      PackageConfig
        { packageConfigProgramPaths = packageConfigProgramPathsLocal
        , packageConfigProgramPathExtra
        }
    } = do
    let fileMonitorCompiler = newFileMonitor $ distProjectCacheFile "compiler"
        userProgramPaths =
          Map.toList
            . getMapLast
            $ packageConfigProgramPathsGlobal <> packageConfigProgramPathsLocal
        userPaths :: ProgramDb -> ProgramDb
        userPaths = userSpecifyPaths userProgramPaths

    progsearchpath <- liftIO getSystemSearchPath

    (hc, plat, hcProgDb) <-
      rerunIfChanged
        verbosity
        fileMonitorCompiler
        ( hcFlavor
        , hcPath
        , hcPkg
        , progsearchpath
        , packageConfigProgramPathsGlobal
        , packageConfigProgramPathsLocal
        , packageConfigProgramPathExtra
        )
        $ do
          liftIO $ info verbosity "Compiler settings changed, reconfiguring..."
          progdb <- liftIO $ do
            -- Add paths in the global config then paths in the local config
            let addPaths pathList = prependProgramSearchPath verbosity (fromNubList pathList) []
            let globalPaths :: IO ProgramDb = addPaths projectConfigProgPathExtra defaultProgramDb
            let localPaths :: ProgramDb -> IO ProgramDb = addPaths packageConfigProgramPathExtra
            (globalPaths >>= localPaths) <&> userPaths
          result@(_, _, progdb') <-
            liftIO $
              Cabal.configCompiler
                hcFlavor
                hcPath
                progdb
                verbosity
          -- Note that we added the user-supplied program locations and args
          -- for /all/ programs, not just those for the compiler prog and
          -- compiler-related utils. In principle we don't know which programs
          -- the compiler will configure (and it does vary between compilers).
          -- We do know however that the compiler will only configure the
          -- programs it cares about, and those are the ones we monitor here.
          monitorFiles (programsMonitorFiles progdb')
          return result

    -- Now, **outside** of the caching logic of 'rerunIfChanged':
    --
    --  1. Call 'clearUnconfiguredPrograms' to ensure the consistency between
    --     the first run (in-memory) and when deserialising from cache.
    --  2. Add on auxiliary unconfigured programs to the ProgramDb
    --     (e.g. hsc2hs, haddock, ar, ld...).
    --
    -- See Note [Caching the result of configuring the compiler]
    finalProgDb <-
      liftIO $ do
        progDb <-
          Cabal.configCompilerProgDb
            verbosity
            hc
            (clearUnconfiguredPrograms hcProgDb)
            hcPkg
        -- Re-apply the user-supplied program locations: 'configCompilerProgDb'
        -- drops the unconfigured programs (along with any user-specified
        -- locations) and re-adds the toolchain programs (gcc, ar, ld, ...)
        -- without them. Without this, @--with-gcc@ and the @program-locations@
        -- section would have no effect (see #11881).
        return $ userPaths progDb
    return (hc, plat, finalProgDb)
    where
      hcFlavor = flagToMaybe projectConfigHcFlavor
      hcPath = flagToMaybe projectConfigHcPath
      hcPkg = flagToMaybe projectConfigHcPkg

{- Note [Caching the result of configuring the compiler]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We can't straightforwardly cache anything that contains a 'ProgramDb', because
the 'Binary' instance for 'ProgramDb' discards all unconfigured programs.
See that instance, as well as 'restoreProgramDb', for a few more details.

This means that if we try to cache the result of configuring the compiler (which
contains a 'ProgramDb'):

 - On the first run, we will obtain a 'ProgramDb' which may contain several
   unconfigured programs. In particular, configuring GHC will add tools such
   as `ar` and `ld` as unconfigured programs to the 'ProgramDb', with custom
   logic for finding their location based on the location of the GHC binary
   and its associated settings file.
 - On subsequent runs, if we use the cache created by 'rerunIfChanged', we will
   deserialise the 'ProgramDb' from disk, which means it won't include any
   unconfigured programs, which might mean we are unable to find 'ar' or 'ld'.

To solve this, we cache the ProgramDb containing the compiler (which will be
a configured program, hence properly serialised/deserialised), and then
re-compute any attendant unconfigured programs (such as hc-pkg, haddock or build
tools such as ar, ld) using 'configCompilerProgDb'.
We also call 'clearUnconfiguredPrograms' on the ProgramDb returned by
'rerunIfChanged', so that the first-run (in-memory) result behaves the same as
the cache hit result: always drop unconfigured programs.

Another idea would be to simply eagerly configure all unconfigured programs,
as was originally attempted. But this doesn't work, for a couple of reasons:

 - it does more work than necessary, by configuring programs that we may not
   end up needing,
 - it means that we prioritise system executables for built-in build tools
   (such as `alex` and `happy`), instead of using the proper version for a
   package or package component, as specified by a `build-tool-depends` stanza
   or by package-level `extra-prog-path` arguments.
   This lead to bug reports #10633 and #10692.

See #9840 for more information about the problems surrounding the lossy
'Binary ProgramDb' instance.
-}

programsMonitorFiles :: ProgramDb -> [MonitorFilePath]
programsMonitorFiles progdb =
  [ monitor
  | prog <- configuredPrograms progdb
  , monitor <-
      monitorFileSearchPath
        (programMonitorFiles prog)
        (programPath prog)
  ]

hostBuildBackendToolchain
  :: Verbosity
  -> (Compiler, Platform, ProgramDb)
  -> Rebuild InstalledPackageIndex
  -> Rebuild BuildBackendToolchain
hostBuildBackendToolchain verbosity (compiler, platform, programDb) readHostPackageDbs = do
  globalPackages <- readHostPackageDbs
  pkgConfigDb <- getPkgConfigDb verbosity programDb
  return
    BuildBackendToolchain
      { toolchainCompiler = compiler
      , toolchainPlatform = platform
      , toolchainProgramDb = programDb
      , toolchainGlobalPackages = globalPackages
      , toolchainPkgConfigDb = pkgConfigDb
      }

getPkgConfigDb :: Verbosity -> ProgramDb -> Rebuild (Maybe PkgConfigDb)
getPkgConfigDb verbosity progdb = do
  dirs <- liftIO $ getPkgConfigDbDirs verbosity progdb
  -- Just monitor the dirs so we'll notice new .pc files.
  -- Alternatively we could monitor all the .pc files too.
  traverse_ monitorDirectoryStatus dirs
  liftIO $ readPkgConfigDb verbosity progdb
