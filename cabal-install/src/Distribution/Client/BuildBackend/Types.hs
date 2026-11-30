{-# LANGUAGE DeriveGeneric #-}

-- | The build backend as a value, since configs and plans are cached. What
-- each backend does is in "Distribution.Client.BuildBackend".
module Distribution.Client.BuildBackend.Types
  ( BuildBackend (..)
  , BuildBackendToolchain (..)
  , buildBackendUnitProgramPathExtra
  ) where

import Distribution.Client.Compat.Prelude
import Prelude ()

import Distribution.Simple.Compiler (Compiler)
import Distribution.Simple.PackageIndex (InstalledPackageIndex)
import Distribution.Simple.Program.Db (ProgramDb)
import Distribution.Solver.Types.PkgConfigDb (PkgConfigDb)
import Distribution.System (Platform)

data BuildBackend
  = -- | cabal's own phases: each unit's Setup steps run on the host, with
    -- the programs and the C libraries that cabal finds there.
    HostBuildBackend
  | -- | A program that builds the plan's units, from CABAL_BUILD_BACKEND.
    ProgramBuildBackend FilePath
  deriving (Eq, Show, Generic)

instance Binary BuildBackend
instance NFData BuildBackend
instance Structured BuildBackend

-- | The compiler, programs and package databases that planning uses.
data BuildBackendToolchain = BuildBackendToolchain
  { toolchainCompiler :: Compiler
  , toolchainPlatform :: Platform
  , toolchainProgramDb :: ProgramDb
  , toolchainGlobalPackages :: InstalledPackageIndex
  , toolchainPkgConfigDb :: Maybe PkgConfigDb
  }
  deriving (Generic)

instance Binary BuildBackendToolchain
instance Structured BuildBackendToolchain

-- | What a unit's configure gets of @extra-prog-path@. A program's units
-- get their programs from the program, not from directories on the host.
buildBackendUnitProgramPathExtra :: BuildBackend -> [FilePath] -> [FilePath]
buildBackendUnitProgramPathExtra HostBuildBackend directories = directories
buildBackendUnitProgramPathExtra (ProgramBuildBackend _) _ = []
