{-# LANGUAGE DeriveGeneric #-}

-- | The build backend as a value, since configs and plans are cached. What
-- each backend does is in "Distribution.Client.BuildBackend".
module Distribution.Client.BuildBackend.Types
  ( BuildBackend (..)
  , buildBackendCacheFileName
  , buildBackendUnitProgramPathExtra
  , buildBackendConfiguresInBuildDirectory
  ) where

import Distribution.Client.Compat.Prelude
import Prelude ()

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

-- | The name of one of a package's cache files. A program's builds keep
-- their own, so that switching backends builds the package again.
buildBackendCacheFileName :: BuildBackend -> String -> String
buildBackendCacheFileName HostBuildBackend name = name
buildBackendCacheFileName (ProgramBuildBackend _) name = "build-backend-" ++ name

-- | What a unit's configure gets of @extra-prog-path@. A program's units
-- get their programs from the program, not from directories on the host.
buildBackendUnitProgramPathExtra :: BuildBackend -> [FilePath] -> [FilePath]
buildBackendUnitProgramPathExtra HostBuildBackend directories = directories
buildBackendUnitProgramPathExtra (ProgramBuildBackend _) _ = []

-- | Whether a unit that the backend built in place has its configuration
-- in its build directory. A program builds the unit elsewhere, so cabal
-- configures it before a repl or a test needs the configuration.
buildBackendConfiguresInBuildDirectory :: BuildBackend -> Bool
buildBackendConfiguresInBuildDirectory HostBuildBackend = True
buildBackendConfiguresInBuildDirectory (ProgramBuildBackend _) = False
