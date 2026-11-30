{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}

-- |
-- Module      :  Distribution.Simple.Setup.Build
-- Copyright   :  Isaac Jones 2003-2004
--                Duncan Coutts 2007
-- License     :  BSD3
--
-- Maintainer  :  cabal-devel@haskell.org
-- Portability :  portable
--
-- Definition of the build command-line options.
-- See: @Distribution.Simple.Setup@
module Distribution.Simple.Setup.Build
  ( BuildFlags
      ( BuildCommonFlags
      , buildVerbosity
      , buildDistPref
      , buildCabalFilePath
      , buildWorkingDir
      , buildTargets
      , ..
      )
  , emptyBuildFlags
  , defaultBuildFlags
  , buildCommand
  , DumpBuildInfo (..)
  , buildOptions
  ) where

import Distribution.Compat.Prelude hiding (get)
import Prelude ()

import Distribution.Simple.Command hiding (boolOpt, boolOpt')
import Distribution.Simple.Flag
import Distribution.Simple.Program
import Distribution.Simple.Setup.Common
import Distribution.Simple.Utils
import Distribution.Types.DumpBuildInfo
import Distribution.Utils.Path
import Distribution.Verbosity

-- ------------------------------------------------------------

-- * Build flags

-- ------------------------------------------------------------

data BuildFlags = BuildFlags
  { buildCommonFlags :: !CommonSetupFlags
  , buildProgramPaths :: [(String, FilePath)]
  , buildProgramArgs :: [(String, [String])]
  , buildNumJobs :: Flag (Maybe Int)
  , buildUseSemaphore :: Flag String
  , buildHaskellModuleCommandsFile :: Flag FilePath
  -- ^ Write the compiler calls for the Haskell modules of the components to
  -- this file instead of making them, a @GhcCall@ each, as
  -- @appendCommandToFile@ writes them. The build then stops before linking.
  , buildHaskellModuleSpliceCommandsFile :: Flag FilePath
  -- ^ With 'buildHaskellModuleCommandsFile', also write to this file the
  -- calls with the compiler's own way added, for splices that the
  -- component's extensions don't turn on.
  , buildHaskellModulesBuilt :: Flag Bool
  -- ^ Don't compile the Haskell modules; link the components from the
  -- objects already in the build directory.
  , buildExtraSourceCommandsFile :: Flag FilePath
  -- ^ Write the compiler calls for the extra sources to this file, an
  -- @ExtraSourceCommand@ each, as @appendCommandToFile@ writes them, and
  -- stop before linking.
  , buildExtraSourcesBuilt :: Flag Bool
  -- ^ Don't compile the extra sources; link the components with their
  -- objects already in the build directory.
  }
  deriving (Read, Show, Generic)
  deriving (Semigroup, Monoid) via Generically BuildFlags

pattern BuildCommonFlags
  :: Flag VerbosityFlags
  -> Flag (SymbolicPath Pkg (Dir Dist))
  -> Flag (SymbolicPath CWD (Dir Pkg))
  -> Flag (SymbolicPath Pkg File)
  -> [String]
  -> BuildFlags
pattern BuildCommonFlags
  { buildVerbosity
  , buildDistPref
  , buildWorkingDir
  , buildCabalFilePath
  , buildTargets
  } <-
  ( buildCommonFlags ->
      CommonSetupFlags
        { setupVerbosity = buildVerbosity
        , setupDistPref = buildDistPref
        , setupWorkingDir = buildWorkingDir
        , setupCabalFilePath = buildCabalFilePath
        , setupTargets = buildTargets
        }
    )

instance Binary BuildFlags
instance Structured BuildFlags

defaultBuildFlags :: BuildFlags
defaultBuildFlags =
  BuildFlags
    { buildCommonFlags = defaultCommonSetupFlags
    , buildProgramPaths = mempty
    , buildProgramArgs = []
    , buildNumJobs = mempty
    , buildUseSemaphore = NoFlag
    , buildHaskellModuleCommandsFile = NoFlag
    , buildHaskellModuleSpliceCommandsFile = NoFlag
    , buildHaskellModulesBuilt = NoFlag
    , buildExtraSourceCommandsFile = NoFlag
    , buildExtraSourcesBuilt = NoFlag
    }

buildCommand :: ProgramDb -> CommandUI BuildFlags
buildCommand progDb =
  CommandUI
    { commandName = "build"
    , commandSynopsis = "Compile all/specific components."
    , commandDescription = Just $ \_ ->
        wrapText $
          "Components encompass executables, tests, and benchmarks.\n"
            ++ "\n"
            ++ "Affected by configuration options, see `configure`.\n"
    , commandNotes = Just $ \pname ->
        "Examples:\n"
          ++ "  "
          ++ pname
          ++ " build           "
          ++ "    All the components in the package\n"
          ++ "  "
          ++ pname
          ++ " build foo       "
          ++ "    A component (i.e. lib, exe, test suite)\n\n"
          ++ programFlagsDescription progDb
    , -- TODO: re-enable once we have support for module/file targets
      --        ++ "  " ++ pname ++ " build Foo.Bar   "
      --        ++ "    A module\n"
      --        ++ "  " ++ pname ++ " build Foo/Bar.hs"
      --        ++ "    A file\n\n"
      --        ++ "If a target is ambiguous it can be qualified with the component "
      --        ++ "name, e.g.\n"
      --        ++ "  " ++ pname ++ " build foo:Foo.Bar\n"
      --        ++ "  " ++ pname ++ " build testsuite1:Foo/Bar.hs\n"
      commandUsage =
        usageAlternatives
          "build"
          [ "[FLAGS]"
          , "COMPONENTS [FLAGS]"
          ]
    , commandDefaultFlags = defaultBuildFlags
    , commandOptions = buildOptions progDb
    }

buildOptions
  :: ProgramDb
  -> ShowOrParseArgs
  -> [OptionField BuildFlags]
buildOptions progDb showOrParseArgs =
  withCommonSetupOptions
    buildCommonFlags
    (\c f -> f{buildCommonFlags = c})
    showOrParseArgs
    [ optionNumJobs
        buildNumJobs
        (\v flags -> flags{buildNumJobs = v})
    , option
        []
        ["semaphore"]
        "Use the specified semaphore identifier so GHC can compile components in parallel"
        buildUseSemaphore
        (\v flags -> flags{buildUseSemaphore = v})
        (reqArg' "SEMAPHORE" Flag flagToList)
    , option
        []
        ["write-haskell-module-commands"]
        ( "Write the binary GhcCall records of the compiler calls for the "
            ++ "Haskell modules to this file instead of making the calls, and "
            ++ "stop before linking"
        )
        buildHaskellModuleCommandsFile
        (\v flags -> flags{buildHaskellModuleCommandsFile = v})
        (reqArg' "FILE" Flag flagToList)
    , option
        []
        ["write-haskell-module-splice-commands"]
        ( "With --write-haskell-module-commands, also write to this file the "
            ++ "calls for the components' ways with the compiler's own way, "
            ++ "which splices need"
        )
        buildHaskellModuleSpliceCommandsFile
        (\v flags -> flags{buildHaskellModuleSpliceCommandsFile = v})
        (reqArg' "FILE" Flag flagToList)
    , option
        []
        ["haskell-modules-are-built"]
        ( "Don't compile the Haskell modules, and link the components from the "
            ++ "objects that are in the build directory"
        )
        buildHaskellModulesBuilt
        (\v flags -> flags{buildHaskellModulesBuilt = v})
        trueArg
    , option
        []
        ["write-extra-source-commands"]
        ( "Write the compiler calls for the C, C++ and other extra sources to "
            ++ "this file instead of making the calls, and stop before linking"
        )
        buildExtraSourceCommandsFile
        (\v flags -> flags{buildExtraSourceCommandsFile = v})
        (reqArg' "FILE" Flag flagToList)
    , option
        []
        ["extra-sources-are-built"]
        ( "Don't compile the C, C++ and other extra sources, and link the "
            ++ "components with their objects that are in the build directory"
        )
        buildExtraSourcesBuilt
        (\v flags -> flags{buildExtraSourcesBuilt = v})
        trueArg
    ]
    ++ programDbPaths
      progDb
      showOrParseArgs
      buildProgramPaths
      (\v flags -> flags{buildProgramPaths = v})
    ++ programDbOption
      progDb
      showOrParseArgs
      buildProgramArgs
      (\v fs -> fs{buildProgramArgs = v})
    ++ programDbOptions
      progDb
      showOrParseArgs
      buildProgramArgs
      (\v flags -> flags{buildProgramArgs = v})

emptyBuildFlags :: BuildFlags
emptyBuildFlags = mempty
