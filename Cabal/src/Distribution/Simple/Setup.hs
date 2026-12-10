{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- Module      :  Distribution.Simple.Setup
-- Copyright   :  Isaac Jones 2003-2004
--                Duncan Coutts 2007
-- License     :  BSD3
--
-- Maintainer  :  cabal-devel@haskell.org
-- Portability :  portable
--
-- This module defines the command line interface for all the Cabal
-- commands. For each command (like @configure@, @build@ etc) it defines a type
-- that holds all the flags, the default set of flags and a 'CommandUI' that
-- maps command line flags to and from the corresponding flags type.
--
-- All the flags types are instances of 'Monoid', see
-- <http://www.haskell.org/pipermail/cabal-devel/2007-December/001509.html>
-- for an explanation.
--
-- The types defined here get used in the front end and especially in
-- @cabal-install@ which has to do quite a bit of manipulating sets of command
-- line flags.
--
-- This is actually relatively nice, it works quite well. The main change it
-- needs is to unify it with the code for managing sets of fields that can be
-- read and written from files. This would allow us to save configure flags in
-- config files.
module Distribution.Simple.Setup
  ( GlobalFlags (..)
  , emptyGlobalFlags
  , defaultGlobalFlags
  , globalCommand
  , CommonSetupFlags (..)
  , defaultCommonSetupFlags
  , commonSetupTempFileOptions
  , ConfigFlags (..)
  , emptyConfigFlags
  , defaultConfigFlags
  , configureCommand
  , configPrograms
  , readPackageDb
  , readPackageDbList
  , showPackageDb
  , showPackageDbList
  , CopyFlags (..)
  , emptyCopyFlags
  , defaultCopyFlags
  , copyCommand
  , InstallFlags (..)
  , emptyInstallFlags
  , defaultInstallFlags
  , installCommand
  , HaddockTarget (..)
  , HaddockFlags (..)
  , emptyHaddockFlags
  , defaultHaddockFlags
  , haddockCommand
  , Visibility (..)
  , HaddockProjectFlags (..)
  , emptyHaddockProjectFlags
  , defaultHaddockProjectFlags
  , haddockProjectCommand
  , HscolourFlags (..)
  , emptyHscolourFlags
  , defaultHscolourFlags
  , hscolourCommand
  , BuildFlags (..)
  , emptyBuildFlags
  , defaultBuildFlags
  , buildCommand
  , DumpBuildInfo (..)
  , ReplFlags (..)
  , defaultReplFlags
  , replCommand
  , ReplOptions (..)
  , CleanFlags (..)
  , emptyCleanFlags
  , defaultCleanFlags
  , cleanCommand
  , RegisterFlags (..)
  , emptyRegisterFlags
  , defaultRegisterFlags
  , registerCommand
  , unregisterCommand
  , SDistFlags (..)
  , emptySDistFlags
  , defaultSDistFlags
  , sdistCommand
  , TestFlags (..)
  , emptyTestFlags
  , defaultTestFlags
  , testCommand
  , TestShowDetails (..)
  , BenchmarkFlags (..)
  , emptyBenchmarkFlags
  , defaultBenchmarkFlags
  , benchmarkCommand
  , CopyDest (..)
  , configureArgs
  , configureOptions
  , configureCCompiler
  , configureLinker
  , buildOptions
  , haddockOptions
  , haddockProjectOptions
  , installDirsOptions
  , testOptions'
  , benchmarkOptions'
  , programDbOptions
  , programDbPaths'
  , programFlagsDescription
  , replOptions
  , splitArgs
  , defaultDistPref
  , optionDistPref
  , Flag
  , pattern Flag
  , pattern NoFlag
  , toFlag
  , fromFlag
  , fromFlagOrDefault
  , flagToMaybe
  , flagToList
  , maybeToFlag
  , boolOpt
  , boolOpt'
  , trueArg
  , falseArg
  , optionVerbosity
  , BuildingWhat (..)
  , HaskellModulesAction (..)
  , buildingWhatHaskellModules
  , ExtraSourcesAction (..)
  , buildingWhatExtraSources
  , ExtraSourceCommand (..)
  , appendCommandToFile
  , readCommandsFile
  , buildingWhatCommonFlags
  , buildingWhatVerbosity
  , buildingWhatWorkingDir
  , buildingWhatDistPref
  ) where

import Distribution.Compat.Prelude
import Prelude ()

import Distribution.Simple.Flag
import Distribution.Simple.InstallDirs
import Distribution.Types.DumpBuildInfo

import Distribution.Simple.Setup.Benchmark
import Distribution.Simple.Setup.Build
import Distribution.Simple.Setup.Clean
import Distribution.Simple.Setup.Common
import Distribution.Simple.Setup.Config
import Distribution.Simple.Setup.Copy
import Distribution.Simple.Setup.Global
import Distribution.Simple.Setup.Haddock
import Distribution.Simple.Setup.Hscolour
import Distribution.Simple.Setup.Install
import Distribution.Simple.Setup.Register
  ( RegisterFlags (..)
  , defaultRegisterFlags
  , emptyRegisterFlags
  , registerCommand
  , unregisterCommand
  )
import Distribution.Simple.Setup.Repl
import Distribution.Simple.Setup.SDist
import Distribution.Simple.Setup.Test
import Distribution.Simple.Program.GHC (GhcCall)
import Distribution.Utils.Path
import Distribution.Utils.Structured (Tag (..), structuredEncode)

import Distribution.Verbosity (VerbosityFlags)

import qualified Distribution.Compat.Binary as Binary
import qualified Data.ByteString.Lazy as LBS

-- | What kind of build phase are we doing/hooking into?
--
-- Is this a normal build, or is it perhaps for running an interactive
-- session or Haddock?
data BuildingWhat
  = -- | A normal build.
    BuildNormal BuildFlags
  | -- | Build steps for an interactive session.
    BuildRepl ReplFlags
  | -- | Build steps for generating documentation.
    BuildHaddock HaddockFlags
  | -- | Build steps for Hscolour.
    BuildHscolour HscolourFlags
  deriving (Generic, Show)

-- | What a build does about the Haskell modules of a component.
data HaskellModulesAction
  = CompileHaskellModules
  | -- | See 'buildHaskellModuleCommandsFile'.
    WriteHaskellModuleCommands FilePath
  | -- | See 'buildHaskellModulesBuilt'.
    UseBuiltHaskellModules
  deriving (Eq, Show)

buildingWhatHaskellModules :: BuildingWhat -> HaskellModulesAction
buildingWhatHaskellModules = \case
  BuildNormal flags
    | Flag file <- buildHaskellModuleCommandsFile flags -> WriteHaskellModuleCommands file
    | fromFlagOrDefault False (buildHaskellModulesBuilt flags) -> UseBuiltHaskellModules
  _ -> CompileHaskellModules

-- | What a build does about the extra sources of a component: its C,
-- C++, assembly, C-- and JavaScript sources.
data ExtraSourcesAction
  = CompileExtraSources
  | -- | See 'buildExtraSourceCommandsFile'.
    WriteExtraSourceCommands FilePath
  | -- | See 'buildExtraSourcesBuilt'.
    UseBuiltExtraSources
  deriving (Eq, Show)

buildingWhatExtraSources :: BuildingWhat -> ExtraSourcesAction
buildingWhatExtraSources = \case
  BuildNormal flags
    | Flag file <- buildExtraSourceCommandsFile flags -> WriteExtraSourceCommands file
    | fromFlagOrDefault False (buildExtraSourcesBuilt flags) -> UseBuiltExtraSources
  -- The written GHCi call names the objects; whoever runs it builds them.
  BuildRepl flags
    | Flag _ <- replWriteCallFile flags -> UseBuiltExtraSources
  _ -> CompileExtraSources

-- | The compiler call for one extra source in one way, as
-- 'WriteExtraSourceCommands' writes it. The paths are relative to the
-- package directory unless the package names them absolute.
data ExtraSourceCommand = ExtraSourceCommand
  { extraSourceFile :: FilePath
  , extraSourceObjectFile :: FilePath
  , extraSourceCall :: GhcCall
  }
  deriving (Show, Generic)

instance Binary ExtraSourceCommand
instance Structured ExtraSourceCommand

-- | Append a command to a file of commands, as 'WriteHaskellModuleCommands'
-- and 'WriteExtraSourceCommands' do.
appendCommandToFile :: (Binary a, Structured a) => FilePath -> a -> IO ()
appendCommandToFile file = LBS.appendFile file . structuredEncode

-- | The commands that 'appendCommandToFile' wrote to a file, in order.
readCommandsFile :: forall a. (Binary a, Structured a) => FilePath -> IO (Either String [a])
readCommandsFile file = decodeCommands <$> LBS.readFile file
  where
    decodeCommands bytes
      | LBS.null bytes = Right []
      | otherwise = case Binary.decodeOrFail bytes of
          Left (_, _, message) -> Left (file ++ ": " ++ message)
          Right (rest, _, (Tag :: Tag a, command)) -> (command :) <$> decodeCommands rest

buildingWhatCommonFlags :: BuildingWhat -> CommonSetupFlags
buildingWhatCommonFlags = \case
  BuildNormal flags -> buildCommonFlags flags
  BuildRepl flags -> replCommonFlags flags
  BuildHaddock flags -> haddockCommonFlags flags
  BuildHscolour flags -> hscolourCommonFlags flags

buildingWhatVerbosity :: BuildingWhat -> VerbosityFlags
buildingWhatVerbosity = fromFlag . setupVerbosity . buildingWhatCommonFlags

buildingWhatWorkingDir :: BuildingWhat -> Maybe (SymbolicPath CWD (Dir Pkg))
buildingWhatWorkingDir = flagToMaybe . setupWorkingDir . buildingWhatCommonFlags

buildingWhatDistPref :: BuildingWhat -> SymbolicPath Pkg (Dir Dist)
buildingWhatDistPref = fromFlag . setupDistPref . buildingWhatCommonFlags

-- The test cases kinda have to be rewritten from the ground up... :/
-- hunitTests :: [Test]
-- hunitTests =
--    let m = [("ghc", GHC), ("nhc98", NHC), ("hugs", Hugs)]
--        (flags, commands', unkFlags, ers)
--               = getOpt Permute options ["configure", "foobar", "--prefix=/foo", "--ghc", "--nhc98", "--hugs", "--with-compiler=/comp", "--unknown1", "--unknown2", "--install-prefix=/foo", "--user", "--global"]
--       in  [TestLabel "very basic option parsing" $ TestList [
--                 "getOpt flags" ~: "failed" ~:
--                 [Prefix "/foo", GhcFlag, NhcFlag, HugsFlag,
--                  WithCompiler "/comp", InstPrefix "/foo", UserFlag, GlobalFlag]
--                 ~=? flags,
--                 "getOpt commands" ~: "failed" ~: ["configure", "foobar"] ~=? commands',
--                 "getOpt unknown opts" ~: "failed" ~:
--                      ["--unknown1", "--unknown2"] ~=? unkFlags,
--                 "getOpt errors" ~: "failed" ~: [] ~=? ers],
--
--               TestLabel "test location of various compilers" $ TestList
--               ["configure parsing for prefix and compiler flag" ~: "failed" ~:
--                    (Right (ConfigCmd (Just comp, Nothing, Just "/usr/local"), []))
--                   ~=? (parseArgs ["--prefix=/usr/local", "--"++name, "configure"])
--                   | (name, comp) <- m],
--
--               TestLabel "find the package tool" $ TestList
--               ["configure parsing for prefix comp flag, withcompiler" ~: "failed" ~:
--                    (Right (ConfigCmd (Just comp, Just "/foo/comp", Just "/usr/local"), []))
--                   ~=? (parseArgs ["--prefix=/usr/local", "--"++name,
--                                   "--with-compiler=/foo/comp", "configure"])
--                   | (name, comp) <- m],
--
--               TestLabel "simpler commands" $ TestList
--               [flag ~: "failed" ~: (Right (flagCmd, [])) ~=? (parseArgs [flag])
--                   | (flag, flagCmd) <- [("build", BuildCmd),
--                                         ("install", InstallCmd Nothing False),
--                                         ("sdist", SDistCmd),
--                                         ("register", RegisterCmd False)]
--                  ]
--               ]

{- Testing ideas:
   * IO to look for hugs and hugs-pkg (which hugs, etc)
   * quickCheck to test permutations of arguments
   * what other options can we over-ride with a command-line flag?
-}

instance Binary BuildingWhat
instance Structured BuildingWhat
