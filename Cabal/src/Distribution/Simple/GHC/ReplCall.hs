{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE PatternSynonyms #-}

-- | A component's GHCi call as a value. @Setup repl --write-repl-call@
-- writes it instead of starting GHCi, so that another program can start
-- GHCi for the component later, with the build products and the output
-- directories somewhere else than in the dist directory that Setup ran with.
module Distribution.Simple.GHC.ReplCall
  ( ReplCall (..)
  , ReplCallRoots (..)
  , replCallPathInDistDirectory
  , relocateReplCall
  , replCallUnitArguments
  , writeReplCall
  , readReplCall
  ) where

import Distribution.Compat.Prelude
import Prelude ()

import qualified Data.ByteString.Lazy as LBS
import Data.List (stripPrefix)
import qualified Data.Map as Map
import qualified Data.Text as Text
import Distribution.ModuleName (ModuleName)
import Distribution.Package (PackageName)
import Distribution.Pretty (prettyShow)
import Distribution.Simple.Compiler (PackageDBStack, reexportedAsSupported)
import Distribution.Simple.Errors (CabalException (MultiReplDoesNotSupportComplexReexportedModules))
import Distribution.Simple.Flag (pattern NoFlag)
import Distribution.Simple.Program.GHC
import Distribution.Simple.Program.Types (programOverrideArgs)
import Distribution.Types.ComponentName (ComponentName)
import Distribution.Utils.Structured (structuredDecodeOrFailIO, structuredEncode)
import System.FilePath (isAbsolute, joinPath, splitDirectories, (</>))

-- | GHCi's call for a component, with what a multi-repl unit adds to it.
data ReplCall = ReplCall
  { replCallGhc :: GhcCall
  -- ^ The call in interactive mode, with the component's modules and its
  -- extra sources' objects. Relative paths are relative to the package
  -- directory.
  , replCallDistDirectory :: FilePath
  -- ^ The dist directory that Setup ran with, relative to the package
  -- directory. The call's paths in it are build products and GHCi's output
  -- directories.
  , replCallPackageName :: PackageName
  , replCallComponentName :: ComponentName
  , replCallReexportedModules :: [(ModuleName, ModuleName)]
  -- ^ A library's reexported modules, by their name in the other package
  -- and their name here.
  , replCallHiddenModules :: [ModuleName]
  }
  deriving (Show, Generic)

instance Binary ReplCall
instance Structured ReplCall

-- | Where 'relocateReplCall' puts the paths of a call.
data ReplCallRoots = ReplCallRoots
  { replRootBuiltObjects :: Map FilePath FilePath
  -- ^ Objects of extra sources by their path in the call, which is the
  -- object path of their @ExtraSourceCommand@.
  , replRootBuildProducts :: FilePath
  -- ^ A directory with the other build products, in the dist directory's
  -- layout.
  , replRootOutputDirectory :: FilePath
  -- ^ A directory that takes the dist directory's place for GHCi's
  -- objects, interfaces and stubs.
  , replRootPackageDatabases :: PackageDBStack
  }

-- | A path of the call relative to its dist directory, if it's in it.
replCallPathInDistDirectory :: ReplCall -> FilePath -> Maybe FilePath
replCallPathInDistDirectory call path
  | isAbsolute path = Nothing
  | otherwise = joinPath <$> stripPrefix (pathParts (replCallDistDirectory call)) (pathParts path)
  where
    pathParts = filter (/= ".") . splitDirectories

-- | The call with the paths in its dist directory moved to the roots and
-- the roots' package databases. Paths in the package directory and
-- absolute paths stay.
relocateReplCall :: ReplCallRoots -> ReplCall -> ReplCall
relocateReplCall roots call =
  call
    { replCallGhc =
        ghcCall
          { ghcCallOptions =
              (mapGhcOptionsPaths relocate (ghcCallOptions ghcCall))
                { ghcOptPackageDBs = replRootPackageDatabases roots
                }
          }
    }
  where
    ghcCall = replCallGhc call
    relocate kind path = case replCallPathInDistDirectory call path of
      Nothing -> path
      Just pathInDist -> case kind of
        GhcOutputPath -> replRootOutputDirectory roots </> pathInDist
        GhcInputPath ->
          fromMaybe
            (replRootBuildProducts roots </> pathInDist)
            (Map.lookup path (replRootBuiltObjects roots))

-- | The call's arguments as a multi-repl unit, for @-unit \@FILE@, with
-- @-working-dir@ when given a working directory.
replCallUnitArguments :: Maybe FilePath -> ReplCall -> Either CabalException [String]
replCallUnitArguments workingDirectory call = do
  reexportedModules <- traverse renderReexportedModule (replCallReexportedModules call)
  pure $
    concat
      [ ["-this-package-name", prettyShow (replCallPackageName call)]
      , concat [["-working-dir", directory] | directory <- maybeToList workingDirectory]
      , concat [["-reexported-module", reexportedModule] | reexportedModule <- reexportedModules]
      , concat [["-hidden-module", prettyShow hiddenModule] | hiddenModule <- replCallHiddenModules call]
      , map
          Text.unpack
          (renderGhcOptions (ghcCallCompiler ghcCall) (ghcCallPlatform ghcCall) (ghcCallOptions ghcCall){ghcOptMode = NoFlag})
      , programOverrideArgs (ghcCallProgram ghcCall)
      ]
  where
    ghcCall = replCallGhc call
    renderReexportedModule (fromModule, toModule)
      | reexportedAsSupported (ghcCallCompiler ghcCall) =
          Right (prettyShow fromModule ++ " as " ++ prettyShow toModule)
      | fromModule == toModule = Right (prettyShow toModule)
      | otherwise =
          Left (MultiReplDoesNotSupportComplexReexportedModules (replCallPackageName call) (replCallComponentName call))

writeReplCall :: FilePath -> ReplCall -> IO ()
writeReplCall file = LBS.writeFile file . structuredEncode

readReplCall :: FilePath -> IO (Either String ReplCall)
readReplCall file = either (Left . ((file ++ ": ") ++)) Right <$> (structuredDecodeOrFailIO =<< LBS.readFile file)
