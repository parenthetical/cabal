module UnitTests.Distribution.Solver.Types.ComponentPlan (tests) where

import qualified Data.ByteString.Char8 as BS8
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)

import Distribution.Types.Component (componentName)
import Distribution.Types.Module (Module (..))
import Distribution.Types.UnitId (unsafeMkDefUnitId)
import Distribution.Backpack.LinkedComponent (LinkedComponent (..))
import Distribution.Backpack.ModuleShape (ModuleShape (..))
import Distribution.Compat.Graph (IsNode (..))
import qualified Distribution.ModuleName as ModuleName
import qualified Distribution.Compat.Graph as Graph
import Distribution.CabalSpecVersion (CabalSpecVersion (..), cabalSpecMinimumLibraryVersion)
import Distribution.Compiler (AbiTag (..), buildCompilerId, unknownCompilerInfo)
import Distribution.Package
import Distribution.PackageDescription
import Distribution.PackageDescription.Parsec (parseGenericPackageDescriptionMaybe)
import Distribution.System (buildPlatform)
import Distribution.Version (mkVersion)

import qualified Distribution.Solver.Types.ComponentDeps as CD
import Distribution.Solver.Types.ComponentPlan
import Distribution.Solver.Types.OptionalStanza (OptionalStanza (..), optStanzaSetFromList)
import Distribution.Solver.Types.ResolverPackage (ResolverPackage (..))
import Distribution.Solver.Types.SolverId (SolverId (..))
import Distribution.Solver.Types.SolverPackage (SolverPackage (..))
import Distribution.Solver.Types.SourcePackage (SourcePackage (..))

import Test.Tasty
import Test.Tasty.HUnit

tests :: [TestTree]
tests =
  [ testCase "components of a package depend on each other" $
      nodeDeps [pkg "a" [aCabal] []] (key "a" (CExeName (mkComponentNameOf "a-exe")))
        @?= [key "a" (CLibName LMainLibName)]
  , testCase "a component depends on the library of another package" $
      nodeDeps [pkg "a" [aCabal] [], pkg "b" [bCabal "a"] [("a", [CD.ComponentLib])]] (key "b" (CLibName LMainLibName))
        @?= [key "a" (CLibName LMainLibName)]
  , testCase "a component depends on the executable it names in build-tools" $
      nodeDeps
        [ pkg "happy" [happyCabal] []
        , withExeDeps [("happy", [CD.ComponentLib])] (pkg "l" [legacyToolCabal] [])
        ]
        (key "l" (CLibName LMainLibName))
        @?= [key "happy" (CExeName (mkComponentNameOf "happy"))]
  , testCase "an executable dependency names the executable" $
      exeDepsOf
        [ pkg "happy" [happyCabal] []
        , withExeDeps [("happy", [CD.ComponentLib])] (pkg "l" [legacyToolCabal] [])
        ]
        (key "l" (CLibName LMainLibName))
        @?= [PlannedExeDependency (key "happy" (CExeName (mkComponentNameOf "happy"))) (mkComponentNameOf "happy")]
  , testCase "an executable dependency on a Custom package names the executable" $
      exeDepsOf
        [ pkg "c" [customExeCabal] []
        , withExeDeps [("c", [CD.ComponentLib])] (pkg "t" [toolUserCabal "c:c-exe"] [])
        ]
        (key "t" (CLibName LMainLibName))
        @?= [PlannedExeDependency (wholeKey "c") (mkComponentNameOf "c-exe")]
  , testCase "a Custom package is one whole node" $ do
      let plan = expectPlan [pkg "c" [customCabal] []]
      sort (map nodeKey (Graph.toList plan)) @?= [wholeKey "c"]
  , testCase "a dependency on a Custom package points at its whole node" $
      nodeDeps [pkg "c" [customCabal] [], pkg "b" [bCabal "c"] [("c", [CD.ComponentLib])]] (key "b" (CLibName LMainLibName))
        @?= [wholeKey "c"]
  , testCase "a Custom package depends on the libraries of its setup-depends" $ do
      let plan = expectPlan [pkg "str-impl" [strImplCabal] [], pkg "c" [customCabal] [("str-impl", [CD.ComponentSetup])]]
      nodeDepsIn plan (wholeKey "c") @?= [strImplKey]
      maybe [] nodeSetupDependencies (Graph.lookup (wholeKey "c") plan) @?= [strImplKey]
  , testCase "a package built whole without its tests doesn't need what only they need" $ do
      let withTests = expectWholePackage "c" customTestPkgs
          withoutTests = wholePackageWithStanzas (optStanzaSetFromList []) withTests
      plannedPackageLibDeps withTests @?= [strImplKey]
      plannedPackageLibDeps withoutTests @?= []
      map (componentName . fst) (plannedPackageComponents withoutTests) @?= [CLibName LMainLibName]
  , testCase "a package built whole with the stanzas it has stays the same" $ do
      let withTests = expectWholePackage "c" customTestPkgs
      wholePackageWithStanzas (optStanzaSetFromList [TestStanzas, BenchStanzas]) withTests @?= withTests
  , testCase "a setup script gets the Cabal that its setup-depends need" $
      plannedPackageSetupCabalVersion
        ( expectWholePackage
            "c"
            [ pkg "Cabal" [libraryCabal "Cabal"] []
            , pkg "setup-helper" [libraryUsingCabal "setup-helper" "Cabal"] [("Cabal", [CD.ComponentLib])]
            , pkg "c" [customCabal] [("setup-helper", [CD.ComponentSetup])]
            ]
        )
        @?= mkVersion [1]
  , testCase "a setup script without Cabal among its setup-depends gets the oldest for its cabal-version" $
      plannedPackageSetupCabalVersion (expectWholePackage "c" [pkg "str-impl" [strImplCabal] [], pkg "c" [customCabal] [("str-impl", [CD.ComponentSetup])]])
        @?= mkVersion (cabalSpecMinimumLibraryVersion CabalSpecV3_0)
  , testCase "the roots of a plan are the nodes that nothing else needs" $
      sort (componentPlanRoots (expectPlan [pkg "a" [aCabal] [], pkg "b" [bCabal "a"] [("a", [CD.ComponentLib])]]))
        @?= sort [key "a" (CExeName (mkComponentNameOf "a-exe")), key "b" (CLibName LMainLibName)]
  , testCase "a dependency the solver chose nothing for is a problem" $
      case componentPlan True False buildPlatform compiler [pkg "b" [bCabal "a"] []] of
        Left (NoSolverChoice _ _ pn :| []) -> pn @?= mkPackageName "a"
        other -> assertFailure ("expected a NoSolverChoice problem, got " ++ show (fmap Graph.toList other))
  , testCase "components that depend on each other in a cycle are a problem" $
      case componentPlan True False buildPlatform compiler [pkg "y" [cycleCabal] []] of
        Left (ComponentCycle pid cns :| []) -> do
          pid @?= pkgId "y"
          sort cns @?= [CLibName LMainLibName, CExeName (mkComponentNameOf "y-exe")]
        other -> assertFailure ("expected a ComponentCycle problem, got " ++ show (fmap Graph.toList other))
  , testCase "a package's components are ordered by their dependencies" $
      fmap (map (componentName . fst)) (packageComponentsInOrder (expectPlan [pkg "a" [aCabal] []]) (pkgId "a"))
        @?= Just [CLibName LMainLibName, CExeName (mkComponentNameOf "a-exe")]
  , testGroup
      "Backpack"
      [ testCase "an indefinite library has holes and no instantiation of its own" $ do
          let plan = expectPlan [pkg "p" [indefCabal] []]
          fmap modShapeRequires (shapeOf plan (key "p" (CLibName LMainLibName)))
            @?= Just (Set.singleton (ModuleName.fromString "Str"))
          [k | k@PlanInstantiationKey{} <- map nodeKey (Graph.toList plan)] @?= []
      , testCase "a package that fills the holes depends on an instantiation" $ do
          let plan = expectPlan backpackPkgs
          nodeDepsIn plan (key "q" (CLibName LMainLibName))
            @?= sort [strImplKey, pInstKey]
      , testCase "the instantiation depends on the indefinite library and the hole's filler" $ do
          let plan = expectPlan backpackPkgs
          nodeDepsIn plan pInstKey @?= sort [key "p" (CLibName LMainLibName), strImplKey]
      , testCase "a definite library has no holes" $ do
          let plan = expectPlan backpackPkgs
          fmap modShapeRequires (shapeOf plan (key "q" (CLibName LMainLibName)))
            @?= Just Set.empty
      , testCase "a mix-in of a library that isn't depended on is a problem" $
          case componentPlan True False buildPlatform compiler [pkg "r" [badMixinCabal] []] of
            Left (LinkingProblem pid _ _ :| []) -> pid @?= pkgId "r"
            other -> assertFailure ("expected a LinkingProblem, got " ++ show (fmap Graph.toList other))
      ]
  ]
  where
    backpackPkgs =
      [ pkg "p" [indefCabal] []
      , pkg "str-impl" [strImplCabal] []
      , pkg "q" [instCabal] [("p", [CD.ComponentLib]), ("str-impl", [CD.ComponentLib])]
      ]
    strImplKey = key "str-impl" (CLibName LMainLibName)
    customTestPkgs =
      [ pkg "str-impl" [strImplCabal] []
      , withStanzas [TestStanzas] (pkg "c" [customTestCabal] [("str-impl", [CD.ComponentTest (mkComponentNameOf "c-test")])])
      ]
    expectWholePackage n pkgs = case Graph.lookup (wholeKey n) (expectPlan pkgs) of
      Just (PlanWholePackage p) -> p
      _ -> error ("no whole-package node for " ++ n)
    -- The instantiation of @p@ with @str-impl@'s @Str@, under the plan's
    -- deterministic ids.
    pInstKey =
      PlanInstantiationKey
        (PlannedId (pkgId "p"))
        (CLibName LMainLibName)
        ( Map.singleton
            (ModuleName.fromString "Str")
            ( Module
                (unsafeMkDefUnitId (newSimpleUnitId (planComponentId (pkgId "str-impl") (CLibName LMainLibName))))
                (ModuleName.fromString "Str")
            )
        )

    nodeDepsIn plan k = sort (maybe [] nodeNeighbors (Graph.lookup k plan))

    shapeOf plan k = case Graph.lookup k plan of
      Just (PlanComponent c) -> lc_shape <$> plannedComponentLinked c
      _ -> Nothing

    compiler = unknownCompilerInfo buildCompilerId NoAbiTag

    expectPlan pkgs = either (\ps -> error ("componentPlan failed: " ++ show ps)) id (componentPlan True False buildPlatform compiler pkgs)

    nodeDeps pkgs k = sort (maybe [] nodeNeighbors (Graph.lookup k (expectPlan pkgs)))

    exeDepsOf pkgs k = maybe [] nodeExeDependencies (Graph.lookup k (expectPlan pkgs))

    key n cn = PlanNodeKey (PlannedId (pkgId n)) (Just cn)
    wholeKey n = PlanNodeKey (PlannedId (pkgId n)) Nothing

pkgId :: String -> PackageId
pkgId n = PackageIdentifier (mkPackageName n) (mkVersion [1])

-- | A source package of the solver's plan, with the solver's choice of
-- packages for each of its components' library dependencies.
pkg :: String -> [String] -> [(String, [CD.Component])] -> ResolverPackage ()
pkg n cabalLines deps =
  Configured
    SolverPackage
      { solverPkgSource =
          SourcePackage
            { srcpkgPackageId = pkgId n
            , srcpkgDescription = gpd
            , srcpkgSource = ()
            , srcpkgDescrOverride = Nothing
            }
      , solverPkgFlags = mempty
      , solverPkgStanzas = optStanzaSetFromList []
      , solverPkgLibDeps =
          CD.fromList [(c, [PlannedId (pkgId d)]) | (d, cs) <- deps, c <- cs]
      , solverPkgExeDeps = mempty
      }
  where
    gpd =
      fromMaybe (error ("can't parse the .cabal file of " ++ n)) $
        parseGenericPackageDescriptionMaybe (BS8.pack (unlines cabalLines))

-- | The package with the solver's choice of test and benchmark stanzas.
withStanzas :: [OptionalStanza] -> ResolverPackage () -> ResolverPackage ()
withStanzas stanzas (Configured spkg) = Configured spkg{solverPkgStanzas = optStanzaSetFromList stanzas}
withStanzas _ other = other

-- | The package with the solver's choice of packages for its components'
-- executable dependencies.
withExeDeps :: [(String, [CD.Component])] -> ResolverPackage () -> ResolverPackage ()
withExeDeps deps (Configured spkg) =
  Configured spkg{solverPkgExeDeps = CD.fromList [(c, [PlannedId (pkgId d)]) | (d, cs) <- deps, c <- cs]}
withExeDeps _ other = other

-- | A package @happy@ with an executable @happy@.
happyCabal :: String
happyCabal =
  unlines
    [ "cabal-version: 3.0"
    , "name: happy"
    , "version: 1"
    , "executable happy"
    , "  main-is: Main.hs"
    , "  default-language: Haskell2010"
    ]

-- | A package @l@ whose library needs @happy@ through the legacy
-- @build-tools@ field, which cabal-version 3.0 removed.
legacyToolCabal :: String
legacyToolCabal =
  unlines
    [ "cabal-version: 2.4"
    , "name: l"
    , "version: 1"
    , "library"
    , "  build-tools: happy"
    , "  default-language: Haskell2010"
    ]

-- | A package with a library and an executable that uses it.
aCabal :: String
aCabal =
  unlines
    [ "cabal-version: 3.0"
    , "name: a"
    , "version: 1"
    , "library"
    , "  default-language: Haskell2010"
    , "executable a-exe"
    , "  main-is: Main.hs"
    , "  build-depends: a"
    , "  default-language: Haskell2010"
    ]

-- | A package @b@ whose library uses package @dep@'s library.
bCabal :: String -> String
bCabal dep =
  unlines
    [ "cabal-version: 3.0"
    , "name: b"
    , "version: 1"
    , "library"
    , "  build-depends: " ++ dep
    , "  default-language: Haskell2010"
    ]

-- | A package @c@ with a Custom setup.
customCabal :: String
customCabal =
  unlines
    [ "cabal-version: 3.0"
    , "name: c"
    , "version: 1"
    , "build-type: Custom"
    , "custom-setup"
    , "  setup-depends: base"
    , "library"
    , "  default-language: Haskell2010"
    ]

-- | A package with a library and nothing else.
libraryCabal :: String -> String
libraryCabal n =
  unlines
    [ "cabal-version: 3.0"
    , "name: " ++ n
    , "version: 1"
    , "library"
    , "  default-language: Haskell2010"
    ]

-- | A package whose library uses the given package.
libraryUsingCabal :: String -> String -> String
libraryUsingCabal n dep =
  unlines
    [ "cabal-version: 3.0"
    , "name: " ++ n
    , "version: 1"
    , "library"
    , "  build-depends: " ++ dep
    , "  default-language: Haskell2010"
    ]

-- | A package @c@ with a Custom setup and a test suite that uses
-- @str-impl@.
customTestCabal :: String
customTestCabal =
  unlines
    [ "cabal-version: 3.0"
    , "name: c"
    , "version: 1"
    , "build-type: Custom"
    , "custom-setup"
    , "  setup-depends: base"
    , "library"
    , "  default-language: Haskell2010"
    , "test-suite c-test"
    , "  type: exitcode-stdio-1.0"
    , "  main-is: Test.hs"
    , "  build-depends: str-impl"
    , "  default-language: Haskell2010"
    ]

-- | A package @c@ with a Custom setup and an executable @c-exe@.
customExeCabal :: String
customExeCabal =
  unlines
    [ "cabal-version: 3.0"
    , "name: c"
    , "version: 1"
    , "build-type: Custom"
    , "custom-setup"
    , "  setup-depends: base"
    , "executable c-exe"
    , "  main-is: Main.hs"
    , "  default-language: Haskell2010"
    ]

-- | A package @t@ whose library needs the given executable.
toolUserCabal :: String -> String
toolUserCabal tool =
  unlines
    [ "cabal-version: 3.0"
    , "name: t"
    , "version: 1"
    , "library"
    , "  build-tool-depends: " ++ tool
    , "  default-language: Haskell2010"
    ]

-- | A package @p@ with an indefinite library: it has a hole @Str@.
indefCabal :: String
indefCabal =
  unlines
    [ "cabal-version: 3.0"
    , "name: p"
    , "version: 1"
    , "library"
    , "  signatures: Str"
    , "  exposed-modules: P"
    , "  default-language: Haskell2010"
    ]

-- | A package @str-impl@ whose library provides a module @Str@.
strImplCabal :: String
strImplCabal =
  unlines
    [ "cabal-version: 3.0"
    , "name: str-impl"
    , "version: 1"
    , "library"
    , "  exposed-modules: Str"
    , "  default-language: Haskell2010"
    ]

-- | A package @q@ that fills @p@'s hole with @str-impl@'s @Str@, just by
-- having both in scope.
instCabal :: String
instCabal =
  unlines
    [ "cabal-version: 3.0"
    , "name: q"
    , "version: 1"
    , "library"
    , "  build-depends: p, str-impl"
    , "  exposed-modules: Q"
    , "  default-language: Haskell2010"
    ]

-- | A package @r@ with a mix-in of a package it doesn't depend on.
badMixinCabal :: String
badMixinCabal =
  unlines
    [ "cabal-version: 3.0"
    , "name: r"
    , "version: 1"
    , "library"
    , "  mixins: p"
    , "  default-language: Haskell2010"
    ]

-- | A package @y@ whose library needs its own executable as a build tool,
-- and whose executable needs its library.
cycleCabal :: String
cycleCabal =
  unlines
    [ "cabal-version: 3.0"
    , "name: y"
    , "version: 1"
    , "library"
    , "  build-tool-depends: y:y-exe"
    , "  default-language: Haskell2010"
    , "executable y-exe"
    , "  main-is: Main.hs"
    , "  build-depends: y"
    , "  default-language: Haskell2010"
    ]
