{-# LANGUAGE DeriveAnyClass #-}
module Pier.Build.Components
    ( buildPackageRules
    , askBuiltLibrary
    , askMaybeBuiltLibrary
    , askBuiltExecutables
    , askBuiltExecutable
    , askBuiltTestSuite
    , askBuiltTestSuites
    , BuiltBinary(..)
    )
    where

import Control.Monad (filterM, when, (>=>))
import Data.List (find, intercalate, nub)
import Data.Maybe (fromMaybe, isJust)
import Development.Shake
import Development.Shake.Classes
import Development.Shake.FilePath hiding (exe)
import Distribution.Package
import Distribution.PackageDescription
import Distribution.System (buildOS, OS(..))
import Distribution.Pretty (prettyShow)
import Distribution.PackageDescription.Parsec
    (parseGenericPackageDescription, runParseResult)
import Distribution.Utils.Path (getSymbolicPath)
import GHC.Generics hiding (packageName)

import qualified Data.HashMap.Strict as HM
import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified Distribution.InstalledPackageInfo as IP

import Pier.Build.Config
import Pier.Build.ConfiguredPackage
import Pier.Build.Executable
import Pier.Build.Hooks
import Pier.Build.Package (flattenToDefaultFlags)
import Pier.Build.CFlags
import Pier.Build.Stackage
import Pier.Build.TargetInfo
import Pier.Core.Artifact
import Pier.Core.Persistent


buildPackageRules :: Rules ()
buildPackageRules = do
    addPersistent buildLibrary
    addPersistent getBuiltinLib
    addPersistent buildExecutables
    addPersistent buildExecutable
    addPersistent buildTestSuites
    addPersistent buildTestSuite
    addPersistent configureWithHooks

data BuiltLibraryQ = BuiltLibraryQ PackageName LibraryName
    deriving (Eq, Generic, Hashable, Binary, NFData)
type instance RuleResult BuiltLibraryQ = Maybe BuiltLibrary

instance Show BuiltLibraryQ where
    show (BuiltLibraryQ p l) = "Library " ++ showLibrary p l

showLibrary :: PackageName -> LibraryName -> String
showLibrary p LMainLibName = prettyShow p
showLibrary p (LSubLibName l) = prettyShow p ++ ":" ++ prettyShow l

-- ghc --package-db .../text-1234.pkg/db --package-id text-1234
data BuiltLibrary = BuiltLibrary
    { builtPackageId :: PackageIdentifier
    , builtLibName :: LibraryName
    , builtUnitId :: UnitId
    , builtPackageTrans :: TransitiveDeps
    }
    deriving (Show,Eq,Hashable,Binary,NFData,Generic)

askBuiltLibraries :: [(PackageName, LibraryName)] -> Action [BuiltLibrary]
askBuiltLibraries = flip forP (uncurry askBuiltLibraryNamed)

askMaybeBuiltLibrary :: PackageName -> Action (Maybe BuiltLibrary)
askMaybeBuiltLibrary pkg = askPersistent (BuiltLibraryQ pkg LMainLibName)

askBuiltLibrary :: PackageName -> Action BuiltLibrary
askBuiltLibrary pkg = askBuiltLibraryNamed pkg LMainLibName

askBuiltLibraryNamed :: PackageName -> LibraryName -> Action BuiltLibrary
askBuiltLibraryNamed pkg l = askPersistent (BuiltLibraryQ pkg l) >>= helper
  where
    helper Nothing = error $ "buildFromDesc: " ++ showLibrary pkg l
                                ++ " does not have a buildable library"
    helper (Just lib) = return lib


data BuiltDeps = BuiltDeps [BuiltLibrary] TransitiveDeps
  deriving Show

askBuiltDeps
    :: [(PackageName, LibraryName)]
    -> Action BuiltDeps
askBuiltDeps pkgs = do
    deps <- askBuiltLibraries pkgs
    return $ BuiltDeps deps (foldMap builtPackageTrans deps)

-- | The uid ID that we register a library under.
libUnitId :: PackageIdentifier -> LibraryName -> UnitId
libUnitId pkg LMainLibName = mkUnitId $ prettyShow pkg
libUnitId pkg (LSubLibName l)
    = mkUnitId $ prettyShow pkg ++ "-" ++ prettyShow l

buildLibrary :: BuiltLibraryQ -> Action (Maybe BuiltLibrary)
buildLibrary (BuiltLibraryQ pkg libN) =
    getHookedPackage pkg >>= \case
        Left (p, uid)
            | LMainLibName <- libN
                -> Just . BuiltLibrary p libN uid <$> askBuiltinLibrary uid
            | otherwise -> error $ "Built-in package " ++ prettyShow p
                                ++ " has no sub-library "
                                ++ showLibrary pkg libN
        Right (confd, hooked)
            | Just lib <- find ((== libN) . libName)
                            (allLibraries $ confdDesc confd)
            , let bi = libBuildInfo lib
            , buildable bi -> Just <$> do
                deps <- askBuiltDeps $ targetDeps (confdDesc confd) bi
                (confd', bi') <- runHooks hooked (CLibName libN) confd bi
                buildLibraryFromDesc deps confd' lib { libBuildInfo = bi' }
            | otherwise -> return Nothing

-- | The result of configuring a package with @build-type: Hooks@: the
-- configured package description, the pre-build rules, and the program that
-- runs them.
newtype HookedPackageQ = HookedPackageQ PackageName
    deriving (Eq, Generic, Hashable, Binary, NFData)
type instance RuleResult HookedPackageQ = Maybe (String, String, BuiltBinary)

instance Show HookedPackageQ where
    show (HookedPackageQ p) = "Setup hooks for " ++ prettyShow p

configureWithHooks :: HookedPackageQ -> Action (Maybe (String, String, BuiltBinary))
configureWithHooks (HookedPackageQ p) = getConfiguredPackage p >>= \case
    Right confd | buildType (confdDesc confd) == Hooks -> Just <$> do
        let desc = confdDesc confd
        let name = prettyShow (packageId confd)
        ghc <- configGhc <$> askConfig
        -- The driver needs the package's own setup dependencies, plus the
        -- libraries that the generated Main module uses.
        BuiltDeps setupLibs setupTrans <- askBuiltDeps $ nub
            $ [ (n, LMainLibName)
              | Dependency n _ _ <- maybe [] setupDepends (setupBuildInfo desc)
              ]
            ++ map ((, LMainLibName) . mkPackageName)
                [ "Cabal", "Cabal-syntax", "base", "binary", "bytestring"
                , "containers", "directory", "filepath"
                ]
        driver <- buildHooksDriver ghc name (map builtUnitId setupLibs)
                        setupTrans (confdSourceDir confd)
        -- Configuring the package needs the dependencies of each of its
        -- components.
        let bis = map libBuildInfo (allLibraries desc)
                    ++ map buildInfo (executables desc)
        BuiltDeps libs trans <- askBuiltDeps $ nub
            [ dep
            | bi <- bis
            , buildable bi
            , dep@(n, _) <- targetDeps desc bi
            , n /= packageName desc
            ]
        (descText, rulesText) <- runHooksConfigure ghc name driver
            (confdSourceDir confd)
            HooksConfigureArgs
                { hooksFlags = [ (prettyShow f, b)
                               | (f, b) <- HM.toList (confdFlags confd)
                               ]
                , hooksDependencies =
                    [ ( showLibrary (packageName $ builtPackageId l)
                                    (builtLibName l)
                      , builtUnitId l
                      )
                    | l <- libs
                    ]
                , hooksTransitiveDeps = trans
                }
        return (descText, rulesText, driver)
    _ -> return Nothing

data Hooked = Hooked HooksInfo BuiltBinary

-- | Like 'getConfiguredPackage', but for a package with @build-type: Hooks@
-- it also lets the package's hooks change how its components are configured.
getHookedPackage
    :: PackageName
    -> Action (Either (PackageId, UnitId) (ConfiguredPackage, Maybe Hooked))
getHookedPackage p = getConfiguredPackage p >>= \case
    Left builtin -> return $ Left builtin
    Right confd -> askPersistent (HookedPackageQ p) >>= \case
        Nothing -> return $ Right (confd, Nothing)
        Just (descText, rulesText, driver) -> do
            conf <- askConfig
            let info = parseHooksInfo rulesText
            when (hooksPostBuild info) $ error
                $ prettyShow (packageId confd)
                    ++ " has a post-build hook, which isn't supported"
            configured <- case runParseResult $ parseGenericPackageDescription
                                $ T.encodeUtf8 $ T.pack descText of
                (_, Right g) -> return $ flattenToDefaultFlags (plan conf) HM.empty g
                e -> error $ "Unable to parse the configured description of "
                            ++ prettyShow (packageId confd) ++ ": " ++ show e
            let desc = (confdDesc confd)
                    { library = library configured
                    , subLibraries = subLibraries configured
                    , executables = executables configured
                    }
            return $ Right (confd { confdDesc = desc }, Just (Hooked info driver))

-- | Run a component's pre-build rules, and make the files that they generate
-- available to the build of that component.
runHooks
    :: Maybe Hooked -> ComponentName -> ConfiguredPackage -> BuildInfo
    -> Action (ConfiguredPackage, BuildInfo)
runHooks (Just (Hooked info driver)) cname confd bi
    | Just comp <- Map.lookup (componentKey cname) (hooksComponents info)
    , not (Map.null $ hookRules comp) = do
        generated <- runHookRules (prettyShow $ packageId confd) driver
                        (confdSourceDir confd) comp (autogenModules bi)
        -- The component's generated modules join its source directories.
        -- TODO: other kinds of generated files, such as C sources.
        dir <- groupGenerated generated
        return ( confd { confdGeneratedSourceDirs = [dir /> hookAutogenDir comp] }
               , bi
               )
runHooks _ _ confd bi = return (confd, bi)

getBuiltinLib :: BuiltinLibraryR -> Action TransitiveDeps
getBuiltinLib (BuiltinLibraryR p) = do
    conf <- askConfig
    let ghc = configGhc conf
    result <- runCommandStdout
                $ ghcPkgProg ghc
                    ["describe", "--unit-id", "--no-expand-pkgroot"
                    , prettyShow p]
    info <- case IP.parseInstalledPackageInfo (T.encodeUtf8 $ T.pack result) of
        Left err -> error (show err)
        Right (_, info) -> return info
    deps <- mapM askBuiltinLibrary $ IP.depends info
    let paths f = Set.fromList . map (parseGlobalPackagePath ghc)
                        . f $ info
    return $ mconcat deps <> TransitiveDeps
                    { transitiveDBs = Set.empty
                    -- Don't bother tracking compile-time files for built-in
                    -- libraries, since they're already provided implicitly
                    -- by `ghcProg`.
                    , transitiveLibFiles = Set.empty
                    , transitiveIncludeDirs = paths IP.includeDirs
                    -- Make dynamic libraries available at runtime,
                    -- falling back to the regular dir if it's not set
                    -- (usually these will be the same).
                    , transitiveDataFiles = paths IP.libraryDirs
                                            <> paths IP.libraryDynDirs
                    }

askBuiltinLibrary :: UnitId -> Action TransitiveDeps
askBuiltinLibrary = askPersistent . BuiltinLibraryR

newtype BuiltinLibraryR = BuiltinLibraryR UnitId
    deriving (Eq, Generic, Hashable, Binary, NFData)
type instance RuleResult BuiltinLibraryR = TransitiveDeps

instance Show BuiltinLibraryR where
    show (BuiltinLibraryR p) = "Library " ++ prettyShow p ++ " (built-in)"


buildLibraryFromDesc
    :: BuiltDeps
    -> ConfiguredPackage
    -> Library
    -> Action BuiltLibrary
buildLibraryFromDesc deps@(BuiltDeps depPkgs transDeps) confd lib = do
    let pkg = package $ confdDesc confd
    conf <- askConfig
    let ghc = configGhc conf
    let lbi = libBuildInfo lib
    let uid = libUnitId pkg (libName lib)
    let unitName = prettyShow uid
    tinfo <- getTargetInfo confd lbi (TargetLibrary $ exposedModules lib)
                (map builtPackageId depPkgs) transDeps ghc
    -- A library might consist of only C sources (for example, to bundle a
    -- C library), in which case there's still something to link against.
    let hasCode = not $ null (exposedModules lib) && null (otherModules lbi)
                        && null (cSources lbi) && null (cxxSources lbi)
                        && null (cmmSources lbi)
    maybeLib <- if not hasCode
            then return Nothing
            else do
                let hiDir = "hi"
                let oDir = "o"
                let libHSName = "HS" ++ unitName
                let dynLibFile = "lib" ++ libHSName
                                    ++ "-ghc" ++ prettyShow (ghcVersion $ plan conf)
                                    <.> dynExt
                (hiDir', dynLib) <- runCommand
                    (liftA2 (,) (output hiDir) (output dynLibFile))
                    $ message (unitName ++ ": building library")
                    -- GHC doesn't create this if there's no Haskell modules.
                    <> createDirectoryA hiDir
                    <> ghcCommand ghc deps confd tinfo
                          (ghcOptions conf ++
                            [ "-this-unit-id", unitName
                            , "-hidir", hiDir
                            , "-hisuf", "dyn_hi"
                            , "-osuf", "dyn_o"
                            , "-odir", oDir
                            , "-shared", "-dynamic"
                            , "-o", dynLibFile
                            ])
                return $ Just (libHSName, dynLib, hiDir')
    (pkgDb, libFiles) <- registerPackage ghc pkg lib
                                (targetCFlags tinfo) maybeLib
                                deps
    let linkerData = maybe Set.empty (\(_,dyn,_) -> Set.singleton dyn)
                        maybeLib
    transInstallIncludes <- collectInstallIncludes (confdSourceDir confd) lbi
    return $ BuiltLibrary pkg (libName lib) uid
            $ transDeps <> TransitiveDeps
                { transitiveDBs = Set.singleton pkgDb
                , transitiveLibFiles = Set.singleton libFiles
                , transitiveIncludeDirs =
                        maybe Set.empty Set.singleton transInstallIncludes
                , transitiveDataFiles = linkerData
                        -- TODO: just the lib
                        <> Set.singleton libFiles
                        -- The library may read its package's data files
                        -- (via the Paths_ module) when it's used.
                        <> maybe Set.empty Set.singleton (confdDataFiles confd)
                }


-- TODO: double-check no two executables with the same name

newtype BuiltExecutablesQ = BuiltExecutablesQ PackageName
    deriving (Eq, Generic, Hashable, Binary, NFData)
type instance RuleResult BuiltExecutablesQ = [BuiltBinary]
instance Show BuiltExecutablesQ where
    show (BuiltExecutablesQ p) = "Executables from " ++ prettyShow p

askBuiltExecutables :: PackageName -> Action [BuiltBinary]
askBuiltExecutables = askPersistent . BuiltExecutablesQ

data BuiltTestSuiteQ = BuiltTestSuiteQ PackageName String
    deriving (Eq, Generic, Hashable, Binary, NFData)
type instance RuleResult BuiltTestSuiteQ = BuiltBinary

instance Show BuiltTestSuiteQ where
    show (BuiltTestSuiteQ p s) = "TestSuite " ++ s ++ " from " ++ prettyShow p

askBuiltTestSuite :: PackageName -> String -> Action BuiltBinary
askBuiltTestSuite p e = askPersistent $ BuiltTestSuiteQ p e

buildExecutables :: BuiltExecutablesQ -> Action [BuiltBinary]
buildExecutables (BuiltExecutablesQ p) = getHookedPackage p >>= \case
    Left _ -> return []
    Right (confd, hooked) ->
            mapM (buildHookedExe hooked confd)
            . filter (buildable . buildInfo)
            $ executables (confdDesc confd)

buildHookedExe :: Maybe Hooked -> ConfiguredPackage -> Executable -> Action BuiltBinary
buildHookedExe hooked confd exe = do
    (confd', bi') <- runHooks hooked (CExeName $ exeName exe) confd (buildInfo exe)
    buildBinaryFromPkg confd' $ exeSpec exe { buildInfo = bi' }

-- TODO: error if not buildable?
buildExecutable :: BuiltExecutableQ -> Action BuiltBinary
buildExecutable (BuiltExecutableQ p e) = getHookedPackage p >>= \case
    Left (pid, _) -> error $ "Built-in package " ++ prettyShow pid
                        ++ " has no executables"
    Right (confd, hooked)
        | Just exe <- find ((== e) . prettyShow . exeName) (executables $ confdDesc confd)
            -> buildHookedExe hooked confd exe
        | otherwise -> error $ "Package " ++ prettyShow (packageId confd)
                            ++ " has no executable named " ++ e

data BinarySpec = BinarySpec
    { binaryTypeName :: String
    , binaryName :: String
    , binaryPath :: FilePath
    , binaryBuildInfo :: BuildInfo
    }

exeSpec :: Executable -> BinarySpec
exeSpec e = BinarySpec
                { binaryTypeName = "executable"
                , binaryName = prettyShow $ exeName e
                , binaryPath = getSymbolicPath $ modulePath e
                , binaryBuildInfo = buildInfo e
                }

testSpec :: TestSuite -> Action BinarySpec
testSpec t@TestSuite { testInterface = TestSuiteExeV10 _ path }
    = return BinarySpec
                { binaryTypeName = "test-suite"
                , binaryName = prettyShow $ testName t
                , binaryPath = getSymbolicPath path
                , binaryBuildInfo = testBuildInfo t
                }
testSpec t = fail $ "Unknown test type " ++ show (testInterface t)
                    ++ " for test " ++ prettyShow (testName t)

buildBinaryFromPkg
    :: ConfiguredPackage
    -> BinarySpec
    -> Action BuiltBinary
buildBinaryFromPkg confd bin = do
    let desc = confdDesc confd
    deps@(BuiltDeps depPkgs transDeps)
        <- askBuiltDeps $ exeDeps desc (binaryBuildInfo bin)
    conf <- askConfig
    let ghc = configGhc conf
    let out = "bin" </> binaryName bin
    tinfo <- getTargetInfo confd (binaryBuildInfo bin) (TargetBinary $ binaryPath bin)
                (map builtPackageId depPkgs) transDeps ghc
    result <- runCommandOutput out
        $ message (prettyShow (package desc) ++ ": building "
                        ++ binaryTypeName bin ++ " " ++ binaryName bin)
        <> ghcCommand ghc deps confd tinfo
              (ghcOptions conf ++
                [ "-o", out
                , "-hidir", "hi"
                , "-odir", "o"
                , "-dynamic"
                , "-threaded"
                ])
    return BuiltBinary
        { builtBinary = result
        , builtBinaryDataFiles = foldr Set.insert (transitiveDataFiles transDeps)
                                (confdDataFiles confd)
        }

newtype BuiltTestSuitesQ = BuiltTestSuitesQ PackageName
    deriving (Eq, Generic, Hashable, Binary, NFData)
type instance RuleResult BuiltTestSuitesQ = [BuiltBinary]
instance Show BuiltTestSuitesQ where
    show (BuiltTestSuitesQ p) = "Test suites from " ++ prettyShow p

askBuiltTestSuites :: PackageName -> Action [BuiltBinary]
askBuiltTestSuites = askPersistent . BuiltTestSuitesQ

buildTestSuites :: BuiltTestSuitesQ -> Action [BuiltBinary]
buildTestSuites (BuiltTestSuitesQ p) = getConfiguredPackage p >>= \case
    Left _ -> return []
    Right confd ->
            mapM (testSpec >=> buildBinaryFromPkg confd)
            . filter (buildable . testBuildInfo)
            $ testSuites (confdDesc confd)

-- TODO: error if not buildable?
buildTestSuite :: BuiltTestSuiteQ -> Action BuiltBinary
buildTestSuite (BuiltTestSuiteQ p s) = getConfiguredPackage p >>= \case
    Left (pid, _) -> error $ "Built-in package " ++ prettyShow pid
                        ++ " has no test suites"
    Right confd
        | Just suite <-
            find ((== s) . prettyShow . testName) (testSuites $ confdDesc confd)
            -> testSpec suite >>= buildBinaryFromPkg confd
        | otherwise -> error $ "Package " ++ prettyShow (packageId confd)
                            ++ " has no test suite named " ++ s

ghcCommand
    :: InstalledGhc
    -> BuiltDeps
    -> ConfiguredPackage
    -> TargetInfo
    -> [String]
    -> Command
ghcCommand ghc (BuiltDeps depPkgs transDeps) confd tinfo args
    = inputs (transitiveDBs transDeps)
        <> inputs (transitiveLibFiles transDeps)
        <> input (cMacros cflags)
        <> inputs (transitiveIncludeDirs transDeps)
        <> inputList (targetSourceInputs tinfo ++ targetOtherInputs tinfo)
        -- Embed extra-source-files two ways: as regular inputs, and shadowed
        -- directly into the working directory.
        -- They're needed as regular inputs so that, if they're headers, they
        -- stay next to c-sources (which the C include system expects).
        -- They're needed directly in the working directory to be available to
        -- template haskell splices.
        <> inputList (map pkgFile $ confdExtraSrcFiles confd)
        <> foldMap (\f -> shadow (pkgFile f) f) (confdExtraSrcFiles confd)
        <> foldMap (inputs . builtBinaryDataFiles) (targetTools tinfo)
        <> ghcProgWithTools (map builtBinary $ targetTools tinfo) ghc
                (allArgs ++ map pathIn (targetSourceInputs tinfo))
  where
    cflags = targetCFlags tinfo
    pkgFile = (confdSourceDir confd />)
    allArgs =
        -- Rely on GHC for module ordering and hs-boot files:
        [ "--make"
        , "-v0"
        , "-fPIC"
        , "-i"
        ]
        -- Necessary for boot files:
        ++ map (("-i" ++) . pathIn) (targetSourceDirs tinfo)
        ++
        concatMap (\p -> ["-package-db", pathIn p])
                (Set.toList $ transitiveDBs transDeps)
        ++
        concat [["-package-id", prettyShow (builtUnitId d)] | d <- depPkgs]
        -- Include files which are sources
        ++ map (("-I" ++) . pathIn . pkgFile) (targetIncludeDirs tinfo)
        -- Include files which are listed as extra-src-files, and thus shadowed directly into
        -- the working dir:
        ++ map ("-I" ++) (targetIncludeDirs tinfo)
        -- Headers installed by our dependencies:
        ++ map (("-I" ++) . pathIn) (Set.toList $ transitiveIncludeDirs transDeps)
        ++ targetOptions tinfo
        ++ concat [ [o ++ "-include", o ++ pathIn (cMacros cflags)]
                  | o <- ["-optP", "-optc", "-optcxx"]
                  ]
        ++ map ("-optP" ++) (cppFlags cflags)
        ++ ["-optc" ++ opt | opt <- ccFlags cflags]
        ++ ["-optcxx" ++ opt | opt <- cxxFlags cflags]
        ++ ["-l" ++ libDep | libDep <- linkLibs cflags]
        ++ ["-optl" ++ f | f <- linkFlags cflags]
        ++ concat [["-framework", f] | f <- macFrameworks cflags]
        -- TODO: configurable
        ++ ["-O0"]
        -- TODO: just for local builds
        ++ ["-w"]
        ++ args

registerPackage
    :: InstalledGhc
    -> PackageIdentifier
    -> Library
    -> CFlags
    -> Maybe ( String  -- Library name for linking
             , Artifact -- dyn lib archive
             , Artifact -- hi
             )
    -> BuiltDeps
    -> Action (Artifact, Artifact)
registerPackage ghc pkg lib cflags maybeLib (BuiltDeps depPkgs transDeps)
    = do
    let libN = libName lib
    let bi = libBuildInfo lib
    let pre = "files"
    let uid = prettyShow $ libUnitId pkg libN
    let depsByName = Map.fromList [ (packageName (builtPackageId p), builtUnitId p)
                                  | p <- depPkgs
                                  , builtLibName p == LMainLibName
                                  ]
    let depUnits = map builtUnitId depPkgs
    -- Find which dependency provides a module that's reexported without
    -- naming its package.
    let findModuleUnit m = do
            found <- fmap words . runCommandStdout
                $ ghcPkgProg ghc
                    ([ "--package-db=" ++ pathIn f
                     | f <-  Set.toList $ transitiveDBs transDeps
                     ]
                    ++ ["find-module", prettyShow m, "--simple-output"
                       , "--show-unit-ids"])
                <> inputs (transitiveDBs transDeps)
            case filter (`elem` depUnits) $ map mkUnitId found of
                u:_ -> return u
                [] -> error $ "Couldn't find a dependency of " ++ uid
                            ++ " that provides the reexported module "
                            ++ prettyShow m
    let ownModules = otherModules bi ++ exposedModules lib
    let renderReexport re = do
            origUnit <- case moduleReexportOriginalPackage re of
                Just p -> return
                    $ fromMaybe (error $ "Unknown package name " ++ prettyShow p
                                    ++ " for module reexport " ++ prettyShow re)
                    $ Map.lookup p depsByName
                Nothing
                    -- A library may reexport its own module under
                    -- another name.
                    | moduleReexportOriginalName re `elem` ownModules
                        -> return $ libUnitId pkg libN
                    | otherwise
                        -> findModuleUnit (moduleReexportOriginalName re)
            return $ prettyShow (moduleReexportName re) ++ " from "
                        ++ prettyShow origUnit ++ ":"
                        ++ prettyShow (moduleReexportOriginalName re)
    reexports <- mapM renderReexport (reexportedModules lib)
    let (collectLibInputs, libDesc) = case maybeLib of
            Nothing -> (createDirectoryA pre, [])
            Just (libHSName, dynLibA, hi) ->
                ( shadow dynLibA (pre </> takeFileName (pathIn dynLibA))
                    <> shadow hi (pre </> "hi")
                , [ "hs-libraries: " ++ libHSName
                  , "library-dirs: ${pkgroot}" </> pre
                  , "dynamic-library-dirs: ${pkgroot}" </> pre
                  , "import-dirs: ${pkgroot}" </> pre </> "hi"
                  , "hidden-modules: " ++ unwords (map prettyShow $ otherModules bi)
                  ]
                )
    spec <- writeArtifact "spec" $ unlines $
        [ "name: " ++ registeredName
        , "version: " ++ prettyShow (packageVersion pkg)
        , "id: " ++ uid
        , "key: " ++ uid
        , "extra-libraries: " ++ unwords (linkLibs cflags)
        -- TODO: this list should be string-separated, and make sure
        -- to quote flags that contain strings (e.g. "-Wl,-E" from hslua).
        -- , "ld-options: " ++ unwords (linkFlags cflags)
        , "depends: " ++ unwords (map (prettyShow . builtUnitId) depPkgs)
        ]
        -- A library with no code of its own may still reexport modules.
        ++ [ "exposed-modules: " ++
                intercalate ", " (map prettyShow (exposedModules lib)
                                    ++ reexports)
           | isJust maybeLib || not (null reexports)
           ]
        ++ subLibFields
        ++ [ "frameworks: " ++ unwords (macFrameworks cflags)
           | not (null $ macFrameworks cflags)
           ]
        ++ libDesc
    let db = uid
    runCommand (liftA2 (,) (output db) (output pre))
        $ collectLibInputs
            <> ghcPkgProg ghc ["init", db]
            <> ghcPkgProg ghc
                    (["-v0"]
                    ++ [ "--package-db=" ++ pathIn f
                       | f <-  Set.toList $ transitiveDBs transDeps
                       ]
                    ++ ["--package-db", db, "register",
                               pathIn spec])
            <> input spec
            <> inputs (transitiveDBs transDeps)
  where
    -- Sub-libraries are registered the same way as Cabal does it: with a
    -- "munged" name that can't clash with a real package, plus fields that
    -- say which package they came from.
    (registeredName, subLibFields) = case libName lib of
        LMainLibName -> (prettyShow (packageName pkg), [])
        LSubLibName l ->
            ( "z-" ++ zdash (prettyShow $ packageName pkg)
                ++ "-z-" ++ zdash (prettyShow l)
            , [ "package-name: " ++ prettyShow (packageName pkg)
              , "lib-name: " ++ prettyShow l
              , "visibility: public"
              ]
            )
    zdash = intercalate "-" . map (\w -> if w == "z" then "zz" else w)
                . wordsBy '-'
    wordsBy c x = case break (== c) x of
                    (y, []) -> [y]
                    (y, _:ys) -> y : wordsBy c ys


dynExt :: String
dynExt = case buildOS of
        OSX -> "dylib"
        _ -> "so"

collectInstallIncludes :: Artifact -> BuildInfo -> Action (Maybe Artifact)
collectInstallIncludes dir bi
    | null (installIncludes bi) = pure Nothing
    | otherwise = fmap Just (mapM (locateHeader . getSymbolicPath)
                                    (installIncludes bi)
                                >>= groupFiles dir)
  where
    -- | Returns the actual location of that header (potentially in some includeDir)
    -- paired with the original name of that header without the dir.
    locateHeader :: FilePath -> Action (FilePath, FilePath)
    locateHeader f = do
        let candidates = map (\d -> (d, dir /> d </> f)) ("" : map getSymbolicPath (includeDirs bi))
        existing <- filterM (doesArtifactExist . snd) candidates
        case existing of
            (d, _):_ -> return (d </> f, f)
            _ -> error $ "Couldn't locate install-include " ++ show f
