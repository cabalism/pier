module Pier.Build.Package
    ( getPackageSourceDir
    , configurePackage
    , flattenToDefaultFlags
    , parseCabalFileInDir
    ) where

import Data.List.NonEmpty (NonEmpty(..))
import Data.Semigroup (sconcat)
import Development.Shake
import Development.Shake.FilePath
import Distribution.Compiler
import Distribution.Package
import Distribution.PackageDescription
import Distribution.PackageDescription.Parsec
import Distribution.System (buildOS, buildArch)
import Distribution.Pretty (prettyShow)
import Distribution.Version (withinRange)

import qualified Data.HashMap.Strict as HM

import Pier.Build.Stackage
import Pier.Core.Artifact
import Pier.Core.Download

downloadCabalPackage :: PackageIdentifier -> Action Artifact
downloadCabalPackage pkg = do
    let n = prettyShow pkg
    askDownload Download
        { downloadName = n <.> "tar.gz"
        , downloadUrlPrefix = "https://hackage.haskell.org/package/" ++ n
        }

getPackageSourceDir :: PackageIdentifier -> Action Artifact
getPackageSourceDir pkg = do
    tarball <- downloadCabalPackage pkg
    runCommandOutput outDir
        $ message ("Unpacking " ++ prettyShow pkg)
        <> prog "tar" ["-xzf", pathIn tarball, "-C", takeDirectory outDir]
        <> input tarball
  where
    outDir = "package/raw" </> prettyShow pkg

-- | Returns the package's description, the directory containing its
-- (configured) source, and the value that was chosen for each of its flags.
configurePackage
    :: BuildPlan -> Flags -> Artifact
    -> Action (PackageDescription, Artifact, Flags)
configurePackage plan flags packageSourceDir = do
    gdesc <- parseCabalFileInDir packageSourceDir
    let desc = flattenToDefaultFlags plan flags gdesc
    let allFlags = flagAssignment flags gdesc
    let name = prettyShow (packageName desc)
    case buildType desc of
        Configure -> do
            let configuredDir = name
            configuredPackage <- runCommandOutput configuredDir
                $ shadow packageSourceDir configuredDir
                <> message ("Configuring " ++ name)
                -- Run it with "sh", like Cabal does: tarballs from Hackage
                -- don't preserve the executable bit.
                <> withCwd configuredDir (prog "sh" ["configure"])
            let buildInfoFile = configuredPackage />
                                    (name <.> "buildinfo")
            buildInfoExists <- doesArtifactExist buildInfoFile
            desc' <- if buildInfoExists
                then do
                    hookedBI <- readHookedBuildInfoA buildInfoFile
                    return $ updatePackageDescription hookedBI desc
                else return desc
            return (desc', configuredPackage, allFlags)
        -- Best effort: ignore custom setup scripts.
        _ -> return (desc, packageSourceDir, allFlags)

parseCabalFileInDir :: Artifact -> Action GenericPackageDescription
parseCabalFileInDir dir = do
    cabalFile <- findCabalFile dir
    cabalContents <- readArtifactB cabalFile
    -- TODO: better error message when parse fails; and maybe warnings too?
    case runParseResult $ parseGenericPackageDescription cabalContents of
        (_, Right pkg) -> return pkg
        e -> error $ show e ++ "\n" ++ show cabalContents

readHookedBuildInfoA :: Artifact -> Action HookedBuildInfo
readHookedBuildInfoA file = do
    hookedBIParse <- parseHookedBuildInfo <$> readArtifactB file
    case runParseResult hookedBIParse of
        (_,Right hookedBI) -> return hookedBI
        e -> error $ "Error reading buildinfo " ++ show file
                                                    ++ ": " ++ show e

findCabalFile :: Artifact -> Action Artifact
findCabalFile dir = do
    cabalFiles <- matchArtifactGlob dir "*.cabal"
    case cabalFiles of
        [f] -> return (dir /> f)
        [] -> error $ "No *.cabal files found in " ++ show dir
        _ -> error $ "Multiple *.cabal files found: " ++ show cabalFiles

flattenToDefaultFlags
    :: BuildPlan -> Flags -> GenericPackageDescription -> PackageDescription
flattenToDefaultFlags plan planFlags gdesc = let
    desc0 = packageDescription gdesc
    flags = flagAssignment planFlags gdesc
    in desc0
        -- TODO: Nothing vs Nothing?
        { library = resolve plan flags <$> condLibrary gdesc
        , subLibraries = map (\(n, l) -> (resolve plan flags l)
                                            { libName = LSubLibName n })
                            $ condSubLibraries gdesc
        , executables = map (\(n, e) -> (resolve plan flags e) { exeName = n })
                            $ condExecutables gdesc
        , testSuites = map (\(n, s) -> (resolve plan flags s) { testName = n })
                            $ condTestSuites gdesc
        , benchmarks = map (\(n, b) -> (resolve plan flags b)
                                            { benchmarkName = n })
                            $ condBenchmarks gdesc
        }

-- | The value of every flag of a package.
flagAssignment :: Flags -> GenericPackageDescription -> Flags
flagAssignment planFlags gdesc
    -- Bias towards plan flags (since they override the defaults)
    = planFlags `HM.union` HM.fromList [ (flagName f, flagDefault f)
                                       | f <- genPackageFlags gdesc
                                       ]

resolve
    :: Semigroup a
    => BuildPlan
    -> HM.HashMap FlagName Bool
    -> CondTree ConfVar [Dependency] a
    -> a
resolve plan flags node
    = sconcat
        $ condTreeData node :|
        [ resolve plan flags t
        | CondBranch cond ifTrue ifFalse
            <- condTreeComponents node
        , Just t <- [if isTrue plan flags cond
                        then Just ifTrue
                        else ifFalse]]

isTrue :: BuildPlan -> HM.HashMap FlagName Bool -> Condition ConfVar -> Bool
isTrue plan flags = loop
  where
    loop (Var (PackageFlag f))
        | Just x <- HM.lookup f flags = x
        | otherwise = error $ "Unknown flag: " ++ show f
    loop (Var (Impl GHC range)) = withinRange (ghcVersion plan) range
    loop (Var (Impl _ _)) = False
    loop (Var (OS os)) = os == buildOS
    loop (Var (Arch arch)) = arch == buildArch
    loop (Lit x) = x
    loop (CNot x) = not $ loop x
    loop (COr x y) = loop x || loop y
    loop (CAnd x y) = loop x && loop y
