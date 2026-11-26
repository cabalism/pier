module Pier.Build.ConfiguredPackage
    ( ConfiguredPackage(..)
    , getConfiguredPackage
    , targetDeps
    , exeDeps
    ) where

import Data.List (nub)
import Development.Shake
import Development.Shake.FilePath ((</>))
import Distribution.Package
import Distribution.PackageDescription
import Distribution.CabalSpecVersion (CabalSpecVersion(..))
import Distribution.Utils.Path (getSymbolicPath)

import qualified Data.HashMap.Strict as HM
import qualified Distribution.Compat.NonEmptySet as NES

import Pier.Build.Config
import Pier.Build.Package
import Pier.Build.Stackage (Flags)
import Pier.Core.Artifact

data ConfiguredPackage = ConfiguredPackage
    { confdDesc :: PackageDescription
    , confdSourceDir :: Artifact
    , confdDataFiles :: Maybe Artifact
    , confdExtraSrcFiles  :: [FilePath] -- relative to source dir
    , confdFlags :: Flags
    , confdGeneratedSourceDirs :: [Artifact]
        -- ^ Extra directories of generated modules (see "Pier.Build.Hooks")
    }

instance Package ConfiguredPackage where
    packageId = packageId . confdDesc

-- TODO: merge with Resolved
-- TODO: don't copy everything if configuring a local package?  Or at least
-- treat deps less coarsely?
getConfiguredPackage
    :: PackageName -> Action (Either (PackageId, UnitId) ConfiguredPackage)
getConfiguredPackage p = do
    conf <- askConfig
    case resolvePackage conf p of
        Builtin pid uid -> return $ Left (pid, uid)
        Hackage pid flags -> do
            dir <- getPackageSourceDir pid
            Right <$> getConfigured conf flags dir
        Local dir _ -> Right <$> getConfigured conf HM.empty dir
  where
    getConfigured :: Config -> Flags -> Artifact -> Action ConfiguredPackage
    getConfigured conf flags dir = do
        (desc, dir', allFlags) <- configurePackage (plan conf) flags dir
        datas <- collectDataFiles desc dir'
        -- Besides extra-source-files, also make the data files available
        -- at build time: Template Haskell splices often embed them.
        extras <- fmap (nub . concat)
                            . mapM (matchArtifactGlob dir')
                            $ map getSymbolicPath (extraSrcFiles desc)
                            ++ map getSymbolicPath (extraFiles desc)
                            ++ map ((getSymbolicPath (dataDir desc) </>)
                                        . getSymbolicPath)
                                    (dataFiles desc)
        return $ ConfiguredPackage desc dir' datas extras allFlags []

-- | The libraries that a component depends on.
--
-- A dependency on a sub-library of the same package may be written either as
-- @pkg:sublib@ or (the older style) as just @sublib@.
targetDeps :: PackageDescription -> BuildInfo -> [(PackageName, LibraryName)]
targetDeps desc bi = nub
    [ resolveInternal n l
    | Dependency n _ ls <- targetBuildDepends bi
    , l <- NES.toList ls
    ]
  where
    subLibNames = [n | LSubLibName n <- map libName (subLibraries desc)]
    resolveInternal n LMainLibName
        | n /= packageName desc
        , let n' = packageNameToUnqualComponentName n
        , n' `elem` subLibNames
            = (packageName desc, LSubLibName n')
    resolveInternal n l = (n, l)

-- | In older versions of Cabal, executables could use packages that were only
-- explicitly depended on in the library or in other executables.  Some existing
-- packages still assume this behavior.
exeDeps :: PackageDescription -> BuildInfo -> [(PackageName, LibraryName)]
exeDeps desc bi
    | specVersion desc >= CabalSpecV1_8 = targetDeps desc bi
    | otherwise = maybe [] (const [(packageName desc, LMainLibName)])
                        (library desc)
                    ++ allDependencies desc

allDependencies :: PackageDescription -> [(PackageName, LibraryName)]
allDependencies desc = let
    allBis = map libBuildInfo (allLibraries desc)
                    ++ map buildInfo (executables desc)
                    ++ map testBuildInfo (testSuites desc)
                    ++ map benchmarkBuildInfo (benchmarks desc)
   in nub . concatMap (targetDeps desc) $ allBis

-- TODO: should we filter out packages without data-files?
-- Or short-cut it somewhere else?
collectDataFiles
    :: PackageDescription -> Artifact -> Action (Maybe Artifact)
collectDataFiles desc dir = do
    let inDir = dir /> getSymbolicPath (dataDir desc)
    if null (dataFiles desc)
        then return Nothing
        else Just <$> do
            files <- concat <$> mapM (matchArtifactGlob inDir . getSymbolicPath)
                                    (dataFiles desc)
            groupFiles inDir . map (\x -> (x,x)) $ files
