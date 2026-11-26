module Pier.Build.TargetInfo
    ( TargetInfo(..)
    , TargetResult(..)
    , TransitiveDeps(..)
    , getTargetInfo
    ) where

import Control.Monad (filterM)
import Data.List (nub)
import Data.Maybe (catMaybes, fromMaybe)
import Development.Shake
import Development.Shake.FilePath ((</>))
import Distribution.Compiler (CompilerFlavor(GHC))
import Distribution.ModuleName
import Distribution.Package (packageId, packageName)
import Distribution.PackageDescription
import Distribution.Pretty (prettyShow)
import Distribution.Utils.Path (getSymbolicPath)
import Language.Haskell.Extension

import Pier.Build.CFlags
import Pier.Build.Config
import Pier.Build.ConfiguredPackage
import Pier.Build.Executable
import Pier.Build.Module
import Pier.Build.Stackage
import Pier.Core.Artifact

data TargetInfo = TargetInfo
    { targetCFlags :: CFlags
    , targetSourceInputs :: [Artifact]
        -- ^ Source files to pass on command line
    , targetOtherInputs :: [Artifact]
        -- ^ Other files to pass on command line
    , targetOptions :: [String]
    , targetIncludeDirs :: [FilePath]
        -- ^ Directories in which GHC should look for includes
        -- TODO: merge with CFlags?  Make Artifact?
    , targetSourceDirs :: [Artifact]
        -- ^ Directories in which GHC should look for boot files
    , targetOtherModules :: [ModuleName]
    , targetTools :: [BuiltBinary]
        -- ^ Programs from @build-tool-depends@, to be put on the @PATH@
    }

data TargetResult
    = TargetBinary { targetModulePath :: FilePath }
    | TargetLibrary
        { targetExposedModules :: [ModuleName]
        }

getTargetInfo ::
       ConfiguredPackage
    -> BuildInfo
    -> TargetResult
    -> [PackageIdentifier] -- ^ Direct dependencies
    -> TransitiveDeps
    -> InstalledGhc
    -> Action TargetInfo
getTargetInfo confd bi result depPkgs deps ghc = do
    let packageSourceDir = confdSourceDir confd
    cflags <- getCFlags (packageId confd) depPkgs deps packageSourceDir bi
    let allOptions = map ("-X" ++)
                    (prettyShow (fromMaybe Haskell98 $ defaultLanguage bi)
                        : map prettyShow (defaultExtensions bi ++ oldExtensions bi))
                    ++ hcOptions GHC bi
    let srcDirs = sourceDirArtifacts packageSourceDir bi
                    ++ confdGeneratedSourceDirs confd
    tools <- getBuildTools bi
    let fixDashes = map $ \c -> if c == '-' then '_' else c
    let pathsMod = fromString $ "Paths_" ++ fixDashes (prettyShow $ packageName confd)
    let allModules = otherModules bi ++ case result of
                        TargetLibrary exposed -> exposed
                        TargetBinary _
                            -- Add the Paths_ module automatically to other-modules
                            -- of binaries.
                            -- TODO: consider whether this is intended behavior of Cabal.
                            -> [pathsMod | pathsMod `notElem` otherModules bi]
    moduleFiles <- mapM (findModule ghc confd cflags srcDirs)
                            allModules
    moduleBootFiles <- catMaybes <$> mapM findBootFile moduleFiles
    let cFiles = map ((packageSourceDir />) . getSymbolicPath) (cSources bi)
                    ++ map ((packageSourceDir />) . getSymbolicPath) (cxxSources bi)
                    ++ map ((packageSourceDir />) . getSymbolicPath) (cmmSources bi)
    cIncludes <- collectCIncludes (confdDesc confd) bi (packageSourceDir />)
    moduleMainFiles <- case result of
                        TargetLibrary{} -> return []
                        TargetBinary f -> do
                            path <- findMainFile ghc cflags srcDirs f
                            return [path | path `notElem` moduleFiles]
    return TargetInfo
        { targetCFlags = cflags
        , targetSourceInputs = cFiles ++ moduleFiles ++ moduleMainFiles
        , targetOtherInputs = cIncludes ++ moduleBootFiles
        , targetOptions = allOptions
        , targetIncludeDirs = map getSymbolicPath $ includeDirs bi
        , targetSourceDirs = srcDirs
        , targetOtherModules = otherModules bi
        , targetTools = tools
        }
                            

-- | Build the programs that a component declares it needs at build time.
--
-- The older @build-tools@ field names programs rather than packages; we
-- assume a package with the same name as the program, if there is one.
-- (That skips programs like @hsc2hs@ that come with GHC.)
getBuildTools :: BuildInfo -> Action [BuiltBinary]
getBuildTools bi = do
    conf <- askConfig
    let legacy = [ (mkPackageName n, n)
                 | LegacyExeDependency n _ <- buildTools bi
                 ]
    let declared = [ (p, prettyShow e)
                   | ExeDependency p e _ <- buildToolDepends bi
                   ]
    let tools = nub $ filter (canBuildPackage conf . fst) $ declared ++ legacy
    mapM (uncurry askBuiltExecutable) tools

collectCIncludes :: PackageDescription -> BuildInfo -> (FilePath -> Artifact) -> Action [Artifact]
collectCIncludes desc bi pkgDir = do
    includeInputs <- findIncludeInputs pkgDir bi
    extraTmps <- fmap catMaybes . mapM ((\f -> doesArtifactExist f >>= \case
                                                True -> return (Just f)
                                                False -> return Nothing)
                                        . pkgDir . getSymbolicPath)
                        $ extraTmpFiles desc
    return $ includeInputs ++ extraTmps

findIncludeInputs :: (FilePath -> Artifact) -> BuildInfo -> Action [Artifact]
findIncludeInputs pkgDir bi = filterM doesArtifactExist candidates
  where
    candidates = nub -- TODO: more efficient
                 [ pkgDir $ d </> f
                -- TODO: maybe just installIncludes shouldn't be prefixed
                -- with include dir?
                 | d <- "" : map getSymbolicPath (includeDirs bi)
                 , f <- map getSymbolicPath (includes bi)
                        ++ map getSymbolicPath (installIncludes bi)
                 ]
