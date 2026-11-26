module Pier.Build.Module
    ( findModule
    , findMainFile
    , findBootFile
    , sourceDirArtifacts
    ) where

import Control.Applicative ((<|>))
import Control.Monad (guard, msum)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Maybe
import Data.List (intercalate)
import Development.Shake
import Distribution.ModuleName
import Distribution.PackageDescription
import Distribution.Version (versionNumbers)
import Development.Shake.FilePath
import Distribution.Pretty (prettyShow)
import Distribution.Utils.ShortText (fromShortText)
import Distribution.Utils.Path (getSymbolicPath)

import qualified Data.Set as Set

import Pier.Build.ConfiguredPackage
import Pier.Build.Executable
import Pier.Build.CFlags
import Pier.Build.Stackage
import Pier.Core.Artifact

findModule
    :: InstalledGhc
    -> ConfiguredPackage
    -> CFlags
    -> [Artifact]   -- ^ Source directory to check
    -> ModuleName
    -> Action Artifact
findModule ghc confd flags paths m = do
    found <- runMaybeT $ genPathsModule m confd <|>
                genPackageInfoModule m confd <|>
                msum (map (search ghc flags m) paths)
    maybe (error $ "Missing module " ++ prettyShow m
                    ++ "; searched " ++ show paths)
        return found

findMainFile
    :: InstalledGhc
    -> CFlags
    -> [Artifact]  -- ^ Source directory to check
    -> FilePath
    -> Action Artifact
findMainFile ghc flags paths f = do
    found <- runMaybeT $ msum $
                map findFileDirectly paths ++
                map (search ghc flags $ filePathToModule f) paths
    maybe (error $ "Missing main file " ++ f
                    ++ "; searched " ++ show paths)
        return found
  where
    findFileDirectly path = do
        let candidate = path /> f
        exists candidate
        return candidate

-- | Generate the @Paths_pkg@ module.
--
-- Pier doesn't install packages, so only the data directory is meaningful;
-- the other directories point at a location that doesn't exist.
genPathsModule
    :: ModuleName -> ConfiguredPackage -> MaybeT Action Artifact
genPathsModule m confd = do
    guard $ m == autogenModule "Paths_" pkg
    lift $ writeArtifact ("paths" </> prettyShow m <.> "hs") $ unlines $
        [ "{-# LANGUAGE CPP #-}"
        , "{-# LANGUAGE ImplicitPrelude #-}"
        , "module " ++ prettyShow m ++ " ("
        , "    version, getDataFileName, getDataDir,"
        , "    getBinDir, getLibDir, getDynLibDir, getLibexecDir, getSysconfDir"
        , "    ) where"
        , "import Data.Version (Version(..))"
        , "version :: Version"
        , "version = Version " ++ show (versionNumbers
                                            $ pkgVersion pkg)
                        ++ " []" -- tags are deprecated
        , "getDataFileName :: FilePath -> IO FilePath"
        , "getDataFileName f = (\\d -> d ++ \"/\" ++ f) <$> getDataDir"
        , "getDataDir :: IO FilePath"
        , "getDataDir = " ++ maybe err (("return " ++) . show . pathIn)
                                (confdDataFiles confd)
        ]
        ++ concat
        [ [ f ++ " :: IO FilePath"
          , f ++ " = return " ++ show ("/pier-does-not-install" </> dir)
          ]
        | (f, dir) <- [ ("getBinDir", "bin"), ("getLibDir", "lib")
                      , ("getDynLibDir", "lib"), ("getLibexecDir", "libexec")
                      , ("getSysconfDir", "etc")
                      ]
        ]
  where
    pkg = package (confdDesc confd)
    err = "error " ++ show ("Missing data files from package " ++ prettyShow pkg)

-- | Generate the @PackageInfo_pkg@ module.
genPackageInfoModule
    :: ModuleName -> ConfiguredPackage -> MaybeT Action Artifact
genPackageInfoModule m confd = do
    guard $ m == autogenModule "PackageInfo_" pkg
    lift $ writeArtifact ("paths" </> prettyShow m <.> "hs") $ unlines
        [ "module " ++ prettyShow m
            ++ " (name, version, synopsis, copyright, homepage) where"
        , "import Data.Version (Version(..))"
        , "import Prelude"
        , "name :: String"
        , "name = " ++ show (map fixHyphen $ prettyShow $ pkgName pkg)
        , "version :: Version"
        , "version = Version " ++ show (versionNumbers $ pkgVersion pkg)
                        ++ " []"
        , "synopsis :: String"
        , "synopsis = " ++ show (fromShortText $ synopsis desc)
        , "copyright :: String"
        , "copyright = " ++ show (fromShortText $ copyright desc)
        , "homepage :: String"
        , "homepage = " ++ show (fromShortText $ homepage desc)
        ]
  where
    desc = confdDesc confd
    pkg = package desc

autogenModule :: String -> PackageIdentifier -> ModuleName
autogenModule prefix pkg
    = fromString $ prefix ++ map fixHyphen (prettyShow $ pkgName pkg)

fixHyphen :: Char -> Char
fixHyphen '-' = '_'
fixHyphen c = c


search
    :: InstalledGhc
    -> CFlags
    -> ModuleName
    -> Artifact -- ^ Source directory to check
    -> MaybeT Action Artifact
search ghc flags m srcDir
    = genHsc2hs <|>
      genHappy "y" <|>
      genHappy "ly" <|>
      genAlex "x" <|>
      genC2hs <|>
      existing "lhs" <|>
      existing "hs"
  where
    macroFlags = ["-include", pathIn (cMacros flags)]

    -- Run a command that generates a Haskell module.  If the module has
    -- a hand-written "hs-boot" file, put a copy next to the result, since
    -- that's where GHC looks for it.
    generate relOutput genCmd = do
        let boot = srcDir /> toFilePath m <.> "hs-boot"
        let relBoot = relOutput -<.> "hs-boot"
        hasBoot <- doesArtifactExist boot
        if hasBoot
            then fst <$> runCommand ((,) <$> output relOutput <*> output relBoot)
                            (genCmd <> shadow boot relBoot)
            else runCommandOutput relOutput genCmd

    existing ext = let f = srcDir /> toFilePath m <.> ext
                 in exists f >> return f

    genHappy ext = do
        let yFile = srcDir /> toFilePath m <.> ext
        exists yFile
        let relOutput = toFilePath m <.> "hs"
        happy <- lift $ askBuiltExecutable (mkPackageName "happy") "happy"
        lift . generate relOutput
             $ progBinary happy
                     ["-agc", "-o", relOutput, pathIn yFile]
                <> input yFile

    genHsc2hs = do
        let hsc = srcDir /> toFilePath m <.> "hsc"
        exists hsc
        let relOutput = toFilePath m <.> "hs"
        lift $ generate relOutput
             $ hsc2hsProg ghc
                      (["-o", relOutput
                       , pathIn hsc
                       ]
                       ++ ["--cflag=" ++ f | f <- macroFlags ++ ccFlags flags
                                                    ++ cppFlags flags]
                       ++ ["-I" ++ pathIn f | f <- Set.toList $ cIncludeDirs flags]
                       ++ ghcDefines ghc)
                <> input hsc <> inputs (cIncludeDirs flags)
                <> input (cMacros flags)

    genAlex ext = do
        let xFile = srcDir /> toFilePath m <.> ext
        exists xFile
        let relOutput = toFilePath m <.> "hs"
        -- TODO: mkPackageName doesn't exist in older ones
        alex <- lift $ askBuiltExecutable (mkPackageName "alex") "alex"
        lift . generate relOutput
            $ progBinary alex
                     ["-g", "-o", relOutput, pathIn xFile]
               <> input xFile
    genC2hs = do
        let chsFile = srcDir /> toFilePath m <.> "chs"
        exists chsFile
        let relOutput = toFilePath m <.> "hs"
        c2hs <- lift $ askBuiltExecutable (mkPackageName "c2hs") "c2hs"
        lift . generate relOutput
             $ input chsFile
            <> inputs (cIncludeDirs flags)
            <> input (cMacros flags)
            <> progBinary c2hs
                    (["-o", relOutput, pathIn chsFile]
                    ++ ["--include=" ++ pathIn f | f <- Set.toList (cIncludeDirs flags)]
                    ++ ["--cppopts=" ++ f | f <- macroFlags
                                                    ++ ccFlags flags ++ cppFlags flags
                                                    ++ ghcDefines ghc]
                    )
-- TODO: issue if this doesn't preserve ".lhs" vs ".hs", for example?
filePathToModule :: FilePath -> ModuleName
filePathToModule = fromString . intercalate "." . splitDirectories . dropExtension

exists :: Artifact -> MaybeT Action ()
exists f = lift (doesArtifactExist f) >>= guard

-- Find the "hs-boot" file corresponding to a "hs" file.
findBootFile :: Artifact -> Action (Maybe Artifact)
findBootFile hs = do
    let hsBoot = replaceArtifactExtension hs "hs-boot"
    bootExists <- doesArtifactExist hsBoot
    return $ guard bootExists >> return hsBoot

sourceDirArtifacts :: Artifact -> BuildInfo -> [Artifact]
sourceDirArtifacts packageSourceDir bi
    = map (packageSourceDir />) $ ifNullDirs $ map getSymbolicPath $ hsSourceDirs bi

-- TODO: Organize the arguments to this function better.
ifNullDirs :: [FilePath] -> [FilePath]
ifNullDirs [] = [""]
ifNullDirs xs = xs
