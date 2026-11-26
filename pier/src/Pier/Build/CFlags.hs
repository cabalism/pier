{-# LANGUAGE DeriveAnyClass #-}
module Pier.Build.CFlags
    ( TransitiveDeps(..)
    , CFlags(..)
    , getCFlags
    , ghcDefines
    ) where

import Control.Monad (guard)
import Data.Set (Set)
import Development.Shake
import Development.Shake.Classes
import Distribution.PackageDescription
import Distribution.System (buildOS, OS(OSX))
import Distribution.Pretty (prettyShow)
import Distribution.Utils.Path (getSymbolicPath)
import Distribution.Version (versionNumbers)
import GHC.Generics (Generic(..))

import qualified Data.Set as Set

import Pier.Build.Stackage
import Pier.Core.Artifact

data TransitiveDeps = TransitiveDeps
    { transitiveDBs :: Set Artifact
    , transitiveLibFiles :: Set Artifact
    , transitiveIncludeDirs :: Set Artifact
    , transitiveDataFiles :: Set Artifact
    } deriving (Show, Eq, Generic, Hashable, Binary, NFData)

instance Semigroup TransitiveDeps where
    TransitiveDeps dbs files is datas
        <> TransitiveDeps dbs' files' is' datas'
        = TransitiveDeps (dbs <> dbs') (files <> files') (is <> is')
                (datas <> datas')

instance Monoid TransitiveDeps where
    mempty = TransitiveDeps Set.empty Set.empty Set.empty Set.empty

-- TODO: macros file also
data CFlags = CFlags
    { ccFlags :: [String]
    , cxxFlags :: [String]
    , cppFlags :: [String]
    , cIncludeDirs :: Set Artifact
    , linkFlags :: [String]
    , linkLibs :: [String]
    , macFrameworks :: [String]
    , cMacros :: Artifact
        -- ^ A header file defining the same macros as Cabal's
        -- @cabal_macros.h@.
    }

getCFlags
    :: PackageIdentifier -- ^ The package being built
    -> [PackageIdentifier] -- ^ Direct dependencies
    -> TransitiveDeps -> Artifact -> BuildInfo -> Action CFlags
getCFlags pkg depPkgs deps pkgDir bi = do
    pkgConfFlags <- mconcat <$> mapM getPkgConfFlags (pkgconfigDepends bi)
    macros <- writeArtifact "cabal_macros.h" $ cabalMacros pkg depPkgs
    return CFlags
            { ccFlags = ccOptions bi ++ fst pkgConfFlags
            , cxxFlags = cxxOptions bi ++ fst pkgConfFlags
            , cppFlags = cppOptions bi
            , cIncludeDirs =
                    Set.fromList (map ((pkgDir />) . getSymbolicPath) $ includeDirs bi)
                    <> transitiveIncludeDirs deps
            , linkFlags = ldOptions bi ++ snd pkgConfFlags
            , linkLibs = extraLibs bi
                            -- C++ code needs its standard library.
                            ++ [ if buildOS == OSX then "c++" else "stdc++"
                               | not (null $ cxxSources bi)
                               ]
            , macFrameworks = guard (buildOS == OSX)
                                >> map getSymbolicPath (frameworks bi)
            , cMacros = macros
            }

-- | Generate the contents of @cabal_macros.h@.  GHC defines most of these
-- itself when preprocessing Haskell modules, but they're also used from
-- @.hsc@, @.chs@ and C files.
cabalMacros :: PackageIdentifier -> [PackageIdentifier] -> String
cabalMacros pkg depPkgs = unlines $
    concatMap packageMacros (Set.toList $ Set.fromList depPkgs)
    ++ [ "#ifndef CURRENT_PACKAGE_KEY"
       , "#define CURRENT_PACKAGE_KEY " ++ show (prettyShow pkg)
       , "#endif"
       , "#ifndef CURRENT_PACKAGE_VERSION"
       , "#define CURRENT_PACKAGE_VERSION "
            ++ show (prettyShow $ pkgVersion pkg)
       , "#endif"
       ]
  where
    packageMacros p =
        let name = map (\ch -> if ch == '-' then '_' else ch)
                    $ prettyShow $ pkgName p
            (a, b, c) = case versionNumbers (pkgVersion p) ++ repeat 0 of
                            x:y:z:_ -> (x, y, z)
                            _ -> (0, 0, 0)
        in [ "#ifndef VERSION_" ++ name
           , "#define VERSION_" ++ name ++ " " ++ show (prettyShow $ pkgVersion p)
           , "#endif"
           , "#ifndef MIN_VERSION_" ++ name
           , "#define MIN_VERSION_" ++ name ++ "(major1,major2,minor) (\\"
           , "  (major1) <  " ++ show a ++ " || \\"
           , "  (major1) == " ++ show a ++ " && (major2) <  " ++ show b
                ++ " || \\"
           , "  (major1) == " ++ show a ++ " && (major2) == " ++ show b
                ++ " && (minor) <= " ++ show c ++ ")"
           , "#endif"
           ]

-- TODO: handle version numbers too
getPkgConfFlags :: PkgconfigDependency -> Action ([String], [String])
getPkgConfFlags (PkgconfigDependency name _) = liftA2 (,)
    (runPkgConfig [prettyShow name, "--cflags"])
    (runPkgConfig [prettyShow name, "--libs"])
  where
    runPkgConfig = fmap words . runCommandStdout . prog "pkg-config"


-- | Definitions that GHC provides by default
ghcDefines :: InstalledGhc -> [String]
ghcDefines ghc = ["-D__GLASGOW_HASKELL__=" ++
                    cppVersion (ghcInstalledVersion ghc)]
  where
    cppVersion v = case versionNumbers v of
        (v1:v2:_) -> show v1 ++ if v2 < 10 then '0':show v2 else show v2
        _ -> error $ "cppVersion: " ++ prettyShow v


