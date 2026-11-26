{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE OverloadedStrings #-}
module Pier.Build.Stackage
    ( buildPlanRules
    , askBuildPlan
    , askInstalledGhc
    , installGhcRules
    , InstalledGhc(..)
    , GhcDistro(..)
    , ghcProg
    , ghcBinDir
    , ghcProgWithTools
    , ghcPkgProg
    , hsc2hsProg
    , parseGlobalPackagePath
    , PlanName(..)
    , BuildPlan(..)
    , PlanPackage(..)
    , Flags
    ) where

import Control.Exception (throw)
import Data.Char (isDigit, isSpace)
import Data.Text (Text)
import Data.Yaml
import Development.Shake
import Development.Shake.Classes
import Development.Shake.FilePath
import Distribution.Package
import Distribution.PackageDescription (FlagName)
import Distribution.System (buildPlatform, Platform(..), Arch(..), OS(..))
import Distribution.Version
import GHC.Generics

import qualified Data.HashMap.Strict as HM
import qualified Data.List as List
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified Distribution.InstalledPackageInfo as IP
import qualified Distribution.Parsec as Cabal
import qualified System.Directory as Directory
import qualified Distribution.Pretty as Cabal

import Pier.Core.Artifact
import Pier.Core.Download
import Pier.Core.Persistent
import Pier.Orphans ()

newtype PlanName = PlanName { renderPlanName :: String }
    deriving (Show,Eq,Hashable,Binary,NFData,Generic)

instance FromJSON PlanName where
    parseJSON = fmap PlanName . parseJSON

-- | A Stackage snapshot, in the format published at
-- <https://github.com/commercialhaskell/stackage-snapshots>.
--
-- The snapshot doesn't list the packages that ship with GHC; those are
-- discovered from the compiler's global package DB (see 'ghcCorePackages').
data BuildPlan = BuildPlan
    { planPackages :: HM.HashMap PackageName PlanPackage
    , ghcVersion :: Version
    } deriving (Show,Eq,Hashable,Binary,NFData,Generic)

data PlanPackage = PlanPackage
    { planPackageVersion :: Version
    , planPackageFlags :: Flags
    } deriving (Show,Eq,Hashable,Binary,NFData,Generic)

type Flags = HM.HashMap FlagName Bool

instance FromJSON BuildPlan where
    parseJSON = withObject "Snapshot" $ \o -> do
        compiler <- (o .:? "resolver" >>= maybe (pure Nothing) (.:? "compiler"))
                        >>= maybe (o .: "compiler") pure
        ghcVers <- parseCompiler compiler
        flags <- o .:? "flags" .!= HM.empty
        pkgs <- o .: "packages" >>= mapM parseSnapshotPackage
        return BuildPlan
            { planPackages = HM.fromList
                [ (pkgName pid, PlanPackage
                        { planPackageVersion = pkgVersion pid
                        , planPackageFlags =
                            HM.lookupDefault HM.empty (pkgName pid) flags
                        })
                | pid <- pkgs
                ]
            , ghcVersion = ghcVers
            }
      where
        parseCompiler :: Text -> Parser Version
        parseCompiler t
            | Just v <- T.stripPrefix "ghc-" t
            , Just v' <- Cabal.simpleParsec (T.unpack v) = pure v'
            | otherwise = fail $ "Unsupported compiler: " ++ show t

        -- Each entry looks like @hackage: name-version\@sha256:hash,size@.
        -- The hash identifies a specific revision of the .cabal file, which
        -- we don't use (yet).
        parseSnapshotPackage :: Value -> Parser PackageIdentifier
        parseSnapshotPackage = withObject "SnapshotPackage" $ \p -> do
            h <- p .: "hackage"
            case Cabal.simpleParsec (T.unpack $ T.takeWhile (/= '@') h) of
                Just pid -> pure pid
                Nothing -> fail $ "Unable to parse package: " ++ show h

buildPlanRules :: Rules ()
buildPlanRules = addPersistent $ \(ReadPlan planName) -> do
        let (dir, file) = planLocation planName
        f <- askDownload Download
                { downloadName = file
                , downloadUrlPrefix = snapshotsUrl ++ "/" ++ dir
                }
        cs <- readArtifactB f
        case decodeEither' cs of
            Left err -> throw err
            Right x -> return x

snapshotsUrl :: String
snapshotsUrl = "https://raw.githubusercontent.com/commercialhaskell/stackage-snapshots/master"

-- | The directory and file name of a snapshot within the snapshots repo.
-- For example, @lts-24.3@ is at @lts/24/3.yaml@ and @nightly-2026-01-05@ is
-- at @nightly/2026/1/5.yaml@.
planLocation :: PlanName -> (String, FilePath)
planLocation (PlanName name)
    | Just v <- List.stripPrefix "lts-" name
    , [major, minor] <- splitOn '.' v
    , all isNumber [major, minor]
        = ("lts/" ++ major, minor <.> "yaml")
    | Just d <- List.stripPrefix "nightly-" name
    , [year, month, day] <- splitOn '-' d
    , all isNumber [year, month, day]
        = ("nightly/" ++ year ++ "/" ++ unpad month, unpad day <.> "yaml")
    | otherwise = error $ "Unrecognized plan name " ++ show name
  where
    isNumber x = not (null x) && all isDigit x
    unpad x = case dropWhile (== '0') x of
                "" -> "0"
                x' -> x'
    splitOn c x = case break (== c) x of
                    (y, []) -> [y]
                    (y, _:ys) -> y : splitOn c ys

newtype ReadPlan = ReadPlan PlanName
    deriving (Eq,Hashable,Binary,NFData,Generic)
type instance RuleResult ReadPlan = BuildPlan

instance Show ReadPlan where
    show (ReadPlan p) = "Read build plan: " ++ renderPlanName p

askBuildPlan :: PlanName -> Action BuildPlan
askBuildPlan = askPersistent . ReadPlan


data InstalledGhcQ = InstalledGhcQ GhcDistro Version
    deriving (Eq, Hashable, Binary, NFData, Generic)

data GhcDistro
    = SystemGhc
    | StackageGhc
    deriving (Show, Eq, Hashable, Binary, NFData, Generic)

instance Show InstalledGhcQ where
    show (InstalledGhcQ d v) = "GHC"
                            ++ " " ++ show d
                            ++ ", version " ++ Cabal.prettyShow v

-- | TODO: make the below functions that use Version take InstalledGhc directly instead
data InstalledGhc = InstalledGhc
    { ghcRoot :: Artifact
        -- ^ The directory containing GHC's @bin@ and @lib@ folders.  The
        -- global package DB refers to files in both using paths relative to
        -- @${pkgroot}@, so they need to stay together.
    , ghcInstalledVersion :: Version
    , ghcCorePackages :: HM.HashMap PackageName (Version, UnitId)
        -- ^ The packages in GHC's global package DB.
    } deriving (Show, Eq, Generic)
instance Hashable InstalledGhc
instance Binary InstalledGhc
instance NFData InstalledGhc

type instance RuleResult InstalledGhcQ = InstalledGhc

-- | GHC's "libdir", as printed by @ghc --print-libdir@.
ghcLibRoot :: InstalledGhc -> Artifact
ghcLibRoot ghc = ghcRoot ghc /> "lib"

globalPackageDb :: InstalledGhc -> Artifact
globalPackageDb ghc = ghcLibRoot ghc /> packageConfD

packageConfD :: String
packageConfD = "package.conf.d"

askInstalledGhc :: BuildPlan -> GhcDistro -> Action InstalledGhc
askInstalledGhc plan distro
    = askPersistent $ InstalledGhcQ distro (ghcVersion plan)

-- | Convert @${pkgroot}@ prefixes, for utilities like hsc2hs that don't
-- see packages directly
--
parseGlobalPackagePath :: InstalledGhc -> FilePath -> Artifact
parseGlobalPackagePath ghc f
    | Just f' <- List.stripPrefix "${pkgroot}/" f
        = ghcLibRoot ghc /> f'
    | otherwise = external f

ghcBinDir :: InstalledGhc -> Artifact
ghcBinDir ghc = ghcRoot ghc /> "bin"

ghcProg :: InstalledGhc -> [String] -> Command
ghcProg = ghcProgWithTools []

-- | Run GHC with some extra programs available on the @PATH@; for example,
-- preprocessors that source files refer to with @-pgmF@.
ghcProgWithTools :: [Artifact] -> InstalledGhc -> [String] -> Command
ghcProgWithTools tools ghc args
    | null tools = progA ghcBin ghcArgs <> input (ghcRoot ghc)
    | otherwise =
        prog "env" (("PATH=" ++ List.intercalate ":" toolPath)
                        : pathIn ghcBin : ghcArgs)
            <> input ghcBin
            <> input (ghcRoot ghc)
            <> inputList tools
  where
    ghcBin = ghcBinDir ghc /> "ghc"
    ghcArgs =
         ["-B" ++ pathIn (ghcLibRoot ghc)
         , "-clear-package-db"
         , "-hide-all-packages"
         , "-package-db=" ++ pathIn (globalPackageDb ghc)
         ] ++ args
    toolPath = List.nub (map (sandboxAbsolute . takeDirectory . pathIn) tools)
                ++ ["/usr/bin", "/bin"]

-- | Make a path within the sandbox absolute, so that it's still valid for
-- programs that run in another directory.
sandboxAbsolute :: FilePath -> FilePath
sandboxAbsolute f
    -- A system GHC is an external artifact with an absolute path already.
    | isAbsolute f = f
    | otherwise = "${TMPDIR}/" ++ f

ghcPkgProg :: InstalledGhc -> [String] -> Command
ghcPkgProg ghc args =
    progA (ghcBinDir ghc /> "ghc-pkg")
        ([ "--global-package-db=" ++ pathIn (globalPackageDb ghc)
         , "--no-user-package-db"
         ] ++ args)
        <> input (ghcRoot ghc)

hsc2hsProg :: InstalledGhc -> [String] -> Command
hsc2hsProg ghc args =
    progA (ghcBinDir ghc /> "hsc2hs")
        (("--template=" ++ sandboxAbsolute (pathIn template)) : args)
    <> input (ghcRoot ghc)
  where
    template = ghcLibRoot ghc /> "template-hsc.h"

installGhcRules :: Rules ()
installGhcRules = addPersistent installGhc

installGhc :: InstalledGhcQ -> Action InstalledGhc
installGhc (InstalledGhcQ distro version) = do
    root <- case distro of
                    StackageGhc -> downloadAndInstallGHC version
                    SystemGhc -> getSystemGhc version
    let ghc = InstalledGhc
                { ghcRoot = root
                , ghcInstalledVersion = version
                , ghcCorePackages = HM.empty
                }
    runCommand_ $ ghcPkgProg ghc ["check", "--simple-output"]
    dump <- runCommandStdout
                $ ghcPkgProg ghc ["dump", "--global", "--no-expand-pkgroot"]
    let parsePkg p = case IP.parseInstalledPackageInfo
                                (T.encodeUtf8 $ T.pack $ unlines p) of
            Right (_, info) ->
                let pid = IP.sourcePackageId info
                in (pkgName pid, (pkgVersion pid, IP.installedUnitId info))
            Left err -> error $ "Unable to parse core package: " ++ show err
    return ghc { ghcCorePackages
                    = HM.fromList . map parsePkg . filter (not . null)
                        . splitWhen (== "---") . lines $ dump }
  where
    splitWhen f xs = case break f xs of
                        (ys, []) -> [ys]
                        (ys, _:zs) -> ys : splitWhen f zs

-- | Locate a GHC that's already installed.  Assumes the layout of a
-- relocatable binary distribution, where the libdir is @ROOT/lib@,
-- the (unwrapped) binaries are in @ROOT/bin@, and the global package DB
-- uses paths relative to @${pkgroot}@.
getSystemGhc :: Version -> Action Artifact
getSystemGhc version = do
    path <- fmap (List.dropWhileEnd isSpace) . runCommandStdout
                $ prog (versionedGhc version) ["--print-libdir"]
    return $ external $ takeDirectory path

-- TODO: check the size and hash of the download
newtype DownloadInfo = DownloadInfo
    { downloadUrl :: String
    }

instance FromJSON DownloadInfo where
    parseJSON = withObject "DownloadInfo" $ \o ->
        DownloadInfo <$> o .: "url"

-- TODO: multiple OSes, configure-env

-- | The GHC downloads for each platform, indexed by names like @linux64@.
newtype StackSetup = StackSetup
    { ghcPlatforms :: HM.HashMap Text (HM.HashMap Version DownloadInfo) }

instance FromJSON StackSetup where
    parseJSON = withObject "StackSetup" $ \o -> StackSetup <$> o .: "ghc"

-- | The names that the setup file might use for this platform, starting
-- with the most specific.
--
-- TODO: make this more configurable (eventually, using
-- `LocalBuildInfo.hostPlatform` to help support cross-compilation)
platformKeys :: Action [Text]
platformKeys = case buildPlatform of
    Platform I386   Linux   -> pure ["linux32"]
    Platform X86_64 Linux   -> linuxVariants "linux64"
    Platform AArch64 Linux  -> linuxVariants "linux-aarch64"
    Platform I386   OSX     -> pure ["macosx"]
    Platform X86_64 OSX     -> pure ["macosx"]
    Platform AArch64 OSX    -> pure ["macosx-aarch64"]
    Platform I386   FreeBSD -> pure ["freebsd32"]
    Platform X86_64 FreeBSD -> pure ["freebsd64"]
    Platform I386   OpenBSD -> pure ["openbsd32"]
    Platform X86_64 OpenBSD -> pure ["openbsd64"]
    Platform I386   Windows -> pure ["windows32"]
    Platform X86_64 Windows -> pure ["windows64"]
    Platform Arm    Linux   -> pure ["linux-armv7"]
    _ -> error $ "Unrecognized platform: " ++ Cabal.prettyShow buildPlatform
  where
    -- Recent Linux distributions have version 6 of libtinfo, which needs
    -- a different build of GHC.
    linuxVariants base = do
        tinfo6 <- liftIO $ anyM Directory.doesFileExist
                    [ dir </> "libtinfo.so.6"
                    | dir <- [ "/lib64", "/usr/lib64", "/lib", "/usr/lib"
                             , "/lib/x86_64-linux-gnu"
                             , "/usr/lib/x86_64-linux-gnu"
                             , "/lib/aarch64-linux-gnu"
                             , "/usr/lib/aarch64-linux-gnu"
                             ]
                    ]
        pure $ [base <> "-tinfo6" | tinfo6] ++ [base]
    anyM f = foldr (\x rest -> f x >>= \b -> if b then pure True else rest)
                (pure False)

setupUrl :: String
setupUrl = "https://raw.githubusercontent.com/commercialhaskell/stackage-content/master/stack"

-- | Download a binary distribution of GHC, and install it into an artifact.
-- Returns the directory containing GHC's @bin@ and @lib@ folders.
downloadAndInstallGHC
    :: Version -> Action Artifact
downloadAndInstallGHC version = do
    setupYaml <- askDownload Download
                    { downloadName = "stack-setup-2.yaml"
                    , downloadUrlPrefix = setupUrl
                    }
    -- TODO: don't re-parse the yaml for every GHC version
    cs <- readArtifactB setupYaml
    keys <- platformKeys
    download <- case decodeEither' cs of
        Left err -> throw err
        Right x
            | d:_ <- [ d
                     | k <- keys
                     , Just vs <- [HM.lookup k (ghcPlatforms x)]
                     , Just d <- [HM.lookup version vs]
                     ]
                -> pure d
            | otherwise -> fail $ "Couldn't find GHC version "
                                ++ Cabal.prettyShow version
                                ++ " for " ++ show keys
    -- TODO: reenable this once we've fixed the issue with nondetermistic
    -- temp file locations.
    -- rerunIfCleaned
    let (url, f) = splitFileName $ downloadUrl download
    tar <- askDownload Download
            { downloadName = f
            , downloadUrlPrefix = dropTrailingPathSeparator url
            }
    -- GHC's configure step requires an absolute prefix, so we install it
    -- explicitly in ${TMPDIR}.  That's OK because the result is relocatable:
    -- the binaries in "lib/ghc-VERSION/bin" find their libraries relative
    -- to themselves, and the package DB uses ${pkgroot}.  (The wrapper
    -- scripts in the top-level "bin" do contain absolute paths, but we
    -- don't use them.)
    let installDir = "ghc-install"
    -- The name of the directory inside the tarball varies by platform.
    let unpackedDir = "ghc-unpacked"
    installed <- runCommand
       (output installDir)
       $ message "Unpacking GHC"
          <> input tar
          <> createDirectoryA unpackedDir
          <> prog "tar" ["-xf", pathIn tar, "-C", unpackedDir
                        , "--strip-components=1"]
          <> withCwd unpackedDir
                (message "Installing GHC locally"
                <> prog "sh" ["configure", "--prefix=${TMPDIR}/" ++ installDir]
                <> prog "make" ["install"])
    return $ installed /> "lib" </> versionedGhc version

versionedGhc :: Version -> String
versionedGhc version = "ghc-" ++ Cabal.prettyShow version
