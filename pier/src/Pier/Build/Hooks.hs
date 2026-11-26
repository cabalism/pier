-- | Support for packages with @build-type: Hooks@.
--
-- Such a package has a @SetupHooks.hs@ module that can change how the
-- package is configured, and that can declare fine-grained "pre-build rules":
-- actions with explicit inputs and outputs that generate source files.
--
-- Pier doesn't link against the package's hooks.  Instead it compiles them
-- into a small "driver" program and runs that as ordinary, sandboxed
-- commands:
--
-- [@configure@]  Runs Cabal's configure step (including the package's
--     configure hooks), then prints the resulting package description and
--     the pre-build rules of each component.
--
-- [@dyn-deps@]  Computes the dynamic dependencies of a single rule.
--
-- [@run-rule@]  Runs a single rule.
--
-- Rules are passed back to the driver as opaque blobs: the driver encodes
-- them and is the only thing that ever decodes them.  As a result, Pier
-- doesn't depend on the version of Cabal that the package's hooks use.
--
-- Since each rule is its own 'Command' whose inputs are exactly the rule's
-- declared dependencies, rules are cached individually.
module Pier.Build.Hooks
    ( -- * The driver program
      buildHooksDriver
    , runHooksConfigure
    , HooksConfigureArgs(..)
      -- * Rules
    , HooksInfo(..)
    , HookComponent(..)
    , parseHooksInfo
    , componentKey
    , runHookRules
    , groupGenerated
    ) where

import Control.Monad (forM)
import Data.List (intercalate, isPrefixOf, nub)
import Data.Maybe (fromMaybe)
import Development.Shake
import Development.Shake.FilePath
import Distribution.ModuleName (ModuleName, toFilePath)
import Distribution.Package (UnitId)
import Distribution.Pretty (prettyShow)
import Distribution.Types.ComponentName (ComponentName(..))
import Distribution.Types.LibraryName (LibraryName(..))

import qualified Data.Map as Map
import qualified Data.Set as Set

import Pier.Build.CFlags (TransitiveDeps(..))
import Pier.Build.Executable
import Pier.Build.Stackage
import Pier.Core.Artifact

-- | The directory (within a command's sandbox) that the package is
-- unpacked into when running the driver.  The driver runs from within it.
pkgDir :: FilePath
pkgDir = "pkg"

-- | A path within the sandbox, as seen from 'pkgDir'.
fromPkgDir :: FilePath -> FilePath
fromPkgDir f
    | isAbsolute f = f
    | otherwise = ".." </> f

-- | Compile the driver for a package.
--
-- It's built from a generated @Main@ module and the package's
-- @SetupHooks.hs@, against the package's @setup-depends@.
buildHooksDriver
    :: InstalledGhc
    -> String -- ^ Name of the package, for messages
    -> [UnitId] -- ^ The setup dependencies
    -> TransitiveDeps -- ^ Of the setup dependencies
    -> Artifact -- ^ Package source directory
    -> Action BuiltBinary
buildHooksDriver ghc name depUnits transDeps srcDir = do
    mainFile <- writeArtifact "hooks/Main.hs" hooksDriverSource
    let setupHooks = srcDir /> "SetupHooks.hs"
    let out = "hooks-driver"
    bin <- runCommandOutput out
        $ message (name ++ ": building setup hooks")
        <> inputs (transitiveDBs transDeps)
        <> inputs (transitiveLibFiles transDeps)
        <> input mainFile
        <> input setupHooks
        <> ghcProg ghc
            ([ "--make", "-v0", "-w"
             , "-dynamic", "-threaded"
             , "-outputdir", "hooks-build"
             , "-o", out
             ]
            ++ concat [ ["-package-db", pathIn db]
                      | db <- Set.toList $ transitiveDBs transDeps
                      ]
            ++ concat [["-package-id", prettyShow u] | u <- depUnits]
            ++ [pathIn mainFile, pathIn setupHooks])
    return BuiltBinary
        { builtBinary = bin
        , builtBinaryDataFiles = transitiveDataFiles transDeps
        }

-- | Run the driver from within 'pkgDir'.
--
-- The programs that we build find their shared libraries through paths that
-- are relative to the root of the sandbox.  Since the driver runs in another
-- directory, tell the dynamic linker explicitly where to look.
driverProg :: BuiltBinary -> [String] -> Command
driverProg driver args =
    prog "env"
        ([ var ++ "=" ++ intercalate ":" libDirs
         | var <- ["LD_LIBRARY_PATH", "DYLD_LIBRARY_PATH"]
         ]
        ++ fromPkgDir (pathIn $ builtBinary driver) : args)
    <> input (builtBinary driver)
    <> inputs (builtBinaryDataFiles driver)
  where
    -- The data files are a mix of individual libraries and directories
    -- of them.
    libDirs = nub
        [ "${TMPDIR}" </> d
        | a <- Set.toList (builtBinaryDataFiles driver)
        , d <- [pathIn a, takeDirectory (pathIn a)]
        , not (isAbsolute d)
        ]

data HooksConfigureArgs = HooksConfigureArgs
    { hooksFlags :: [(String, Bool)]
        -- ^ The package's flag assignment
    , hooksDependencies :: [(String, UnitId)]
        -- ^ Each library that the package's components depend on, as
        -- @pkg@ or @pkg:sublib@
    , hooksTransitiveDeps :: TransitiveDeps
    }

-- | Configure the package.  Returns the contents of the configured package
-- description, and the output to be parsed by 'parseHooksInfo'.
runHooksConfigure
    :: InstalledGhc
    -> String -- ^ Name of the package, for messages
    -> BuiltBinary -- ^ The driver
    -> Artifact -- ^ Package source directory
    -> HooksConfigureArgs
    -> Action (String, String)
runHooksConfigure ghc name driver srcDir args = do
    let descOut = "hooks-out/package.cabal"
    let rulesOut = "hooks-out/rules"
    let transDeps = hooksTransitiveDeps args
    -- Configure hooks can read anything in the package, so track all of it.
    -- (Shadowing the directory doesn't, by itself.)
    srcFiles <- filter (not . ignored) <$> matchArtifactGlob srcDir "**"
    (desc, rules) <- runCommand ((,) <$> output descOut <*> output rulesOut)
        $ message (name ++ ": configuring with setup hooks")
        <> shadow srcDir pkgDir
        <> inputList (map (srcDir />) srcFiles)
        <> inputs (transitiveDBs transDeps)
        <> inputs (transitiveLibFiles transDeps)
        <> input (ghcRoot ghc)
        <> withCwd pkgDir (driverProg driver $
            [ "configure", fromPkgDir descOut, fromPkgDir rulesOut
            , "-v0"
            , "--with-compiler=" ++ fromPkgDir (pathIn $ ghcBinDir ghc /> "ghc")
            , "--with-hc-pkg=" ++ fromPkgDir (pathIn $ ghcBinDir ghc /> "ghc-pkg")
            , "--package-db=clear"
            , "--package-db=global"
            ]
            ++ [ "--package-db=" ++ fromPkgDir (pathIn db)
               | db <- Set.toList $ transitiveDBs transDeps
               ]
            -- Pier has already chosen the dependencies and flags.
            ++ [ "--exact-configuration" ]
            ++ [ "--dependency=" ++ n ++ "=" ++ prettyShow u
               | (n, u) <- hooksDependencies args
               ]
            ++ [ "--flags=" ++ (if b then "+" else "-") ++ f
               | (f, b) <- hooksFlags args
               ]
            -- TODO: hooks for test suites and benchmarks.  Enabling them
            -- here would require all of their dependencies whenever the
            -- library is built.
            ++ [ "--disable-tests", "--disable-benchmarks" ])
    (,) <$> readArtifact desc <*> readArtifact rules
  where
    -- Build products, in case the package is in the same directory as
    -- "pier.yaml".
    ignored f = any (`isPrefixOf` f) ["_pier/", "dist/", "dist-newstyle/", ".git/"]

-- | What the package's hooks say about how to build it.
data HooksInfo = HooksInfo
    { hooksPostBuild :: Bool
        -- ^ Whether there's a post-build hook (which we don't support)
    , hooksComponents :: Map.Map String HookComponent
        -- ^ Indexed by 'componentKey'
    }

data HookComponent = HookComponent
    { hookAutogenDir :: FilePath
        -- ^ Where the component's generated modules go, relative to the
        -- root of the package
    , hookRules :: Map.Map RuleId HookRule
    }

-- | An opaque identifier for a rule, unique within a component.
type RuleId = String

data HookRule = HookRule
    { hookRuleBlob :: String
        -- ^ The rule itself, encoded by (and only meaningful to) the driver
    , hookRuleDynamic :: Bool
        -- ^ Whether the rule has dependencies that need to be computed by
        -- running an action
    , hookRuleDeps :: [HookDep]
    , hookRuleResults :: [FilePath]
        -- ^ Relative to the root of the package
    }

data HookDep
    = DepFile FilePath -- ^ A source file, relative to the root of the package
    | DepRule RuleId Int -- ^ A numbered result of another rule

-- | How the driver names a component.
componentKey :: ComponentName -> String
componentKey (CLibName LMainLibName) = "lib"
componentKey (CLibName (LSubLibName n)) = "sublib " ++ prettyShow n
componentKey (CFLibName n) = "flib " ++ prettyShow n
componentKey (CExeName n) = "exe " ++ prettyShow n
componentKey (CTestName n) = "test " ++ prettyShow n
componentKey (CBenchName n) = "bench " ++ prettyShow n

-- | Parse the rules printed by the driver's @configure@ command.
--
-- It's a sequence of lines, each a keyword followed by an argument:
--
-- > post-build-hook
-- > component lib
-- > autogen dist/build/autogen
-- > rule <id>
-- > blob <contents>
-- > dynamic
-- > dep-file A.chs
-- > dep-rule <id> 0
-- > result dist/build/autogen/A.hs
parseHooksInfo :: String -> HooksInfo
parseHooksInfo = go (HooksInfo False Map.empty) . map keyword . lines
  where
    keyword l = let (k, v) = break (== ' ') l in (k, drop 1 v)

    go info [] = info
    go info (("post-build-hook", _) : ls) = go info { hooksPostBuild = True } ls
    go info (("component", c) : ("autogen", dir) : ls) =
        let (rs, ls') = rules Map.empty ls
        in go info { hooksComponents
                        = Map.insert c (HookComponent (normalise dir) rs)
                            $ hooksComponents info
                   }
                ls'
    go _ (l : _) = error $ "parseHooksInfo: unexpected " ++ show l

    rules rs (("rule", rid) : ("blob", blob) : ls) =
        let (dyn, ls') = case ls of
                ("dynamic", _) : rest -> (True, rest)
                _ -> (False, ls)
            (deps, ls'') = span (("dep-" `isPrefixOf`) . fst) ls'
            (results, ls''') = span ((== "result") . fst) ls''
            rule = HookRule
                    { hookRuleBlob = blob
                    , hookRuleDynamic = dyn
                    , hookRuleDeps = map parseDep deps
                    , hookRuleResults = map (normalise . snd) results
                    }
        in rules (Map.insert rid rule rs) ls'''
    rules rs ls = (rs, ls)

parseDep :: (String, String) -> HookDep
parseDep ("dep-file", f) = DepFile (normalise f)
parseDep ("dep-rule", r)
    | [rid, n] <- words r = DepRule rid (read n)
parseDep l = error $ "parseHooksInfo: unexpected dependency " ++ show l

parseDeps :: String -> [HookDep]
parseDeps = map (parseDep . (\l -> let (k, v) = break (== ' ') l
                                   in (k, drop 1 v)))
                . lines

-- | Run the rules that generate a component's @autogen-modules@, along with
-- the rules that those depend on.
--
-- Returns the files that were generated, relative to the root of the
-- package.  Like Cabal, we don't run rules that aren't needed.
runHookRules
    :: String -- ^ Name of the package, for messages
    -> BuiltBinary -- ^ The driver
    -> Artifact -- ^ Package source directory
    -> HookComponent
    -> [ModuleName] -- ^ The component's @autogen-modules@
    -> Action [(FilePath, Artifact)]
runHookRules name driver srcDir comp autogenModules = do
    let wanted = Set.fromList
                    [ normalise $ hookAutogenDir comp </> toFilePath m <.> "hs"
                    | m <- autogenModules
                    ]
    let leaves = [ rid
                 | (rid, r) <- Map.toList (hookRules comp)
                 , any (`Set.member` wanted) (hookRuleResults r)
                 ]
    Map.toList . Map.unions <$> mapM (fmap snd . runRule) leaves
  where
    -- Returns the results of this rule, followed by the results of every
    -- rule that was needed in order to run it (including itself).
    runRule :: RuleId -> Action ([(FilePath, Artifact)], Map.Map FilePath Artifact)
    runRule rid = do
        let r = fromMaybe (error $ "runHookRules: unknown rule in " ++ name)
                    $ Map.lookup rid (hookRules comp)
        blob <- writeArtifact "hooks/rule" (hookRuleBlob r)
        (staticInputs, staticAll) <- depInputs (hookRuleDeps r)
        let call inps extraInputs args =
                createDirectoryA pkgDir
                <> foldMap (\(f, a) -> shadow a (pkgDir </> f)) (nub inps)
                -- Shadowing a file doesn't track changes to it.
                <> inputList (map snd inps)
                <> input blob
                <> inputList extraInputs
                <> withCwd pkgDir (driverProg driver args)
        -- Rules with dynamic dependencies run in two steps: the first
        -- computes the extra dependencies (along with some data to pass
        -- to the second step).
        (dynInputs, dynAll, dynArgs, dynData) <- if not (hookRuleDynamic r)
            then return ([], Map.empty, [], [])
            else do
                let depsOut = "hooks-out/deps"
                let dataOut = "hooks-out/data"
                (depsA, dataA) <- runCommand
                    ((,) <$> output depsOut <*> output dataOut)
                    $ call staticInputs []
                        [ "dyn-deps", fromPkgDir (pathIn blob)
                        , fromPkgDir depsOut, fromPkgDir dataOut
                        ]
                deps <- parseDeps <$> readArtifact depsA
                (is, as) <- depInputs deps
                return (is, as, [fromPkgDir (pathIn dataA)], [dataA])
        outs <- runCommand
            (traverse (output . (pkgDir </>)) (hookRuleResults r))
            $ message (name ++ ": generating "
                            ++ intercalate ", " (hookRuleResults r))
            <> call (staticInputs ++ dynInputs) dynData
                    (["run-rule", fromPkgDir (pathIn blob)] ++ dynArgs)
        let results = zip (hookRuleResults r) outs
        return (results, Map.unions [Map.fromList results, staticAll, dynAll])

    depInputs deps = do
        xs <- forM deps $ \case
            DepFile f -> return ([(f, srcDir /> f)], Map.empty)
            DepRule rid n -> do
                (results, allResults) <- runRule rid
                case drop n results of
                    x : _ -> return ([x], allResults)
                    [] -> error $ "runHookRules: a rule in " ++ name
                                ++ " depends on a result that doesn't exist"
        return (concatMap fst xs, Map.unions (map snd xs))

-- | Collect generated files into a single directory, laid out the same way
-- as they would be within the package.
groupGenerated :: [(FilePath, Artifact)] -> Action Artifact
groupGenerated generated =
    let out = "generated"
    in runCommandOutput out
        $ createDirectoryA out
        <> foldMap (\(f, a) -> shadow a (out </> f)) generated

-- | The source of the driver program.  It's compiled against whichever
-- version of Cabal the package's setup hooks use.
hooksDriverSource :: String
hooksDriverSource = unlines
    [ "{-# LANGUAGE DataKinds #-}"
    , "{-# LANGUAGE DuplicateRecordFields #-}"
    , "{-# LANGUAGE LambdaCase #-}"
    , "module Main (main) where"
    , ""
    , "import Data.Binary (Binary, decode, encode)"
    , "import Data.Char (chr, intToDigit, digitToInt, isHexDigit, ord)"
    , "import Data.Foldable (for_)"
    , "import Data.Maybe (isJust)"
    , "import System.Directory (createDirectoryIfMissing)"
    , "import System.Environment (getArgs)"
    , "import System.FilePath (takeDirectory)"
    , ""
    , "import qualified Data.ByteString.Lazy.Char8 as LBC"
    , "import qualified Data.List.NonEmpty as NE"
    , "import qualified Data.Map as Map"
    , ""
    , "import Distribution.PackageDescription.PrettyPrint (showPackageDescription)"
    , "import Distribution.Pretty (prettyShow)"
    , "import Distribution.Simple (defaultMainWithSetupHooksArgs)"
    , "import Distribution.Simple.BuildPaths (autogenComponentModulesDir)"
    , "import Distribution.Simple.Configure (getPersistBuildConfig)"
    , "import Distribution.Simple.Flag (toFlag)"
    , "import Distribution.Simple.LocalBuildInfo"
    , "    (LocalBuildInfo, componentLocalName, localPkgDescr)"
    , "import Distribution.Types.LocalBuildInfo (allTargetsInBuildOrder')"
    , "import Distribution.Simple.Setup"
    , "    (BuildFlags(..), BuildingWhat(..), CommonSetupFlags(..), defaultBuildFlags)"
    , "import Distribution.Types.ComponentName (ComponentName(..))"
    , "import Distribution.Types.LibraryName (LibraryName(..))"
    , "import Distribution.Types.TargetInfo (TargetInfo, targetCLBI)"
    , "import Distribution.Utils.Path (getSymbolicPath, makeSymbolicPath)"
    , "import Distribution.Verbosity (normal)"
    , ""
    , "import qualified Distribution.Simple.SetupHooks.Internal as H"
    , "import qualified Distribution.Simple.SetupHooks.Rule as R"
    , ""
    , "import qualified SetupHooks"
    , ""
    , "main :: IO ()"
    , "main = getArgs >>= \\case"
    , "    \"configure\" : descOut : rulesOut : confArgs -> do"
    , "        defaultMainWithSetupHooksArgs SetupHooks.setupHooks (\"configure\" : confArgs)"
    , "        lbi <- getPersistBuildConfig Nothing (makeSymbolicPath \"dist\")"
    , "        let pkg = localPkgDescr lbi"
    , "        writeFile descOut (showPackageDescription pkg)"
    , "        ls <- concat <$> traverse (componentRules lbi) (allTargetsInBuildOrder' pkg lbi)"
    , "        writeFile rulesOut $ unlines $"
    , "            [\"post-build-hook\" | isJust (H.postBuildComponentHook buildHooks)] ++ ls"
    , "    [\"dyn-deps\", ruleFile, depsOut, dataOut] -> do"
    , "        rule <- readRule ruleFile"
    , "        case R.runRuleDynDepsCmd (R.ruleDepsCmd (R.ruleCommands rule)) of"
    , "            Nothing -> fail \"dyn-deps: not a rule with dynamic dependencies\""
    , "            Just act -> do"
    , "                (deps, dat) <- act"
    , "                writeFile depsOut (unlines (map depLine deps))"
    , "                writeFile dataOut (toHex dat)"
    , "    \"run-rule\" : ruleFile : dataFiles -> do"
    , "        rule <- readRule ruleFile"
    , "        dat <- case dataFiles of"
    , "            [] -> pure Nothing"
    , "            f : _ -> Just . fromHex <$> readFile f"
    , "        for_ (R.results rule) $ \\l ->"
    , "            createDirectoryIfMissing True (takeDirectory (loc l))"
    , "        R.runRuleExecCmd (R.ruleExecCmd R.SUser (R.ruleCommands rule) dat)"
    , "    args -> fail $ \"Unrecognized arguments: \" ++ show args"
    , "  where"
    , "    buildHooks = H.buildHooks SetupHooks.setupHooks"
    , ""
    , "readRule :: FilePath -> IO R.Rule"
    , "readRule f = do"
    , "    s <- readFile f"
    , "    let rule = decode (fromHex s)"
    , "    rule `seq` pure rule"
    , ""
    , "componentRules :: LocalBuildInfo -> TargetInfo -> IO [String]"
    , "componentRules lbi tgt = do"
    , "    let clbi = targetCLBI tgt"
    , "        common = (buildCommonFlags defaultBuildFlags)"
    , "                    { setupVerbosity = toFlag normal"
    , "                    , setupDistPref = toFlag (makeSymbolicPath \"dist\")"
    , "                    }"
    , "        inputs = H.PreBuildComponentInputs"
    , "                    { H.buildingWhat = BuildNormal defaultBuildFlags { buildCommonFlags = common }"
    , "                    , H.localBuildInfo = lbi"
    , "                    , H.targetInfo = tgt"
    , "                    }"
    , "    rs <- case H.preBuildComponentRules (H.buildHooks SetupHooks.setupHooks) of"
    , "        Nothing -> pure Map.empty"
    , "        Just r -> fst <$> R.computeRules normal inputs r"
    , "    pure $"
    , "        [ \"component \" ++ componentKey (componentLocalName clbi)"
    , "        , \"autogen \" ++ getSymbolicPath (autogenComponentModulesDir lbi clbi)"
    , "        ]"
    , "        ++ concatMap ruleLines (Map.toList rs)"
    , ""
    , "componentKey :: ComponentName -> String"
    , "componentKey (CLibName LMainLibName) = \"lib\""
    , "componentKey (CLibName (LSubLibName n)) = \"sublib \" ++ prettyShow n"
    , "componentKey (CFLibName n) = \"flib \" ++ prettyShow n"
    , "componentKey (CExeName n) = \"exe \" ++ prettyShow n"
    , "componentKey (CTestName n) = \"test \" ++ prettyShow n"
    , "componentKey (CBenchName n) = \"bench \" ++ prettyShow n"
    , ""
    , "ruleLines :: (R.RuleId, R.Rule) -> [String]"
    , "ruleLines (rid, r) ="
    , "    [ \"rule \" ++ ruleKey rid"
    , "    , \"blob \" ++ toHex (encode r)"
    , "    ]"
    , "    ++ [\"dynamic\" | isDynamic (R.ruleCommands r)]"
    , "    ++ map depLine (R.staticDependencies r)"
    , "    ++ [\"result \" ++ loc l | l <- NE.toList (R.results r)]"
    , ""
    , "isDynamic :: R.RuleCommands 'R.User deps ruleCmd -> Bool"
    , "isDynamic = \\case"
    , "    R.DynamicRuleCommands{} -> True"
    , "    R.StaticRuleCommand{} -> False"
    , ""
    , "depLine :: R.Dependency -> String"
    , "depLine (R.RuleDependency (R.RuleOutput rid i)) = \"dep-rule \" ++ ruleKey rid ++ \" \" ++ show i"
    , "depLine (R.FileDependency l) = \"dep-file \" ++ loc l"
    , ""
    , "ruleKey :: R.RuleId -> String"
    , "ruleKey = toHex . encode"
    , ""
    , "loc :: R.Location -> FilePath"
    , "loc = getSymbolicPath . R.location"
    , ""
    , "toHex :: LBC.ByteString -> String"
    , "toHex = concatMap (\\c -> [intToDigit (ord c `div` 16), intToDigit (ord c `mod` 16)]) . LBC.unpack"
    , ""
    , "fromHex :: String -> LBC.ByteString"
    , "fromHex = LBC.pack . go . filter isHexDigit"
    , "  where"
    , "    go (a : b : cs) = chr (digitToInt a * 16 + digitToInt b) : go cs"
    , "    go _ = []"
    ]
