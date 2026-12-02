{-# LANGUAGE OverloadedStrings #-}

{- | Build the TUF-signed static Hackage overlay repository in @_repo/@.

This script packages companion repositories, git subtrees under @subtrees/*@,
and patched Hackage entries under @_sources/*/*/meta.toml@ using only GHC
boot libraries and standard POSIX tools (@git@, @cabal@, @curl@, @patch@,
GNU @tar@, @gzip@, @sha256sum@, and @hackage-repo-tool@).
-}
module Main (main) where

import Control.Exception (bracket)
import Control.Monad (filterM, forM, forM_, unless, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (isAlphaNum, isDigit, isSpace, toLower)
import Data.List (isPrefixOf, isSuffixOf, sort, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (POSIXTime, utcTimeToPOSIXSeconds)
import Data.Time.Format (defaultTimeLocale, formatTime, parseTimeM)
import System.Directory (
    canonicalizePath,
    copyFile,
    createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    findExecutable,
    listDirectory,
    pathIsSymbolicLink,
    removeDirectoryRecursive,
 )
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode (..), die)
import System.FilePath (
    dropTrailingPathSeparator,
    normalise,
    takeBaseName,
    takeDirectory,
    takeExtension,
    takeFileName,
    (</>),
 )
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (setFileTimes)
import System.Posix.Types (EpochTime)
import System.Process (
    CreateProcess (..),
    proc,
    readCreateProcessWithExitCode,
 )

-- | Controls whether Haddock documentation is generated and copied into @_repo/@.
data HaddockMode
    = HaddockAuto
    | HaddockOn
    | HaddockOff
    deriving (Eq, Show)

-- | Command-line options for building the overlay repository.
data Options = Options
    { optRepoDir :: Maybe FilePath
    , optKeysDir :: Maybe FilePath
    , optIncludeOptional :: Bool
    , optAllowDirty :: Bool
    , optWriteMetadata :: Bool
    , optValidateOnly :: Bool
    , optHaddock :: HaddockMode
    , optWithGhc :: Maybe FilePath
    }
    deriving (Eq, Show)

-- | Companion repository entry from @manifest.toml@.
data CompanionSpec = CompanionSpec
    { compName :: String
    , compLocalPath :: FilePath
    , compGithubRepo :: Maybe String
    , compSubdirs :: [FilePath]
    , compOptional :: Bool
    }
    deriving (Eq, Show)

-- | Third-party subtree entry from @manifest.toml@ or @subtrees/*@.
data SubtreeSpec = SubtreeSpec
    { subName :: String
    , subPath :: FilePath
    , subSubdirs :: [FilePath]
    }
    deriving (Eq, Show)

-- | Packaged source distribution ready for repository assembly.
data BuiltPackage = BuiltPackage
    { pkgName :: String
    , pkgVersion :: String
    , pkgTarball :: FilePath
    , pkgCabalBytes :: ByteString
    , pkgTimestamp :: UTCTime
    }
    deriving (Eq, Show)

-- | Minimal TOML value representation for @manifest.toml@ and @meta.toml@.
data TomlVal
    = TStr String
    | TBool Bool
    | TList [String]
    deriving (Eq, Show)

-- | Parsed TOML document with top-level keys, named tables, and array-of-tables.
data TomlDoc = TomlDoc
    { tomlTop :: Map String TomlVal
    , tomlTables :: Map String (Map String TomlVal)
    , tomlArrays :: Map String [Map String TomlVal]
    }
    deriving (Eq, Show)

-- | Default CLI options.
defaultOptions :: Options
defaultOptions = Options Nothing Nothing False False True False HaddockAuto Nothing

-- | Parse command-line arguments into 'Options'.
parseArgs :: [String] -> IO Options
parseArgs = go defaultOptions
  where
    go opts [] = pure opts
    go opts ("--repo-dir" : p : rest) = go opts{optRepoDir = Just p} rest
    go opts ("--keys-dir" : p : rest) = go opts{optKeysDir = Just p} rest
    go opts ("--include-optional" : rest) = go opts{optIncludeOptional = True} rest
    go opts ("--allow-dirty" : rest) = go opts{optAllowDirty = True} rest
    go opts ("--no-write-metadata" : rest) = go opts{optWriteMetadata = False} rest
    go opts ("--validate-only" : rest) = go opts{optValidateOnly = True} rest
    go opts ("--haddock" : rest) = go opts{optHaddock = HaddockOn} rest
    go opts ("--no-haddock" : rest) = go opts{optHaddock = HaddockOff} rest
    go opts ("--with-ghc" : p : rest) = go opts{optWithGhc = Just p} rest
    go opts (arg : rest)
        | "--with-ghc=" `isPrefixOf` arg =
            go opts{optWithGhc = Just (drop (length ("--with-ghc=" :: String)) arg)} rest
    go _ ("-h" : _) = usage >> pure defaultOptions
    go _ ("--help" : _) = usage >> pure defaultOptions
    go _ (unknown : _) = die ("Unknown argument: " ++ unknown)

    usage :: IO ()
    usage = do
        hPutStrLn stderr "Usage: runghc scripts/PublishAll.hs [--repo-dir DIR] [--keys-dir DIR] [--haddock | --no-haddock] [--with-ghc PATH] [--include-optional] [--allow-dirty] [--no-write-metadata] [--validate-only]"
        die ""

-- | Default deterministic release timestamp when git metadata is absent.
defaultEpoch :: UTCTime
defaultEpoch =
    case parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" "2026-11-27T00:00:00Z" of
        Just t -> t
        Nothing -> error "Invalid defaultEpoch literal"

-- | Format a 'UTCTime' in RFC 3339 UTC syntax for @meta.toml@.
formatUtcToml :: UTCTime -> String
formatUtcToml = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"

-- | Parse an ISO 8601 / RFC 3339 timestamp string into 'UTCTime'.
parseIsoUtc :: String -> Maybe UTCTime
parseIsoUtc raw =
    let trimmed = trim raw
     in parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" trimmed
            `orElseMay` parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Ez" trimmed
            `orElseMay` parseTimeM True defaultTimeLocale "%Y-%m-%d %H:%M:%S %z" trimmed
  where
    orElseMay (Just x) _ = Just x
    orElseMay Nothing y = y

-- | Trim leading and trailing whitespace.
trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- | Strip comments outside double-quoted strings.
stripTomlComment :: String -> String
stripTomlComment = go False
  where
    go _ [] = []
    go inQuotes ('\\' : c : cs) | inQuotes = '\\' : c : go inQuotes cs
    go inQuotes ('"' : cs) = '"' : go (not inQuotes) cs
    go False ('#' : _) = []
    go inQuotes (c : cs) = c : go inQuotes cs

-- | Parse a restricted TOML file (@manifest.toml@ or @meta.toml@).
parseTomlFile :: FilePath -> IO TomlDoc
parseTomlFile path = do
    contents <- readFile path
    either (\err -> die (path ++ ": " ++ err)) pure (parseToml contents)

-- | Pure parser for flat TOML tables and @[[array]]@ sections.
parseToml :: String -> Either String TomlDoc
parseToml input = finalize <$> foldl' step (Right (CtxTop, emptyDoc)) (zip [1 :: Int ..] (lines input))
  where
    emptyDoc = TomlDoc Map.empty Map.empty Map.empty

    finalize (_, doc) =
        doc{tomlArrays = Map.map reverse (tomlArrays doc)}

    step acc (lineNo, rawLine) = do
        (ctx, doc) <- acc
        let line = trim (stripTomlComment rawLine)
        if null line
            then Right (ctx, doc)
            else
                if "[[" `isPrefixOf` line && "]]" `isSuffixOf` line
                    then do
                        let sec = trim (drop 2 (take (length line - 2) line))
                        let arr = Map.findWithDefault [] sec (tomlArrays doc)
                        Right (CtxArray sec, doc{tomlArrays = Map.insert sec (Map.empty : arr) (tomlArrays doc)})
                    else
                        if "[" `isPrefixOf` line && "]" `isSuffixOf` line
                            then do
                                let sec = trim (drop 1 (take (length line - 1) line))
                                let tbls = Map.insertWith (\_ old -> old) sec Map.empty (tomlTables doc)
                                Right (CtxTable sec, doc{tomlTables = tbls})
                            else case break (== '=') line of
                                (kRaw, '=' : vRaw) -> do
                                    let k = trim kRaw
                                    val <- parseTomlVal lineNo (trim vRaw)
                                    Right (ctx, insertVal ctx k val doc)
                                _ -> Left ("line " ++ show lineNo ++ ": expected key = value, got: " ++ line)

    insertVal CtxTop k v doc = doc{tomlTop = Map.insert k v (tomlTop doc)}
    insertVal (CtxTable sec) k v doc =
        let m = Map.findWithDefault Map.empty sec (tomlTables doc)
         in doc{tomlTables = Map.insert sec (Map.insert k v m) (tomlTables doc)}
    insertVal (CtxArray sec) k v doc =
        case Map.findWithDefault [] sec (tomlArrays doc) of
            (cur : rest) -> doc{tomlArrays = Map.insert sec (Map.insert k v cur : rest) (tomlArrays doc)}
            [] -> doc{tomlArrays = Map.insert sec [Map.singleton k v] (tomlArrays doc)}

data TomlCtx
    = CtxTop
    | CtxTable String
    | CtxArray String

parseTomlVal :: Int -> String -> Either String TomlVal
parseTomlVal lineNo s
    | s == "true" = Right (TBool True)
    | s == "false" = Right (TBool False)
    | Just str <- parseQuoted s = Right (TStr str)
    | "[" `isPrefixOf` s && "]" `isSuffixOf` s = do
        let inner = trim (drop 1 (take (length s - 1) s))
        if null inner
            then Right (TList [])
            else TList <$> mapM (parseListElem lineNo . trim) (splitComma inner)
    | otherwise = Right (TStr s)
  where
    parseListElem ln item =
        case parseQuoted item of
            Just str -> Right str
            Nothing -> Left ("line " ++ show ln ++ ": expected quoted string in list, got: " ++ item)

    parseQuoted ('"' : rest)
        | '"' : revBody <- reverse rest = Just (reverse revBody)
    parseQuoted _ = Nothing

    splitComma = go False ""
      where
        go _ cur [] = [reverse cur]
        go inQ cur ('"' : cs) = go (not inQ) ('"' : cur) cs
        go False cur (',' : cs) = reverse cur : go False "" cs
        go inQ cur (c : cs) = go inQ (c : cur) cs

getStr :: String -> Map String TomlVal -> Maybe String
getStr k m = case Map.lookup k m of
    Just (TStr s) -> Just s
    _ -> Nothing

getBool :: String -> Bool -> Map String TomlVal -> Bool
getBool k defVal m = case Map.lookup k m of
    Just (TBool b) -> b
    _ -> defVal

getList :: String -> [String] -> Map String TomlVal -> [String]
getList k defVal m = case Map.lookup k m of
    Just (TList xs) -> xs
    _ -> defVal

-- | Parse @manifest.toml@ into companion and subtree specifications.
parseManifest :: FilePath -> IO ([CompanionSpec], [SubtreeSpec])
parseManifest path = do
    doc <- parseTomlFile path
    let compMaps = Map.findWithDefault [] "companions" (tomlArrays doc)
        subMaps = Map.findWithDefault [] "subtrees" (tomlArrays doc)
    companions <- forM compMaps $ \m ->
        case (getStr "name" m, getStr "local_path" m) of
            (Just nm, Just lp) ->
                pure
                    CompanionSpec
                        { compName = nm
                        , compLocalPath = lp
                        , compGithubRepo = getStr "github_repo" m
                        , compSubdirs = getList "subdirs" ["."] m
                        , compOptional = getBool "optional" False m
                        }
            _ -> die ("Invalid [[companions]] entry in " ++ path)
    subtrees <- forM subMaps $ \m ->
        case (getStr "name" m, getStr "path" m) of
            (Just nm, Just sp) ->
                pure
                    SubtreeSpec
                        { subName = nm
                        , subPath = sp
                        , subSubdirs = getList "subdirs" ["."] m
                        }
            _ -> die ("Invalid [[subtrees]] entry in " ++ path)
    pure (companions, subtrees)

-- | Run an external command and return stdout, failing on non-zero exit code.
runCmd :: Maybe FilePath -> String -> [String] -> IO String
runCmd mCwd cmd args = do
    (ec, out, err) <- readCreateProcessWithExitCode ((proc cmd args){cwd = mCwd}) ""
    case ec of
        ExitSuccess -> pure out
        ExitFailure code ->
            die
                ( "Command failed ("
                    ++ show code
                    ++ "): "
                    ++ unwords (cmd : args)
                    ++ "\n"
                    ++ err
                )

-- | Run an external command without throwing on failure.
runCmdMaybe :: Maybe FilePath -> String -> [String] -> IO (ExitCode, String, String)
runCmdMaybe mCwd cmd args =
    readCreateProcessWithExitCode ((proc cmd args){cwd = mCwd}) ""

-- | Create a temporary directory, run an action, and remove the directory.
withTempDir :: String -> (FilePath -> IO a) -> IO a
withTempDir prefix action =
    bracket
        (trim <$> runCmd Nothing "mktemp" ["-d", "-t", prefix ++ ".XXXXXX"])
        removeDirectoryRecursive
        action

-- | Extract package @name@ and @version@ fields from a @.cabal@ file.
parseCabalIdentity :: String -> FilePath -> IO (String, String)
parseCabalIdentity cabalText srcDesc =
    case (findField "name", findField "version") of
        (Just nm, Just ver)
            | all (\c -> isAlphaNum c || c == '-') nm && isValidVer ver ->
                pure (nm, ver)
        _ -> die ("Cannot parse name/version from " ++ srcDesc)
  where
    ls = lines cabalText
    findField key =
        case mapMaybe (matchField key) ls of
            (v : _) -> Just v
            [] -> Nothing
    matchField key rawLine =
        let stripped = dropWhile isSpace rawLine
            (lhs, rhs) = break (== ':') stripped
         in if not ("--" `isPrefixOf` stripped)
                && map toLower (trim lhs) == key
                && not (null rhs)
                then Just (takeWhile (not . isSpace) (trim (drop 1 rhs)))
                else Nothing
    isValidVer v = not (null v) && all (\c -> isDigit c || c == '.') v

-- | Find the unique @.cabal@ file in a package directory.
findSingleCabal :: FilePath -> IO FilePath
findSingleCabal pkgDir = do
    entries <- sort <$> listDirectory pkgDir
    let cabals = [pkgDir </> e | e <- entries, takeExtension e == ".cabal"]
    files <- filterM doesFileExist cabals
    case files of
        [single] -> pure single
        _ -> die ("Expected 1 .cabal file in " ++ pkgDir ++ ", found " ++ show (length files))

-- | Read the latest git commit SHA and committer timestamp for a path.
parseGitCommitInfo :: FilePath -> Maybe FilePath -> IO (Maybe (String, UTCTime))
parseGitCommitInfo repoDir mRelPath = do
    let baseArgs = ["log", "-1", "--format=%H %ct"]
        args = case mRelPath of
            Nothing -> baseArgs
            Just rel -> baseArgs ++ ["--", rel]
    (ec, out, _) <- runCmdMaybe (Just repoDir) "git" args
    case (ec, words (trim out)) of
        (ExitSuccess, [rev, epochStr])
            | all isDigit epochStr -> do
                let isoOut = trim <$> runCmd (Just repoDir) "git" (["log", "-1", "--format=%cI"] ++ maybe [] (\r -> ["--", r]) mRelPath)
                iso <- isoOut
                pure ((,) rev <$> parseIsoUtc iso)
        _ -> pure Nothing

-- | Convert a 'UTCTime' to integer POSIX seconds.
utcEpochSeconds :: UTCTime -> Integer
utcEpochSeconds t = floor (utcTimeToPOSIXSeconds t :: POSIXTime)

-- | Set a file's access and modification times to a 'UTCTime'.
setDeterministicMtime :: FilePath -> UTCTime -> IO ()
setDeterministicMtime path ts = do
    let ep = fromInteger (utcEpochSeconds ts) :: EpochTime
    setFileTimes path ep ep

-- | Pack @parentDir/topEntry@ into a deterministic @.tar.gz@ archive.
packDeterministicTarGz :: FilePath -> FilePath -> FilePath -> UTCTime -> IO ()
packDeterministicTarGz parentDir topEntry dstTarGz ts = do
    createDirectoryIfMissing True (takeDirectory dstTarGz)
    let epoch = show (utcEpochSeconds ts)
        cmd =
            "tar --format=pax --sort=name"
                ++ " --mtime='@"
                ++ epoch
                ++ "'"
                ++ " --owner=0 --group=0 --numeric-owner"
                ++ " --pax-option=exthdr.name=%d/PaxHeaders/%f,delete=atime,delete=ctime"
                ++ " -C "
                ++ shellQuote parentDir
                ++ " -cf - "
                ++ shellQuote topEntry
                ++ " | gzip -nc > "
                ++ shellQuote dstTarGz
    _ <- runCmd Nothing "sh" ["-c", cmd]
    pure ()

-- | Escape a single-quoted POSIX shell argument.
shellQuote :: String -> String
shellQuote s = "'" ++ concatMap escapeChar s ++ "'"
  where
    escapeChar '\'' = "'\\''"
    escapeChar c = [c]

-- | Normalize a @cabal sdist@ tarball and return the embedded @.cabal@ bytes.
normalizeTarball :: FilePath -> FilePath -> UTCTime -> IO ByteString
normalizeTarball srcTarGz dstTarGz ts =
    withTempDir "norm-sdist" $ \tmpDir -> do
        _ <- runCmd Nothing "tar" ["-xzf", srcTarGz, "-C", tmpDir]
        entries <- filter (not . ("." `isPrefixOf`)) . sort <$> listDirectory tmpDir
        topDir <- case entries of
            [single] -> pure single
            _ -> die ("Expected single top-level directory in " ++ srcTarGz)
        cabalPath <- findSingleCabal (tmpDir </> topDir)
        cabalBytes <- BS.readFile cabalPath
        packDeterministicTarGz tmpDir topDir dstTarGz ts
        pure cabalBytes

-- | Pack an unpacked and patched package directory as @<name>-<ver>.tar.gz@.
packDirectoryAsSdist :: FilePath -> String -> String -> FilePath -> UTCTime -> IO ByteString
packDirectoryAsSdist pkgRoot pkgNm pkgVer dstTarGz ts =
    withTempDir "pack-sdist" $ \tmpDir -> do
        let prefix = pkgNm ++ "-" ++ pkgVer
            stageRoot = tmpDir </> prefix
        copyCleanWorktree pkgRoot stageRoot
        cabalPath <- findSingleCabal stageRoot
        cabalBytes <- BS.readFile cabalPath
        packDeterministicTarGz tmpDir prefix dstTarGz ts
        pure cabalBytes

-- | Run @cabal sdist --ignore-project@ in an isolated directory and normalize output.
runCabalSdistIsolated :: FilePath -> FilePath -> UTCTime -> IO BuiltPackage
runCabalSdistIsolated workPkgDir distOutDir ts = do
    cabalFile <- findSingleCabal workPkgDir
    cabalText <- readFile cabalFile
    (pkgNm, pkgVer) <- parseCabalIdentity cabalText cabalFile
    withTempDir ("sdist-" ++ pkgNm) $ \tmpOut -> do
        _ <-
            runCmd
                (Just workPkgDir)
                "cabal"
                [ "sdist"
                , "--ignore-project"
                , "--builddir=" ++ (tmpOut </> "dist-sdist")
                , "--output-directory=" ++ (tmpOut </> "out")
                ]
        let rawTarball = tmpOut </> "out" </> (pkgNm ++ "-" ++ pkgVer ++ ".tar.gz")
        exists <- doesFileExist rawTarball
        unless exists $ die ("Expected cabal sdist output at " ++ rawTarball)
        let finalTarball = distOutDir </> (pkgNm ++ "-" ++ pkgVer ++ ".tar.gz")
        cabalBytes <- normalizeTarball rawTarball finalTarball ts
        pure
            BuiltPackage
                { pkgName = pkgNm
                , pkgVersion = pkgVer
                , pkgTarball = finalTarball
                , pkgCabalBytes = cabalBytes
                , pkgTimestamp = ts
                }

-- | Copy a source tree while omitting VCS metadata and build artifacts.
copyCleanWorktree :: FilePath -> FilePath -> IO ()
copyCleanWorktree srcDir dstDir = do
    createDirectoryIfMissing True dstDir
    entries <- sort <$> listDirectory srcDir
    forM_ entries $ \entry ->
        unless (shouldIgnore entry) $ do
            let srcPath = srcDir </> entry
                dstPath = dstDir </> entry
            isSym <- pathIsSymbolicLink srcPath
            if isSym
                then do
                    isFile <- doesFileExist srcPath
                    when isFile $ copyFile srcPath dstPath
                else do
                    isDir <- doesDirectoryExist srcPath
                    if isDir
                        then copyCleanWorktree srcPath dstPath
                        else do
                            isFile <- doesFileExist srcPath
                            when isFile $ copyFile srcPath dstPath
  where
    shouldIgnore name =
        name `elem` [".git", "dist-newstyle", "_build", "__pycache__", ".venv"]
            || ".ghc.environment." `isPrefixOf` name

-- | Extract @HEAD@ of a git repository into a destination directory.
extractGitHead :: FilePath -> FilePath -> IO ()
extractGitHead repoDir dstDir = do
    createDirectoryIfMissing True dstDir
    let cmd =
            "git -C "
                ++ shellQuote repoDir
                ++ " archive --format=tar HEAD | tar -xf - -C "
                ++ shellQuote dstDir
    _ <- runCmd Nothing "sh" ["-c", cmd]
    pure ()

-- | Write companion package metadata to @_sources/<pkg>/<ver>/meta.toml@.
writeCompanionMeta ::
    FilePath ->
    String ->
    String ->
    UTCTime ->
    Maybe String ->
    Maybe String ->
    FilePath ->
    IO ()
writeCompanionMeta sourcesDir pkgNm pkgVer ts mGhRepo mRev subdir = do
    let metaDir = sourcesDir </> pkgNm </> pkgVer
    createDirectoryIfMissing True metaDir
    let baseLines =
            ["timestamp = " ++ formatUtcToml ts]
                ++ ['s' : "ubdir = \"" ++ subdir ++ "\"" | subdir /= "."]
        ghLines = case (mGhRepo, mRev) of
            (Just repo, Just rev) ->
                ["", "[github]", "repo = \"" ++ repo ++ "\"", "rev = \"" ++ rev ++ "\""]
            _ -> []
    writeFile (metaDir </> "meta.toml") (unlines (baseLines ++ ghLines))

-- | Write subtree package metadata to @_sources/<pkg>/<ver>/meta.toml@.
writeSubtreeMeta :: FilePath -> String -> String -> UTCTime -> FilePath -> IO ()
writeSubtreeMeta sourcesDir pkgNm pkgVer ts subtreeRel = do
    let metaDir = sourcesDir </> pkgNm </> pkgVer
    createDirectoryIfMissing True metaDir
    writeFile
        (metaDir </> "meta.toml")
        ( unlines
            [ "# Built from monorepo subtree: " ++ subtreeRel
            , "timestamp = " ++ formatUtcToml ts
            , "subtree = \"" ++ subtreeRel ++ "\""
            ]
        )

-- | Built companion repository record used for optional Haddock generation.
data BuiltCompanion = BuiltCompanion
    { bcSpec :: CompanionSpec
    , bcRepoPath :: FilePath
    , bcUseGitArchive :: Bool
    , bcPackages :: [BuiltPackage]
    }
    deriving (Eq, Show)

-- | Package companion repositories declared in @manifest.toml@.
buildCompanions ::
    FilePath ->
    [CompanionSpec] ->
    FilePath ->
    FilePath ->
    Bool ->
    Bool ->
    Bool ->
    IO (Map (String, String) BuiltPackage, [BuiltCompanion])
buildCompanions repoRoot specs distDir sourcesDir includeOpt allowDirty writeMeta = do
    mCodeDir <- lookupEnv "DEPENDENT_CODE_DIR"
    builtGroups <- forM specs $ \spec ->
        if compOptional spec && not includeOpt
            then pure []
            else do
                let candidatePath = case mCodeDir of
                        Just codeDir -> codeDir </> takeFileName (compLocalPath spec)
                        Nothing -> repoRoot </> compLocalPath spec
                exists <- doesDirectoryExist candidatePath
                if not exists
                    then do
                        if compOptional spec
                            then putStrLn ("[skip] optional companion " ++ compName spec ++ " not present")
                            else putStrLn ("[info] companion " ++ compName spec ++ " not on disk; deferring to _sources/")
                        pure []
                    else do
                        srcRepo <- canonicalizePath candidatePath
                        mCommit <- parseGitCommitInfo srcRepo Nothing
                        case mCommit of
                            Nothing
                                | not allowDirty ->
                                    if compOptional spec
                                        then do
                                            putStrLn ("[skip] optional companion " ++ compName spec ++ " has no commits yet")
                                            pure []
                                        else die ("Companion " ++ compName spec ++ " has no commits (pass --allow-dirty)")
                            _ -> do
                                let repoRev = fst <$> mCommit
                                    repoTs = maybe defaultEpoch snd mCommit
                                    useArchive = mCommit /= Nothing && not allowDirty
                                withTempDir ("comp-" ++ compName spec) $ \tmpDir -> do
                                    let workRoot = tmpDir </> "src"
                                    if useArchive
                                        then extractGitHead srcRepo workRoot
                                        else copyCleanWorktree srcRepo workRoot
                                    pkgs <- fmap concat . forM (compSubdirs spec) $ \subdir -> do
                                        let pkgDir = if subdir == "." then workRoot else workRoot </> subdir
                                        subExists <- doesDirectoryExist pkgDir
                                        if not subExists
                                            then
                                                if compOptional spec
                                                    then pure []
                                                    else die ("Missing subdir " ++ subdir ++ " in " ++ srcRepo)
                                            else do
                                                mSubCommit <-
                                                    if subdir == "."
                                                        then pure mCommit
                                                        else parseGitCommitInfo srcRepo (Just subdir)
                                                let mRev = maybe repoRev (Just . fst) mSubCommit
                                                    ts = maybe repoTs snd mSubCommit
                                                pkg <- runCabalSdistIsolated pkgDir distDir ts
                                                putStrLn ("[companion] packaged " ++ pkgName pkg ++ "-" ++ pkgVersion pkg)
                                                when writeMeta $
                                                    writeCompanionMeta sourcesDir (pkgName pkg) (pkgVersion pkg) ts (compGithubRepo spec) mRev subdir
                                                pure [pkg]
                                    pure [BuiltCompanion spec srcRepo useArchive pkgs | not (null pkgs)]
    let groups = concat builtGroups
        pkgMap =
            Map.fromList
                [ ((pkgName pkg, pkgVersion pkg), pkg)
                | grp <- groups
                , pkg <- bcPackages grp
                ]
    pure (pkgMap, groups)

-- | Compute the hex SHA-256 digest of a file on disk.
sha256File :: FilePath -> IO String
sha256File path = do
    out <- runCmd Nothing "sha256sum" [path]
    case words out of
        (digest : _) -> pure digest
        [] -> die ("Failed to compute sha256sum for " ++ path)

-- | Resolve the GHC executable, matching Haddock executable, and GHC ABI hash.
resolveGhcAndHaddock :: FilePath -> Maybe FilePath -> IO (FilePath, FilePath, String)
resolveGhcAndHaddock repoRoot mCliGhc = do
    mEnvGhc <- lookupEnv "DEPENDENT_GHC"
    let siblingGhc =
            normalise
                ( repoRoot
                    </> ".."
                    </> "ghc"
                    </> "_build"
                    </> "current"
                    </> "source"
                    </> "_build"
                    </> "stage1"
                    </> "bin"
                    </> "ghc"
                )
    hasSibling <- doesFileExist siblingGhc
    ghcRaw <- case mCliGhc of
        Just p | not (null (trim p)) -> pure (trim p)
        _ -> case mEnvGhc of
            Just envP | not (null (trim envP)) -> pure (trim envP)
            _
                | hasSibling -> pure siblingGhc
                | otherwise -> do
                    mFound <- findExecutable "ghc"
                    maybe (die "Cannot find ghc (pass --with-ghc PATH or set DEPENDENT_GHC)") pure mFound
    hasGhcFile <- doesFileExist ghcRaw
    ghcBin <-
        if hasGhcFile
            then canonicalizePath ghcRaw
            else do
                mExe <- findExecutable ghcRaw
                maybe (die ("GHC executable not found: " ++ ghcRaw)) canonicalizePath mExe

    libdirOut <- trim <$> runCmd Nothing ghcBin ["--print-libdir"]
    let stageRoot = takeDirectory (dropTrailingPathSeparator (normalise libdirOut))
        haddockCandidates =
            [ takeDirectory ghcRaw </> "haddock"
            , takeDirectory ghcBin </> "haddock"
            , stageRoot </> "bin" </> "haddock"
            ]
    existingHaddocks <- filterM doesFileExist haddockCandidates
    haddockBin <- case existingHaddocks of
        (h : _) -> canonicalizePath h
        [] -> do
            mH <- findExecutable "haddock"
            maybe (die ("Cannot find haddock matching " ++ ghcBin)) canonicalizePath mH

    (ecAbi, abiOut, _) <- runCmdMaybe Nothing ghcBin ["--abi-hash", "-package", "base", "-package", "ghc"]
    abiHash <-
        if ecAbi == ExitSuccess && not (null (trim abiOut))
            then pure (trim abiOut)
            else sha256File ghcBin
    pure (ghcBin, haddockBin, abiHash)

-- | Locate Cabal's generated HTML directory for @<pkgName>-<pkgVersion>@ under @buildDir@.
findBuiltHaddockDir :: FilePath -> String -> String -> IO (Maybe FilePath)
findBuiltHaddockDir buildDir pkgNm pkgVer = do
    let root = buildDir </> "build"
    hasRoot <- doesDirectoryExist root
    if not hasRoot
        then pure Nothing
        else do
            archDirs <- sort <$> listDirectory root
            found <- fmap concat . forM archDirs $ \arch -> do
                let archPath = root </> arch
                isArchDir <- doesDirectoryExist archPath
                if not isArchDir
                    then pure []
                    else do
                        ghcDirs <- sort <$> listDirectory archPath
                        fmap concat . forM ghcDirs $ \ghcDir -> do
                            let cand = archPath </> ghcDir </> (pkgNm ++ "-" ++ pkgVer) </> "doc" </> "html" </> pkgNm
                            hasIdx <- doesFileExist (cand </> "index.html")
                            pure [cand | hasIdx]
            pure $ case found of
                (firstHit : _) -> Just firstHit
                [] -> Nothing

-- | Generate standalone cross-linked Haddock trees into @_dist/docs/<pkg>-<ver>/@.
buildCompanionHaddocks ::
    FilePath ->
    [BuiltCompanion] ->
    FilePath ->
    FilePath ->
    FilePath ->
    Maybe FilePath ->
    IO ()
buildCompanionHaddocks repoRoot builtComps localPkgRepoDir cacheDir distDocsDir mWithGhc =
    unless (null builtComps) $ do
        (ghcBin, haddockBin, abiHash) <- resolveGhcAndHaddock repoRoot mWithGhc
        mJobsEnv <- lookupEnv "DEPENDENT_HADDOCK_JOBS"
        let jobsFlag =
                case mJobsEnv of
                    Just j | not (null (trim j)) && all isDigit (trim j) -> "-j" ++ trim j
                    _ -> "-j8"
        putStrLn ("[haddock] compiler=" ++ ghcBin ++ " abi=" ++ take 16 abiHash)
        createDirectoryIfMissing True distDocsDir
        forM_ builtComps $ \bc -> do
            let spec = bcSpec bc
                pkgs = bcPackages bc
            pkgStamps <- forM pkgs $ \pkg -> do
                tarSha <- sha256File (pkgTarball pkg)
                pure (pkg, tarSha ++ ":" ++ abiHash)
            upToDateFlags <- forM pkgStamps $ \(pkg, expectedStamp) -> do
                let pkgId = pkgName pkg ++ "-" ++ pkgVersion pkg
                    docsDir = distDocsDir </> pkgId
                    idxFile = docsDir </> "index.html"
                    stampFile = docsDir </> ".stamp"
                hasIdx <- doesFileExist idxFile
                hasStamp <- doesFileExist stampFile
                if hasIdx && hasStamp
                    then (== expectedStamp) . trim <$> readFile stampFile
                    else pure False
            if and upToDateFlags
                then
                    putStrLn
                        ( "[haddock] up-to-date "
                            ++ compName spec
                            ++ " ("
                            ++ show (length pkgs)
                            ++ " package(s))"
                        )
                else do
                    let workBase = cacheDir </> "haddock-work" </> compName spec
                        workSrc = workBase </> "src"
                        workDist = workBase </> "dist"
                    hasOldSrc <- doesDirectoryExist workSrc
                    when hasOldSrc $ removeDirectoryRecursive workSrc
                    createDirectoryIfMissing True workBase
                    if bcUseGitArchive bc
                        then extractGitHead (bcRepoPath bc) workSrc
                        else copyCleanWorktree (bcRepoPath bc) workSrc
                    hasCabalProj <- doesFileExist (workSrc </> "cabal.project")
                    unless hasCabalProj $
                        writeFile
                            (workSrc </> "cabal.project")
                            ( unlines $
                                ["packages:"]
                                    ++ map ("  " ++) (compSubdirs spec)
                                    ++ [ ""
                                       , "repository head.hackage.ghc.haskell.org"
                                       , "  url: https://ghc.gitlab.haskell.org/head.hackage/"
                                       , "  secure: True"
                                       , "  key-threshold: 3"
                                       , "  root-keys:"
                                       , "    f76d08be13e9a61a377a85e2fb63f4c5435d40f8feb3e12eb05905edb8cdea89"
                                       , "    26021a13b401500c8eb2761ca95c61f2d625bfef951b939a8124ed12ecf07329"
                                       , "    7541f32a4ccca4f97aea3b22f5e593ba2c0267546016b992dfadcd2fe944e55d"
                                       , ""
                                       , "repository dependent.head.hackage"
                                       , "  url: file+noindex://" ++ localPkgRepoDir
                                       , ""
                                       , "active-repositories:"
                                       , "  hackage.haskell.org,"
                                       , "  head.hackage.ghc.haskell.org:merge,"
                                       , "  dependent.head.hackage:override"
                                       ]
                            )
                    writeFile
                        (workSrc </> "cabal.project.local")
                        ( unlines
                            [ "repository dependent.head.hackage"
                            , "  url: file+noindex://" ++ localPkgRepoDir
                            ]
                        )
                    let targets = ["lib:" ++ pkgName p | (p, _) <- pkgStamps]
                        haddockArgs =
                            ["haddock"]
                                ++ targets
                                ++ [ "-w"
                                   , ghcBin
                                   , "--with-haddock=" ++ haddockBin
                                   , "--builddir=" ++ workDist
                                   , jobsFlag
                                   , "--haddock-hyperlink-source"
                                   , "--haddock-quickjump"
                                   , "--haddock-html-location=https://dh-hackage.tharkun.se/package/$pkg-$version/docs"
                                   ]
                    putStrLn
                        ( "[haddock] building "
                            ++ compName spec
                            ++ " ("
                            ++ unwords (map (pkgName . fst) pkgStamps)
                            ++ ")..."
                        )
                    (ec, out, err) <- runCmdMaybe (Just workSrc) "cabal" haddockArgs
                    case ec of
                        ExitFailure code -> do
                            let combined = lines (out ++ "\n" ++ err)
                                tailLines = drop (max 0 (length combined - 25)) combined
                            hPutStrLn
                                stderr
                                ( "[warn] haddock failed for companion "
                                    ++ compName spec
                                    ++ " (exit "
                                    ++ show code
                                    ++ "); skipping docs:\n"
                                    ++ unlines (map ("  " ++) tailLines)
                                )
                        ExitSuccess ->
                            forM_ pkgStamps $ \(pkg, expectedStamp) -> do
                                let pkgId = pkgName pkg ++ "-" ++ pkgVersion pkg
                                mHtmlDir <- findBuiltHaddockDir workDist (pkgName pkg) (pkgVersion pkg)
                                case mHtmlDir of
                                    Nothing ->
                                        hPutStrLn stderr ("[warn] haddock HTML output missing for " ++ pkgId)
                                    Just htmlDir -> do
                                        let dstDocs = distDocsDir </> pkgId
                                        hasDst <- doesDirectoryExist dstDocs
                                        when hasDst $ removeDirectoryRecursive dstDocs
                                        copyCleanWorktree htmlDir dstDocs
                                        writeFile (dstDocs </> ".stamp") (expectedStamp ++ "\n")
                                        putStrLn ("[haddock] staged " ++ pkgId ++ "/docs/")

-- | Order explicit subtree entries declared in @manifest.toml@.
discoverSubtrees :: [SubtreeSpec] -> [SubtreeSpec]
discoverSubtrees = sortOn subPath

-- | Validate @manifest.toml@, active companions/subtrees, and @_sources/*/*/meta.toml@ without building tarballs.
validateRepository :: FilePath -> FilePath -> [CompanionSpec] -> [SubtreeSpec] -> IO ()
validateRepository repoRoot sourcesDir companions subtrees = do
    mCodeDir <- lookupEnv "DEPENDENT_CODE_DIR"
    forM_ companions $ \spec -> do
        let candidatePath = case mCodeDir of
                Just codeDir -> codeDir </> takeFileName (compLocalPath spec)
                Nothing -> repoRoot </> compLocalPath spec
        exists <- doesDirectoryExist candidatePath
        when exists $
            forM_ (compSubdirs spec) $ \subdir -> do
                let pkgDir = if subdir == "." then candidatePath else candidatePath </> subdir
                subExists <- doesDirectoryExist pkgDir
                if not subExists
                    then unless (compOptional spec) $ die ("Missing companion subdir " ++ subdir ++ " in " ++ candidatePath)
                    else do
                        cabalFile <- findSingleCabal pkgDir
                        cabalText <- readFile cabalFile
                        _ <- parseCabalIdentity cabalText cabalFile
                        pure ()
    forM_ subtrees $ \spec -> do
        let subtreeDir = repoRoot </> subPath spec
        exists <- doesDirectoryExist subtreeDir
        when exists $
            forM_ (subSubdirs spec) $ \subdir -> do
                let pkgDir = if subdir == "." then subtreeDir else subtreeDir </> subdir
                cabalFile <- findSingleCabal pkgDir
                cabalText <- readFile cabalFile
                _ <- parseCabalIdentity cabalText cabalFile
                pure ()
    hasSources <- doesDirectoryExist sourcesDir
    metaCount <-
        if not hasSources
            then pure (0 :: Int)
            else do
                pkgNames <- sort <$> listDirectory sourcesDir
                counts <- forM pkgNames $ \pName -> do
                    let pDir = sourcesDir </> pName
                    isDir <- doesDirectoryExist pDir
                    if not isDir
                        then pure 0
                        else do
                            vers <- sort <$> listDirectory pDir
                            verCounts <- forM vers $ \ver -> do
                                let mf = pDir </> ver </> "meta.toml"
                                hasMf <- doesFileExist mf
                                if not hasMf
                                    then pure 0
                                    else do
                                        doc <- parseTomlFile mf
                                        let top = tomlTop doc
                                            mGh = Map.lookup "github" (tomlTables doc)
                                            hasSourceKey =
                                                Map.member "url" top
                                                    || Map.member "subtree" top
                                                    || mGh /= Nothing
                                        unless hasSourceKey $
                                            die ("Missing source key (url, subtree, or [github]) in " ++ mf)
                                        case mGh of
                                            Just gh ->
                                                case (getStr "repo" gh, getStr "rev" gh) of
                                                    (Just r, Just rv) | not (null r) && not (null rv) -> pure ()
                                                    _ -> die ("Incomplete [github] table (expected repo and rev) in " ++ mf)
                                            Nothing -> pure ()
                                        let patchesDir = takeDirectory mf </> "patches"
                                        hasPatches <- doesDirectoryExist patchesDir
                                        when hasPatches $ do
                                            pfs <- filter (\f -> takeExtension f == ".patch") . sort <$> listDirectory patchesDir
                                            forM_ pfs $ \pf -> do
                                                bs <- BS.readFile (patchesDir </> pf)
                                                when (BS.null bs) $
                                                    die ("Empty patch file: " ++ (patchesDir </> pf))
                                        pure 1
                            pure (sum verCounts)
                pure (sum counts)
    putStrLn
        ( "[ok] validated "
            ++ show (length companions)
            ++ " companion spec(s), "
            ++ show (length subtrees)
            ++ " subtree spec(s), and "
            ++ show metaCount
            ++ " _sources metadata file(s)"
        )

-- | Package third-party git subtrees under @subtrees/*@.
buildSubtrees ::
    FilePath ->
    [SubtreeSpec] ->
    FilePath ->
    FilePath ->
    Bool ->
    IO (Map (String, String) BuiltPackage)
buildSubtrees repoRoot specs distDir sourcesDir writeMeta = do
    pairs <- forM specs $ \spec -> do
        let subtreeDir = repoRoot </> subPath spec
        exists <- doesDirectoryExist subtreeDir
        if not exists
            then pure []
            else do
                mCommit <- parseGitCommitInfo repoRoot (Just (subPath spec))
                let ts = maybe defaultEpoch snd mCommit
                withTempDir ("subtree-" ++ subName spec) $ \tmpDir -> do
                    let workRoot = tmpDir </> "src"
                    copyCleanWorktree subtreeDir workRoot
                    forM (subSubdirs spec) $ \subdir -> do
                        let pkgDir = if subdir == "." then workRoot else workRoot </> subdir
                        pkg <- runCabalSdistIsolated pkgDir distDir ts
                        putStrLn ("[subtree] packaged " ++ pkgName pkg ++ "-" ++ pkgVersion pkg ++ " from " ++ subPath spec)
                        when writeMeta $ do
                            let relMeta = if subdir == "." then subPath spec else subPath spec ++ "/" ++ subdir
                            writeSubtreeMeta sourcesDir (pkgName pkg) (pkgVersion pkg) ts relMeta
                        pure ((pkgName pkg, pkgVersion pkg), pkg)
    pure (Map.fromList (concat pairs))

-- | Download a URL into @_cache/downloads/@ keyed by SHA-256 of the URL.
downloadCached :: String -> FilePath -> IO FilePath
downloadCached url cacheDir = do
    createDirectoryIfMissing True cacheDir
    shaOut <- runCmd Nothing "sh" ["-c", "printf '%s' " ++ shellQuote url ++ " | sha256sum"]
    digest <- case words shaOut of
        (w : _) -> pure (take 16 w)
        [] -> die ("Failed to hash URL: " ++ url)
    let cleanUrl = takeWhile (/= '?') url
        base =
            let fn = takeFileName cleanUrl
             in if null fn then "archive.tar.gz" else fn
        target = cacheDir </> (digest ++ "-" ++ base)
    cached <- doesFileExist target
    unless cached $ do
        mToken <- lookupEnv "GITHUB_TOKEN"
        let authArgs = case mToken of
                Just tok | "github.com" `isInfixOfStr` url -> ["-H", "Authorization: Bearer " ++ tok]
                _ -> []
        _ <- runCmd Nothing "curl" (["-fsSL", "--retry", "3", "-o", target] ++ authArgs ++ [url])
        pure ()
    pure target
  where
    isInfixOfStr needle hay = any (needle `isPrefixOf`) (tailsStr hay)
    tailsStr [] = [[]]
    tailsStr xs@(_ : rest) = xs : tailsStr rest

-- | Package external Hackage or GitHub sources declared under @_sources/*/*/meta.toml@.
buildExternalSources ::
    FilePath ->
    FilePath ->
    FilePath ->
    Set.Set (String, String) ->
    IO (Map (String, String) BuiltPackage)
buildExternalSources sourcesDir cacheDir distDir alreadyBuilt = do
    hasSources <- doesDirectoryExist sourcesDir
    if not hasSources
        then pure Map.empty
        else do
            pkgNames <- sort <$> listDirectory sourcesDir
            metaFiles <- fmap concat . forM pkgNames $ \pName -> do
                let pDir = sourcesDir </> pName
                isDir <- doesDirectoryExist pDir
                if not isDir
                    then pure []
                    else do
                        vers <- sort <$> listDirectory pDir
                        fmap concat . forM vers $ \ver -> do
                            let mf = pDir </> ver </> "meta.toml"
                            hasMf <- doesFileExist mf
                            pure [(pName, ver, mf) | hasMf]
            pairs <- forM metaFiles $ \(pkgNm, pkgVer, metaFile) ->
                if Set.member (pkgNm, pkgVer) alreadyBuilt
                    then pure []
                    else do
                        doc <- parseTomlFile metaFile
                        let top = tomlTop doc
                        if Map.member "subtree" top
                            then pure []
                            else do
                                let ts = fromMaybe defaultEpoch (getStr "timestamp" top >>= parseIsoUtc)
                                    subdir = fromMaybe "." (getStr "subdir" top)
                                (archivePath, isGithub, mRevisedCabal) <- resolveArchive pkgNm pkgVer metaFile doc
                                withTempDir ("ext-" ++ pkgNm) $ \tmpDir -> do
                                    let unpackDir = tmpDir </> "unpacked"
                                    createDirectoryIfMissing True unpackDir
                                    _ <- runCmd Nothing "tar" ["-xf", archivePath, "-C", unpackDir]
                                    topEntries <- filter (not . ("." `isPrefixOf`)) . sort <$> listDirectory unpackDir
                                    baseDir <- case topEntries of
                                        [single] -> do
                                            isD <- doesDirectoryExist (unpackDir </> single)
                                            pure (if isD then unpackDir </> single else unpackDir)
                                        _ -> pure unpackDir
                                    let pkgRoot = if subdir == "." then baseDir else baseDir </> subdir
                                    forM_ mRevisedCabal $ \revCabal -> do
                                        cabalTarget <- findSingleCabal pkgRoot
                                        copyFile revCabal cabalTarget
                                    let patchesDir = takeDirectory metaFile </> "patches"
                                    hasPatches <- doesDirectoryExist patchesDir
                                    when hasPatches $ do
                                        patchFiles <- filter (\f -> takeExtension f == ".patch") . sort <$> listDirectory patchesDir
                                        forM_ patchFiles $ \pf ->
                                            runCmd (Just pkgRoot) "patch" ["-p1", "-i", patchesDir </> pf]
                                    let revisionsDir = takeDirectory metaFile </> "revisions"
                                    hasRevs <- doesDirectoryExist revisionsDir
                                    when hasRevs $ do
                                        revFiles <-
                                            sortOn (\f -> read (takeBaseName f) :: Int)
                                                . filter (\f -> takeExtension f == ".cabal" && all isDigit (takeBaseName f))
                                                <$> listDirectory revisionsDir
                                        case reverse revFiles of
                                            latestRev : _ -> do
                                                cabalTarget <- findSingleCabal pkgRoot
                                                copyFile (revisionsDir </> latestRev) cabalTarget
                                            [] -> pure ()
                                    pkg <-
                                        if isGithub
                                            then runCabalSdistIsolated pkgRoot distDir ts
                                            else do
                                                let finalTarball = distDir </> (pkgNm ++ "-" ++ pkgVer ++ ".tar.gz")
                                                cabalBytes <- packDirectoryAsSdist pkgRoot pkgNm pkgVer finalTarball ts
                                                pure (BuiltPackage pkgNm pkgVer finalTarball cabalBytes ts)
                                    putStrLn ("[source] packaged " ++ pkgName pkg ++ "-" ++ pkgVersion pkg)
                                    pure [((pkgName pkg, pkgVersion pkg), pkg)]
            pure (Map.fromList (concat pairs))
  where
    resolveArchive pkgNm pkgVer metaFile doc =
        case getStr "url" (tomlTop doc) of
            Just url
                | "file://" `isPrefixOf` url ->
                    pure (drop (length ("file://" :: String)) url, False, Nothing)
                | otherwise -> do
                    let dlDir = cacheDir </> "downloads"
                    arch <- downloadCached url dlDir
                    mCabal <-
                        if "https://hackage.haskell.org/package/" `isPrefixOf` url
                            then do
                                let cabalUrl = "https://hackage.haskell.org/package/" ++ pkgNm ++ "-" ++ pkgVer ++ "/" ++ pkgNm ++ ".cabal"
                                Just <$> downloadCached cabalUrl dlDir
                            else pure Nothing
                    pure (arch, False, mCabal)
            Nothing ->
                case Map.lookup "github" (tomlTables doc) of
                    Just gh
                        | Just repo <- getStr "repo" gh
                        , Just rev <- getStr "rev" gh -> do
                            let url = "https://github.com/" ++ repo ++ "/archive/" ++ rev ++ ".tar.gz"
                            arch <- downloadCached url (cacheDir </> "downloads")
                            pure (arch, True, Nothing)
                    _ -> die ("Unsupported source specification in " ++ metaFile)

-- | Invoke @hackage-repo-tool@, falling back to @nix-shell@ if not on @PATH@.
runHackageRepoTool :: [String] -> IO ()
runHackageRepoTool args = do
    mExe <- findExecutable "hackage-repo-tool"
    case mExe of
        Just exe -> do
            _ <- runCmd Nothing exe args
            pure ()
        Nothing -> do
            let quoted = unwords (map shellQuote ("hackage-repo-tool" : args))
            _ <- runCmd Nothing "nix-shell" ["-p", "haskellPackages.hackage-repo-tool", "--run", quoted]
            pure ()

-- | Read sorted TUF root public key IDs from @_keys/root/*.private@.
readRootKeys :: FilePath -> IO [String]
readRootKeys keysDir = do
    let rootDir = keysDir </> "root"
    exists <- doesDirectoryExist rootDir
    unless exists $ die ("Missing TUF root keys directory: " ++ rootDir)
    files <- sort <$> listDirectory rootDir
    pure [takeBaseName f | f <- files, takeExtension f == ".private"]

-- | Render @cabal.project.snippet@ pointing at @https://dh-hackage.tharkun.se/@.
renderCabalSnippet :: [String] -> String
renderCabalSnippet rootKeys =
    let threshold = min 3 (length rootKeys)
        keyLines = map ("    " ++) rootKeys
        commentedKeyLines = map ("--     " ++) rootKeys
     in unlines $
            [ "-- cabal.project configuration for dependent-hackage"
            , ""
            , "-- Option 1: Hosted TUF-signed overlay on dh-hackage.tharkun.se"
            , "-- Run before building:"
            , "--   cabal update dependent.head.hackage"
            , "repository head.hackage.ghc.haskell.org"
            , "  url: https://ghc.gitlab.haskell.org/head.hackage/"
            , "  secure: True"
            , "  key-threshold: 3"
            , "  root-keys:"
            , "    f76d08be13e9a61a377a85e2fb63f4c5435d40f8feb3e12eb05905edb8cdea89"
            , "    26021a13b401500c8eb2761ca95c61f2d625bfef951b939a8124ed12ecf07329"
            , "    7541f32a4ccca4f97aea3b22f5e593ba2c0267546016b992dfadcd2fe944e55d"
            , ""
            , "repository dependent.head.hackage"
            , "  url: https://dh-hackage.tharkun.se/"
            , "  secure: True"
            , "  key-threshold: " ++ show threshold
            , "  root-keys:"
            ]
                ++ keyLines
                ++ [ ""
                   , "active-repositories:"
                   , "  hackage.haskell.org,"
                   , "  head.hackage.ghc.haskell.org:merge,"
                   , "  dependent.head.hackage:override"
                   , ""
                   , "-- Option 2: Local TUF-verified overlay from a checkout:"
                   , "-- repository dependent.head.hackage"
                   , "--   url: file:///path/to/dependent-hackage/_repo"
                   , "--   secure: True"
                   , "--   key-threshold: " ++ show threshold
                   , "--   root-keys:"
                   ]
                ++ commentedKeyLines
                ++ [ ""
                   , "-- Option 3: Zero-update local file+noindex overlay during package development:"
                   , "-- repository dependent.head.hackage"
                   , "--   url: file+noindex:///path/to/dependent-hackage/_repo/package"
                   ]

-- | Write a static HTML index listing the published overlay packages and optional Haddock links.
writeIndexHtml :: FilePath -> [BuiltPackage] -> [String] -> IO ()
writeIndexHtml repoDir packages rootKeys = do
    rows <- forM packages $ \p -> do
        let pkgId = pkgName p ++ "-" ++ pkgVersion p
            docsIdx = repoDir </> "package" </> pkgId </> "docs" </> "index.html"
        hasDocs <- doesFileExist docsIdx
        let docsLink =
                if hasDocs
                    then ", <a href=\"package/" ++ pkgId ++ "/docs/\">docs</a>"
                    else ""
        pure $
            "      <li><code>"
                ++ pkgId
                ++ "</code> (<a href=\"package/"
                ++ pkgId
                ++ ".tar.gz\">tarball</a>"
                ++ docsLink
                ++ ", "
                ++ formatUtcToml (pkgTimestamp p)
                ++ ")</li>"
    let keyLines = map ("    " ++) rootKeys
        htmlLines =
            [ "<!DOCTYPE html>"
            , "<html lang=\"en\">"
            , "<head>"
            , "  <meta charset=\"utf-8\">"
            , "  <title>dependent-hackage</title>"
            , "</head>"
            , "<body>"
            , "  <h1>dependent-hackage</h1>"
            , "  <p>Static Hackage overlay repository for <a href=\"https://github.com/TharkunAB/dependent-ghc\">Dependent Haskell</a> (GHC 10.1).</p>"
            , "  <h2>Packages (" ++ show (length packages) ++ ")</h2>"
            , "  <ul>"
            ]
                ++ rows
                ++ [ "  </ul>"
                   , "  <h2>cabal.project</h2>"
                   , "  <pre>repository dependent.head.hackage"
                   , "  url: https://dh-hackage.tharkun.se/"
                   , "  secure: True"
                   , "  key-threshold: " ++ show (min 3 (length rootKeys))
                   , "  root-keys:"
                   ]
                ++ keyLines
                ++ [ ""
                   , "active-repositories:"
                   , "  hackage.haskell.org,"
                   , "  head.hackage.ghc.haskell.org:merge,"
                   , "  dependent.head.hackage:override</pre>"
                   , "</body>"
                   , "</html>"
                   ]
    writeFile (repoDir </> "index.html") (unlines htmlLines)

-- | Assemble @_repo/@ and sign TUF metadata using @hackage-repo-tool@.
assembleRepo ::
    FilePath ->
    FilePath ->
    FilePath ->
    HaddockMode ->
    (FilePath -> IO ()) ->
    [BuiltPackage] ->
    IO [String]
assembleRepo repoDir keysDir distDocsDir haddockMode buildDocsHook packages = do
    when (null packages) $ die "Cannot build repository index with zero packages"
    repoExists <- doesDirectoryExist repoDir
    when repoExists $ removeDirectoryRecursive repoDir
    let pkgOut = repoDir </> "package"
        idxOut = repoDir </> "index"
    createDirectoryIfMissing True pkgOut
    createDirectoryIfMissing True idxOut

    forM_ packages $ \pkg -> do
        let dstTar = pkgOut </> (pkgName pkg ++ "-" ++ pkgVersion pkg ++ ".tar.gz")
            cabalDir = idxOut </> pkgName pkg </> pkgVersion pkg
            cabalFile = cabalDir </> (pkgName pkg ++ ".cabal")
        copyFile (pkgTarball pkg) dstTar
        createDirectoryIfMissing True cabalDir
        BS.writeFile cabalFile (pkgCabalBytes pkg)
        setDeterministicMtime dstTar (pkgTimestamp pkg)
        setDeterministicMtime cabalFile (pkgTimestamp pkg)

    hasRootKeys <- doesDirectoryExist (keysDir </> "root")
    unless hasRootKeys $ do
        createDirectoryIfMissing True keysDir
        putStrLn ("[keys] generating TUF key set in " ++ keysDir)
        runHackageRepoTool ["create-keys", "--keys", keysDir]

    runHackageRepoTool ["bootstrap", "--keys", keysDir, "--repo", repoDir]

    forM_ packages $ \pkg -> do
        let cabalFile = idxOut </> pkgName pkg </> pkgVersion pkg </> (pkgName pkg ++ ".cabal")
        exists <- doesFileExist cabalFile
        when exists $ setDeterministicMtime cabalFile (pkgTimestamp pkg)

    runHackageRepoTool ["update", "--keys", keysDir, "--repo", repoDir]

    when (haddockMode == HaddockOn) $
        buildDocsHook pkgOut

    -- Copy staged Haddock trees (_dist/docs/<pkg>-<ver>/) after TUF signing so
    -- hackage-repo-tool only indexes source tarballs in package/.
    unless (haddockMode == HaddockOff) $ do
        hasDistDocs <- doesDirectoryExist distDocsDir
        when hasDistDocs $
            forM_ packages $ \pkg -> do
                let pkgId = pkgName pkg ++ "-" ++ pkgVersion pkg
                    srcDocs = distDocsDir </> pkgId
                    dstDocs = pkgOut </> pkgId </> "docs"
                    stampFile = srcDocs </> ".stamp"
                hasPkgDocs <- doesFileExist (srcDocs </> "index.html")
                when hasPkgDocs $ do
                    hasStamp <- doesFileExist stampFile
                    stampValid <-
                        if not hasStamp
                            then pure True
                            else do
                                tarSha <- sha256File (pkgTarball pkg)
                                stampRaw <- trim <$> readFile stampFile
                                pure (takeWhile (/= ':') stampRaw == tarSha)
                    when stampValid $
                        copyCleanWorktree srcDocs dstDocs

    rootKeys <- readRootKeys keysDir
    writeIndexHtml repoDir packages rootKeys
    pure rootKeys

-- | Entry point for building @_repo/@.
main :: IO ()
main = do
    opts <- getArgs >>= parseArgs
    repoRoot <- canonicalizePath "."
    let manifestPath = repoRoot </> "manifest.toml"
        sourcesDir = repoRoot </> "_sources"
        cacheDir = repoRoot </> "_cache"
        distDir = repoRoot </> "_dist"
        distDocsDir = distDir </> "docs"
    (companionSpecs, explicitSubtrees) <- parseManifest manifestPath
    let subtreeSpecs = discoverSubtrees explicitSubtrees

    if optValidateOnly opts
        then validateRepository repoRoot sourcesDir companionSpecs subtreeSpecs
        else do
            createDirectoryIfMissing True distDir
            repoDir <- maybe (pure (repoRoot </> "_repo")) canonicalizePathMaybe (optRepoDir opts)
            keysDir <- maybe (pure (repoRoot </> "_keys")) canonicalizePathMaybe (optKeysDir opts)

            (compPkgs, builtComps) <-
                buildCompanions
                    repoRoot
                    companionSpecs
                    distDir
                    sourcesDir
                    (optIncludeOptional opts)
                    (optAllowDirty opts)
                    (optWriteMetadata opts)
            subPkgs <-
                buildSubtrees
                    repoRoot
                    subtreeSpecs
                    distDir
                    sourcesDir
                    (optWriteMetadata opts)
            let builtSoFar = Map.union subPkgs compPkgs
            extPkgs <-
                buildExternalSources
                    sourcesDir
                    cacheDir
                    distDir
                    (Map.keysSet builtSoFar)

            let allPkgs = Map.union extPkgs builtSoFar
                ordered = sortOn (\p -> (pkgName p, pkgVersion p)) (Map.elems allPkgs)
                docsHook localPkgRepo =
                    buildCompanionHaddocks
                        repoRoot
                        builtComps
                        localPkgRepo
                        cacheDir
                        distDocsDir
                        (optWithGhc opts)
            rootKeys <- assembleRepo repoDir keysDir distDocsDir (optHaddock opts) docsHook ordered
            let snippet = renderCabalSnippet rootKeys
            writeFile (repoDir </> "cabal.project.snippet") snippet
            when (optWriteMetadata opts) $
                writeFile (repoRoot </> "cabal.project.snippet") snippet
            putStrLn ("[done] built " ++ show (length ordered) ++ " package(s) into " ++ repoDir)
  where
    canonicalizePathMaybe p = do
        createDirectoryIfMissing True p
        canonicalizePath p
