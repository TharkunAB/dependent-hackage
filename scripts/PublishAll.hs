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
import Data.Bits (shiftL, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (chr, isAlphaNum, isDigit, isSpace, toLower)
import Data.List (isPrefixOf, isSuffixOf, sort, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Time.Clock (UTCTime, getCurrentTime)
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
    removeFile,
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
    , optStoreDir :: Maybe FilePath
    }
    deriving (Eq, Show)

-- | Companion repository entry from @manifest.toml@.
data CompanionSpec = CompanionSpec
    { compName :: String
    , compLocalPath :: FilePath
    , compGithubRepo :: Maybe String
    , compSubdirs :: [FilePath]
    , compHaddockTargets :: [String]
    , compHaddockFlags :: [String]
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
defaultOptions = Options Nothing Nothing False False True False HaddockAuto Nothing Nothing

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
    go opts ("--store-dir" : p : rest) = go opts{optStoreDir = Just p} rest
    go opts (arg : rest)
        | "--store-dir=" `isPrefixOf` arg =
            go opts{optStoreDir = Just (drop (length ("--store-dir=" :: String)) arg)} rest
    go _ ("-h" : _) = usage >> pure defaultOptions
    go _ ("--help" : _) = usage >> pure defaultOptions
    go _ (unknown : _) = die ("Unknown argument: " ++ unknown)

    usage :: IO ()
    usage = do
        hPutStrLn stderr "Usage: runghc scripts/PublishAll.hs [--repo-dir DIR] [--keys-dir DIR] [--haddock | --no-haddock] [--with-ghc PATH] [--store-dir DIR] [--include-optional] [--allow-dirty] [--no-write-metadata] [--validate-only]"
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
                        , compHaddockTargets = getList "haddock_targets" [] m
                        , compHaddockFlags = getList "haddock_flags" [] m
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

-- | Ensure the top-level @version:@ field in a @.cabal@ file matches @targetVer@.
ensureCabalVersion :: FilePath -> String -> IO ()
ensureCabalVersion pkgRoot targetVer = do
    cabalPath <- findSingleCabal pkgRoot
    raw <- BS.readFile cabalPath
    let txt = decodeUtf8Lossy raw
    (_, curVer) <- parseCabalIdentity txt cabalPath
    when (curVer /= targetVer) $ do
        let rewriteLine (done, acc) ln
                | done = (True, ln : acc)
                | otherwise =
                    let (hasCr, core) =
                            case reverse ln of
                                ('\r' : revCore) -> (True, reverse revCore)
                                _ -> (False, ln)
                        lead = takeWhile isSpace core
                        rest = drop (length lead) core
                     in if null lead
                            then case break (== ':') rest of
                                (lhs, ':' : rhs)
                                    | map toLower (trim lhs) == "version" ->
                                        let pad = takeWhile isSpace rhs
                                            sep = if null pad then " " else pad
                                            rebuilt = lhs ++ ":" ++ sep ++ targetVer ++ (if hasCr then "\r" else "")
                                         in (True, rebuilt : acc)
                                _ -> (False, ln : acc)
                            else (False, ln : acc)
            (replaced, revLines) = foldl' rewriteLine (False, []) (lines txt)
        unless replaced $
            die ("Failed to rewrite version field to " ++ targetVer ++ " in " ++ cabalPath)
        writeFile cabalPath (unlines (reverse revLines))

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
    , bcUnpackTarballs :: Bool
    , bcPackages :: [BuiltPackage]
    }
    deriving (Eq, Show)

-- | Check whether @_sources/<pkg>/@ declares an overlay version strictly newer than @curVer@.
hasHigherOverlayVersion :: FilePath -> String -> String -> IO Bool
hasHigherOverlayVersion sourcesDir pNm curVer = do
    let pDir = sourcesDir </> pNm
    hasDir <- doesDirectoryExist pDir
    if not hasDir
        then pure False
        else do
            vers <- listDirectory pDir
            flags <- forM vers $ \v -> do
                hasMf <- doesFileExist (pDir </> v </> "meta.toml")
                pure (hasMf && parseVersionComponents v > parseVersionComponents curVer)
            pure (or flags)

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
                                                cabalFile <- findSingleCabal pkgDir
                                                cabalText <- readFile cabalFile
                                                (pNm, pVer) <- parseCabalIdentity cabalText cabalFile
                                                let existingMeta = sourcesDir </> pNm </> pVer </> "meta.toml"
                                                hasExistingMeta <- doesFileExist existingMeta
                                                superseded <- hasHigherOverlayVersion sourcesDir pNm pVer
                                                if superseded || hasExistingMeta
                                                    then do
                                                        putStrLn
                                                            ( "[companion] deferring "
                                                                ++ pNm
                                                                ++ "-"
                                                                ++ pVer
                                                                ++ " to pinned _sources/"
                                                                ++ pNm
                                                                ++ "/* metadata"
                                                            )
                                                        pure [BuiltPackage pNm pVer "" BS.empty defaultEpoch]
                                                    else do
                                                        mSubCommit <-
                                                            if subdir == "."
                                                                then pure mCommit
                                                                else parseGitCommitInfo srcRepo (Just subdir)
                                                        let mRev = repoRev
                                                            ts = maybe repoTs snd mSubCommit
                                                        pkg <- runCabalSdistIsolated pkgDir distDir ts
                                                        putStrLn ("[companion] packaged " ++ pkgName pkg ++ "-" ++ pkgVersion pkg)
                                                        when writeMeta $
                                                            writeCompanionMeta sourcesDir (pkgName pkg) (pkgVersion pkg) ts (compGithubRepo spec) mRev subdir
                                                        pure [pkg]
                                    pure [BuiltCompanion spec srcRepo useArchive False pkgs | not (null pkgs)]
    let groups = concat builtGroups
        pkgMap =
            Map.fromList
                [ ((pkgName pkg, pkgVersion pkg), pkg)
                | grp <- groups
                , pkg <- bcPackages grp
                , not (null (pkgTarball pkg))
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

    let ghcPkgCandidates =
            [ takeDirectory ghcRaw </> "ghc-pkg"
            , takeDirectory ghcBin </> "ghc-pkg"
            , stageRoot </> "bin" </> "ghc-pkg"
            ]
    existingGhcPkgs <- filterM doesFileExist ghcPkgCandidates
    hSha <- sha256File haddockBin
    abiHash <- case existingGhcPkgs of
        (gp : _) -> do
            (ecB, outB, _) <- runCmdMaybe Nothing gp ["field", "base", "abi", "--simple-output"]
            (ecG, outG, _) <- runCmdMaybe Nothing gp ["field", "ghc", "abi", "--simple-output"]
            case (ecB, trim outB, ecG, trim outG) of
                (ExitSuccess, b, ExitSuccess, g)
                    | not (null b) && not (null g) ->
                        pure (take 16 b ++ "-" ++ take 16 g ++ "-" ++ take 16 hSha)
                _ -> (\gSha -> take 32 gSha ++ "-" ++ take 16 hSha) <$> sha256File ghcBin
        [] -> (\gSha -> take 32 gSha ++ "-" ++ take 16 hSha) <$> sha256File ghcBin
    pure (ghcBin, haddockBin, abiHash)

-- | Locate Cabal's generated HTML directory for @<pkgName>-<pkgVersion>@ (main library or public sublibrary).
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
                            let pkgBase = archPath </> ghcDir </> (pkgNm ++ "-" ++ pkgVer)
                                mainCand = pkgBase </> "doc" </> "html" </> pkgNm
                            hasMain <- doesFileExist (mainCand </> "index.html")
                            if hasMain
                                then pure [mainCand]
                                else do
                                    let subRoot = pkgBase </> "l"
                                    hasSubRoot <- doesDirectoryExist subRoot
                                    if not hasSubRoot
                                        then pure []
                                        else do
                                            subs <- sort <$> listDirectory subRoot
                                            fmap concat . forM subs $ \sub -> do
                                                let cands =
                                                        [ subRoot </> sub </> "doc" </> "html" </> pkgNm </> sub
                                                        , subRoot </> sub </> "doc" </> "html" </> sub
                                                        ]
                                                filterM (\c -> doesFileExist (c </> "index.html")) cands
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
    Maybe FilePath ->
    IO ()
buildCompanionHaddocks repoRoot builtComps localPkgRepoDir cacheDir distDocsDir mWithGhc mCliStore =
    unless (null builtComps) $ do
        (ghcBin, haddockBin, abiHash) <- resolveGhcAndHaddock repoRoot mWithGhc
        mJobsEnv <- lookupEnv "DEPENDENT_HADDOCK_JOBS"
        mStoreEnv <- lookupEnv "DEPENDENT_CABAL_STORE"
        let jobsFlag =
                case mJobsEnv of
                    Just j | not (null (trim j)) && all isDigit (trim j) -> "-j" ++ trim j
                    _ -> "-j8"
            storeArgs =
                case mCliStore of
                    Just s | not (null (trim s)) -> ["--store-dir=" ++ trim s]
                    _ -> case mStoreEnv of
                        Just s | not (null (trim s)) -> ["--store-dir=" ++ trim s]
                        _ -> []
        putStrLn ("[haddock] compiler=" ++ ghcBin ++ " abi=" ++ take 16 abiHash)
        createDirectoryIfMissing True distDocsDir
        forM_ [bc | bc <- builtComps, compHaddockTargets (bcSpec bc) /= ["none"]] $ \bc -> do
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
                    pkgSubdirs <-
                        if bcUnpackTarballs bc
                            then do
                                createDirectoryIfMissing True workSrc
                                forM_ pkgs $ \pkg ->
                                    runCmd Nothing "tar" ["-xzf", pkgTarball pkg, "-C", workSrc]
                                pure [pkgName p ++ "-" ++ pkgVersion p | p <- pkgs]
                            else do
                                if bcUseGitArchive bc
                                    then extractGitHead (bcRepoPath bc) workSrc
                                    else copyCleanWorktree (bcRepoPath bc) workSrc
                                pure (compSubdirs spec)
                    let freezePath = workSrc </> "cabal.project.freeze"
                        localProjPath = workSrc </> "cabal.project.local"
                    hasFreeze <- doesFileExist freezePath
                    when hasFreeze $ removeFile freezePath
                    hasLocalProj <- doesFileExist localProjPath
                    when hasLocalProj $ removeFile localProjPath
                    writeFile
                        (workSrc </> "cabal.project")
                        ( unlines $
                            ["packages:"]
                                ++ map ("  " ++) pkgSubdirs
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
                                   , ""
                                   , "allow-newer: all"
                                   ]
                        )
                    let targets =
                            if null (compHaddockTargets spec)
                                then ["lib:" ++ pkgName p | (p, _) <- pkgStamps]
                                else compHaddockTargets spec
                        haddockArgs =
                            storeArgs
                                ++ ["haddock"]
                                ++ compHaddockFlags spec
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
                    writeFile (workBase </> "haddock.log") (out ++ "\n" ++ err)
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
                let fallbackTs = maybe defaultEpoch snd mCommit
                withTempDir ("subtree-" ++ subName spec) $ \tmpDir -> do
                    let workRoot = tmpDir </> "src"
                    copyCleanWorktree subtreeDir workRoot
                    forM (subSubdirs spec) $ \subdir -> do
                        let pkgDir = if subdir == "." then workRoot else workRoot </> subdir
                        cabalFile <- findSingleCabal pkgDir
                        cabalText <- readFile cabalFile
                        (pNm, pVer) <- parseCabalIdentity cabalText cabalFile
                        let existingMeta = sourcesDir </> pNm </> pVer </> "meta.toml"
                        hasExisting <- doesFileExist existingMeta
                        ts <-
                            if hasExisting
                                then do
                                    doc <- parseTomlFile existingMeta
                                    pure (fromMaybe fallbackTs (getStr "timestamp" (tomlTop doc) >>= parseIsoUtc))
                                else do
                                    nowUtc <- getCurrentTime
                                    let nowSec = fromMaybe nowUtc (parseIsoUtc (formatUtcToml nowUtc))
                                    pure (max fallbackTs nowSec)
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
                                    ensureCabalVersion pkgRoot pkgVer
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
    resolveArchive pkgNm _pkgVer metaFile doc =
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
                                let upstreamId = takeFileName (dropTrailingPathSeparator (takeDirectory url))
                                    cabalUrl = "https://hackage.haskell.org/package/" ++ upstreamId ++ "/" ++ pkgNm ++ ".cabal"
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

-- | Enriched package metadata used to render @_repo/index.html@.
data IndexPkg = IndexPkg
    { ipPkg :: BuiltPackage
    , ipSynopsis :: String
    , ipCategory :: String
    , ipHasDocs :: Bool
    , ipIsDependent :: Bool
    , ipOriginTag :: String
    , ipSourceUrl :: String
    }
    deriving (Eq, Show)

-- | Decode UTF-8 bytes into a 'String', replacing malformed sequences with U+FFFD.
decodeUtf8Lossy :: ByteString -> String
decodeUtf8Lossy = go . BS.unpack
  where
    go [] = []
    go (b0 : rest)
        | b0 < 0x80 = chr (fromIntegral b0) : go rest
        | b0 >= 0xC2
        , b0 <= 0xDF
        , (b1 : rest1) <- rest
        , isCont b1 =
            let cp = ((fromIntegral b0 .&. 0x1F) `shiftL` 6) .|. (fromIntegral b1 .&. 0x3F)
             in chr cp : go rest1
        | b0 >= 0xE0
        , b0 <= 0xEF
        , (b1 : b2 : rest2) <- rest
        , isCont b1
        , isCont b2 =
            let cp =
                    ((fromIntegral b0 .&. 0x0F) `shiftL` 12)
                        .|. ((fromIntegral b1 .&. 0x3F) `shiftL` 6)
                        .|. (fromIntegral b2 .&. 0x3F)
             in if cp >= 0x800 && (cp < 0xD800 || cp > 0xDFFF)
                    then chr cp : go rest2
                    else '\xFFFD' : go rest
        | b0 >= 0xF0
        , b0 <= 0xF4
        , (b1 : b2 : b3 : rest3) <- rest
        , isCont b1
        , isCont b2
        , isCont b3 =
            let cp =
                    ((fromIntegral b0 .&. 0x07) `shiftL` 18)
                        .|. ((fromIntegral b1 .&. 0x3F) `shiftL` 12)
                        .|. ((fromIntegral b2 .&. 0x3F) `shiftL` 6)
                        .|. (fromIntegral b3 .&. 0x3F)
             in if cp >= 0x10000 && cp <= 0x10FFFF
                    then chr cp : go rest3
                    else '\xFFFD' : go rest
        | otherwise = '\xFFFD' : go rest

    isCont w = (w .&. 0xC0) == 0x80

data CabalFieldScan
    = ScanFields (Maybe (String, [String]))
    | ScanDone

-- | Extract top-level @key: value@ fields (including continuation lines) from @.cabal@ bytes.
parseCabalTopFields :: ByteString -> Map String String
parseCabalTopFields cabalBytes =
    finalize (foldl' step (Map.empty, ScanFields Nothing) (lines (decodeUtf8Lossy cabalBytes)))
  where
    finalize (acc, ScanFields (Just (k, chunks))) = Map.insert k (collapse chunks) acc
    finalize (acc, _) = acc

    collapse = unwords . words . unlines . reverse

    isSectionHeader low =
        any
            (\kw -> low == kw || (kw ++ " ") `isPrefixOf` low)
            [ "library"
            , "executable"
            , "test-suite"
            , "benchmark"
            , "foreign-library"
            , "common"
            , "flag"
            , "source-repository"
            ]

    step (acc, ScanDone) _ = (acc, ScanDone)
    step (acc, ScanFields mCur) rawLine =
        let strippedRight = reverse (dropWhile (== '\r') (reverse rawLine))
            leadingSpaces = length (takeWhile isSpace strippedRight)
            content = drop leadingSpaces strippedRight
         in if null content || "--" `isPrefixOf` content
                then (acc, ScanFields mCur)
                else
                    if leadingSpaces > 0
                        then case mCur of
                            Just (k, chunks) ->
                                let piece = if content == "." then " " else content
                                 in (acc, ScanFields (Just (k, piece : chunks)))
                            Nothing -> (acc, ScanFields Nothing)
                        else
                            let acc' = finalize (acc, ScanFields mCur)
                                low = map toLower content
                             in if isSectionHeader low
                                    then (acc', ScanDone)
                                    else case break (== ':') content of
                                        (lhs, ':' : rhs) ->
                                            let k = map toLower (trim lhs)
                                                v = trim rhs
                                             in (acc', ScanFields (Just (k, [v | not (null v)])))
                                        _ -> (acc', ScanFields Nothing)

-- | Escape special characters for safe embedding in HTML text and double-quoted attributes.
escapeHtml :: String -> String
escapeHtml = concatMap esc
  where
    esc '&' = "&amp;"
    esc '<' = "&lt;"
    esc '>' = "&gt;"
    esc '"' = "&quot;"
    esc '\'' = "&#39;"
    esc c = [c]

-- | Enrich a 'BuiltPackage' with @.cabal@ synopsis/category, Haddock status, and GitHub source URL.
enrichPackage ::
    FilePath ->
    FilePath ->
    Set.Set String ->
    Set.Set (String, String) ->
    BuiltPackage ->
    IO IndexPkg
enrichPackage repoDir sourcesDir compGhRepos compKeys pkg = do
    let pkgId = pkgName pkg ++ "-" ++ pkgVersion pkg
        fields = parseCabalTopFields (pkgCabalBytes pkg)
        synopsis = Map.findWithDefault "" "synopsis" fields
        category = Map.findWithDefault "" "category" fields
        docsIdx = repoDir </> "package" </> pkgId </> "docs" </> "index.html"
        metaFile = sourcesDir </> pkgName pkg </> pkgVersion pkg </> "meta.toml"
    hasDocs <- doesFileExist docsIdx
    hasMeta <- doesFileExist metaFile
    (isDep, originTag, sourceUrl) <-
        if not hasMeta
            then do
                let inComp = Set.member (pkgName pkg, pkgVersion pkg) compKeys
                pure
                    ( inComp
                    , if inComp then classifyDep (pkgName pkg) category else "Overlay"
                    , "https://github.com/TharkunAB/dependent-hackage"
                    )
            else do
                doc <- parseTomlFile metaFile
                let top = tomlTop doc
                    subdir = fromMaybe "." (getStr "subdir" top)
                case Map.lookup "github" (tomlTables doc) >>= getStr "repo" of
                    Just ghRepo -> do
                        let isComp =
                                Set.member (pkgName pkg, pkgVersion pkg) compKeys
                                    || Set.member ghRepo compGhRepos
                            ghUrl =
                                if null subdir || subdir == "."
                                    then "https://github.com/" ++ ghRepo
                                    else "https://github.com/" ++ ghRepo ++ "/tree/main/" ++ subdir
                        pure
                            ( isComp
                            , if isComp then classifyDep (pkgName pkg) category else "GitHub"
                            , ghUrl
                            )
                    Nothing ->
                        case getStr "subtree" top of
                            Just subRel ->
                                pure
                                    ( False
                                    , "Subtree"
                                    , "https://github.com/TharkunAB/dependent-hackage/tree/main/" ++ subRel
                                    )
                            Nothing ->
                                pure
                                    ( False
                                    , "Patch"
                                    , "https://github.com/TharkunAB/dependent-hackage/tree/main/_sources/"
                                        ++ pkgName pkg
                                        ++ "/"
                                        ++ pkgVersion pkg
                                    )
    pure
        IndexPkg
            { ipPkg = pkg
            , ipSynopsis = synopsis
            , ipCategory = category
            , ipHasDocs = hasDocs
            , ipIsDependent = isDep
            , ipOriginTag = originTag
            , ipSourceUrl = sourceUrl
            }
  where
    classifyDep nm cat
        | nm == "dependent-cabal" = "CLI Tool"
        | "plugin" `isSubstrCi` cat = "Compiler Plugin"
        | otherwise = "Core Library"
    isSubstrCi needle hay =
        let nLow = map toLower needle
            hLow = map toLower hay
         in any (nLow `isPrefixOf`) (tailsList hLow)
    tailsList [] = [[]]
    tailsList xs@(_ : rest) = xs : tailsList rest

-- | Parse a dotted version string into numeric components for version ordering.
parseVersionComponents :: String -> ([Int], String)
parseVersionComponents ver =
    let splitDots [] = [""]
        splitDots ('.' : rest) = "" : splitDots rest
        splitDots (c : rest) =
            case splitDots rest of
                (h : t) -> (c : h) : t
                [] -> [[c]]
        parts = splitDots ver
        nums = [read p | p <- parts, not (null p), all isDigit p]
     in (nums, ver)

-- | Canonical display order for the Featured Dependent Haskell section.
featuredSortKey :: IndexPkg -> (Int, String)
featuredSortKey ip =
    let nm = pkgName (ipPkg ip)
        rank = case nm of
            "dependent-base" -> 1
            "dependent-math" -> 2
            "dependent-containers" -> 3
            "dependent-linear" -> 4
            "dependent-array" -> 5
            "dependent-transformers" -> 6
            "dependent-mtl" -> 7
            "dependent-stm" -> 8
            "dependent-gpu" -> 9
            "dependent-accelerate" -> 10
            "dependent-obs-eq" -> 11
            "dependent-ott" -> 12
            "dependent-xtt" -> 13
            "dependent-proof-search" -> 14
            "dependent-refined" -> 15
            "dependent-liquid-haskell-plugin" -> 16
            "dependent-eqsat" -> 17
            "dependent-gpu-plugin" -> 18
            "dependent-productivity" -> 19
            "core-eqsat-plugin" -> 20
            "cfta" -> 21
            "dependent-cabal" -> 22
            _ -> 99
     in (rank, nm)

-- | Write a Hackage-style static HTML landing page listing featured packages, setup, and directory.
writeIndexHtml ::
    FilePath ->
    FilePath ->
    [CompanionSpec] ->
    Set.Set (String, String) ->
    [BuiltPackage] ->
    [String] ->
    IO ()
writeIndexHtml repoDir sourcesDir companionSpecs compKeys packages rootKeys = do
    builtAt <- getCurrentTime
    let compGhRepos = Set.fromList (mapMaybe compGithubRepo companionSpecs)
        latestPackages =
            sortOn pkgName . Map.elems $
                Map.fromListWith
                    (\pNew pOld -> if parseVersionComponents (pkgVersion pNew) >= parseVersionComponents (pkgVersion pOld) then pNew else pOld)
                    [(pkgName p, p) | p <- packages]
    enriched <- forM latestPackages (enrichPackage repoDir sourcesDir compGhRepos compKeys)
    let featured = sortOn featuredSortKey (filter ipIsDependent enriched)
        totalCount = length enriched
        depCount = length featured
        docsCount = length (filter ipHasDocs enriched)
        patchCount = totalCount - depCount
        threshold = min 3 (length rootKeys)
        keyLines = map ("    " ++) rootKeys
        cabalBlock =
            unlines $
                [ "repository head.hackage.ghc.haskell.org"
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
                       ]
        featuredCards = map renderFeaturedCard featured
        tableRows = map renderTableRow enriched
        htmlLines =
            [ "<!DOCTYPE html>"
            , "<html lang=\"en\">"
            , "<head>"
            , "  <meta charset=\"utf-8\">"
            , "  <meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">"
            , "  <title>dependent-hackage: Dependent Haskell Package Repository</title>"
            , "  <style>"
            , "    :root {"
            , "      --hk-purple-dark: #453a62;"
            , "      --hk-purple: #5e5086;"
            , "      --hk-purple-soft: #efecf6;"
            , "      --hk-purple-border: #d5cee6;"
            , "      --bg-page: #f7f6fa;"
            , "      --bg-surface: #ffffff;"
            , "      --border: #e2dfec;"
            , "      --text-main: #221e2e;"
            , "      --text-muted: #5f5872;"
            , "      --link: #4b3d73;"
            , "      --link-hover: #2c2247;"
            , "      --green-bg: #e8f5ee;"
            , "      --green-fg: #1d6b41;"
            , "      --font-sans: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, 'Helvetica Neue', Arial, sans-serif;"
            , "      --font-mono: 'SFMono-Regular', ui-monospace, Menlo, Monaco, Consolas, 'Liberation Mono', monospace;"
            , "    }"
            , "    * { box-sizing: border-box; }"
            , "    body {"
            , "      margin: 0;"
            , "      background: var(--bg-page);"
            , "      color: var(--text-main);"
            , "      font-family: var(--font-sans);"
            , "      font-size: 15px;"
            , "      line-height: 1.5;"
            , "    }"
            , "    a { color: var(--link); text-decoration: none; }"
            , "    a:hover { color: var(--link-hover); text-decoration: underline; }"
            , "    .topbar {"
            , "      background: linear-gradient(180deg, #4b3f6b 0%, var(--hk-purple-dark) 100%);"
            , "      border-bottom: 3px solid var(--hk-purple);"
            , "      color: #ffffff;"
            , "    }"
            , "    .topbar-inner {"
            , "      max-width: 1180px;"
            , "      margin: 0 auto;"
            , "      padding: 0.7rem 1.25rem;"
            , "      display: flex;"
            , "      align-items: center;"
            , "      justify-content: space-between;"
            , "      gap: 1rem;"
            , "      flex-wrap: wrap;"
            , "    }"
            , "    .brand {"
            , "      display: inline-flex;"
            , "      align-items: center;"
            , "      gap: 0.65rem;"
            , "      color: #ffffff;"
            , "      font-weight: 700;"
            , "      font-size: 1.15rem;"
            , "      letter-spacing: -0.01em;"
            , "    }"
            , "    .brand:hover { color: #ffffff; text-decoration: none; }"
            , "    .brand-badge {"
            , "      font-family: var(--font-mono);"
            , "      font-size: 0.72rem;"
            , "      font-weight: 600;"
            , "      background: rgba(255, 255, 255, 0.15);"
            , "      border: 1px solid rgba(255, 255, 255, 0.24);"
            , "      padding: 0.12rem 0.48rem;"
            , "      border-radius: 999px;"
            , "      color: #f3f0fa;"
            , "    }"
            , "    .topnav {"
            , "      display: flex;"
            , "      align-items: center;"
            , "      gap: 0.35rem;"
            , "      flex-wrap: wrap;"
            , "    }"
            , "    .topnav a {"
            , "      color: #ece8f6;"
            , "      font-size: 0.88rem;"
            , "      font-weight: 500;"
            , "      padding: 0.32rem 0.62rem;"
            , "      border-radius: 5px;"
            , "      transition: background 0.12s ease;"
            , "    }"
            , "    .topnav a:hover {"
            , "      background: rgba(255, 255, 255, 0.14);"
            , "      color: #ffffff;"
            , "      text-decoration: none;"
            , "    }"
            , "    .topnav .nav-sep {"
            , "      width: 1px;"
            , "      height: 16px;"
            , "      background: rgba(255, 255, 255, 0.24);"
            , "      margin: 0 0.2rem;"
            , "    }"
            , "    .hero {"
            , "      background: var(--bg-surface);"
            , "      border-bottom: 1px solid var(--border);"
            , "    }"
            , "    .hero-inner {"
            , "      max-width: 1180px;"
            , "      margin: 0 auto;"
            , "      padding: 1.35rem 1.25rem 1.25rem;"
            , "      display: flex;"
            , "      align-items: center;"
            , "      justify-content: space-between;"
            , "      gap: 1.25rem;"
            , "      flex-wrap: wrap;"
            , "    }"
            , "    .hero-copy { max-width: 720px; }"
            , "    .hero-copy h1 {"
            , "      margin: 0 0 0.3rem;"
            , "      font-size: 1.45rem;"
            , "      color: var(--hk-purple-dark);"
            , "      letter-spacing: -0.015em;"
            , "    }"
            , "    .hero-copy p {"
            , "      margin: 0;"
            , "      color: var(--text-muted);"
            , "      font-size: 0.95rem;"
            , "    }"
            , "    .hero-stats {"
            , "      display: flex;"
            , "      gap: 0.6rem;"
            , "      flex-wrap: wrap;"
            , "    }"
            , "    .stat-pill {"
            , "      background: var(--hk-purple-soft);"
            , "      border: 1px solid var(--hk-purple-border);"
            , "      color: var(--hk-purple-dark);"
            , "      padding: 0.35rem 0.72rem;"
            , "      border-radius: 6px;"
            , "      font-size: 0.83rem;"
            , "      font-weight: 600;"
            , "    }"
            , "    .stat-pill.tuf {"
            , "      background: var(--green-bg);"
            , "      border-color: #bde2cc;"
            , "      color: var(--green-fg);"
            , "    }"
            , "    .container {"
            , "      max-width: 1180px;"
            , "      margin: 0 auto;"
            , "      padding: 1.5rem 1.25rem 2.5rem;"
            , "    }"
            , "    .section {"
            , "      margin-bottom: 2.1rem;"
            , "    }"
            , "    .section-header {"
            , "      display: flex;"
            , "      align-items: baseline;"
            , "      justify-content: space-between;"
            , "      gap: 0.75rem;"
            , "      flex-wrap: wrap;"
            , "      margin-bottom: 0.85rem;"
            , "      border-bottom: 2px solid var(--border);"
            , "      padding-bottom: 0.45rem;"
            , "    }"
            , "    .section-header h2 {"
            , "      margin: 0;"
            , "      font-size: 1.18rem;"
            , "      color: var(--hk-purple-dark);"
            , "    }"
            , "    .section-sub {"
            , "      color: var(--text-muted);"
            , "      font-size: 0.86rem;"
            , "    }"
            , "    .featured-grid {"
            , "      display: grid;"
            , "      grid-template-columns: repeat(auto-fill, minmax(340px, 1fr));"
            , "      gap: 0.85rem;"
            , "    }"
            , "    .pkg-card {"
            , "      background: var(--bg-surface);"
            , "      border: 1px solid var(--border);"
            , "      border-left: 4px solid var(--hk-purple);"
            , "      border-radius: 7px;"
            , "      padding: 0.9rem 1rem;"
            , "      display: flex;"
            , "      flex-direction: column;"
            , "      justify-content: space-between;"
            , "      gap: 0.6rem;"
            , "      transition: border-color 0.12s ease, box-shadow 0.12s ease;"
            , "    }"
            , "    .pkg-card:hover {"
            , "      border-color: #b7add1;"
            , "      border-left-color: var(--hk-purple-dark);"
            , "      box-shadow: 0 2px 8px rgba(69, 58, 98, 0.07);"
            , "    }"
            , "    .card-top {"
            , "      display: flex;"
            , "      align-items: center;"
            , "      justify-content: space-between;"
            , "      gap: 0.5rem;"
            , "      flex-wrap: wrap;"
            , "    }"
            , "    .card-title-group {"
            , "      display: inline-flex;"
            , "      align-items: center;"
            , "      gap: 0.45rem;"
            , "      flex-wrap: wrap;"
            , "    }"
            , "    .card-name {"
            , "      font-family: var(--font-mono);"
            , "      font-weight: 700;"
            , "      font-size: 0.98rem;"
            , "      color: var(--hk-purple-dark);"
            , "    }"
            , "    .ver-pill {"
            , "      font-family: var(--font-mono);"
            , "      font-size: 0.76rem;"
            , "      font-weight: 600;"
            , "      background: var(--hk-purple-soft);"
            , "      color: var(--hk-purple-dark);"
            , "      border: 1px solid var(--hk-purple-border);"
            , "      padding: 0.08rem 0.44rem;"
            , "      border-radius: 4px;"
            , "      white-space: nowrap;"
            , "    }"
            , "    .kind-tag {"
            , "      font-size: 0.72rem;"
            , "      font-weight: 600;"
            , "      color: var(--text-muted);"
            , "      background: #f2f0f7;"
            , "      padding: 0.1rem 0.45rem;"
            , "      border-radius: 4px;"
            , "      white-space: nowrap;"
            , "    }"
            , "    .card-synopsis {"
            , "      margin: 0;"
            , "      color: #352f46;"
            , "      font-size: 0.89rem;"
            , "      line-height: 1.42;"
            , "    }"
            , "    .card-actions {"
            , "      display: flex;"
            , "      align-items: center;"
            , "      gap: 0.65rem;"
            , "      flex-wrap: wrap;"
            , "      padding-top: 0.15rem;"
            , "    }"
            , "    .btn-docs {"
            , "      display: inline-flex;"
            , "      align-items: center;"
            , "      background: var(--hk-purple);"
            , "      color: #ffffff;"
            , "      font-size: 0.8rem;"
            , "      font-weight: 600;"
            , "      padding: 0.28rem 0.68rem;"
            , "      border-radius: 5px;"
            , "      transition: background 0.12s ease;"
            , "    }"
            , "    .btn-docs:hover {"
            , "      background: var(--hk-purple-dark);"
            , "      color: #ffffff;"
            , "      text-decoration: none;"
            , "    }"
            , "    .card-link {"
            , "      font-size: 0.81rem;"
            , "      font-weight: 500;"
            , "      color: var(--text-muted);"
            , "    }"
            , "    .card-link:hover { color: var(--hk-purple-dark); }"
            , "    .cmd-pill {"
            , "      font-family: var(--font-mono);"
            , "      font-size: 0.75rem;"
            , "      background: #efecf6;"
            , "      color: var(--hk-purple-dark);"
            , "      border: 1px solid var(--hk-purple-border);"
            , "      padding: 0.16rem 0.5rem;"
            , "      border-radius: 4px;"
            , "    }"
            , "    .controls-bar {"
            , "      background: var(--bg-surface);"
            , "      border: 1px solid var(--border);"
            , "      border-radius: 7px 7px 0 0;"
            , "      padding: 0.75rem 0.9rem;"
            , "      display: flex;"
            , "      align-items: center;"
            , "      justify-content: space-between;"
            , "      gap: 0.75rem;"
            , "      flex-wrap: wrap;"
            , "    }"
            , "    .filter-tabs {"
            , "      display: flex;"
            , "      align-items: center;"
            , "      gap: 0.35rem;"
            , "      flex-wrap: wrap;"
            , "    }"
            , "    .tab-btn {"
            , "      appearance: none;"
            , "      border: 1px solid var(--border);"
            , "      background: #faf9fc;"
            , "      color: var(--text-muted);"
            , "      font-family: var(--font-sans);"
            , "      font-size: 0.82rem;"
            , "      font-weight: 600;"
            , "      padding: 0.34rem 0.68rem;"
            , "      border-radius: 5px;"
            , "      cursor: pointer;"
            , "    }"
            , "    .tab-btn:hover { border-color: #b7add1; color: var(--hk-purple-dark); }"
            , "    .tab-btn.active {"
            , "      background: var(--hk-purple-dark);"
            , "      border-color: var(--hk-purple-dark);"
            , "      color: #ffffff;"
            , "    }"
            , "    .search-wrap {"
            , "      display: flex;"
            , "      align-items: center;"
            , "      gap: 0.6rem;"
            , "      flex: 1 1 280px;"
            , "      justify-content: flex-end;"
            , "    }"
            , "    .search-input {"
            , "      width: 100%;"
            , "      max-width: 340px;"
            , "      padding: 0.38rem 0.68rem;"
            , "      border: 1px solid #cbc4de;"
            , "      border-radius: 5px;"
            , "      font-family: var(--font-sans);"
            , "      font-size: 0.86rem;"
            , "      color: var(--text-main);"
            , "      background: #ffffff;"
            , "    }"
            , "    .search-input:focus {"
            , "      outline: 2px solid rgba(94, 80, 134, 0.25);"
            , "      border-color: var(--hk-purple);"
            , "    }"
            , "    .results-count {"
            , "      font-size: 0.8rem;"
            , "      color: var(--text-muted);"
            , "      white-space: nowrap;"
            , "    }"
            , "    .table-wrap {"
            , "      background: var(--bg-surface);"
            , "      border: 1px solid var(--border);"
            , "      border-top: 0;"
            , "      border-radius: 0 0 7px 7px;"
            , "      overflow-x: auto;"
            , "    }"
            , "    table.pkg-table {"
            , "      width: 100%;"
            , "      border-collapse: collapse;"
            , "      font-size: 0.88rem;"
            , "    }"
            , "    .pkg-table th {"
            , "      text-align: left;"
            , "      background: #f3f1f8;"
            , "      color: var(--hk-purple-dark);"
            , "      font-size: 0.78rem;"
            , "      font-weight: 700;"
            , "      text-transform: uppercase;"
            , "      letter-spacing: 0.03em;"
            , "      padding: 0.58rem 0.85rem;"
            , "      border-bottom: 1px solid var(--border);"
            , "      white-space: nowrap;"
            , "    }"
            , "    .pkg-table td {"
            , "      padding: 0.55rem 0.85rem;"
            , "      border-bottom: 1px solid #efedf5;"
            , "      vertical-align: middle;"
            , "    }"
            , "    .pkg-table tbody tr:hover { background: #faf9fd; }"
            , "    .pkg-table tbody tr:last-child td { border-bottom: 0; }"
            , "    .td-name {"
            , "      font-family: var(--font-mono);"
            , "      font-weight: 600;"
            , "      white-space: nowrap;"
            , "    }"
            , "    .td-ver { white-space: nowrap; }"
            , "    .td-syn { color: #352f46; min-width: 240px; }"
            , "    .td-docs, .td-links { white-space: nowrap; }"
            , "    .docs-pill {"
            , "      display: inline-block;"
            , "      background: var(--hk-purple-soft);"
            , "      border: 1px solid var(--hk-purple-border);"
            , "      color: var(--hk-purple-dark);"
            , "      font-size: 0.76rem;"
            , "      font-weight: 600;"
            , "      padding: 0.1rem 0.5rem;"
            , "      border-radius: 999px;"
            , "    }"
            , "    .docs-pill:hover {"
            , "      background: var(--hk-purple);"
            , "      border-color: var(--hk-purple);"
            , "      color: #ffffff;"
            , "      text-decoration: none;"
            , "    }"
            , "    .muted-dash { color: #b0a9c0; }"
            , "    .setup-box {"
            , "      background: var(--bg-surface);"
            , "      border: 1px solid var(--border);"
            , "      border-radius: 7px;"
            , "      padding: 1rem 1.1rem;"
            , "    }"
            , "    .setup-toolbar {"
            , "      display: flex;"
            , "      align-items: center;"
            , "      justify-content: space-between;"
            , "      gap: 0.75rem;"
            , "      flex-wrap: wrap;"
            , "      margin-bottom: 0.65rem;"
            , "    }"
            , "    .setup-links {"
            , "      display: flex;"
            , "      align-items: center;"
            , "      gap: 0.85rem;"
            , "      flex-wrap: wrap;"
            , "      font-size: 0.86rem;"
            , "    }"
            , "    .copy-btn {"
            , "      appearance: none;"
            , "      background: var(--hk-purple-dark);"
            , "      color: #ffffff;"
            , "      border: 0;"
            , "      border-radius: 5px;"
            , "      padding: 0.34rem 0.75rem;"
            , "      font-family: var(--font-sans);"
            , "      font-size: 0.81rem;"
            , "      font-weight: 600;"
            , "      cursor: pointer;"
            , "    }"
            , "    .copy-btn:hover { background: var(--hk-purple); }"
            , "    pre.code-block {"
            , "      margin: 0;"
            , "      padding: 0.85rem 1rem;"
            , "      background: #231e30;"
            , "      color: #f4f2fa;"
            , "      border-radius: 6px;"
            , "      font-family: var(--font-mono);"
            , "      font-size: 0.81rem;"
            , "      line-height: 1.48;"
            , "      overflow-x: auto;"
            , "    }"
            , "    .setup-cmd {"
            , "      margin: 0.65rem 0 0;"
            , "      font-size: 0.85rem;"
            , "      color: var(--text-muted);"
            , "    }"
            , "    .setup-cmd code {"
            , "      font-family: var(--font-mono);"
            , "      background: #efecf6;"
            , "      color: var(--hk-purple-dark);"
            , "      padding: 0.12rem 0.4rem;"
            , "      border-radius: 4px;"
            , "      font-size: 0.81rem;"
            , "    }"
            , "    .empty-row td {"
            , "      text-align: center;"
            , "      padding: 1.4rem;"
            , "      color: var(--text-muted);"
            , "    }"
            , "    footer.site-footer {"
            , "      border-top: 1px solid var(--border);"
            , "      background: var(--bg-surface);"
            , "      color: var(--text-muted);"
            , "      font-size: 0.82rem;"
            , "    }"
            , "    .footer-inner {"
            , "      max-width: 1180px;"
            , "      margin: 0 auto;"
            , "      padding: 1rem 1.25rem;"
            , "      display: flex;"
            , "      align-items: center;"
            , "      justify-content: space-between;"
            , "      gap: 0.75rem;"
            , "      flex-wrap: wrap;"
            , "    }"
            , "    .footer-inner code { font-family: var(--font-mono); font-size: 0.78rem; }"
            , "  </style>"
            , "</head>"
            , "<body>"
            , "  <header class=\"topbar\">"
            , "    <div class=\"topbar-inner\">"
            , "      <a class=\"brand\" href=\"#\">"
            , "        <svg width=\"24\" height=\"24\" viewBox=\"0 0 24 24\" aria-hidden=\"true\" fill=\"none\">"
            , "          <path d=\"M2 18L6.8 12L2 6H5.6L10.4 12L5.6 18H2Z\" fill=\"#b8a9df\"/>"
            , "          <path d=\"M7.2 18L12 12L7.2 6H10.8L20.4 18H16.8L13.8 14.25L10.8 18H7.2Z\" fill=\"#ffffff\"/>"
            , "          <path d=\"M16.6 10.5L15.1 8.6H22V10.5H16.6ZM18.9 13.4L17.4 11.5H22V13.4H18.9Z\" fill=\"#d6cde9\"/>"
            , "        </svg>"
            , "        <span>dependent-hackage</span>"
            , "        <span class=\"brand-badge\">GHC 10.1 &middot; hiVersion 98</span>"
            , "      </a>"
            , "      <nav class=\"topnav\" aria-label=\"Primary\">"
            , "        <a href=\"#featured\">Featured</a>"
            , "        <a href=\"#packages\">All Packages</a>"
            , "        <a href=\"#setup\">Setup</a>"
            , "        <span class=\"nav-sep\" aria-hidden=\"true\"></span>"
            , "        <a href=\"https://github.com/TharkunAB/dependent-ghc\">dependent-ghc</a>"
            , "        <a href=\"https://github.com/TharkunAB/dependent-libraries\">dependent-libraries</a>"
            , "        <a href=\"https://github.com/TharkunAB/dependent-plugins\">dependent-plugins</a>"
            , "        <a href=\"https://github.com/TharkunAB/dependent-cabal\">dependent-cabal</a>"
            , "        <a href=\"https://github.com/TharkunAB/dependent-hackage\">dependent-hackage</a>"
            , "        <a href=\"https://github.com/TharkunAB/dependent-ghc/releases/tag/snapshot-2026-12-17-1c05063e19\">Releases</a>"
            , "      </nav>"
            , "    </div>"
            , "  </header>"
            , ""
            , "  <div class=\"hero\">"
            , "    <div class=\"hero-inner\">"
            , "      <div class=\"hero-copy\">"
            , "        <h1>Dependent Haskell Package Overlay</h1>"
            , "        <p>TUF-signed static Hackage overlay for <a href=\"https://github.com/TharkunAB/dependent-ghc\">Dependent Haskell</a> (GHC 10.1): core dependent libraries, typechecker and hole-fit plugins, cross-linked Haddock documentation, and GHC 10.1 ecosystem overrides.</p>"
            , "      </div>"
            , "      <div class=\"hero-stats\">"
            , "        <span class=\"stat-pill\">" ++ show totalCount ++ " packages</span>"
            , "        <span class=\"stat-pill\">" ++ show docsCount ++ " Haddock doc sets</span>"
            , "        <span class=\"stat-pill tuf\">TUF signed (hackage-security)</span>"
            , "      </div>"
            , "    </div>"
            , "  </div>"
            , ""
            , "  <main class=\"container\">"
            , "    <section id=\"featured\" class=\"section\">"
            , "      <div class=\"section-header\">"
            , "        <h2>Dependent Haskell Packages</h2>"
            , "        <span class=\"section-sub\">Core libraries, compiler plugins, and CLI tools with hosted Haddock API documentation</span>"
            , "      </div>"
            , "      <div class=\"featured-grid\">"
            ]
                ++ featuredCards
                ++ [ "      </div>"
                   , "    </section>"
                   , ""
                   , "    <section id=\"setup\" class=\"section\">"
                   , "      <div class=\"section-header\">"
                   , "        <h2>cabal.project Setup</h2>"
                   , "        <span class=\"section-sub\">Layer <code>dependent.head.hackage</code> on top of Hackage and <code>head.hackage</code> &middot; Compiler snapshot <a href=\"https://github.com/TharkunAB/dependent-ghc/releases/tag/snapshot-2026-12-17-1c05063e19\"><code>snapshot-2026-12-17-1c05063e19</code></a> (<code>hiVersion 98</code>)</span>"
                   , "      </div>"
                   , "      <div class=\"setup-box\">"
                   , "        <div class=\"setup-toolbar\">"
                   , "          <div class=\"setup-links\">"
                   , "            <a href=\"cabal.project.snippet\">Raw <code>cabal.project.snippet</code></a>"
                   , "            <span>&middot;</span>"
                   , "            <a href=\"https://github.com/TharkunAB/dependent-ghc/releases/download/snapshot-2026-12-17-1c05063e19/ghc-10.1.20261217-x86_64-ubuntu24.04-linux-dependent-1c05063e19.tar.xz\">Bindist <code>snapshot-2026-12-17-1c05063e19</code></a>"
                   , "            <span>&middot;</span>"
                   , "            <a href=\"https://github.com/TharkunAB/dependent-cabal\"><code>cabal-dependent</code> CLI</a>"
                   , "            <span>&middot;</span>"
                   , "            <a href=\"01-index.tar.gz\"><code>01-index.tar.gz</code></a>"
                   , "          </div>"
                   , "          <button type=\"button\" id=\"copy-snippet-btn\" class=\"copy-btn\">Copy cabal.project</button>"
                   , "        </div>"
                   , "        <pre id=\"cabal-snippet-code\" class=\"code-block\"><code>" ++ escapeHtml (trimTrailingNewline cabalBlock) ++ "</code></pre>"
                   , "        <p class=\"setup-cmd\">Fetch the overlay index and build with <a href=\"https://github.com/TharkunAB/dependent-ghc/releases/tag/snapshot-2026-12-17-1c05063e19\"><code>snapshot-2026-12-17-1c05063e19</code></a> (<code>hiVersion 98</code>, bindist SHA-256 <code>79c1ec7b4e1d4624b291627b71234133c2e0741f3c1c7b5258ec109ac172f579</code>): <code>cabal update dependent.head.hackage &amp;&amp; cabal build -w /path/to/dependent-ghc/bin/ghc</code>. Install the interface verdict inspector from <a href=\"https://github.com/TharkunAB/dependent-cabal\"><code>dependent-cabal</code></a> with <code>cabal install exe:cabal-dependent -w /path/to/dependent-ghc/bin/ghc --enable-executable-dynamic</code>.</p>"
                   , "      </div>"
                   , "    </section>"
                   , ""
                   , "    <section id=\"packages\" class=\"section\">"
                   , "      <div class=\"section-header\">"
                   , "        <h2>All Packages (" ++ show totalCount ++ ")</h2>"
                   , "        <span class=\"section-sub\">Browse or filter all published tarballs, Haddock documentation, and GHC 10.1 source overrides</span>"
                   , "      </div>"
                   , "      <div class=\"controls-bar\">"
                   , "        <div class=\"filter-tabs\" role=\"tablist\" aria-label=\"Package filters\">"
                   , "          <button type=\"button\" class=\"tab-btn active\" data-filter=\"all\">All (" ++ show totalCount ++ ")</button>"
                   , "          <button type=\"button\" class=\"tab-btn\" data-filter=\"dependent\">Dependent Haskell (" ++ show depCount ++ ")</button>"
                   , "          <button type=\"button\" class=\"tab-btn\" data-filter=\"docs\">Has Docs (" ++ show docsCount ++ ")</button>"
                   , "          <button type=\"button\" class=\"tab-btn\" data-filter=\"patch\">Overlay Patches (" ++ show patchCount ++ ")</button>"
                   , "        </div>"
                   , "        <div class=\"search-wrap\">"
                   , "          <input id=\"pkg-search\" class=\"search-input\" type=\"search\" placeholder=\"Filter by name, synopsis, or category\8230 (/)\" aria-label=\"Filter packages\">"
                   , "          <span id=\"pkg-results-count\" class=\"results-count\">" ++ show totalCount ++ " / " ++ show totalCount ++ "</span>"
                   , "        </div>"
                   , "      </div>"
                   , "      <div class=\"table-wrap\">"
                   , "        <table class=\"pkg-table\">"
                   , "          <thead>"
                   , "            <tr>"
                   , "              <th>Package</th>"
                   , "              <th>Version</th>"
                   , "              <th>Synopsis</th>"
                   , "              <th>Docs</th>"
                   , "              <th>Links</th>"
                   , "            </tr>"
                   , "          </thead>"
                   , "          <tbody id=\"pkg-tbody\">"
                   ]
                ++ tableRows
                ++ [ "            <tr id=\"pkg-empty-row\" class=\"empty-row\" hidden>"
                   , "              <td colspan=\"5\">No packages match the current search or filter.</td>"
                   , "            </tr>"
                   , "          </tbody>"
                   , "        </table>"
                   , "      </div>"
                   , "    </section>"
                   , "  </main>"
                   , ""
                   , "  <footer class=\"site-footer\">"
                   , "    <div class=\"footer-inner\">"
                   , "      <div>"
                   , "        <strong>dependent-hackage</strong> &middot; "
                        ++ show totalCount
                        ++ " packages &middot; "
                        ++ show docsCount
                        ++ " with Haddock docs &middot; TUF <code>hackage-security</code> signed (<a href=\"root.json\">root.json</a>, <a href=\"timestamp.json\">timestamp.json</a>)"
                   , "      </div>"
                   , "      <div>Built <code>" ++ escapeHtml (formatUtcToml builtAt) ++ "</code></div>"
                   , "    </div>"
                   , "  </footer>"
                   , ""
                   , "  <script>"
                   , "    (function () {"
                   , "      var searchInput = document.getElementById('pkg-search');"
                   , "      var tabBtns = Array.prototype.slice.call(document.querySelectorAll('.tab-btn'));"
                   , "      var rows = Array.prototype.slice.call(document.querySelectorAll('#pkg-tbody tr[data-pkg]'));"
                   , "      var emptyRow = document.getElementById('pkg-empty-row');"
                   , "      var countEl = document.getElementById('pkg-results-count');"
                   , "      var total = rows.length;"
                   , "      var activeFilter = 'all';"
                   , ""
                   , "      function applyFilter() {"
                   , "        var q = (searchInput ? searchInput.value : '').toLowerCase().trim();"
                   , "        var shown = 0;"
                   , "        for (var i = 0; i < rows.length; i++) {"
                   , "          var r = rows[i];"
                   , "          var matchTab ="
                   , "            activeFilter === 'all' ||"
                   , "            (activeFilter === 'dependent' && r.getAttribute('data-dep') === '1') ||"
                   , "            (activeFilter === 'docs' && r.getAttribute('data-docs') === '1') ||"
                   , "            (activeFilter === 'patch' && r.getAttribute('data-dep') === '0');"
                   , "          var hay = r.getAttribute('data-search') || '';"
                   , "          var matchQuery = q === '' || hay.indexOf(q) !== -1;"
                   , "          var vis = matchTab && matchQuery;"
                   , "          r.hidden = !vis;"
                   , "          if (vis) shown++;"
                   , "        }"
                   , "        if (emptyRow) emptyRow.hidden = shown !== 0;"
                   , "        if (countEl) countEl.textContent = shown + ' / ' + total;"
                   , "      }"
                   , ""
                   , "      for (var i = 0; i < tabBtns.length; i++) {"
                   , "        tabBtns[i].addEventListener('click', function () {"
                   , "          activeFilter = this.getAttribute('data-filter') || 'all';"
                   , "          for (var j = 0; j < tabBtns.length; j++) {"
                   , "            tabBtns[j].classList.toggle('active', tabBtns[j] === this);"
                   , "          }"
                   , "          applyFilter();"
                   , "        });"
                   , "      }"
                   , ""
                   , "      if (searchInput) {"
                   , "        searchInput.addEventListener('input', applyFilter);"
                   , "        document.addEventListener('keydown', function (e) {"
                   , "          var tag = e.target && e.target.tagName ? e.target.tagName.toLowerCase() : '';"
                   , "          if (e.key === '/' && tag !== 'input' && tag !== 'textarea') {"
                   , "            e.preventDefault();"
                   , "            searchInput.focus();"
                   , "          } else if (e.key === 'Escape' && document.activeElement === searchInput) {"
                   , "            searchInput.value = '';"
                   , "            applyFilter();"
                   , "            searchInput.blur();"
                   , "          }"
                   , "        });"
                   , "      }"
                   , ""
                   , "      var copyBtn = document.getElementById('copy-snippet-btn');"
                   , "      var codeEl = document.getElementById('cabal-snippet-code');"
                   , "      if (copyBtn && codeEl) {"
                   , "        copyBtn.addEventListener('click', function () {"
                   , "          var txt = codeEl.textContent || '';"
                   , "          if (navigator.clipboard && navigator.clipboard.writeText) {"
                   , "            navigator.clipboard.writeText(txt).then(function () {"
                   , "              copyBtn.textContent = 'Copied!';"
                   , "              setTimeout(function () { copyBtn.textContent = 'Copy cabal.project'; }, 1800);"
                   , "            });"
                   , "          }"
                   , "        });"
                   , "      }"
                   , "    })();"
                   , "  </script>"
                   , "</body>"
                   , "</html>"
                   ]
    writeFile (repoDir </> "index.html") (unlines htmlLines)
  where
    trimTrailingNewline s =
        case reverse s of
            ('\n' : rest) -> reverse rest
            _ -> s

    renderFeaturedCard ip =
        let p = ipPkg ip
            nm = pkgName p
            ver = pkgVersion p
            pkgId = nm ++ "-" ++ ver
            tarHref = "package/" ++ pkgId ++ ".tar.gz"
            docsHref = "package/" ++ pkgId ++ "/docs/"
            primaryHref = if ipHasDocs ip then docsHref else ipSourceUrl ip
            syn =
                if null (ipSynopsis ip)
                    then "Dependent Haskell package."
                    else ipSynopsis ip
            docsBtn
                | ipHasDocs ip =
                    "<a class=\"btn-docs\" href=\"" ++ escapeHtml docsHref ++ "\">Haddock Docs</a>"
                | nm == "dependent-cabal" =
                    "<code class=\"cmd-pill\">cabal install exe:cabal-dependent</code>"
                | otherwise = ""
         in unlines
                [ "        <article class=\"pkg-card\">"
                , "          <div>"
                , "            <div class=\"card-top\">"
                , "              <span class=\"card-title-group\">"
                , "                <a class=\"card-name\" href=\"" ++ escapeHtml primaryHref ++ "\">" ++ escapeHtml nm ++ "</a>"
                , "                <span class=\"ver-pill\">" ++ escapeHtml ver ++ "</span>"
                , "              </span>"
                , "              <span class=\"kind-tag\">" ++ escapeHtml (ipOriginTag ip) ++ "</span>"
                , "            </div>"
                , "            <p class=\"card-synopsis\" style=\"margin-top:0.45rem\">" ++ escapeHtml syn ++ "</p>"
                , "          </div>"
                , "          <div class=\"card-actions\">"
                , "            " ++ docsBtn
                , "            <a class=\"card-link\" href=\"" ++ escapeHtml (ipSourceUrl ip) ++ "\">Source</a>"
                , "            <a class=\"card-link\" href=\"" ++ escapeHtml tarHref ++ "\">Tarball</a>"
                , "          </div>"
                , "        </article>"
                ]

    renderTableRow ip =
        let p = ipPkg ip
            nm = pkgName p
            ver = pkgVersion p
            pkgId = nm ++ "-" ++ ver
            tarHref = "package/" ++ pkgId ++ ".tar.gz"
            docsHref = "package/" ++ pkgId ++ "/docs/"
            nameHref = if ipHasDocs ip then docsHref else ipSourceUrl ip
            searchKey =
                map
                    toLower
                    ( nm
                        ++ " "
                        ++ ver
                        ++ " "
                        ++ ipSynopsis ip
                        ++ " "
                        ++ ipCategory ip
                        ++ " "
                        ++ ipOriginTag ip
                    )
            docsCell =
                if ipHasDocs ip
                    then "<a class=\"docs-pill\" href=\"" ++ escapeHtml docsHref ++ "\">Docs</a>"
                    else "<span class=\"muted-dash\">&mdash;</span>"
         in unlines
                [ "            <tr data-pkg=\""
                    ++ escapeHtml nm
                    ++ "\" data-dep=\""
                    ++ (if ipIsDependent ip then "1" else "0")
                    ++ "\" data-docs=\""
                    ++ (if ipHasDocs ip then "1" else "0")
                    ++ "\" data-search=\""
                    ++ escapeHtml searchKey
                    ++ "\">"
                , "              <td class=\"td-name\"><a href=\"" ++ escapeHtml nameHref ++ "\">" ++ escapeHtml nm ++ "</a></td>"
                , "              <td class=\"td-ver\"><span class=\"ver-pill\">" ++ escapeHtml ver ++ "</span></td>"
                , "              <td class=\"td-syn\">" ++ escapeHtml (ipSynopsis ip) ++ "</td>"
                , "              <td class=\"td-docs\">" ++ docsCell ++ "</td>"
                , "              <td class=\"td-links\"><a href=\""
                    ++ escapeHtml tarHref
                    ++ "\">tarball</a> &middot; <a href=\""
                    ++ escapeHtml (ipSourceUrl ip)
                    ++ "\">source</a></td>"
                , "            </tr>"
                ]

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

    readRootKeys keysDir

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
                extLatestByPkg =
                    Map.fromListWith
                        (\pNew pOld -> if parseVersionComponents (pkgVersion pNew) >= parseVersionComponents (pkgVersion pOld) then pNew else pOld)
                        [(pkgName p, p) | p <- Map.elems extPkgs]
                upgradedComps =
                    [ let pkgs' =
                            [ case Map.lookup (pkgName p) extLatestByPkg of
                                Just extP
                                    | null (pkgTarball p)
                                        || parseVersionComponents (pkgVersion extP) > parseVersionComponents (pkgVersion p) ->
                                        extP
                                _ -> p
                            | p <- bcPackages bc
                            ]
                          changed = pkgs' /= bcPackages bc
                       in bc{bcUnpackTarballs = bcUnpackTarballs bc || changed, bcPackages = pkgs'}
                    | bc <- builtComps
                    ]
                docsHook localPkgRepo =
                    buildCompanionHaddocks
                        repoRoot
                        upgradedComps
                        localPkgRepo
                        cacheDir
                        distDocsDir
                        (optWithGhc opts)
                        (optStoreDir opts)
            rootKeys <- assembleRepo repoDir keysDir distDocsDir (optHaddock opts) docsHook ordered
            writeIndexHtml repoDir sourcesDir companionSpecs (Map.keysSet compPkgs) ordered rootKeys
            let snippet = renderCabalSnippet rootKeys
            writeFile (repoDir </> "cabal.project.snippet") snippet
            when (optWriteMetadata opts) $
                writeFile (repoRoot </> "cabal.project.snippet") snippet
            putStrLn ("[done] built " ++ show (length ordered) ++ " package(s) into " ++ repoDir)
  where
    canonicalizePathMaybe p = do
        createDirectoryIfMissing True p
        canonicalizePath p
