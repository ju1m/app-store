#!/usr/bin/env nix
#! nix shell --impure --expr ``
#! nix let nixpkgs = builtins.getFlake "flake:nixpkgs"; in
#! nix let pkgs = import nixpkgs {}; in
#! nix [
#! nix    (pkgs.haskellPackages.ghcWithPackages (hs: [
#! nix       hs.aeson
#! nix       hs.opt-env-conf
#! nix       hs.time
#! nix    ]))
#! nix ]
#! nix ``
#! nix --command runhaskell

-- Usage
-- -----
--
-- Renegenerate Hydra jobsets from Nixpkgs:
-- $ scripts/cross-report.hs --source nixpkgs --format jobset \
--     --output forge/modules/hydra/nixpkgs.nix
--
-- Cross compile to `riscv64` (glibc):
-- $ scripts/cross-report.hs --source forge --format markdown \
--     --flake '.?dir=templates/cross/riscv64-unknown-linux-gnu'


{-# OPTIONS_GHC -Wno-x-partial #-}
{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.QSem (newQSem, signalQSem, waitQSem)
import Control.Exception (finally)
import Control.Monad (forM, forM_, unless, when)
import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecode, encode, object, withObject, (.:), (.=))
import qualified Data.ByteString.Lazy as BL
import Data.List (sort)
import Data.Maybe (fromMaybe, mapMaybe, listToMaybe)
import Data.Text (Text)
import Data.Time.Clock (getCurrentTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Data.Time.Format.ISO8601 (iso8601Show)
import qualified Data.List as List
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import Data.Version (Version, makeVersion)
import OptEnvConf
import System.Directory
import System.Exit (ExitCode (..))
import System.FilePath
import System.IO (IOMode (WriteMode), hSetEncoding, stderr, stdout, utf8, withFile)
import System.Process (readProcessWithExitCode)
import Text.Read (readMaybe)

data Source
  = SourceForge
  | SourceNixpkgs
  deriving (Eq, Show)

-- | What to generate for the selected packages.
data Format
  = FormatJobset
  | FormatMarkdown
  deriving (Eq, Show)

data Opts = Opts
  { optsFormat :: Format
  , optsSource :: Source
  , optsTeam :: Text
  , optsOutput :: Maybe FilePath
  , optsCache :: Maybe FilePath
  , optsJobs :: Int
  , optsTimeout :: Int
  , optsSystem :: Text
  , optsFlake :: Maybe Text
  , optsCross :: Text
  , optsStatic :: Bool
  , optsEvalOnly :: Bool
  , optsForce :: Bool
  , optsOnly :: [Text]
  , optsPackages :: [Text]
  , optsPackagesFile :: Maybe FilePath
  }

instance HasParser Opts where
  settingsParser = withoutConfig $ do
    optsFormat <-
      withShownDefault showFormat FormatMarkdown $
        setting
          [ option
          , long "format"
          , metavar "FORMAT"
          , help "markdown report (default) or hydra jobset"
          , reader (maybeReader parseFormat)
          ]
    optsSource <-
      withShownDefault showSource SourceForge $
        setting
          [ option
          , long "source"
          , metavar "SOURCE"
          , help "package source: forge (default) or nixpkgs"
          , reader (maybeReader parseSource)
          ]
    optsTeam <-
      withDefault "ngi" $
        setting [option, long "team", metavar "TEAM", help "Nixpkgs team (--source nixpkgs)", reader str]
    optsOutput <-
      optional (setting [option, long "output", short 'o', metavar "FILE", help "file to write (markdown report, or jobset with --format jobset)", reader str])
    optsCache <-
      optional (setting [option, long "cache", short 'c', metavar "DIR", help "cache directory", reader str])
    optsJobs <-
      withDefault 1 $
        setting [option, long "jobs", short 'j', metavar "N", help "packages in parallel", reader auto]
    optsTimeout <-
      withDefault 3600 $
        setting [option, long "timeout", short 't', metavar "SECONDS", help "per-package build timeout", reader auto]
    optsSystem <-
      withDefault "x86_64-linux" $
        setting [option, long "system", metavar "SYSTEM", help "build platform", reader str]
    optsFlake <-
      optional
        ( setting
            [ option
            , long "flake"
            , metavar "FLAKE"
            , help "flake whose .#pkgs to report on (--source forge), eg. ./templates/cross/riscv64-unknown-linux-gnu"
            , reader str
            ]
        )
    optsCross <-
      withDefault "riscv64" $
        setting [option, long "cross-system", metavar "TARGET", help "pkgsCross attribute (--source nixpkgs)", reader str]
    optsStatic <-
      withDefault False $
        setting [switch True, long "static", help "use pkgsStatic instead of pkgsCross (--source nixpkgs)"]
    optsEvalOnly <-
      withDefault False $
        setting [switch True, long "eval-only", help "evaluate only, do not build"]
    optsForce <-
      withDefault False $
        setting [switch True, long "force", help "ignore cached results"]
    optsOnly <-
      withDefault [] $
        setting
          [ option
          , long "only"
          , metavar "LIST"
          , help "comma-separated package names"
          , reader (commaSeparatedList str)
          ]
    optsPackages <-
      withDefault [] $
        setting
          [ option
          , long "packages"
          , metavar "LIST"
          , help "explicit package list (--source nixpkgs)"
          , reader (commaSeparatedList str)
          ]
    optsPackagesFile <-
      optional
        ( setting
            [ option
            , long "packages-file"
            , metavar "FILE"
            , help "file with one attribute path per line (--source nixpkgs)"
            , reader str
            ]
        )
    pure
      Opts
        { optsFormat
        , optsSource
        , optsTeam
        , optsOutput
        , optsCache
        , optsJobs
        , optsTimeout
        , optsSystem
        , optsFlake
        , optsCross
        , optsStatic
        , optsEvalOnly
        , optsForce
        , optsOnly
        , optsPackages
        , optsPackagesFile
        }

-- opt-env-conf takes String here (library-forced).
showFormat :: Format -> String
showFormat FormatMarkdown = "markdown"
showFormat FormatJobset = "jobset"

parseFormat :: String -> Maybe Format
parseFormat s = case s of
  "markdown" -> Just FormatMarkdown
  "jobset" -> Just FormatJobset
  _ -> Nothing

showSource :: Source -> String
showSource SourceForge = "forge"
showSource SourceNixpkgs = "nixpkgs"

parseSource :: String -> Maybe Source
parseSource s = case s of
  "forge" -> Just SourceForge
  "nixpkgs" -> Just SourceNixpkgs
  _ -> Nothing

version :: Version
version = makeVersion [0, 1, 0]

progDesc :: String
progDesc = "cross-compiling build report for packages in Forge or Nixpkgs"

data Run = Run
  { runRoot :: FilePath
  , runOpts :: Opts
  , runPkgsSet :: Text -- pkgsCross.riscv64 / pkgsStatic
  , runTargetExpr :: Text -- pkgsCross.riscv64 / pkgsStatic (nixpkgs)
  , runTitle :: Text
  , runOutput :: FilePath
  , runCache :: FilePath
  , runDir :: FilePath
  , runScanDir :: FilePath
  , runNixpkgsRev :: Text
  , runForgeRev :: Text
  }

tshow :: Show a => a -> Text
tshow = Text.pack . show

textToInt :: Text -> Int
textToInt t = fromMaybe 0 (readMaybe (Text.unpack t))

pathToText :: FilePath -> Text
pathToText = Text.pack

textToPath :: Text -> FilePath
textToPath = Text.unpack

-- | Run a command. stdout/stderr are converted to Text right here:
-- System.Process hands us String, which is the one place that is forced.
sh :: FilePath -> [Text] -> IO (ExitCode, Text, Text)
sh cmd args = do
  (rc, out, err) <- readProcessWithExitCode cmd (map Text.unpack args) ""
  pure (rc, Text.pack out, Text.pack err)

shOut :: FilePath -> [Text] -> IO (Maybe Text)
shOut cmd args = do
  (rc, out, _) <- sh cmd args
  pure $ case rc of
    ExitSuccess -> Just (Text.strip out)
    _ -> Nothing

-- | Write a file as UTF-8 (the report is ASCII, but quoted log excerpts need
-- not be).
writeUtf8 :: FilePath -> Text -> IO ()
writeUtf8 path content = do
  createDirectoryIfMissing True (takeDirectory path)
  withFile path WriteMode $ \h -> do
    hSetEncoding h utf8
    Text.hPutStr h content

flakeLockToNixpkgsRev :: FilePath -> IO Text
flakeLockToNixpkgsRev lock = do
  exists <- doesFileExist lock
  if not exists
    then pure "unknown"
    else do
      ls <- Text.lines <$> Text.readFile lock
      -- find the node whose locked source is the Nixpkgs repository
      let afterRepo = dropWhile (not . Text.isInfixOf "\"repo\": \"nixpkgs\"") ls
          revLine = case filter (Text.isInfixOf "\"rev\"") afterRepo of
            (l : _) -> l
            [] -> ""
      pure $ fromMaybe "unknown" (quotedValue "rev" revLine)

quotedValue :: Text -> Text -> Maybe Text
quotedValue key line = do
  i <- findIdx ("\"" <> key <> "\"") line
  let rest = Text.dropWhile (\c -> c == ':' || c == ' ') (Text.drop (i + Text.length key + 2) line)
  case Text.uncons rest of
    Just ('"', tl) -> pure (Text.takeWhile (/= '"') tl)
    _ -> Nothing

findIdx :: Text -> Text -> Maybe Int
findIdx needle hay
  | Text.null needle = Just 0
  | otherwise = case Text.breakOn needle hay of
      (before, rest)
        | Text.null rest -> Nothing
        | otherwise -> Just (Text.length before)

-- | Flake installables (`path:...#attr`) evaluate in pure mode.
runNixEvalRaw :: [Text] -> IO (ExitCode, Text, Text)
runNixEvalRaw args = sh "nix" (["eval", "--raw"] <> args)

-- | `builtins.getFlake` (and reading a file from the working tree) is only
-- allowed in impure evaluation, so the `--expr` paths need this variant.
runNixEvalRawImpure :: [Text] -> IO (ExitCode, Text, Text)
runNixEvalRawImpure args = sh "nix" (["eval", "--impure", "--raw"] <> args)

runNixBuild :: Opts -> Bool -> [Text] -> IO (ExitCode, Text, Text)
runNixBuild o impure targetArgs = do
  t <- findExecutable "timeout"
  let impureFlag = ["--impure" | impure]
      base = ["build"] <> impureFlag <> ["--no-link", "--print-out-paths", "--max-jobs", "1"]
      args = base <> targetArgs
  case t of
    Nothing -> sh "nix" args
    Just exe -> sh exe (["--signal=TERM", "--kill-after=60", tshow (optsTimeout o), "nix"] <> args)

-- | The flake whose `.#pkgs` is reported on: `--flake`, or this repository.
forgeRefOf :: Maybe Text -> FilePath -> Text
forgeRefOf ref root = fromMaybe ("path:" <> pathToText root) ref

forgeRef :: Run -> Text
forgeRef r = forgeRefOf (optsFlake (runOpts r)) (runRoot r)

-- | Flake reference for a generated jobset. A flake that is a subdirectory of
-- this repository cannot be referenced as `path:/repo/sub`: Nix resolves it to
-- the Git root plus a `dir`, and the template's own relative input
-- (`../../..`) then points at the filesystem root. `git+file:` with `?dir=`
-- keeps the working directory of the flake intact.
jobsetForgeRef :: Run -> Text
jobsetForgeRef r = case optsFlake (runOpts r) of
  Nothing -> "path:" <> pathToText (runRoot r)
  Just ref
    | Text.isPrefixOf "./" ref || Text.isPrefixOf "../" ref || Text.isPrefixOf "/" ref ->
        let absPath = normalise (runRoot r </> dropDotSlash ref)
            rel = makeRelative (runRoot r) absPath
        in if rel == absPath
             then "path:" <> pathToText absPath
             else "git+file://" <> pathToText (runRoot r) <> "?dir=" <> Text.pack rel
    | otherwise -> ref
  where
    dropDotSlash t
      | "./" `Text.isPrefixOf` t = Text.unpack (Text.drop 2 t)
      | otherwise = Text.unpack t

-- | Cache and file-name component of the selected target:
-- `native` for this repository,
-- the last path component of `--flake` otherwise (eg. `riscv64-unknown-linux-gnu`).
--
-- Warning(correctness): this is a kludge, not a real parsing of the flake-ref to extract `?dir=`
flakeSlug :: Opts -> Text
flakeSlug o = case optsFlake o of
  Nothing -> "native"
  Just ref -> Text.pack (takeFileName (Text.unpack ref))

mkRun :: FilePath -> Opts -> IO Run
mkRun root o = do
  nixpkgsRev <- flakeLockToNixpkgsRev (root </> "flake.lock")
  gitRev <- shOut "git" ["-C", pathToText root, "rev-parse", "--short", "HEAD"]
  (drc, dout, _) <- sh "git" ["-C", pathToText root, "status", "--porcelain"]
  let dirty = drc == ExitSuccess && not (Text.null (Text.strip dout))
      forgeRev = fromMaybe "unknown" gitRev <> (if dirty then " (dirty)" else "")
      forgeTag = Text.map (\c -> if c == ' ' then '_' else c) forgeRev
      pkgsSet
        | optsSource o == SourceForge = "#pkgs of " <> forgeRefOf (optsFlake o) root
        | optsStatic o = "pkgsStatic"
        | otherwise = "pkgsCross." <> optsCross o
      title
        | optsSource o == SourceForge =
            if optsFlake o == Nothing then "Build" else "Cross-compilation"
        | optsStatic o = "Static (musl) build"
        | optsCross o == "riscv64" = "RISC-V cross-compilation"
        | otherwise = "Cross-compilation (" <> optsCross o <> ")"
      cache = fromMaybe (root </> ".cache" </> "cross-report") (optsCache o)
      reportDir = root </> "scripts" </> "cross-report"
      runDirPath = case optsSource o of
        SourceForge ->
          cache
            </> textToPath nixpkgsRev
            </> textToPath forgeTag
            </> textToPath (optsSystem o)
            </> textToPath (flakeSlug o)
        SourceNixpkgs ->
          cache
            </> textToPath nixpkgsRev
            </> textToPath (optsSystem o)
            </> textToPath pkgsSet
      scanDirPath = cache </> textToPath nixpkgsRev </> "scan"
      defaultOut = case optsFormat o of
        FormatJobset -> "jobset.nix"
        FormatMarkdown -> reportDir </> case optsSource o of
          SourceForge -> "forge-" <> Text.unpack (flakeSlug o) <> "-report.md"
          SourceNixpkgs ->
            if optsStatic o
              then Text.unpack (optsTeam o) <> "-static-report.md"
              else Text.unpack (optsTeam o) <> "-" <> Text.unpack (optsCross o) <> "-report.md"
  pure
    Run
      { runRoot = root
      , runOpts = o
      , runPkgsSet = pkgsSet
      , runTargetExpr = pkgsSet
      , runTitle = title
      , runOutput = fromMaybe defaultOut (optsOutput o)
      , runCache = cache
      , runDir = runDirPath
      , runScanDir = scanDirPath
      , runNixpkgsRev = nixpkgsRev
      , runForgeRev = forgeRev
      }

-- forge: `.#pkgs` without the manifest attributes and the identity re-exports.
--
-- Also returns the packages the flake marks `broken`: they are filtered out of
-- `.#pkgs`, so they can only be seen in the flake's configuration
-- (`flakeConfig`, which this repository exposes; a consumer flake that does not
-- simply reports none).
forgeListing :: Run -> IO (Int, [Text], [Text])
forgeListing r = do
  let apply =
        "p: let manifest = [ \"all\" \"name\" \"system\" \"type\" ];"
          <> " names = builtins.filter (n: !(builtins.elem n manifest)) (builtins.attrNames p);"
          <> " builder = n: let r = builtins.tryEval (p.${n}.forge.builder or \"\"); in if r.success then r.value else \"\";"
          <> " isIdentity = n: builder n == \"identity\";"
          <> " skipped = builtins.filter isIdentity names;"
          <> " in \"skipped=\" + builtins.toString (builtins.length skipped)"
          <> " + \"\\n\" + builtins.concatStringsSep \"\\n\" (builtins.filter (n: !(isIdentity n)) names)"
  (rc, out, err) <- runNixEvalRaw [forgeRef r <> "#pkgs", "--apply", apply]
  case rc of
    ExitSuccess -> do
      let ls = Text.lines out
          first = fromMaybe "" (listToMaybe ls)
          skipped = maybe 0 textToInt (stripPrefixT "skipped=" first)
          names = filter (not . Text.null) (drop 1 ls)
      broken <- brokenListing r
      pure (if null ls then 0 else skipped, broken, names)
    _ -> dieWith ("failed to list packages:\n" <> err)

-- | Packages the flake marks @broken@: not published in @.#pkgs@, hence not
-- built, but worth reporting.
brokenListing :: Run -> IO [Text]
brokenListing r = do
  let o = runOpts r
      apply =
        "ps: let broken = n: let r = builtins.tryEval (ps.${n}.broken or false); in r.success && r.value;"
          <> " in builtins.concatStringsSep \"\\n\" (builtins.filter broken (builtins.attrNames ps))"
  (rc, out, _) <-
    runNixEvalRaw
      [ forgeRef r <> "#flakeConfig.allSystems." <> optsSystem o <> ".forge.pkgs"
      , "--apply"
      , apply
      ]
  pure (if rc == ExitSuccess then filter (not . Text.null) (Text.lines out) else [])

stripPrefixT :: Text -> Text -> Maybe Text
stripPrefixT p s
  | p `Text.isPrefixOf` s = Just (Text.drop (Text.length p) s)
  | otherwise = Nothing

-- Explicit list, or the chunked team scan.
nixpkgsListing :: Run -> IO [Text]
nixpkgsListing r = case (optsPackages (runOpts r), optsPackagesFile (runOpts r)) of
  (ps@(_ : _), _) -> pure ps
  ([], Just f) -> do
    exists <- doesFileExist f
    unless exists $ dieWith ("no such file: " <> pathToText f)
    filter (not . Text.null) . map Text.strip . Text.lines <$> Text.readFile f
  _ -> scanTeam r

scanTeam :: Run -> IO [Text]
scanTeam r = do
  let o = runOpts r
      tops = runScanDir r </> "top-level-names.txt"
      -- The scan result depends on the team, so name the cache after it: a
      -- `--team` switch must not reuse the previous team's list.
      cached = runScanDir r </> ("team-" <> Text.unpack (optsTeam o) <> "-packages.txt")
      chunk = 2000 :: Int
  createDirectoryIfMissing True (runScanDir r)
  haveCache <- doesFileExist cached
  if haveCache && not (optsForce o)
    then filter (not . Text.null) . Text.lines <$> Text.readFile cached
    else do
      writeTops r tops
      ls <- Text.lines <$> Text.readFile tops
      let n = length (filter (not . Text.null) ls)
      Text.hPutStrLn stderr ("Scanning " <> tshow n <> " top-level attributes for team " <> optsTeam o)
      chunks <- forM [0, chunk .. n - 1] $ \off -> do
        (rc, out, err) <- runNixEvalRawImpure ["--expr", scanExpr r off chunk tops]
        case rc of
          ExitSuccess -> pure (filter (not . Text.null) (Text.lines out))
          _ -> dieWith ("scan failed at " <> tshow off <> ":\n" <> err)
      let found = List.nub (concat chunks)
      writeUtf8 cached (Text.unlines found)
      pure found
  where
    writeTops rr path = do
      (rc, out, err) <- runNixEvalRawImpure
        [ "--expr"
        , "let f = builtins.getFlake \"path:" <> pathToText (runRoot rr) <> "\";"
            <> " p = import f.inputs.nixpkgs { system = \"" <> optsSystem (runOpts rr) <> "\"; };"
            <> " in builtins.concatStringsSep \"\\n\" (builtins.attrNames p)"
        ]
      case rc of
        ExitSuccess -> writeUtf8 path out
        _ -> dieWith ("failed to list top-level attributes:\n" <> err)

scanExpr :: Run -> Int -> Int -> FilePath -> Text
scanExpr r off count tops =
  Text.unlines
    [ "let"
    , "  f = builtins.getFlake \"path:" <> pathToText (runRoot r) <> "\";"
    , "  p = import f.inputs.nixpkgs { system = \"" <> optsSystem (runOpts r) <> "\"; config.allowUnfree = true; };"
    , "  lib = p.lib;"
    , "  team = lib.teams.\"" <> optsTeam (runOpts r) <> "\";"
    , "  all = builtins.filter (n: n != \"\") (lib.splitString \"\\n\" (builtins.readFile \"" <> pathToText tops <> "\"));"
    , "  names = lib.sublist " <> tshow off <> " " <> tshow count <> " all;"
    , "  hasTeam = pkg: let r = builtins.tryEval (builtins.elem team (pkg.meta.teams or [ ])); in r.success && r.value;"
    , "  isSet = pkg: let r = builtins.tryEval (builtins.isAttrs pkg && (pkg.recurseForDerivations or false)); in r.success && r.value;"
    , "  visit = set: prefix: name:"
    , "    let v = set.${name}; in"
    , "    if hasTeam v then [ (prefix + name) ]"
    , "    else if isSet v then lib.concatMap (n: visit v (prefix + name + \".\") n) (builtins.attrNames v)"
    , "    else [ ];"
    , "in builtins.concatStringsSep \"\\n\" (lib.concatMap (visit p \"\") names)"
    ]

data PackageStatus
  = PackageStatus_Ok
  | PackageStatus_EvalOk
  | PackageStatus_EvalFail
  | PackageStatus_BuildFail
  | PackageStatus_Timeout
  deriving (Eq, Show)

data Package = Package
  { packageMode :: Text
  , packageStatus :: PackageStatus
  , packageName :: Text
  , packageSeconds :: Int
  , packageVersion :: Text
  , packageReason :: Text
  }

packageStatusToText :: PackageStatus -> Text
packageStatusToText PackageStatus_Ok = "ok"
packageStatusToText PackageStatus_EvalOk = "eval-ok"
packageStatusToText PackageStatus_EvalFail = "eval-fail"
packageStatusToText PackageStatus_BuildFail = "build-fail"
packageStatusToText PackageStatus_Timeout = "timeout"

textToPackageStatus :: Text -> PackageStatus
textToPackageStatus "ok" = PackageStatus_Ok
textToPackageStatus "eval-ok" = PackageStatus_EvalOk
textToPackageStatus "eval-fail" = PackageStatus_EvalFail
textToPackageStatus "timeout" = PackageStatus_Timeout
textToPackageStatus _ = PackageStatus_BuildFail

instance ToJSON Package where
  toJSON r =
    object
      [ "mode" .= packageMode r
      , "status" .= packageStatusToText (packageStatus r)
      , "name" .= packageName r
      , "seconds" .= packageSeconds r
      , "version" .= packageVersion r
      , "reason" .= packageReason r
      ]

instance FromJSON Package where
  parseJSON = withObject "cache entry" $ \o -> do
    packageMode <- o .: "mode"
    packageStatus <- textToPackageStatus <$> o .: "status"
    packageName <- o .: "name"
    packageSeconds <- o .: "seconds"
    packageVersion <- o .: "version"
    packageReason <- o .: "reason"
    pure Package {packageMode, packageStatus, packageName, packageSeconds, packageVersion, packageReason}

writePackage :: FilePath -> Package -> IO ()
writePackage path rec = BL.writeFile path (encode rec <> "\n")

readRecord :: FilePath -> IO (Maybe Package)
readRecord f = do
  exists <- doesFileExist f
  if not exists
    then pure Nothing
    else do
      bs <- BL.readFile f
      pure $ case eitherDecode bs of
        Right r -> Just r
        Left _ -> Nothing

modeOf :: Run -> Text
modeOf r = if optsEvalOnly (runOpts r) then "eval" else "build"

pkgTarget :: Run -> Text -> Text
pkgTarget r pkg = case optsSource (runOpts r) of
  SourceForge -> forgeRef r <> "#pkgs." <> pkg
  SourceNixpkgs -> nixpkgsExpr r pkg

drvInfoApply :: Text
drvInfoApply = "d: builtins.concatStringsSep \"\\t\" [ d.drvPath d.name (d.version or \"-\") ]"

checkPackage :: Run -> [Text] -> Text -> IO ()
checkPackage r targets pkg = do
  let o = runOpts r
      packagePath = runDir r </> Text.unpack pkg <> ".json"
      logPath = runDir r </> "logs" </> Text.unpack pkg <> ".log"
      mode = modeOf r
  cached <- readRecord packagePath
  if maybe False (\c -> packageMode c == mode) cached && not (optsForce o)
    then Text.putStrLn ("cached  " <> pkg)
    else do
      start <- dateNow
      if pkg `notElem` targets
        then do
          let reason = "not published for " <> runPkgsSet r <> " (broken or unsupported)"
          writePackage
            packagePath
            Package
              { packageMode = mode
              , packageStatus = PackageStatus_EvalFail
              , packageName = "-"
              , packageSeconds = 0
              , packageVersion = "-"
              , packageReason = reason
              }
          Text.putStrLn ("ABSENT  " <> pkg)
        else do
          let target = pkgTarget r pkg
              targetArgs = case optsSource o of
                SourceForge -> [target]
                SourceNixpkgs -> ["--expr", target]
          (rc, out, err) <- case optsSource o of
            SourceForge -> runNixEvalRaw (targetArgs <> ["--apply", drvInfoApply])
            SourceNixpkgs -> runNixEvalRawImpure (targetArgs <> ["--apply", drvInfoApply])
          now <- dateNow
          let secs = fromIntegral (now - start)
          if rc /= ExitSuccess
            then do
              writeUtf8 logPath err
              writePackage
                packagePath
                Package
                  { packageMode = mode
                  , packageStatus = PackageStatus_EvalFail
                  , packageName = "-"
                  , packageSeconds = secs
                  , packageVersion = "-"
                  , packageReason = (shorten 220 (firstError err))
                  }
              Text.putStrLn ("EVAL    " <> pkg)
            else case Text.splitOn "\t" (Text.strip out) of
              [_, packageName, packageVersion] -> do
                if optsEvalOnly o
                  then do
                    writePackage
                      packagePath
                      Package
                        { packageMode = mode
                        , packageStatus = PackageStatus_EvalOk
                        , packageName
                        , packageSeconds = 0
                        , packageVersion
                        , packageReason = ("instantiates for " <> runPkgsSet r <> " (not built)")
                        }
                    Text.putStrLn ("EVAL-OK " <> pkg)
                  else do
                    (brc, _, berr) <- runNixBuild o (optsSource o == SourceNixpkgs) targetArgs
                    end <- dateNow
                    let buildSeconds = fromIntegral (end - start)
                    writeUtf8 logPath berr
                    if brc == ExitSuccess
                      then do
                        writePackage
                          packagePath
                          Package
                            { packageMode = mode
                            , packageStatus = PackageStatus_Ok
                            , packageName
                            , packageSeconds = buildSeconds
                            , packageVersion
                            , packageReason = "builds"
                            }
                        Text.putStrLn ("BUILT   " <> pkg <> " (" <> tshow buildSeconds <> "s)")
                      else
                        if brc == ExitFailure 124 || brc == ExitFailure 137
                          then do
                            writePackage
                              packagePath
                              Package
                                { packageMode = mode
                                , packageStatus = PackageStatus_Timeout
                                , packageName
                                , packageSeconds = buildSeconds
                                , packageVersion
                                , packageReason = ("timed out after " <> tshow (optsTimeout o) <> "s")
                                }
                            Text.putStrLn ("TIMEOUT " <> pkg)
                          else do
                            let reason = classify berr
                            writePackage
                              packagePath
                              Package
                                { packageMode = mode
                                , packageStatus = PackageStatus_BuildFail
                                , packageName
                                , packageSeconds = buildSeconds
                                , packageVersion
                                , packageReason = reason
                                }
                            Text.putStrLn ("FAIL    " <> pkg <> ": " <> reason)
              _ -> do
                writePackage
                  packagePath
                  Package
                    { packageMode = mode
                    , packageStatus = PackageStatus_EvalFail
                    , packageName = "-"
                    , packageSeconds = secs
                    , packageVersion = "-"
                    , packageReason = "unexpected eval output"
                    }
                Text.putStrLn ("EVAL    " <> pkg)

dateNow :: IO Integer
dateNow = round . utcTimeToPOSIXSeconds <$> getCurrentTime

firstError :: Text -> Text
firstError err =
  let ls = filter (Text.isInfixOf "error:") (Text.lines err)
   in if null ls then "" else Text.strip (last ls)

shorten :: Int -> Text -> Text
shorten n s = if Text.length s <= n then s else Text.take (n - 1) s <> "..."

classify :: Text -> Text
classify err
  | has ["cannot execute binary file", "Exec format error"] = "build runs target-architecture code (Exec format error)"
  | has ["is not available on the requested hostPlatform", "is not supported on"] = "a dependency does not support this target"
  | has ["has an unfree license"] = "unfree package"
  | has ["hash mismatch in fixed-output derivation", "specified hash"] = "source fetch failed (hash mismatch)"
  | has ["Could not resolve host", "name resolution", "cannot download source from any mirror"] = "source download failed (no network in the build sandbox)"
  | has ["can not be used when making a shared object"] = "links shared objects that this package set cannot build"
  | has ["ld returned 1 exit status", "undefined reference to"] = "link failed"
  | has ["attribute", "missing"] = "evaluation failed: missing attribute"
  | has ["No space left on device"] = "out of disk space"
  | has ["infinite recursion encountered"] = "infinite recursion while instantiating the derivation"
  | has ["error: builder for"] = "build failed"
  | otherwise = "failed"
  where
    has pats = any (`Text.isInfixOf` err) pats

-- Markdown must stay free of terminal junk: drop ANSI/OSC sequences and
-- control characters (tab and newline survive) from everything we embed.
-- This is a character scanner, so it works on the unpacked text.
cleanText :: Text -> Text
cleanText = Text.pack . go . Text.unpack
  where
    go [] = []
    go ('\ESC' : '[' : rest) = go (dropCsi rest)
    go ('\ESC' : ']' : rest) = go (dropOsc rest)
    go ('\ESC' : _ : rest) = go rest
    go (c : rest)
      | c == '\n' || c == '\t' = c : go rest
      | fromEnum c < 0x20 || fromEnum c == 0x7f = go rest
      | otherwise = c : go rest
    dropCsi s = case dropWhile (\c -> not (c >= '@' && c <= '~')) s of
      [] -> []
      (_ : rest) -> rest
    dropOsc s = case break (\c -> c == '\a' || c == '\ESC') s of
      (_, '\a' : rest) -> rest
      (_, '\ESC' : '\\' : rest) -> rest
      _ -> []

-- The report is plain ASCII: transliterate the typography that Nix error
-- messages use, and replace any other non-ASCII character.
ascii :: Text -> Text
ascii = Text.concatMap t
  where
    t '\x2018' = "'"
    t '\x2019' = "'"
    t '\x201c' = "\""
    t '\x201d' = "\""
    t '\x00ab' = "\""
    t '\x00bb' = "\""
    t '\x2010' = "-"
    t '\x2011' = "-"
    t '\x2013' = "-"
    t '\x2014' = "-"
    t '\x2026' = "..."
    t c
      | fromEnum c < 128 = Text.singleton c
      | otherwise = "?"

-- Table cells additionally escape the pipe that would split the row.
mdCell :: Text -> Text
mdCell = Text.concatMap (\c -> if c == '|' then "\\|" else Text.singleton c) . cleanText

-- | Quote a string for Nix source.
nixString :: Text -> Text
nixString t = "\"" <> Text.concatMap esc t <> "\""
  where
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc c = Text.singleton c

-- | A Hydra jobset: one job per package, evaluated and built by Hydra.
writeJobset :: Run -> [Text] -> IO ()
writeJobset r pkgs = do
  let o = runOpts r
      (header, body) = case optsSource o of
        SourceForge ->
          ( [ "{"
            , "  forge ? builtins.getFlake \"" <> jobsetForgeRef r <> "\","
            , "  system ? \"" <> optsSystem o <> "\","
            , "}:"
            , "let"
            , "  packages = forge.packages.${system}.pkgs;"
            , "in"
            ]
          , "packages"
          )
        SourceNixpkgs ->
          ( [ "{"
            , "  nixpkgs ? <nixpkgs>,"
            , "  system ? \"" <> optsSystem o <> "\","
            , "  # Nixpkgs `crossSystem` spec of the target, eg. an entry of"
            , "  # `lib.systems.examples`; `null` builds natively, and"
            , "  # `isStatic = true` builds statically."
            , "  crossSystem ? (import nixpkgs { inherit system; }).lib.systems.examples."
                <> optsCross o
                <> (if optsStatic o then " // { isStatic = true; }" else "")
                <> ","
            , "}:"
            , "let"
            , "  pkgs = import nixpkgs { inherit system crossSystem; config.allowUnfree = true; };"
            , "in"
            ]
          , "pkgs"
          )
      jobs = ["  " <> nixString p <> " = " <> body <> "." <> nixString p <> ";" | p <- pkgs]
      sourceNote = case optsSource o of
        SourceForge -> "every package published in the forge's .#pkgs"
        SourceNixpkgs -> "every Nixpkgs package of team " <> optsTeam o
      doc =
        [ "# Generated by scripts/cross-report.hs - Hydra jobset"
        , "#"
        , case optsSource o of
            SourceForge ->
              "# Builds " <> sourceNote <> ", as that flake defines them (its"
                <> " target is whatever `forge.crossSystem` says)."
            SourceNixpkgs ->
              "# Builds " <> sourceNote <> " with `crossSystem = <crossSystem>`"
                <> " (default `lib.systems.examples." <> optsCross o
                <> (if optsStatic o then " // { isStatic = true; }" else "")
                <> "`)."
        , "#"
        , "#   hydra-eval-jobs " <> pathToText (runOutput r)
        , ""
        ]
  writeUtf8 (runOutput r) (Text.unlines (doc <> header <> ["{"] <> jobs <> ["}"]))
  Text.putStrLn ("Jobset written to " <> pathToText (runOutput r) <> " (" <> tshow (length pkgs) <> " jobs)")

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  o <- runSettingsParser version progDesc
  run o

run :: Opts -> IO ()
run o = do
  cwd <- getCurrentDirectory
  root <- findRoot cwd
  r <- mkRun root o
  createDirectoryIfMissing True (runDir r </> "logs")
  createDirectoryIfMissing True (runScanDir r)
  (skipped, broken, names) <- case optsSource o of
    SourceForge -> forgeListing r
    SourceNixpkgs -> (,,) 0 [] <$> nixpkgsListing r
  when (null names) $ dieWith "no packages to report on"
  forM_ (optsOnly o) $ \w ->
    unless (w `elem` names) $ dieWith ("unknown package: " <> w)
  targets <- case optsSource o of
    SourceForge -> targetNames r
    SourceNixpkgs -> pure names
  let want = if null (optsOnly o) then names else optsOnly o
  case optsFormat o of
    FormatJobset -> writeJobset r want
    FormatMarkdown -> do
      Text.putStrLn ("Evaluating " <> tshow (length want) <> " package(s) against " <> runPkgsSet r)
      runPool (optsJobs o) [checkPackage r targets w | w <- want]
      writeReport r skipped broken want

findRoot :: FilePath -> IO FilePath
findRoot cwd = do
  let guess = if takeFileName cwd == "scripts" then takeDirectory cwd else cwd
  isFlake <- doesFileExist (guess </> "flake.nix")
  pure (if isFlake then guess else cwd)

runPool :: Int -> [IO ()] -> IO ()
runPool n acts = do
  sem <- newQSem (max 1 n)
  vars <- forM acts $ \a -> do
    v <- newEmptyMVar
    _ <- forkIO $ (waitQSem sem >> a) `finally` (signalQSem sem >> putMVar v ())
    pure v
  mapM_ takeMVar vars

targetNames :: Run -> IO [Text]
targetNames r = do
  let ref = forgeRef r <> "#pkgs"
  (rc, out, err) <- runNixEvalRaw [ref, "--apply", "s: builtins.concatStringsSep \"\\n\" (builtins.attrNames s)"]
  case rc of
    ExitSuccess -> pure (filter (not . Text.null) (Text.lines out))
    _ -> dieWith ("the flake does not expose " <> ref <> ":\n" <> err)

dieWith :: Text -> IO a
dieWith msg = Text.hPutStrLn stderr ("error: " <> msg) >> ioError (userError (Text.unpack msg))

nixpkgsExpr :: Run -> Text -> Text
nixpkgsExpr r p =
  "let f = builtins.getFlake \"path:"
    <> pathToText (runRoot r)
    <> "\";"
    <> " p = import f.inputs.nixpkgs { system = \""
    <> optsSystem (runOpts r)
    <> "\"; config.allowUnfree = true; };"
    <> " in p."
    <> runTargetExpr r
    <> "."
    <> p

writeReport :: Run -> Int -> [Text] -> [Text] -> IO ()
writeReport r skipped broken pkgs = do
  -- Whole seconds, as `date -u +%Y-%m-%dT%H:%M:%SZ` gave.
  secs <- dateNow
  let generated = Text.pack (iso8601Show (posixSecondsToUTCTime (fromInteger secs)))
  pairs <- fmap (mapMaybe id) $ forM (sort pkgs) $ \p -> do
    m <- readRecord (runDir r </> Text.unpack p <> ".json")
    pure (fmap ((,) p) m)
  logs <- forM pairs $ \(p, _) -> do
    let f = runDir r </> "logs" </> Text.unpack p <> ".log"
    e <- doesFileExist f
    if e then Text.lines <$> Text.readFile f else pure []
  let o = runOpts r
      recs = pairs
      count st = length [() | (_, c) <- recs, packageStatus c == st]
      ok = count PackageStatus_Ok
      eok = count PackageStatus_EvalOk
      efail = count PackageStatus_EvalFail
      bfail = count PackageStatus_BuildFail
      tout = count PackageStatus_Timeout
      total = length recs
      label st = case st of
        PackageStatus_Ok -> "yes"
        PackageStatus_EvalOk -> "instantiates"
        PackageStatus_EvalFail -> "no (eval)"
        PackageStatus_BuildFail -> "no (build)"
        PackageStatus_Timeout -> "no (timeout)"
      reproduce p = case optsSource o of
        SourceForge -> "nix build '" <> pkgTarget r p <> "'"
        SourceNixpkgs -> "nix build --impure --expr '" <> pkgTarget r p <> "'"
      evalOnlyCmd p = case optsSource o of
        SourceForge -> "nix eval --raw '" <> pkgTarget r p <> ".drvPath'"
        SourceNixpkgs -> "nix eval --impure --raw --expr '" <> pkgTarget r p <> ".drvPath'"
      failures = [(p, c) | (p, c) <- recs, packageStatus c `notElem` [PackageStatus_Ok, PackageStatus_EvalOk]]
      header =
        [ "<!-- generated by scripts/cross-report.hs -->"
        , ""
        , "# " <> runTitle r <> " report - " <> sourceLabel r
        , ""
        , "| | |"
        , "|---|---|"
        , "| Generated | `" <> generated <> "` |"
        , "| ngi-forge revision | `" <> runForgeRev r <> "` |"
        , "| nixpkgs revision | `" <> runNixpkgsRev r <> "` |"
        , "| Build platform | `" <> optsSystem o <> "` |"
        , "| Target package set | `" <> runPkgsSet r <> "` |"
        ]
          <> ( if optsSource o == SourceForge
                then
                  ["| Skipped | " <> tshow skipped <> " re-exported from Nixpkgs (`identity` builder) |"]
                    <> ( if null broken then
                           []
                         else
                           [ "| Disabled | "
                               <> tshow (length broken)
                               <> " marked `broken` (not published, not built) |"
                           ]
                       )
                else ["| Team | `" <> optsTeam o <> "` (`lib.teams." <> optsTeam o <> "`) |"]
             )
          <> ["| Mode | " <> (if optsEvalOnly o then "evaluation only - packages were **not** built" else "evaluate + `nix build`") <> " |"]
          <> (if null (optsOnly o) then [] else ["| Selection | `--only " <> Text.intercalate "," (optsOnly o) <> "` |"])
          <> [""]
      summary =
        [ "## Summary"
        , ""
        , "| Result | Packages |"
        , "|---|---:|"
        , "| yes (builds) | " <> tshow ok <> " |"
        , "| no (build) | " <> tshow bfail <> " |"
        , "| no (eval) | " <> tshow efail <> " |"
        , "| no (timeout) | " <> tshow tout <> " |"
        ]
          <> (if optsEvalOnly o then ["| untested (not built) | " <> tshow eok <> " |"] else [])
          <> ["| **total** | **" <> tshow total <> "** |", ""]
      table =
        [ "## Packages"
        , ""
        , "| Package | Version | Supported | Reason |"
        , "|---|---|---|---|"
        ]
          <> [ "| `" <> p <> "` | `" <> (if Text.null (packageVersion c) then "-" else packageVersion c) <> "` | "
                 <> label (packageStatus c)
                 <> " | "
                 <> mdCell (packageReason c)
                 <> " |"
             | (p, c) <- recs
             ]
          <> [""]
      repro =
        [ "## Reproducing"
        , ""
        , "```bash"
        , reproduce "<pkg>"
        , evalOnlyCmd "<pkg>"
        , "```"
        , ""
        ]
      details =
        if null failures
          then []
          else
            ["## Failure details", ""]
              <> concat
                [ [ "<details>"
                  , "<summary><a id=\"pkg-" <> p <> "\"></a><code>" <> p <> "</code> - " <> cleanText (packageReason c) <> "</summary>"
                  , ""
                  , "```"
                  ]
                    <> map cleanText (takeLast 25 (logs !! idxFor p))
                    <> ["```", "", "```bash", reproduce p, evalOnlyCmd p, "```", "", "</details>", ""]
                | (p, c) <- failures
                ]
      idxFor p = length (takeWhile (\(q, _) -> q /= p) recs)
      caveats =
        [ "## Method and caveats"
        , ""
        , "- Generated by `scripts/cross-report.hs`."
        , "- Results are cached as JSON under `<cache>/<nixpkgs rev>/...`; `--force` recomputes them."
        , "- " <> (if optsEvalOnly o then "This run did not build anything; evaluation only proves that the derivation can be instantiated." else "Builds ran on " <> optsSystem o <> "; no target binaries were executed.")
        , "- Packages whose build runs target binaries fail with `Exec format error`; that is a real cross-compilation defect."
        , ""
        ]
      disabled =
        if null broken
          then []
          else
            [ ""
            , "## Disabled packages"
            , ""
            , "Marked `broken` by the flake: neither published nor built."
            , ""
            ]
            <> ["- `" <> n <> "`" | n <- broken]
            <> [ "" ]
  writeUtf8 (runOutput r) (ascii (Text.unlines (header <> summary <> table <> disabled <> repro <> details <> caveats)))
  Text.putStrLn
    ( "\nReport written to "
        <> pathToText (runOutput r)
        <> " ("
        <> tshow total
        <> " packages: "
        <> tshow ok
        <> " ok, "
        <> tshow bfail
        <> " build-fail, "
        <> tshow efail
        <> " eval-fail, "
        <> tshow tout
        <> " timeout)"
    )

sourceLabel :: Run -> Text
sourceLabel r = case optsSource (runOpts r) of
  SourceForge -> "`" <> forgeRef r <> "` `.#pkgs`"
  SourceNixpkgs -> "Nixpkgs packages of team `" <> optsTeam (runOpts r) <> "`"

takeLast :: Int -> [Text] -> [Text]
takeLast n xs = drop (max 0 (length xs - n)) xs
