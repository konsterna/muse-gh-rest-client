{-# LANGUAGE OverloadedStrings #-}

-- | CLI shell for the GitHub REST client (custom.gh-rest connector).
--
-- > gh-rest-client --version
-- > gh-rest-client repo --repo owner/repo
-- > gh-rest-client get-file --repo owner/repo --path docs/a.md [--ref dev]
-- > gh-rest-client list-issues --repo owner/repo [--state open|closed|all]
-- > gh-rest-client create-issue --repo owner/repo --arguments-file issue.json
-- > gh-rest-client list-pulls --repo owner/repo [--state ...]
-- > gh-rest-client create-pull --repo owner/repo --arguments-file pull.json
-- > gh-rest-client create-branch --repo owner/repo --branch NAME --from REF-OR-SHA
-- > gh-rest-client push-files --repo owner/repo --branch NAME --message MSG --manifest manifest.json
-- > gh-rest-client list-runs --repo owner/repo
-- > gh-rest-client run-logs --repo owner/repo --run ID [--failed-only]
-- > gh-rest-client job-logs --repo owner/repo --job ID [--failed-only]
-- > gh-rest-client close-pull --repo owner/repo --number N
-- > gh-rest-client update-pull --repo owner/repo --number N --arguments-file pull-update.json
-- > gh-rest-client delete-branch --repo owner/repo --branch NAME
-- > gh-rest-client create-release --repo owner/repo --arguments-file release.json
-- > gh-rest-client list-releases --repo owner/repo
-- > gh-rest-client list-release-assets --repo owner/repo --release ID
--
-- The repository is resolved through the token registry
-- (default: ~/workspace/custom-connectors/custom.gh-rest/tokens.json,
-- override with GH_REST_REGISTRY). An unregistered repository, or
-- one whose token is not verified, is refused before any credential
-- fetch or network call. Exit codes: 0 success (result JSON on
-- stdout; get-file writes the raw file bytes), 1 operational failure,
-- 2 usage error (including registry refusals).
module Main (main) where

import Control.Exception (IOException, try)
import Data.Aeson (Value, eitherDecodeStrict, encode)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (getHomeDirectory)
import System.Environment (getArgs, getProgName, lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (takeDirectory, (</>))
import System.IO (hPutStrLn, stderr)

import GhRest.Client
  ( HttpDownload,
    HttpSend,
    ResolvedFile (..),
    closePull,
    createBranch,
    createIssue,
    createPull,
    createRelease,
    deleteBranch,
    getFileBytes,
    getRepo,
    jobLogs,
    listIssues,
    listPulls,
    listReleaseAssets,
    listReleases,
    listRuns,
    pushFiles,
    updatePull,
    runLogs,
  )
import GhRest.Core
  ( ListState (..),
    ManifestEntry (..),
    parseIssueDraft,
    parseListState,
    parseManifest,
    parsePullDraft,
    parsePullUpdate,
    parseRefSource,
    parseReleaseDraft,
  )
import GhRest.Credential (fetchBearerSurrogate)
import GhRest.Error (ClientError (..), renderError)
import GhRest.Registry
  ( Registry,
    RepoRef,
    TokenEntry (..),
    lookupToken,
    mkRepoRef,
    parseRegistry,
  )
import GhRest.Transport (newHttpDownload, newHttpSend)
import GhRest.Version (versionString)
import qualified Paths_gh_rest_client

-- ---------------------------------------------------------------------------
-- Commands

data Command
  = RepoCmd RepoRef
  | GetFileCmd RepoRef Text (Maybe Text)
  | ListIssuesCmd RepoRef ListState
  | CreateIssueCmd RepoRef FilePath
  | ListPullsCmd RepoRef ListState
  | CreatePullCmd RepoRef FilePath
  | CreateBranchCmd RepoRef Text Text
  | PushFilesCmd RepoRef Text Text FilePath
  | ListRunsCmd RepoRef
  | RunLogsCmd RepoRef Int Bool
  | JobLogsCmd RepoRef Int Bool
  | ClosePullCmd RepoRef Int
  | UpdatePullCmd RepoRef Int FilePath
  | DeleteBranchCmd RepoRef Text
  | CreateReleaseCmd RepoRef FilePath
  | ListReleasesCmd RepoRef
  | ListReleaseAssetsCmd RepoRef Int

-- ---------------------------------------------------------------------------
-- Argument parsing (hand-rolled, argparse-shaped errors)

type Args = [(String, String)]

parseFlags :: [String] -> Either String Args
parseFlags args = case args of
  [] -> Right []
  (flag : value : rest)
    | take 2 flag == "--" -> ((flag, value) :) <$> parseFlags rest
  _ -> Left ("unrecognized arguments: " ++ unwords args)

flagValue :: Args -> String -> Either String String
flagValue args name = case lookup name args of
  Just value -> Right value
  Nothing -> Left ("the following arguments are required: " ++ name)

optionalFlag :: Args -> String -> Maybe String
optionalFlag args name = lookup name args

intArg :: Args -> String -> Either String Int
intArg args name = do
  raw <- flagValue args name
  case reads raw of
    [(n, "")] -> Right n
    _ -> Left ("argument " ++ name ++ ": invalid integer value: '" ++ raw ++ "'")

repoArg :: Args -> Either String RepoRef
repoArg args = do
  raw <- flagValue args "--repo"
  case mkRepoRef (T.pack raw) of
    Right ref -> Right ref
    Left err -> Left (T.unpack (renderError err))

stateArg :: Args -> Either String ListState
stateArg args = case optionalFlag args "--state" of
  Nothing -> Right StateOpen
  Just raw -> case parseListState (T.pack raw) of
    Right state -> Right state
    Left err -> Left (T.unpack (renderError err))

parseCommand :: [String] -> Either String Command
parseCommand args = case args of
  [] -> Left "the following arguments are required: command"
  (name : rest) -> do
    let failedOnly = "--failed-only" `elem` rest
    flags <- parseFlags (filter (/= "--failed-only") rest)
    case name of
      "repo" -> RepoCmd <$> repoArg flags
      "get-file" ->
        GetFileCmd
          <$> repoArg flags
          <*> (T.pack <$> flagValue flags "--path")
          <*> pure (T.pack <$> optionalFlag flags "--ref")
      "list-issues" -> ListIssuesCmd <$> repoArg flags <*> stateArg flags
      "create-issue" -> CreateIssueCmd <$> repoArg flags <*> flagValue flags "--arguments-file"
      "list-pulls" -> ListPullsCmd <$> repoArg flags <*> stateArg flags
      "create-pull" -> CreatePullCmd <$> repoArg flags <*> flagValue flags "--arguments-file"
      "create-branch" ->
        CreateBranchCmd
          <$> repoArg flags
          <*> (T.pack <$> flagValue flags "--branch")
          <*> (T.pack <$> flagValue flags "--from")
      "push-files" ->
        PushFilesCmd
          <$> repoArg flags
          <*> (T.pack <$> flagValue flags "--branch")
          <*> (T.pack <$> flagValue flags "--message")
          <*> flagValue flags "--manifest"
      "list-runs" -> ListRunsCmd <$> repoArg flags
      "run-logs" -> RunLogsCmd <$> repoArg flags <*> intArg flags "--run" <*> pure failedOnly
      "job-logs" -> JobLogsCmd <$> repoArg flags <*> intArg flags "--job" <*> pure failedOnly
      "close-pull" -> ClosePullCmd <$> repoArg flags <*> intArg flags "--number"
      "update-pull" -> do
        raw <- flagValue flags "--number"
        case reads raw of
          [(n, "")] ->
            UpdatePullCmd
              <$> repoArg flags
              <*> pure n
              <*> flagValue flags "--arguments-file"
          _ -> Left ("argument --number: invalid integer value: '" ++ raw ++ "'")
      "delete-branch" ->
        DeleteBranchCmd <$> repoArg flags <*> (T.pack <$> flagValue flags "--branch")
      "create-release" -> CreateReleaseCmd <$> repoArg flags <*> flagValue flags "--arguments-file"
      "list-releases" -> ListReleasesCmd <$> repoArg flags
      "list-release-assets" -> do
        raw <- flagValue flags "--release"
        case reads raw of
          [(n, "")] -> ListReleaseAssetsCmd <$> repoArg flags <*> pure n
          _ -> Left ("argument --release: invalid integer value: '" ++ raw ++ "'")
      other ->
        Left
          ( "argument command: invalid choice: '"
              ++ other
              ++ "' (choose from 'repo', 'get-file', 'list-issues', 'create-issue', \
                 \'list-pulls', 'create-pull', 'create-branch', 'push-files', \
                 \'list-runs', 'run-logs', 'job-logs', 'close-pull', 'update-pull', \
                 \'delete-branch', 'create-release', 'list-releases', 'list-release-assets')"
          )

commandRepo :: Command -> RepoRef
commandRepo cmd = case cmd of
  RepoCmd ref -> ref
  GetFileCmd ref _ _ -> ref
  ListIssuesCmd ref _ -> ref
  CreateIssueCmd ref _ -> ref
  ListPullsCmd ref _ -> ref
  CreatePullCmd ref _ -> ref
  CreateBranchCmd ref _ _ -> ref
  PushFilesCmd ref _ _ _ -> ref
  ListRunsCmd ref -> ref
  RunLogsCmd ref _ _ -> ref
  JobLogsCmd ref _ _ -> ref
  ClosePullCmd ref _ -> ref
  UpdatePullCmd ref _ _ -> ref
  DeleteBranchCmd ref _ -> ref
  CreateReleaseCmd ref _ -> ref
  ListReleasesCmd ref -> ref
  ListReleaseAssetsCmd ref _ -> ref

-- ---------------------------------------------------------------------------
-- IO helpers

readFileBytes :: FilePath -> IO (Either ClientError BS.ByteString)
readFileBytes path = do
  attempted <- try (BS.readFile path)
  pure $ case attempted of
    Left err -> Left (UsageProblem (T.pack (show (err :: IOException))))
    Right bytes -> Right bytes

readJsonFile :: FilePath -> IO (Either ClientError Value)
readJsonFile path = do
  bytes <- readFileBytes path
  pure $ case bytes of
    Left err -> Left err
    Right raw -> case eitherDecodeStrict raw of
      Left _ -> Left (ParseProblem (T.pack path <> " was not JSON"))
      Right value -> Right value

registryPath :: IO FilePath
registryPath = do
  fromEnv <- lookupEnv "GH_REST_REGISTRY"
  case fromEnv of
    Just path -> pure path
    Nothing -> do
      home <- getHomeDirectory
      pure (home </> "workspace/custom-connectors/custom.gh-rest/tokens.json")

loadRegistry :: IO (Either ClientError Registry)
loadRegistry = do
  path <- registryPath
  bytes <- readFileBytes path
  pure (bytes >>= parseRegistry)

-- ---------------------------------------------------------------------------
-- Execution

printJson :: Value -> IO ()
printJson value = BL.putStr (encode value) >> putStrLn ""

failWith :: ClientError -> IO a
failWith err = do
  hPutStrLn stderr ("error: " ++ T.unpack (renderError err))
  exitWith (exitCodeFor err)

exitCodeFor :: ClientError -> ExitCode
exitCodeFor err = case err of
  UsageProblem _ -> ExitFailure 2
  RegistryProblem _ -> ExitFailure 2
  _ -> ExitFailure 1

runCommand :: HttpSend -> HttpDownload -> Text -> Command -> IO ()
runCommand send download surrogate cmd = case cmd of
  RepoCmd ref -> getRepo send surrogate ref >>= finish
  GetFileCmd ref path maybeRef -> do
    result <- getFileBytes send surrogate ref path maybeRef
    case result of
      Left err -> failWith err
      Right bytes -> BS.putStr bytes
  ListIssuesCmd ref state -> listIssues send surrogate ref state >>= finish
  CreateIssueCmd ref file -> do
    parsed <- readJsonFile file
    case parsed >>= parseIssueDraft of
      Left err -> failWith err
      Right draft -> createIssue send surrogate ref draft >>= finish
  ListPullsCmd ref state -> listPulls send surrogate ref state >>= finish
  CreatePullCmd ref file -> do
    parsed <- readJsonFile file
    case parsed >>= parsePullDraft of
      Left err -> failWith err
      Right draft -> createPull send surrogate ref draft >>= finish
  CreateBranchCmd ref branch from ->
    createBranch send surrogate ref branch (parseRefSource from) >>= finish
  PushFilesCmd ref branch message manifestFile -> do
    result <- preparePush manifestFile
    case result of
      Left err -> failWith err
      Right (files, deletes) ->
        pushFiles send surrogate ref branch message files deletes >>= finish
  ListRunsCmd ref -> listRuns send surrogate ref >>= finish
  RunLogsCmd ref runId failedOnly ->
    runLogs download send surrogate ref runId failedOnly >>= finishBytes
  JobLogsCmd ref jobId failedOnly ->
    jobLogs download send surrogate ref jobId failedOnly >>= finishBytes
  ClosePullCmd ref number -> closePull send surrogate ref number >>= finish
  UpdatePullCmd ref number file -> do
    parsed <- readJsonFile file
    case parsed >>= parsePullUpdate of
      Left err -> failWith err
      Right update -> updatePull send surrogate ref number update >>= finish
  DeleteBranchCmd ref branch -> deleteBranch send surrogate ref branch >>= finish
  CreateReleaseCmd ref file -> do
    parsed <- readJsonFile file
    case parsed >>= parseReleaseDraft of
      Left err -> failWith err
      Right draft -> createRelease send surrogate ref draft >>= finish
  ListReleasesCmd ref -> listReleases send surrogate ref >>= finish
  ListReleaseAssetsCmd ref releaseId ->
    listReleaseAssets send surrogate ref releaseId >>= finish
  where
    finish result = case result of
      Left err -> failWith err
      Right value -> printJson value
    finishBytes result = case result of
      Left err -> failWith err
      Right bytes -> BS.putStr bytes

-- | Read the manifest and the local files it names. Content files
-- are resolved relative to the manifest's directory.
preparePush :: FilePath -> IO (Either ClientError ([ResolvedFile], [Text]))
preparePush manifestFile = do
  bytes <- readFileBytes manifestFile
  case bytes >>= parseManifest of
    Left err -> pure (Left err)
    Right entries -> go entries [] []
  where
    baseDir = takeDirectory manifestFile
    go [] files deletes = pure (Right (reverse files, reverse deletes))
    go (entry : rest) files deletes = case entry of
      DeleteFileEntry path -> go rest files (path : deletes)
      AddFileEntry path contentFile -> do
        content <- readFileBytes (baseDir </> contentFile)
        case content of
          Left err -> pure (Left err)
          Right bytes -> go rest (ResolvedFile path bytes : files) deletes

-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  args <- getArgs
  case args of
    ("--version" : _) -> putStrLn (versionString Paths_gh_rest_client.version)
    _ -> dispatch args

-- | Run one of the repository commands. @--version@ is handled in
-- 'main' before this point, so it never touches the registry, a
-- credential, or the network.
dispatch :: [String] -> IO ()
dispatch args = case parseCommand args of
  Left problem -> do
    prog <- getProgName
    hPutStrLn stderr (prog ++ ": error: " ++ problem)
    exitWith (ExitFailure 2)
  Right cmd -> do
      registryResult <- loadRegistry
      case registryResult of
        Left err -> failWith err
        Right registry -> case lookupToken registry (commandRepo cmd) of
          Left err -> failWith err
          Right entry -> do
            surrogateResult <- fetchBearerSurrogate (teVaultProvider entry)
            case surrogateResult of
              Left err -> failWith err
              Right surrogate -> do
                send <- newHttpSend
                download <- newHttpDownload
                runCommand send download surrogate cmd
