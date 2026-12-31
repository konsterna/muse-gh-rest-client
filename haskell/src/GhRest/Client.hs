{-# LANGUAGE OverloadedStrings #-}

-- | Client orchestration: pure request builders from "GhRest.Core"
-- executed over an injected 'HttpSend' transport. The transport is a
-- parameter everywhere, so tests drive the whole client over a
-- scripted fake.
--
-- The second argument of every operation is the vault surrogate for
-- the repository's own token (see "GhRest.Credential"); callers
-- resolve it from the registry entry for exactly that repository.
module GhRest.Client
  ( HttpSend,
    HttpDownload,
    runRaw,
    runJson,
    downloadBytes,
    runLogs,
    jobLogs,
    getRepo,
    getFileBytes,
    listIssues,
    createIssue,
    listPulls,
    createPull,
    listRuns,
    createBranch,
    deleteBranch,
    closePull,
    updatePull,
    createRelease,
    listReleases,
    listReleaseAssets,
    ResolvedFile (..),
    pushFiles,
  )
where

import Data.Aeson (Value (..), eitherDecodeStrict, object, (.=))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)

import GhRest.Core
  ( IssueDraft,
    ListState,
    Method (..),
    PullDraft,
    PullUpdate,
    RefSource (..),
    ReleaseDraft,
    RequestSpec (..),
    TreeEntry (..),
    branchRefRequest,
    closePullRequest,
    commitRequest,
    createBlobRequest,
    createCommitRequest,
    createIssueRequest,
    createPullRequest,
    createRefRequest,
    createReleaseRequest,
    createTreeRequest,
    decodeContentsResponse,
    deleteRefRequest,
    fileContentsRequest,
    listIssuesRequest,
    listPullsRequest,
    listReleaseAssetsRequest,
    listReleasesRequest,
    jobLogsRequest,
    jobRequest,
    listRunsRequest,
    runJobsRequest,
    runLogsRequest,
    parseCommitTreeSha,
    parseCreatedSha,
    parseObjectSha,
    repoRequest,
    resolveRefRequest,
    updatePullRequest,
    updateRefRequest,
    withBearerAuth,
  )
import GhRest.Error (ClientError (..))
import GhRest.Logs
  ( LogPayload (..),
    classifyPayload,
    jobRunId,
    parseJob,
    parseRunJobs,
    renderEntries,
    selectFailedEntries,
    selectJobFailedEntries,
    selectPrintableEntries,
  )
import GhRest.Registry (RepoRef)

-- | One HTTP exchange: request in, (status, body) out, or a
-- transport-level error. Implemented by "GhRest.Transport" live and
-- by fakes in tests.
type HttpSend = RequestSpec -> IO (Either ClientError (Int, ByteString))

-- ---------------------------------------------------------------------------
-- Execution primitives

-- | Send a request with the Bearer surrogate attached. A non-2xx
-- status becomes an 'HttpProblem' carrying an excerpt of GitHub's
-- error body (GitHub error bodies never echo credentials).
runRaw :: HttpSend -> Text -> RequestSpec -> IO (Either ClientError ByteString)
runRaw send surrogate spec = do
  result <- send (withBearerAuth surrogate spec)
  pure $ case result of
    Left err -> Left err
    Right (status, body)
      | status >= 200 && status < 300 -> Right body
      | otherwise ->
          Left
            ( HttpProblem
                status
                (T.strip (TE.decodeUtf8With lenientDecode (BS.take 500 body)))
            )

-- | 'runRaw' plus JSON decoding of the response body. An empty body
-- (e.g. a 204) decodes to an empty object.
runJson :: HttpSend -> Text -> RequestSpec -> IO (Either ClientError Value)
runJson send surrogate spec = do
  result <- runRaw send surrogate spec
  pure $ case result of
    Left err -> Left err
    Right body
      | BS.null (BS.filter (not . isSpaceByte) body) -> Right (Object mempty)
      | otherwise -> case eitherDecodeStrict body of
          Left _ -> Left (ParseProblem "response body was not JSON")
          Right value -> Right value
  where
    isSpaceByte w = w == 32 || w == 10 || w == 13 || w == 9

-- ---------------------------------------------------------------------------
-- Downloads with redirect following (Actions logs)
--
-- The logs endpoints answer a redirect to a signed download URL on
-- another host. The download transport never follows redirects
-- itself; this orchestration does, hop by hop, and only the FIRST
-- request carries the Bearer surrogate. The signed URL must be
-- fetched with no Authorization header at all: it is already
-- authenticated by its signature, and the surrogate swap is only
-- defined for api.github.com.

-- | One HTTP exchange for a download: request in, (status,
-- response headers, body) out. Redirects are reported, not
-- followed. Implemented by "GhRest.Transport" live and by fakes in
-- tests.
type HttpDownload =
  RequestSpec -> IO (Either ClientError (Int, [(ByteString, ByteString)], ByteString))

-- | The most redirect hops a download may take after the initial
-- API request (the API redirect plus any storage-side hops).
maxDownloadRedirects :: Int
maxDownloadRedirects = 5

isRedirectStatus :: Int -> Bool
isRedirectStatus status = status `elem` [301, 302, 303, 307, 308]

lookupLocation :: [(ByteString, ByteString)] -> Maybe Text
lookupLocation headers = case filter isLocation headers of
  ((_, value) : _) -> Just (TE.decodeUtf8With lenientDecode value)
  [] -> Nothing
  where
    isLocation (name, _) = BS.map lowerByte name == "location"
    lowerByte w
      | w >= 65 && w <= 90 = w + 32
      | otherwise = w

httpExcerpt :: ByteString -> Text
httpExcerpt body = T.strip (TE.decodeUtf8With lenientDecode (BS.take 500 body))

-- | GET a URL whose response may redirect: send the first request
-- with the Bearer surrogate attached, then follow redirects with
-- bare requests (no headers at all) up to 'maxDownloadRedirects'
-- hops. A 2xx body is the result.
downloadBytes :: HttpDownload -> Text -> RequestSpec -> IO (Either ClientError ByteString)
downloadBytes download surrogate spec = do
  first <- download (withBearerAuth surrogate spec)
  case first of
    Left err -> pure (Left err)
    Right (status, headers, body)
      | status >= 200 && status < 300 -> pure (Right body)
      | isRedirectStatus status -> case lookupLocation headers of
          Just location -> followRedirect download location maxDownloadRedirects
          Nothing -> pure (Left (HttpProblem status "redirect response had no Location header"))
      | otherwise -> pure (Left (HttpProblem status (httpExcerpt body)))

followRedirect :: HttpDownload -> Text -> Int -> IO (Either ClientError ByteString)
followRedirect download location hopsLeft
  | hopsLeft <= 0 = pure (Left (TransportProblem "download exceeded the redirect limit"))
  | otherwise = do
      result <- download (RequestSpec Get location [] BS.empty)
      case result of
        Left err -> pure (Left err)
        Right (status, headers, body)
          | status >= 200 && status < 300 -> pure (Right body)
          | isRedirectStatus status -> case lookupLocation headers of
              Just next -> followRedirect download next (hopsLeft - 1)
              Nothing -> pure (Left (HttpProblem status "redirect response had no Location header"))
          | otherwise -> pure (Left (HttpProblem status (httpExcerpt body)))

-- | Download one run's logs and render them for stdout. With
-- @failedOnly@, only the failed steps' files are rendered (the
-- failed set comes from the run's jobs response).
runLogs ::
  HttpDownload ->
  HttpSend ->
  Text ->
  RepoRef ->
  Int ->
  Bool ->
  IO (Either ClientError ByteString)
runLogs download send surrogate ref runId failedOnly = do
  downloaded <- downloadBytes download surrogate (runLogsRequest ref runId)
  case downloaded of
    Left err -> pure (Left err)
    Right bytes -> case classifyPayload bytes of
      Left err -> pure (Left err)
      Right (TextPayload _) ->
        pure (Left (ParseProblem "run logs payload was not a zip archive"))
      Right (ZipPayload entries)
        | not failedOnly ->
            pure (Right (renderEntries (selectPrintableEntries entries)))
        | otherwise -> do
            jobsResult <- runJson send surrogate (runJobsRequest ref runId)
            pure $ case jobsResult of
              Left err -> Left err
              Right value -> case parseRunJobs value of
                Left err -> Left err
                Right jobs -> Right (renderEntries (selectFailedEntries jobs entries))

-- | Download one job's logs and render them for stdout. Plain mode
-- prints the job's own text log as served. With @failedOnly@, the
-- job's failed steps are selected out of its run's ZIP instead:
-- the plain-text job log has no reliable per-step boundaries, while
-- the ZIP has one file per step.
jobLogs ::
  HttpDownload ->
  HttpSend ->
  Text ->
  RepoRef ->
  Int ->
  Bool ->
  IO (Either ClientError ByteString)
jobLogs download send surrogate ref jobId failedOnly
  | not failedOnly = do
      downloaded <- downloadBytes download surrogate (jobLogsRequest ref jobId)
      pure $ case downloaded >>= classifyPayload of
        Left err -> Left err
        Right (TextPayload text) -> Right text
        Right (ZipPayload entries) ->
          Right (renderEntries (selectPrintableEntries entries))
  | otherwise = do
      jobResult <- runJson send surrogate (jobRequest ref jobId)
      case jobResult of
        Left err -> pure (Left err)
        Right value -> case parseJob value of
          Left err -> pure (Left err)
          Right job -> do
            downloaded <-
              downloadBytes download surrogate (runLogsRequest ref (jobRunId job))
            pure $ case downloaded >>= classifyPayload of
              Left err -> Left err
              Right (ZipPayload entries) ->
                Right (renderEntries (selectJobFailedEntries job entries))
              Right (TextPayload _) ->
                Left (ParseProblem "run logs payload was not a zip archive")

-- ---------------------------------------------------------------------------
-- Simple operations

getRepo :: HttpSend -> Text -> RepoRef -> IO (Either ClientError Value)
getRepo send surrogate ref = runJson send surrogate (repoRequest ref)

getFileBytes :: HttpSend -> Text -> RepoRef -> Text -> Maybe Text -> IO (Either ClientError ByteString)
getFileBytes send surrogate ref path maybeRef = do
  result <- runRaw send surrogate (fileContentsRequest ref path maybeRef)
  pure (result >>= decodeContentsResponse)

listIssues :: HttpSend -> Text -> RepoRef -> ListState -> IO (Either ClientError Value)
listIssues send surrogate ref state = runJson send surrogate (listIssuesRequest ref state)

createIssue :: HttpSend -> Text -> RepoRef -> IssueDraft -> IO (Either ClientError Value)
createIssue send surrogate ref draft = runJson send surrogate (createIssueRequest ref draft)

listPulls :: HttpSend -> Text -> RepoRef -> ListState -> IO (Either ClientError Value)
listPulls send surrogate ref state = runJson send surrogate (listPullsRequest ref state)

createPull :: HttpSend -> Text -> RepoRef -> PullDraft -> IO (Either ClientError Value)
createPull send surrogate ref draft = runJson send surrogate (createPullRequest ref draft)

listRuns :: HttpSend -> Text -> RepoRef -> IO (Either ClientError Value)
listRuns send surrogate ref = runJson send surrogate (listRunsRequest ref)

closePull :: HttpSend -> Text -> RepoRef -> Int -> IO (Either ClientError Value)
closePull send surrogate ref number = runJson send surrogate (closePullRequest ref number)

updatePull :: HttpSend -> Text -> RepoRef -> Int -> PullUpdate -> IO (Either ClientError Value)
updatePull send surrogate ref number update =
  runJson send surrogate (updatePullRequest ref number update)

createRelease :: HttpSend -> Text -> RepoRef -> ReleaseDraft -> IO (Either ClientError Value)
createRelease send surrogate ref draft = runJson send surrogate (createReleaseRequest ref draft)

listReleases :: HttpSend -> Text -> RepoRef -> IO (Either ClientError Value)
listReleases send surrogate ref = runJson send surrogate (listReleasesRequest ref)

listReleaseAssets :: HttpSend -> Text -> RepoRef -> Int -> IO (Either ClientError Value)
listReleaseAssets send surrogate ref releaseId =
  runJson send surrogate (listReleaseAssetsRequest ref releaseId)

deleteBranch :: HttpSend -> Text -> RepoRef -> Text -> IO (Either ClientError Value)
deleteBranch send surrogate ref branch = do
  result <- runJson send surrogate (deleteRefRequest ref branch)
  pure $ case result of
    Left err -> Left err
    Right _ -> Right (object ["deleted_branch" .= branch])

-- ---------------------------------------------------------------------------
-- Branch creation

createBranch :: HttpSend -> Text -> RepoRef -> Text -> RefSource -> IO (Either ClientError Value)
createBranch send surrogate ref branch source = do
  resolved <- case source of
    FromSha sha -> pure (Right sha)
    FromBranch from -> do
      body <- runRaw send surrogate (resolveRefRequest ref from)
      pure (body >>= parseObjectSha)
  case resolved of
    Left err -> pure (Left err)
    Right sha -> runJson send surrogate (createRefRequest ref branch sha)

-- ---------------------------------------------------------------------------
-- push-files: one commit on top of a branch, via the Git Data API.
--
--   GET  branch ref        -> head commit SHA
--   GET  commit            -> base tree SHA
--   POST blob   (per file) -> blob SHAs
--   POST tree   (base_tree + entries; a deletion is an entry with
--                a null sha)
--   POST commit (tree + parent)
--   PATCH ref   (non-force update)
--
-- Any failure stops the sequence; the ref is only moved by the last
-- step, so a failed push leaves the branch untouched.

data ResolvedFile = ResolvedFile
  { rfPath :: Text,
    rfContent :: ByteString
  }
  deriving (Eq, Show)

pushFiles ::
  HttpSend ->
  Text ->
  RepoRef ->
  -- | branch
  Text ->
  -- | commit message
  Text ->
  [ResolvedFile] ->
  -- | paths to delete
  [Text] ->
  IO (Either ClientError Value)
pushFiles send surrogate ref branch message files deletePaths =
  runEitherIO $ do
    headBody <- lift (runRaw send surrogate (branchRefRequest ref branch))
    parentSha <- pureE (parseObjectSha headBody)
    commitBody <- lift (runRaw send surrogate (commitRequest ref parentSha))
    baseTree <- pureE (parseCommitTreeSha commitBody)
    blobShas <- mapM (lift . createBlob) files
    let entries =
          zipWith (AddEntry . rfPath) files blobShas
            ++ map DeleteEntry deletePaths
    treeBody <- lift (runRaw send surrogate (createTreeRequest ref baseTree entries))
    newTree <- pureE (parseCreatedSha treeBody)
    commitResult <-
      lift (runRaw send surrogate (createCommitRequest ref message newTree parentSha))
    newCommit <- pureE (parseCreatedSha commitResult)
    _ <- lift (runRaw send surrogate (updateRefRequest ref branch newCommit))
    pure
      ( object
          [ "branch" .= branch,
            "commit" .= newCommit,
            "tree" .= newTree,
            "files" .= map rfPath files,
            "deleted" .= deletePaths
          ]
      )
  where
    createBlob file = do
      body <- runRaw send surrogate (createBlobRequest ref (rfContent file))
      pure (body >>= parseCreatedSha)

-- A tiny Either-over-IO sequencing helper, local to this module.
newtype EitherIO a = EitherIO {runEitherIO :: IO (Either ClientError a)}

instance Functor EitherIO where
  fmap f (EitherIO io) = EitherIO (fmap (fmap f) io)

instance Applicative EitherIO where
  pure value = EitherIO (pure (Right value))
  EitherIO iof <*> EitherIO ioa = EitherIO $ do
    ef <- iof
    case ef of
      Left err -> pure (Left err)
      Right f -> fmap (fmap f) ioa

instance Monad EitherIO where
  EitherIO io >>= f = EitherIO $ do
    result <- io
    case result of
      Left err -> pure (Left err)
      Right value -> runEitherIO (f value)

lift :: IO (Either ClientError a) -> EitherIO a
lift = EitherIO

pureE :: Either ClientError a -> EitherIO a
pureE = EitherIO . pure
