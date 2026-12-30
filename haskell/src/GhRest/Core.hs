{-# LANGUAGE OverloadedStrings #-}

-- | Pure core of the GitHub REST client: request construction and
-- response parsing for api.github.com. No IO lives here.
--
-- Every request is built for one registry repository; authentication
-- is added by 'withBearerAuth' with the vault surrogate for that
-- repository's token (Sentinel swaps the surrogate for the real PAT
-- on egress to api.github.com).
module GhRest.Core
  ( Method (..),
    renderMethod,
    RequestSpec (..),
    apiBase,
    withBearerAuth,
    ListState (..),
    parseListState,
    IssueDraft (..),
    parseIssueDraft,
    PullDraft (..),
    parsePullDraft,
    ReleaseDraft (..),
    parseReleaseDraft,
    PullState (..),
    PullUpdate (..),
    parsePullUpdate,
    RefSource (..),
    parseRefSource,
    TreeEntry (..),
    ManifestEntry (..),
    parseManifest,
    repoRequest,
    fileContentsRequest,
    listIssuesRequest,
    createIssueRequest,
    listPullsRequest,
    createPullRequest,
    resolveRefRequest,
    branchRefRequest,
    commitRequest,
    createRefRequest,
    createBlobRequest,
    createTreeRequest,
    createCommitRequest,
    updateRefRequest,
    deleteRefRequest,
    listRunsRequest,
    createReleaseRequest,
    listReleasesRequest,
    listReleaseAssetsRequest,
    runLogsRequest,
    jobLogsRequest,
    runJobsRequest,
    jobRequest,
    closePullRequest,
    updatePullRequest,
    parseObjectSha,
    parseCommitTreeSha,
    parseCreatedSha,
    parseCreatedNumber,
    decodeContentsResponse,
  )
where

import Data.Aeson (Value (..), eitherDecodeStrict, encode, object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Lazy as BL
import Data.Char (isHexDigit)
import Data.Maybe (catMaybes)
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import Network.HTTP.Types.URI (urlEncode)

import GhRest.Error (ClientError (..))
import GhRest.Registry (RepoRef, unRepoRef)

-- ---------------------------------------------------------------------------
-- Requests

data Method = Get | Post | Patch | Delete deriving (Eq, Show)

renderMethod :: Method -> Text
renderMethod method = case method of
  Get -> "GET"
  Post -> "POST"
  Patch -> "PATCH"
  Delete -> "DELETE"

data RequestSpec = RequestSpec
  { reqMethod :: Method,
    reqUrl :: Text,
    reqHeaders :: [(Text, Text)],
    reqBody :: ByteString
  }
  deriving (Eq, Show)

apiBase :: Text
apiBase = "https://api.github.com"

repoPath :: RepoRef -> Text
repoPath ref = "/repos/" <> unRepoRef ref

request :: Method -> Text -> RequestSpec
request method url = RequestSpec method url [] BS.empty

jsonRequest :: Method -> Text -> Value -> RequestSpec
jsonRequest method url body =
  RequestSpec method url [] (BL.toStrict (encode body))

-- | Attach the standard GitHub headers and the Bearer surrogate.
-- The surrogate is the only credential material this client ever
-- handles; it is never logged.
withBearerAuth :: Text -> RequestSpec -> RequestSpec
withBearerAuth surrogate spec =
  spec
    { reqHeaders =
        [ ("Authorization", "Bearer " <> surrogate),
          ("Accept", "application/vnd.github+json"),
          ("X-GitHub-Api-Version", "2022-11-28"),
          ("User-Agent", "gh-rest-client")
        ]
          <> reqHeaders spec
    }

-- | Percent-encode one URL path segment.
escapeSegment :: Text -> Text
escapeSegment segment =
  TE.decodeUtf8 (urlEncode True (TE.encodeUtf8 segment))

-- | Percent-encode a @/@-separated path, keeping the separators.
escapePath :: Text -> Text
escapePath path = T.intercalate "/" (map escapeSegment (T.splitOn "/" path))

escapeQueryValue :: Text -> Text
escapeQueryValue = escapeSegment

-- ---------------------------------------------------------------------------
-- List state (issues / pull requests)

data ListState = StateOpen | StateClosed | StateAll deriving (Eq, Show)

parseListState :: Text -> Either ClientError ListState
parseListState text = case text of
  "open" -> Right StateOpen
  "closed" -> Right StateClosed
  "all" -> Right StateAll
  _ -> Left (UsageProblem ("invalid state (expected open|closed|all): " <> text))

listStateParam :: ListState -> Text
listStateParam state = case state of
  StateOpen -> "open"
  StateClosed -> "closed"
  StateAll -> "all"

-- ---------------------------------------------------------------------------
-- Drafts parsed from caller-supplied JSON (Parse, Don't Validate)

data IssueDraft = IssueDraft
  { issueTitle :: Text,
    issueBody :: Maybe Text
  }
  deriving (Eq, Show)

parseIssueDraft :: Value -> Either ClientError IssueDraft
parseIssueDraft value = case value of
  Object o -> do
    title <- requiredNonEmpty o "title"
    Right (IssueDraft title (optionalString o "body"))
  _ -> Left (ParseProblem "issue arguments were not a JSON object")

data PullDraft = PullDraft
  { pullTitle :: Text,
    pullHead :: Text,
    pullBase :: Text,
    pullBody :: Maybe Text
  }
  deriving (Eq, Show)

parsePullDraft :: Value -> Either ClientError PullDraft
parsePullDraft value = case value of
  Object o -> do
    title <- requiredNonEmpty o "title"
    headRef <- requiredNonEmpty o "head"
    baseRef <- requiredNonEmpty o "base"
    Right (PullDraft title headRef baseRef (optionalString o "body"))
  _ -> Left (ParseProblem "pull request arguments were not a JSON object")

requiredNonEmpty :: KM.KeyMap Value -> Text -> Either ClientError Text
requiredNonEmpty o key = case KM.lookup (Key.fromText key) o of
  Just (String text)
    | not (T.null (T.strip text)) -> Right text
  _ -> Left (ParseProblem ("missing or empty required string field \"" <> key <> "\""))

optionalString :: KM.KeyMap Value -> Text -> Maybe Text
optionalString o key = case KM.lookup (Key.fromText key) o of
  Just (String text) -> Just text
  _ -> Nothing

-- | A field that may be absent; when present it must be a non-empty
-- string.
optionalNonEmpty :: KM.KeyMap Value -> Text -> Either ClientError (Maybe Text)
optionalNonEmpty o key = case KM.lookup (Key.fromText key) o of
  Nothing -> Right Nothing
  Just (String text)
    | not (T.null (T.strip text)) -> Right (Just text)
  _ -> Left (ParseProblem ("field \"" <> key <> "\" must be a non-empty string"))

-- | A field that may be absent; when present it must be a string. An
-- empty string is a real value here: it clears the field.
optionalPresentString :: KM.KeyMap Value -> Text -> Either ClientError (Maybe Text)
optionalPresentString o key = case KM.lookup (Key.fromText key) o of
  Nothing -> Right Nothing
  Just (String text) -> Right (Just text)
  Just _ -> Left (ParseProblem ("field \"" <> key <> "\" must be a string"))

-- ---------------------------------------------------------------------------
-- Pull request updates parsed from caller-supplied JSON. Every field
-- is optional, but at least one must be present, and a field that is
-- present must be well-formed (Parse, Don't Validate). Only the
-- fields the update-pull endpoint accepts are carried through:
-- title, body, state, base.

data PullState = PullOpen | PullClosed deriving (Eq, Show)

pullStateParam :: PullState -> Text
pullStateParam state = case state of
  PullOpen -> "open"
  PullClosed -> "closed"

data PullUpdate = PullUpdate
  { pullUpdateTitle :: Maybe Text,
    pullUpdateBody :: Maybe Text,
    pullUpdateState :: Maybe PullState,
    pullUpdateBase :: Maybe Text
  }
  deriving (Eq, Show)

parsePullUpdate :: Value -> Either ClientError PullUpdate
parsePullUpdate value = case value of
  Object o -> do
    title <- optionalNonEmpty o "title"
    body <- optionalPresentString o "body"
    state <- parsePullStateField o
    base <- optionalNonEmpty o "base"
    case (title, body, state, base) of
      (Nothing, Nothing, Nothing, Nothing) ->
        Left
          ( ParseProblem
              "pull request update has no fields to change (expected at least one of \"title\", \"body\", \"state\", \"base\")"
          )
      _ -> Right (PullUpdate title body state base)
  _ -> Left (ParseProblem "pull request update arguments were not a JSON object")

parsePullStateField :: KM.KeyMap Value -> Either ClientError (Maybe PullState)
parsePullStateField o = case KM.lookup (Key.fromText "state") o of
  Nothing -> Right Nothing
  Just (String "open") -> Right (Just PullOpen)
  Just (String "closed") -> Right (Just PullClosed)
  Just _ -> Left (ParseProblem "pull request update field \"state\" must be \"open\" or \"closed\"")

-- | A field that may be absent; when present it must be a boolean.
optionalBool :: KM.KeyMap Value -> Text -> Either ClientError (Maybe Bool)
optionalBool o key = case KM.lookup (Key.fromText key) o of
  Nothing -> Right Nothing
  Just (Bool b) -> Right (Just b)
  Just _ -> Left (ParseProblem ("field \"" <> key <> "\" must be a boolean"))

-- ---------------------------------------------------------------------------
-- Release drafts parsed from caller-supplied JSON (Parse, Don't
-- Validate). Only @tag_name@ is required; every other field is
-- passed through to the create-release endpoint only when present.

data ReleaseDraft = ReleaseDraft
  { releaseTagName :: Text,
    releaseTargetCommitish :: Maybe Text,
    releaseName :: Maybe Text,
    releaseBody :: Maybe Text,
    releaseDraft :: Maybe Bool,
    releasePrerelease :: Maybe Bool,
    releaseGenerateNotes :: Maybe Bool
  }
  deriving (Eq, Show)

parseReleaseDraft :: Value -> Either ClientError ReleaseDraft
parseReleaseDraft value = case value of
  Object o -> do
    tagName <- requiredNonEmpty o "tag_name"
    target <- optionalNonEmpty o "target_commitish"
    name <- optionalPresentString o "name"
    body <- optionalPresentString o "body"
    draft <- optionalBool o "draft"
    prerelease <- optionalBool o "prerelease"
    generate <- optionalBool o "generate_release_notes"
    Right (ReleaseDraft tagName target name body draft prerelease generate)
  _ -> Left (ParseProblem "release arguments were not a JSON object")

-- ---------------------------------------------------------------------------
-- Ref sources for create-branch: a full commit SHA, or a branch name
-- to resolve through the API.

data RefSource
  = FromSha Text
  | FromBranch Text
  deriving (Eq, Show)

parseRefSource :: Text -> RefSource
parseRefSource text
  | T.length text == 40 && T.all isHexDigit text = FromSha text
  | otherwise = FromBranch text

-- ---------------------------------------------------------------------------
-- Endpoint requests

repoRequest :: RepoRef -> RequestSpec
repoRequest ref = request Get (apiBase <> repoPath ref)

fileContentsRequest :: RepoRef -> Text -> Maybe Text -> RequestSpec
fileContentsRequest ref path maybeRef =
  request Get (apiBase <> repoPath ref <> "/contents/" <> escapePath path <> query)
  where
    query = case maybeRef of
      Nothing -> ""
      Just refName -> "?ref=" <> escapeQueryValue refName

listIssuesRequest :: RepoRef -> ListState -> RequestSpec
listIssuesRequest ref state =
  request Get (apiBase <> repoPath ref <> "/issues?state=" <> listStateParam state <> "&per_page=100")

createIssueRequest :: RepoRef -> IssueDraft -> RequestSpec
createIssueRequest ref draft =
  jsonRequest Post (apiBase <> repoPath ref <> "/issues") body
  where
    body = case issueBody draft of
      Nothing -> object ["title" .= issueTitle draft]
      Just text -> object ["title" .= issueTitle draft, "body" .= text]

listPullsRequest :: RepoRef -> ListState -> RequestSpec
listPullsRequest ref state =
  request Get (apiBase <> repoPath ref <> "/pulls?state=" <> listStateParam state <> "&per_page=100")

createPullRequest :: RepoRef -> PullDraft -> RequestSpec
createPullRequest ref draft =
  jsonRequest Post (apiBase <> repoPath ref <> "/pulls") body
  where
    body = case pullBody draft of
      Nothing ->
        object
          [ "title" .= pullTitle draft,
            "head" .= pullHead draft,
            "base" .= pullBase draft
          ]
      Just text ->
        object
          [ "title" .= pullTitle draft,
            "head" .= pullHead draft,
            "base" .= pullBase draft,
            "body" .= text
          ]

resolveRefRequest :: RepoRef -> Text -> RequestSpec
resolveRefRequest = branchRefRequest

branchRefRequest :: RepoRef -> Text -> RequestSpec
branchRefRequest ref branch =
  request Get (apiBase <> repoPath ref <> "/git/ref/heads/" <> escapePath branch)

commitRequest :: RepoRef -> Text -> RequestSpec
commitRequest ref sha =
  request Get (apiBase <> repoPath ref <> "/git/commits/" <> escapeSegment sha)

createRefRequest :: RepoRef -> Text -> Text -> RequestSpec
createRefRequest ref branch sha =
  jsonRequest
    Post
    (apiBase <> repoPath ref <> "/git/refs")
    (object ["ref" .= ("refs/heads/" <> branch), "sha" .= sha])

deleteRefRequest :: RepoRef -> Text -> RequestSpec
deleteRefRequest ref branch =
  request Delete (apiBase <> repoPath ref <> "/git/refs/heads/" <> escapePath branch)

listRunsRequest :: RepoRef -> RequestSpec
listRunsRequest ref =
  request Get (apiBase <> repoPath ref <> "/actions/runs?per_page=30")

-- | POST a create-release request carrying exactly the fields the
-- caller supplied; absent fields stay absent so GitHub applies its
-- own defaults.
createReleaseRequest :: RepoRef -> ReleaseDraft -> RequestSpec
createReleaseRequest ref draft =
  jsonRequest Post (apiBase <> repoPath ref <> "/releases") (object (catMaybes fields))
  where
    fields =
      [ Just ("tag_name" .= releaseTagName draft),
        fmap ("target_commitish" .=) (releaseTargetCommitish draft),
        fmap ("name" .=) (releaseName draft),
        fmap ("body" .=) (releaseBody draft),
        fmap ("draft" .=) (releaseDraft draft),
        fmap ("prerelease" .=) (releasePrerelease draft),
        fmap ("generate_release_notes" .=) (releaseGenerateNotes draft)
      ]

listReleasesRequest :: RepoRef -> RequestSpec
listReleasesRequest ref =
  request Get (apiBase <> repoPath ref <> "/releases?per_page=100")

listReleaseAssetsRequest :: RepoRef -> Int -> RequestSpec
listReleaseAssetsRequest ref releaseId =
  request
    Get
    ( apiBase
        <> repoPath ref
        <> "/releases/"
        <> T.pack (show releaseId)
        <> "/assets?per_page=100"
    )
-- | The logs download for one workflow run. GitHub answers this
-- with a redirect to a signed URL (see "GhRest.Client" for the
-- redirect-following download).
runLogsRequest :: RepoRef -> Int -> RequestSpec
runLogsRequest ref runId =
  request Get (apiBase <> repoPath ref <> "/actions/runs/" <> T.pack (show runId) <> "/logs")

-- | The logs download for one job: a redirect to a signed URL
-- serving the job's plain-text log.
jobLogsRequest :: RepoRef -> Int -> RequestSpec
jobLogsRequest ref jobId =
  request Get (apiBase <> repoPath ref <> "/actions/jobs/" <> T.pack (show jobId) <> "/logs")

-- | All jobs of one run (used to find failed steps for
-- @--failed-only@).
runJobsRequest :: RepoRef -> Int -> RequestSpec
runJobsRequest ref runId =
  request Get (apiBase <> repoPath ref <> "/actions/runs/" <> T.pack (show runId) <> "/jobs?per_page=100")

-- | One job (used to scope @job-logs --failed-only@ to that job's
-- run and failed steps).
jobRequest :: RepoRef -> Int -> RequestSpec
jobRequest ref jobId =
  request Get (apiBase <> repoPath ref <> "/actions/jobs/" <> T.pack (show jobId))

closePullRequest :: RepoRef -> Int -> RequestSpec
closePullRequest ref number =
  jsonRequest
    Patch
    (apiBase <> repoPath ref <> "/pulls/" <> T.pack (show number))
    (object ["state" .= ("closed" :: Text)])

-- | PATCH a pull request with exactly the fields the caller asked
-- to change; fields absent from the update are absent from the body.
updatePullRequest :: RepoRef -> Int -> PullUpdate -> RequestSpec
updatePullRequest ref number update =
  jsonRequest
    Patch
    (apiBase <> repoPath ref <> "/pulls/" <> T.pack (show number))
    (object (catMaybes fields))
  where
    fields =
      [ fmap ("title" .=) (pullUpdateTitle update),
        fmap ("body" .=) (pullUpdateBody update),
        fmap (("state" .=) . pullStateParam) (pullUpdateState update),
        fmap ("base" .=) (pullUpdateBase update)
      ]

-- ---------------------------------------------------------------------------
-- Git Data API building blocks (push-files)

createBlobRequest :: RepoRef -> ByteString -> RequestSpec
createBlobRequest ref content =
  jsonRequest
    Post
    (apiBase <> repoPath ref <> "/git/blobs")
    ( object
        [ "content" .= TE.decodeUtf8 (B64.encode content),
          "encoding" .= ("base64" :: Text)
        ]
    )

data TreeEntry
  = AddEntry
      { addPath :: Text,
        addBlobSha :: Text
      }
  | DeleteEntry
      { deletePath :: Text
      }
  deriving (Eq, Show)

createTreeRequest :: RepoRef -> Text -> [TreeEntry] -> RequestSpec
createTreeRequest ref baseTree entries =
  jsonRequest
    Post
    (apiBase <> repoPath ref <> "/git/trees")
    ( object
        [ "base_tree" .= baseTree,
          "tree" .= map treeEntryJson entries
        ]
    )
  where
    treeEntryJson entry = case entry of
      AddEntry path sha ->
        object
          [ "path" .= path,
            "mode" .= ("100644" :: Text),
            "type" .= ("blob" :: Text),
            "sha" .= sha
          ]
      DeleteEntry path ->
        object
          [ "path" .= path,
            "mode" .= ("100644" :: Text),
            "type" .= ("blob" :: Text),
            "sha" .= Null
          ]

createCommitRequest :: RepoRef -> Text -> Text -> Text -> RequestSpec
createCommitRequest ref message treeSha parentSha =
  jsonRequest
    Post
    (apiBase <> repoPath ref <> "/git/commits")
    ( object
        [ "message" .= message,
          "tree" .= treeSha,
          "parents" .= [parentSha]
        ]
    )

updateRefRequest :: RepoRef -> Text -> Text -> RequestSpec
updateRefRequest ref branch commitSha =
  jsonRequest
    Patch
    (apiBase <> repoPath ref <> "/git/refs/heads/" <> escapePath branch)
    (object ["sha" .= commitSha, "force" .= False])

-- ---------------------------------------------------------------------------
-- push-files manifest (parsed in the shell from a JSON file)

data ManifestEntry
  = AddFileEntry
      { manifestPath :: Text,
        manifestContentFile :: FilePath
      }
  | DeleteFileEntry
      { manifestDeletePath :: Text
      }
  deriving (Eq, Show)

parseManifest :: ByteString -> Either ClientError [ManifestEntry]
parseManifest raw = case eitherDecodeStrict raw of
  Left _ -> Left (ParseProblem "manifest was not JSON")
  Right (Array entries)
    | V.null entries -> Left (ParseProblem "manifest is empty")
    | otherwise -> traverse parseManifestEntry (V.toList entries)
  Right _ -> Left (ParseProblem "manifest was not a JSON array")

parseManifestEntry :: Value -> Either ClientError ManifestEntry
parseManifestEntry value = case value of
  Object o -> do
    path <- requiredNonEmpty o "path"
    case KM.lookup (Key.fromText "delete") o of
      Just (Bool True) -> Right (DeleteFileEntry path)
      _ -> case KM.lookup (Key.fromText "contentFile") o of
        Just (String file) -> Right (AddFileEntry path (T.unpack file))
        _ -> Left (ParseProblem "manifest entry needs \"contentFile\" or \"delete\": true")
  _ -> Left (ParseProblem "manifest entry was not an object")

-- ---------------------------------------------------------------------------
-- Response parsers

decodeJson :: ByteString -> Either ClientError Value
decodeJson raw = case eitherDecodeStrict raw of
  Left _ -> Left (ParseProblem "response body was not JSON")
  Right value -> Right value

objectField :: Value -> Text -> Either ClientError Value
objectField value key = case value of
  Object o -> case KM.lookup (Key.fromText key) o of
    Just found -> Right found
    Nothing -> Left (ParseProblem ("response is missing field \"" <> key <> "\""))
  _ -> Left (ParseProblem "response was not a JSON object")

stringField :: Value -> Text -> Either ClientError Text
stringField value key = case objectField value key of
  Right (String text) -> Right text
  Right _ -> Left (ParseProblem ("response field \"" <> key <> "\" was not a string"))
  Left err -> Left err

-- | The commit SHA a ref points at (@object.sha@, with a top-level
-- @sha@ fallback for create-ref responses).
parseObjectSha :: ByteString -> Either ClientError Text
parseObjectSha raw = do
  value <- decodeJson raw
  case objectField value "object" of
    Right objectValue -> stringField objectValue "sha"
    Left _ -> stringField value "sha"

-- | The tree SHA of a commit object (@tree.sha@).
parseCommitTreeSha :: ByteString -> Either ClientError Text
parseCommitTreeSha raw = do
  value <- decodeJson raw
  tree <- objectField value "tree"
  stringField tree "sha"

-- | The @sha@ field of a blob / tree / commit creation response.
parseCreatedSha :: ByteString -> Either ClientError Text
parseCreatedSha raw = decodeJson raw >>= \value -> stringField value "sha"

-- | The @number@ of a created issue or pull request.
parseCreatedNumber :: ByteString -> Either ClientError Int
parseCreatedNumber raw = do
  value <- decodeJson raw
  numberValue <- objectField value "number"
  case numberValue of
    Number n -> case toBoundedInteger n of
      Just i -> Right i
      Nothing -> Left (ParseProblem "response \"number\" was out of range")
    _ -> Left (ParseProblem "response \"number\" was not a number")

-- | Decode a contents-API response: base64 content (the API inserts
-- newlines) decoded to the raw file bytes.
decodeContentsResponse :: ByteString -> Either ClientError ByteString
decodeContentsResponse raw = do
  value <- decodeJson raw
  encoding <- stringField value "encoding"
  case encoding of
    "base64" -> do
      content <- stringField value "content"
      case B64.decode (TE.encodeUtf8 (T.filter (not . isSpace) content)) of
        Right bytes -> Right bytes
        Left _ -> Left (ParseProblem "contents response content was not valid base64")
    other -> Left (ParseProblem ("unsupported contents encoding: " <> other))
  where
    isSpace c = c == ' ' || c == '\n' || c == '\r' || c == '\t'
