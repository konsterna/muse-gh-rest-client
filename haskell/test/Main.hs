{-# LANGUAGE OverloadedStrings #-}

-- Test suite for the gh-rest-client (custom.gh-rest connector).
-- Written BEFORE the implementation (strict TDD): the first run must
-- fail because the GhRest.* modules do not exist yet.
--
-- No test touches the network or a real credential: pure-core tests
-- plus client orchestration over a scripted fake transport.

module Main (main) where

import Control.Exception (SomeException (..), evaluate, try)
import Control.Monad (forM_, unless, void)
import Data.Aeson (Value (..), eitherDecodeStrict, encode, object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import Data.Version (makeVersion, showVersion)
import qualified Paths_gh_rest_client
import System.Exit (exitFailure)
import Test.QuickCheck
  ( Args (..),
    Gen,
    Property,
    Result (..),
    arbitrary,
    elements,
    forAll,
    ioProperty,
    isSuccess,
    listOf1,
    property,
    quickCheckWithResult,
    stdArgs,
    (.&&.),
    (===),
  )

import qualified Codec.Archive.Zip as Zip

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
    downloadBytes,
    getFileBytes,
    getRepo,
    jobLogs,
    listReleaseAssets,
    listReleases,
    listRuns,
    pushFiles,
    runJson,
    runLogs,
    updatePull,
  )
import GhRest.Core
  ( IssueDraft (..),
    ListState (..),
    Method (..),
    PullDraft (..),
    PullState (..),
    PullUpdate (..),
    RefSource (..),
    ReleaseDraft (..),
    RequestSpec (..),
    TreeEntry (..),
    apiBase,
    branchRefRequest,
    closePullRequest,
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
    jobLogsRequest,
    jobRequest,
    listIssuesRequest,
    listPullsRequest,
    listReleaseAssetsRequest,
    listReleasesRequest,
    listRunsRequest,
    runJobsRequest,
    runLogsRequest,
    parseCommitTreeSha,
    parseCreatedNumber,
    parseIssueDraft,
    parseListState,
    parseManifest,
    ManifestEntry (..),
    parseObjectSha,
    parsePullDraft,
    parsePullUpdate,
    parseRefSource,
    parseReleaseDraft,
    renderMethod,
    repoRequest,
    resolveRefRequest,
    updatePullRequest,
    updateRefRequest,
    withBearerAuth,
  )
import GhRest.Credential
  ( Placement (..),
    SurrogateEntry (..),
    authdRequest,
    bearerAuthorization,
    parseAuthdResponse,
    parseSurrogateResponse,
  )
import GhRest.Error (ClientError (..))
import GhRest.Logs
  ( JobStep (..),
    JobSteps (..),
    LogEntry (..),
    LogPayload (..),
    classifyPayload,
    extractZipEntries,
    failedSteps,
    parseJob,
    parseRunJobs,
    parseStepEntryName,
    renderEntries,
    selectFailedEntries,
    selectJobFailedEntries,
    selectPrintableEntries,
  )
import GhRest.Registry
  ( Registry,
    RepoRef,
    TokenEntry (..),
    lookupToken,
    registryTokens,
    mkRepoRef,
    parseRegistry,
    repoName,
    repoOwner,
    unRepoRef,
  )
import GhRest.Version (versionString)

-- ---------------------------------------------------------------------------
-- Tiny test harness

data Outcome = Pass | Fail String

type TestCase = (String, IO Outcome)

ok :: String -> Bool -> TestCase
ok name cond = (name, pure (if cond then Pass else Fail "assertion was false"))

eq :: (Eq a, Show a) => String -> a -> a -> TestCase
eq name expected actual =
  ( name,
    pure
      ( if expected == actual
          then Pass
          else Fail ("expected " ++ show expected ++ " but got " ++ show actual)
      )
  )

isLeft :: String -> Either ClientError a -> TestCase
isLeft name value = (name, pure (case value of Left _ -> Pass; Right _ -> Fail "expected Left"))

jsonValue :: ByteString -> Value
jsonValue raw = case eitherDecodeStrict raw of
  Right value -> value
  Left err -> error ("fixture did not parse: " ++ err)

field :: Text -> Value -> Maybe Value
field key value = case value of
  Object o -> KM.lookup (Key.fromText key) o
  _ -> Nothing

bodyJson :: RequestSpec -> Value
bodyJson spec = jsonValue (reqBody spec)

kvadrat :: Either ClientError GhRest.Registry.RepoRef
kvadrat = mkRepoRef "konsterna/kvadrat"

withRepo :: (GhRest.Registry.RepoRef -> TestCase) -> String -> TestCase
withRepo f name = case kvadrat of
  Right r -> f r
  Left err -> (name, pure (Fail ("fixture repo failed: " ++ show err)))

-- ---------------------------------------------------------------------------
-- Registry fixtures

registryJson :: ByteString
registryJson =
  "{\"version\":1,\"owner\":\"konsterna\",\"tokens\":[\
  \{\"repo\":\"konsterna/kvadrat\",\"token_name\":\"muse-kvadrat\",\"vault_provider\":\"custom.gh-rest-kvadrat\",\"status\":\"verified\",\"issued\":\"2026-12-30\",\"expires\":\"2027-03-30\"},\
  \{\"repo\":\"konsterna/stroke\",\"token_name\":\"muse-stroke\",\"vault_provider\":\"custom.gh-rest-stroke\",\"status\":\"pending\",\"issued\":null,\"expires\":null}]}"

-- ---------------------------------------------------------------------------
-- QuickCheck properties for the pure core

-- | Run a QuickCheck property as a harness test case. Failures keep
-- QuickCheck's own report (including the counterexample) as the
-- failure message.
prop :: String -> Property -> TestCase
prop name theProperty = (name, run)
  where
    run = do
      result <- quickCheckWithResult stdArgs {maxSuccess = 200, chatty = False} theProperty
      pure (if isSuccess result then Pass else Fail (resultOutput result))

resultOutput :: Result -> String
resultOutput result = case result of
  Success {} -> ""
  Failure {output = text} -> text
  GaveUp {} -> "QuickCheck gave up"
  NoExpectedFailure {} -> "QuickCheck expected a failure but found none"

-- | One valid 'RepoRef' part: non-empty, with no slash, space, or
-- tab, matching the rule 'mkRepoRef' enforces.
genRepoPart :: Gen Text
genRepoPart = T.pack <$> listOf1 (elements partChars)
  where
    partChars = ['a' .. 'z'] ++ ['A' .. 'Z'] ++ ['0' .. '9'] ++ "-_."

genRepoRefText :: Gen Text
genRepoRefText = do
  owner <- genRepoPart
  name <- genRepoPart
  pure (owner <> "/" <> name)

genBytes :: Gen ByteString
genBytes = BS.pack <$> arbitrary

-- | Parse, render, and re-parse: a valid repository reference
-- round-trips exactly.
propRepoRefRoundTrip :: Property
propRepoRefRoundTrip = forAll genRepoRefText $ \raw ->
  case mkRepoRef raw of
    Left _ -> property False
    Right ref -> unRepoRef ref === raw .&&. mkRepoRef (unRepoRef ref) === Right ref

-- | The base64 codec the Git Data and Contents APIs rely on
-- round-trips arbitrary bytes.
propBase64RoundTrip :: Property
propBase64RoundTrip = forAll genBytes $ \bytes ->
  B64.decode (B64.encode bytes) === Right bytes

-- | A contents-API response carrying base64 content (with the
-- line breaks the API inserts) decodes back to the original bytes
-- through the client's own response parser.
propContentsRoundTrip :: Property
propContentsRoundTrip = forAll genBytes $ \bytes ->
  let encoded = TE.decodeUtf8 (B64.encode bytes)
      withBreaks = T.intercalate "\n" (T.chunksOf 60 encoded)
      body =
        BL.toStrict
          ( encode
              ( object
                  [ "encoding" .= ("base64" :: Text),
                    "content" .= withBreaks
                  ]
              )
          )
   in decodeContentsResponse body === Right bytes

-- | Forcing the result of a total parser over arbitrary input
-- either yields a value or a structured error; it never throws.
neverThrows :: Show a => Either ClientError a -> IO Bool
neverThrows parsed = do
  outcome <- try (evaluate (length (show parsed)))
  pure (case outcome of Left (SomeException _) -> False; Right _ -> True)

propManifestTotal :: Property
propManifestTotal = forAll genBytes $ \bytes ->
  ioProperty (neverThrows (parseManifest bytes))

propRegistryParseTotal :: Property
propRegistryParseTotal = forAll genBytes $ \bytes ->
  ioProperty (neverThrows (parseRegistry bytes))

-- | Against the fixture registry, resolution succeeds only for the
-- one verified repository; every other reference is refused with a
-- 'RegistryProblem' before any credential or network use.
propRegistryRefusal :: Property
propRegistryRefusal = forAll genRepoRefText $ \raw ->
  case (parseRegistry registryJson, mkRepoRef raw) of
    (Right registry, Right ref) ->
      case lookupToken registry ref of
        Right _ -> raw === "konsterna/kvadrat"
        Left (RegistryProblem _) -> property True
        Left _ -> property False
    _ -> property False

-- ---------------------------------------------------------------------------
-- Actions-log fixtures

-- | Build a ZIP archive in memory (never via an external tool).
fixtureZip :: [(FilePath, ByteString)] -> ByteString
fixtureZip entries =
  BL.toStrict (Zip.fromArchive (foldr add Zip.emptyArchive entries))
  where
    add (path, bytes) =
      Zip.addEntryToArchive (Zip.toEntry path 0 (BL.fromStrict bytes))

logsZipEntries :: [(FilePath, ByteString)]
logsZipEntries =
  [ ("0_Build.txt", "combined build"),
    ("1_Lint.txt", "combined lint"),
    ("Build/1_Set up job.txt", "build setup"),
    ("Build/2_Run tests.txt", "build tests FAILED"),
    ("Build/3_Deploy.txt", "deploy skipped"),
    ("Build/system.txt", "build system"),
    ("Lint/1_Set up job.txt", "lint setup"),
    ("Lint/2_Run lint.txt", "lint timed out")
  ]

logsZipBytes :: ByteString
logsZipBytes = fixtureZip logsZipEntries

runJobsFixture :: Value
runJobsFixture =
  jsonValue
    "{ \"total_count\": 2, \"jobs\": [ \
    \  { \"id\": 11, \"run_id\": 99, \"name\": \"Build\", \"conclusion\": \"failure\", \"steps\": [ \
    \      {\"number\": 1, \"name\": \"Set up job\", \"status\": \"completed\", \"conclusion\": \"success\", \"started_at\": \"2026-12-30T14:24:15Z\", \"completed_at\": \"2026-12-30T14:24:16Z\"}, \
    \      {\"number\": 2, \"name\": \"Run tests\", \"status\": \"completed\", \"conclusion\": \"failure\", \"started_at\": \"2026-12-30T14:25:00Z\", \"completed_at\": \"2026-12-30T14:25:30Z\"}, \
    \      {\"number\": 3, \"name\": \"Deploy\", \"status\": \"completed\", \"conclusion\": \"skipped\", \"started_at\": null, \"completed_at\": null} ] }, \
    \  { \"id\": 12, \"run_id\": 99, \"name\": \"Lint\", \"conclusion\": \"success\", \"steps\": [ \
    \      {\"number\": 1, \"name\": \"Set up job\", \"status\": \"completed\", \"conclusion\": \"success\", \"started_at\": \"2026-12-30T14:24:15Z\", \"completed_at\": \"2026-12-30T14:24:16Z\"}, \
    \      {\"number\": 2, \"name\": \"Run lint\", \"status\": \"completed\", \"conclusion\": \"timed_out\", \"started_at\": \"2026-12-30T14:25:00Z\", \"completed_at\": \"2026-12-30T14:25:05Z\"} ] } ] }"

jobFixture :: Value
jobFixture =
  jsonValue
    "{ \"id\": 11, \"run_id\": 99, \"name\": \"Build\", \"conclusion\": \"failure\", \"steps\": [ \
    \    {\"number\": 1, \"name\": \"Set up job\", \"status\": \"completed\", \"conclusion\": \"success\", \"started_at\": \"2026-12-30T14:24:15Z\", \"completed_at\": \"2026-12-30T14:24:16Z\"}, \
    \    {\"number\": 2, \"name\": \"Run tests\", \"status\": \"completed\", \"conclusion\": \"failure\", \"started_at\": \"2026-12-30T14:25:00Z\", \"completed_at\": \"2026-12-30T14:25:30Z\"}, \
    \    {\"number\": 3, \"name\": \"Deploy\", \"status\": \"completed\", \"conclusion\": \"skipped\", \"started_at\": null, \"completed_at\": null} ] }"

extractedLogs :: Either ClientError [LogEntry]
extractedLogs = extractZipEntries logsZipBytes

isZipPayload :: LogPayload -> Bool
isZipPayload payload = case payload of
  ZipPayload _ -> True
  TextPayload _ -> False

entryNames :: Either ClientError [LogEntry] -> Either ClientError [Text]
entryNames = fmap (map leName)

-- ---------------------------------------------------------------------------
-- Tests

tests :: [TestCase]
tests =
  [ -- RepoRef parsing (Parse, Don't Validate)
    withRepo (eq "repoRef owner" "konsterna" . repoOwner) "repoRef owner",
    withRepo (eq "repoRef name" "kvadrat" . repoName) "repoRef name",
    withRepo (eq "repoRef roundtrip" "konsterna/kvadrat" . unRepoRef) "repoRef roundtrip",
    isLeft "repoRef rejects missing slash" (mkRepoRef "kvadrat"),
    isLeft "repoRef rejects extra slash" (mkRepoRef "a/b/c"),
    isLeft "repoRef rejects empty owner" (mkRepoRef "/kvadrat"),
    isLeft "repoRef rejects empty name" (mkRepoRef "konsterna/"),
    isLeft "repoRef rejects spaces" (mkRepoRef "konsterna/kva drat"),
    -- Registry
    eq "registry parses token count" (Right 2) (fmap (length . regTokensForTest) (parseRegistry registryJson)),
    withRepo
      ( \r ->
          eq
            "registry lookup verified"
            (Right "custom.gh-rest-kvadrat")
            (fmap teVaultProvider (parseRegistry registryJson >>= \reg -> lookupToken reg r))
      )
      "registry lookup verified",
    eq
      "registry lookup unknown repo refused"
      True
      ( case (parseRegistry registryJson, mkRepoRef "konsterna/nope") of
          (Right reg, Right r) -> case lookupToken reg r of Left (RegistryProblem _) -> True; _ -> False
          _ -> False
      ),
    eq
      "registry lookup unverified refused"
      True
      ( case (parseRegistry registryJson, mkRepoRef "konsterna/stroke") of
          (Right reg, Right r) -> case lookupToken reg r of Left (RegistryProblem _) -> True; _ -> False
          _ -> False
      ),
    isLeft "registry rejects malformed JSON" (parseRegistry "{not json"),
    isLeft "registry rejects missing tokens field" (parseRegistry "{\"version\":1}"),
    -- Core: basic requests
    eq "api base" "https://api.github.com" apiBase,
    withRepo (\r -> eq "repo request" (Get, "https://api.github.com/repos/konsterna/kvadrat") (reqMethod (repoRequest r), reqUrl (repoRequest r))) "repo request",
    withRepo (\r -> eq "get-file url" "https://api.github.com/repos/konsterna/kvadrat/contents/docs/a.md" (reqUrl (fileContentsRequest r "docs/a.md" Nothing))) "get-file url",
    withRepo (\r -> eq "get-file url with ref" "https://api.github.com/repos/konsterna/kvadrat/contents/docs/a.md?ref=dev" (reqUrl (fileContentsRequest r "docs/a.md" (Just "dev")))) "get-file url with ref",
    withRepo (\r -> eq "list-issues default url" "https://api.github.com/repos/konsterna/kvadrat/issues?state=open&per_page=100" (reqUrl (listIssuesRequest r StateOpen))) "list-issues url",
    withRepo (\r -> eq "list-issues all url" "https://api.github.com/repos/konsterna/kvadrat/issues?state=all&per_page=100" (reqUrl (listIssuesRequest r StateAll))) "list-issues all url",
    eq "parseListState open" (Right StateOpen) (parseListState "open"),
    eq "parseListState closed" (Right StateClosed) (parseListState "closed"),
    isLeft "parseListState rejects bogus" (parseListState "bogus"),
    withRepo (\r -> eq "list-pulls url" "https://api.github.com/repos/konsterna/kvadrat/pulls?state=open&per_page=100" (reqUrl (listPullsRequest r StateOpen))) "list-pulls url",
    withRepo (eq "list-runs url" "https://api.github.com/repos/konsterna/kvadrat/actions/runs?per_page=30" . reqUrl . listRunsRequest) "list-runs url",
    -- Issue / pull drafts
    eq
      "issue draft parses"
      (Right ("Bug", Just "details"))
      (fmap (\d -> (GhRest.Core.issueTitle d, GhRest.Core.issueBody d)) (parseIssueDraft (jsonValue "{\"title\":\"Bug\",\"body\":\"details\"}"))),
    eq
      "issue draft body optional"
      (Right ("Bug", Nothing))
      (fmap (\d -> (GhRest.Core.issueTitle d, GhRest.Core.issueBody d)) (parseIssueDraft (jsonValue "{\"title\":\"Bug\"}"))),
    isLeft "issue draft requires title" (parseIssueDraft (jsonValue "{\"body\":\"x\"}")),
    isLeft "issue draft rejects empty title" (parseIssueDraft (jsonValue "{\"title\":\"\"}")),
    withRepo
      ( \r -> case parseIssueDraft (jsonValue "{\"title\":\"Bug\",\"body\":\"details\"}") of
          Right d ->
            eq
              "create-issue request"
              (Post, "https://api.github.com/repos/konsterna/kvadrat/issues", Just (String "Bug"))
              ( let spec = createIssueRequest r d
                 in (reqMethod spec, reqUrl spec, field "title" (bodyJson spec))
              )
          Left err -> ("create-issue request", pure (Fail (show err)))
      )
      "create-issue request",
    eq
      "pull draft parses"
      (Right (PullDraft "T" "feat" "main" Nothing))
      (parsePullDraft (jsonValue "{\"title\":\"T\",\"head\":\"feat\",\"base\":\"main\"}")),
    isLeft "pull draft requires head" (parsePullDraft (jsonValue "{\"title\":\"T\",\"base\":\"main\"}")),
    withRepo
      ( \r -> case parsePullDraft (jsonValue "{\"title\":\"T\",\"head\":\"feat\",\"base\":\"main\",\"body\":\"B\"}") of
          Right d ->
            eq
              "create-pull request"
              (Post, "https://api.github.com/repos/konsterna/kvadrat/pulls", Just (String "feat"))
              ( let spec = createPullRequest r d
                 in (reqMethod spec, reqUrl spec, field "head" (bodyJson spec))
              )
          Left err -> ("create-pull request", pure (Fail (show err)))
      )
      "create-pull request",
    eq
      "pull update parses title and body"
      (Right (PullUpdate (Just "T2") (Just "B2") Nothing Nothing))
      (parsePullUpdate (jsonValue "{\"title\":\"T2\",\"body\":\"B2\"}")),
    eq
      "pull update parses state and base"
      (Right (PullUpdate Nothing Nothing (Just PullClosed) (Just "dev")))
      (parsePullUpdate (jsonValue "{\"state\":\"closed\",\"base\":\"dev\"}")),
    eq
      "pull update parses open state"
      (Right (PullUpdate Nothing Nothing (Just PullOpen) Nothing))
      (parsePullUpdate (jsonValue "{\"state\":\"open\"}")),
    isLeft "pull update rejects invalid state" (parsePullUpdate (jsonValue "{\"state\":\"all\"}")),
    isLeft "pull update rejects empty update" (parsePullUpdate (jsonValue "{}")),
    isLeft "pull update rejects non-object" (parsePullUpdate (jsonValue "[1,2]")),
    isLeft "pull update rejects non-string title" (parsePullUpdate (jsonValue "{\"title\":5}")),
    isLeft "pull update rejects empty title" (parsePullUpdate (jsonValue "{\"title\":\"  \"}")),
    isLeft "pull update rejects empty base" (parsePullUpdate (jsonValue "{\"base\":\"\"}")),
    -- Release drafts and release requests
    eq
      "release draft parses full"
      ( Right
          ( ReleaseDraft
              "v1.2.3"
              (Just "main")
              (Just "Release 1")
              (Just "notes")
              (Just True)
              (Just False)
              (Just False)
          )
      )
      ( parseReleaseDraft
          ( jsonValue
              "{\"tag_name\":\"v1.2.3\",\"target_commitish\":\"main\",\"name\":\"Release 1\",\"body\":\"notes\",\"draft\":true,\"prerelease\":false,\"generate_release_notes\":false}"
          )
      ),
    eq
      "release draft parses minimal"
      (Right (ReleaseDraft "v1" Nothing Nothing Nothing Nothing Nothing Nothing))
      (parseReleaseDraft (jsonValue "{\"tag_name\":\"v1\"}")),
    isLeft "release draft requires tag_name" (parseReleaseDraft (jsonValue "{\"name\":\"x\"}")),
    isLeft "release draft rejects empty tag_name" (parseReleaseDraft (jsonValue "{\"tag_name\":\"\"}")),
    isLeft "release draft rejects non-boolean draft" (parseReleaseDraft (jsonValue "{\"tag_name\":\"v1\",\"draft\":\"yes\"}")),
    isLeft "release draft rejects non-string name" (parseReleaseDraft (jsonValue "{\"tag_name\":\"v1\",\"name\":3}")),
    withRepo
      ( \r -> case parseReleaseDraft (jsonValue "{\"tag_name\":\"v1.2.3\",\"draft\":true}") of
          Right d ->
            eq
              "create-release request"
              ( Post,
                "https://api.github.com/repos/konsterna/kvadrat/releases",
                Just (String "v1.2.3"),
                Just (Bool True),
                Nothing,
                Nothing
              )
              ( let spec = createReleaseRequest r d
                 in ( reqMethod spec,
                      reqUrl spec,
                      field "tag_name" (bodyJson spec),
                      field "draft" (bodyJson spec),
                      field "name" (bodyJson spec),
                      field "prerelease" (bodyJson spec)
                    )
              )
          Left err -> ("create-release request", pure (Fail (show err)))
      )
      "create-release request",
    withRepo
      ( \r ->
          eq
            "create-release request full body"
            ( Just (String "main"),
              Just (String "Release 1"),
              Just (String "notes"),
              Just (Bool True)
            )
            ( let spec =
                    createReleaseRequest
                      r
                      ( ReleaseDraft
                          "v1.2.3"
                          (Just "main")
                          (Just "Release 1")
                          (Just "notes")
                          (Just False)
                          (Just True)
                          (Just True)
                      )
               in ( field "target_commitish" (bodyJson spec),
                    field "name" (bodyJson spec),
                    field "body" (bodyJson spec),
                    field "generate_release_notes" (bodyJson spec)
                  )
            )
      )
      "create-release request full body",
    withRepo (eq "list-releases url" "https://api.github.com/repos/konsterna/kvadrat/releases?per_page=100" . reqUrl . listReleasesRequest) "list-releases url",
    withRepo (\r -> eq "list-release-assets url" "https://api.github.com/repos/konsterna/kvadrat/releases/42/assets?per_page=100" (reqUrl (listReleaseAssetsRequest r 42))) "list-release-assets url",
    -- Refs and branches
    eq "ref source sha" (FromSha "0123456789abcdef0123456789abcdef01234567") (parseRefSource "0123456789abcdef0123456789abcdef01234567"),
    eq "ref source branch" (FromBranch "main") (parseRefSource "main"),
    withRepo (\r -> eq "resolve ref url" "https://api.github.com/repos/konsterna/kvadrat/git/ref/heads/main" (reqUrl (resolveRefRequest r "main"))) "resolve ref url",
    withRepo (\r -> eq "branch ref url" "https://api.github.com/repos/konsterna/kvadrat/git/ref/heads/dev" (reqUrl (branchRefRequest r "dev"))) "branch ref url",
    withRepo
      ( \r ->
          eq
            "create-ref request"
            (Post, Just (String "refs/heads/muse-x"), Just (String "abc123"))
            ( let spec = createRefRequest r "muse-x" "abc123"
               in (reqMethod spec, field "ref" (bodyJson spec), field "sha" (bodyJson spec))
            )
      )
      "create-ref request",
    withRepo
      ( \r ->
          eq
            "delete-ref request"
            (Delete, "https://api.github.com/repos/konsterna/kvadrat/git/refs/heads/muse-x")
            (reqMethod (deleteRefRequest r "muse-x"), reqUrl (deleteRefRequest r "muse-x"))
      )
      "delete-ref request",
    withRepo
      ( \r ->
          eq
            "close-pull request"
            (Patch, "https://api.github.com/repos/konsterna/kvadrat/pulls/7", Just (String "closed"))
            ( let spec = closePullRequest r 7
               in (reqMethod spec, reqUrl spec, field "state" (bodyJson spec))
            )
      )
      "close-pull request",
    withRepo
      ( \r -> case parsePullUpdate (jsonValue "{\"title\":\"T2\",\"body\":\"B2\"}") of
          Right u ->
            eq
              "update-pull request"
              (Patch, "https://api.github.com/repos/konsterna/kvadrat/pulls/7", Just (String "T2"), Just (String "B2"), Nothing, Nothing)
              ( let spec = updatePullRequest r 7 u
                 in (reqMethod spec, reqUrl spec, field "title" (bodyJson spec), field "body" (bodyJson spec), field "state" (bodyJson spec), field "base" (bodyJson spec))
              )
          Left err -> ("update-pull request", pure (Fail (show err)))
      )
      "update-pull request",
    withRepo
      ( \r -> case parsePullUpdate (jsonValue "{\"state\":\"closed\"}") of
          Right u ->
            eq
              "update-pull request state only"
              (Just (String "closed"), Nothing, Nothing)
              ( let spec = updatePullRequest r 7 u
                 in (field "state" (bodyJson spec), field "title" (bodyJson spec), field "base" (bodyJson spec))
              )
          Left err -> ("update-pull request state only", pure (Fail (show err)))
      )
      "update-pull request state only",
    eq "renderMethod" ("GET", "POST", "PATCH", "DELETE") (renderMethod Get, renderMethod Post, renderMethod Patch, renderMethod Delete),
    -- Git Data API building blocks
    withRepo
      ( \r ->
          eq
            "blob request encodes base64"
            (Just (String "base64"), Just (String "aGVsbG8="))
            ( let spec = createBlobRequest r "hello"
               in (field "encoding" (bodyJson spec), field "content" (bodyJson spec))
            )
      )
      "blob request",
    withRepo
      ( \r ->
          eq
            "tree request entries"
            ( Just (String "basetree"),
              Just
                ( Array
                    ( V.fromList
                        [ object ["path" .= ("a.md" :: Text), "mode" .= ("100644" :: Text), "type" .= ("blob" :: Text), "sha" .= ("blob1" :: Text)],
                          object ["path" .= ("gone.md" :: Text), "mode" .= ("100644" :: Text), "type" .= ("blob" :: Text), "sha" .= Null]
                        ]
                    )
                )
            )
            ( let spec = createTreeRequest r "basetree" [AddEntry "a.md" "blob1", DeleteEntry "gone.md"]
               in (field "base_tree" (bodyJson spec), field "tree" (bodyJson spec))
            )
      )
      "tree request",
    withRepo
      ( \r ->
          eq
            "commit request"
            (Just (String "msg"), Just (String "tree1"), Just (Array (V.fromList [String "parent1"])))
            ( let spec = createCommitRequest r "msg" "tree1" "parent1"
               in (field "message" (bodyJson spec), field "tree" (bodyJson spec), field "parents" (bodyJson spec))
            )
      )
      "commit request",
    withRepo
      ( \r ->
          eq
            "update-ref request non-force"
            (Just (String "commit1"), Just (Bool False))
            ( let spec = updateRefRequest r "dev" "commit1"
               in (field "sha" (bodyJson spec), field "force" (bodyJson spec))
            )
      )
      "update-ref request",
    -- Response parsers
    eq "parse object sha" (Right "deadbeef") (parseObjectSha "{\"object\":{\"sha\":\"deadbeef\"}}"),
    isLeft "parse object sha missing" (parseObjectSha "{\"object\":{}}"),
    eq "parse commit tree sha" (Right "tree9") (parseCommitTreeSha "{\"sha\":\"c1\",\"tree\":{\"sha\":\"tree9\"}}"),
    eq "parse created number" (Right 42) (parseCreatedNumber "{\"number\":42}"),
    eq "decode contents response" (Right "hello") (decodeContentsResponse "{\"encoding\":\"base64\",\"content\":\"aGVs\\nbG8=\"}"),
    isLeft "decode contents rejects non-base64" (decodeContentsResponse "{\"encoding\":\"none\",\"content\":\"x\"}"),
    -- Manifest
    eq
      "manifest parses"
      (Right [AddFileEntry "a.md" "local/a.md", DeleteFileEntry "gone.md"])
      (parseManifest "[{\"path\":\"a.md\",\"contentFile\":\"local/a.md\"},{\"path\":\"gone.md\",\"delete\":true}]"),
    isLeft "manifest rejects entry without path" (parseManifest "[{\"contentFile\":\"x\"}]"),
    isLeft "manifest rejects empty list" (parseManifest "[]"),
    -- Auth header
    withRepo
      ( eq
          "bearer auth header added"
          [("Authorization", "Bearer hsurr:test"), ("Accept", "application/vnd.github+json"), ("X-GitHub-Api-Version", "2022-11-28"), ("User-Agent", "gh-rest-client")]
          . reqHeaders
          . withBearerAuth "hsurr:test"
          . repoRequest
      )
      "bearer auth header",
    -- Credential module (adapted from Garmin)
    eq
      "surrogate response parses bearer"
      (Right (SurrogateEntry "hsurr:abc" BearerHeader))
      (parseSurrogateResponse "custom.gh-rest-kvadrat" "{\"credentials\":[{\"name\":\"access_token\",\"surrogate\":\"hsurr:abc\",\"placement\":\"bearer_header\"}]}"),
    isLeft
      "surrogate response rejects other credential name"
      (parseSurrogateResponse "custom.gh-rest-kvadrat" "{\"credentials\":[{\"name\":\"other\",\"surrogate\":\"hsurr:abc\",\"placement\":\"bearer_header\"}]}"),
    isLeft
      "surrogate response rejects non-surrogate"
      (parseSurrogateResponse "custom.gh-rest-kvadrat" "{\"credentials\":[{\"name\":\"access_token\",\"surrogate\":\"real-token\",\"placement\":\"bearer_header\"}]}"),
    eq
      "bearer authorization from entry"
      (Right ("Authorization", "Bearer hsurr:abc"))
      (bearerAuthorization (SurrogateEntry "hsurr:abc" BearerHeader)),
    isLeft
      "bearer authorization rejects custom header placement"
      (bearerAuthorization (SurrogateEntry "hsurr:abc" (CustomHeader "X-Key"))),
    ok
      "authd request shape"
      ( BS.isPrefixOf "POST /v1/credentials/surrogate HTTP/1.1\r\n" (authdRequest "custom.gh-rest-kvadrat")
          && BS.isInfixOf "\"name\":\"custom.gh-rest-kvadrat\"" (authdRequest "custom.gh-rest-kvadrat")
      ),
    eq
      "authd response parses body"
      (Right "{}")
      (parseAuthdResponse "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\n\r\n{}"),
    eq
      "authd response non-200 is error"
      True
      (case parseAuthdResponse "HTTP/1.1 403 Forbidden\r\n\r\nnope" of Left (CredentialProblem _) -> True; _ -> False),
    eq
      "version string renders the program name and version"
      "gh-rest-client 0.2.0"
      (versionString (makeVersion [0, 2, 0])),
    eq
      "version string matches the package version"
      ("gh-rest-client " ++ showVersion Paths_gh_rest_client.version)
      (versionString Paths_gh_rest_client.version),
    -- Actions logs: endpoint requests
    withRepo (\r -> eq "run-logs url" "https://api.github.com/repos/konsterna/kvadrat/actions/runs/99/logs" (reqUrl (runLogsRequest r 99))) "run-logs url",
    withRepo (\r -> eq "job-logs url" "https://api.github.com/repos/konsterna/kvadrat/actions/jobs/55/logs" (reqUrl (jobLogsRequest r 55))) "job-logs url",
    withRepo (\r -> eq "run-jobs url" "https://api.github.com/repos/konsterna/kvadrat/actions/runs/99/jobs?per_page=100" (reqUrl (runJobsRequest r 99))) "run-jobs url",
    withRepo (\r -> eq "job url" "https://api.github.com/repos/konsterna/kvadrat/actions/jobs/55" (reqUrl (jobRequest r 55))) "job url",
    -- Actions logs: ZIP extraction and payload classification
    eq
      "zip entries extract in order"
      (Right (map (T.pack . fst) logsZipEntries))
      (entryNames extractedLogs),
    eq
      "zip entry content round-trips"
      (Right "build tests FAILED")
      (fmap (\es -> case filter ((== "Build/2_Run tests.txt") . leName) es of (e : _) -> leContent e; [] -> "") extractedLogs),
    isLeft "zip extraction rejects garbage" (extractZipEntries "this is not a zip"),
    eq "payload classifies zip" (Right True) (fmap isZipPayload (classifyPayload logsZipBytes)),
    eq "payload classifies text" (Right (TextPayload "plain log")) (classifyPayload "plain log"),
    -- Actions logs: jobs parsing and failed-step selection
    eq
      "run jobs parse"
      ( Right
          [ JobSteps
              "Build"
              99
              [ JobStep 1 "Set up job" (Just "success") (Just "2026-12-30T14:24:15Z") (Just "2026-12-30T14:24:16Z"),
                JobStep 2 "Run tests" (Just "failure") (Just "2026-12-30T14:25:00Z") (Just "2026-12-30T14:25:30Z"),
                JobStep 3 "Deploy" (Just "skipped") Nothing Nothing
              ],
            JobSteps
              "Lint"
              99
              [ JobStep 1 "Set up job" (Just "success") (Just "2026-12-30T14:24:15Z") (Just "2026-12-30T14:24:16Z"),
                JobStep 2 "Run lint" (Just "timed_out") (Just "2026-12-30T14:25:00Z") (Just "2026-12-30T14:25:05Z")
              ]
          ]
      )
      (parseRunJobs runJobsFixture),
    eq
      "single job parses"
      ( Right
          ( JobSteps
              "Build"
              99
              [ JobStep 1 "Set up job" (Just "success") (Just "2026-12-30T14:24:15Z") (Just "2026-12-30T14:24:16Z"),
                JobStep 2 "Run tests" (Just "failure") (Just "2026-12-30T14:25:00Z") (Just "2026-12-30T14:25:30Z"),
                JobStep 3 "Deploy" (Just "skipped") Nothing Nothing
              ]
          )
      )
      (parseJob jobFixture),
    isLeft "run jobs rejects non-object" (parseRunJobs (String "nope")),
    eq
      "failed steps collect failure and timed_out"
      (Right [("Build", 2), ("Lint", 2)])
      (fmap (concatMap failedSteps) (parseRunJobs runJobsFixture)),
    eq "step entry name parses" (Just ("Build", 23)) (parseStepEntryName "Build/23_Verify the thing.txt"),
    eq "step entry name rejects combined file" Nothing (parseStepEntryName "0_Build.txt"),
    eq "step entry name rejects system file" Nothing (parseStepEntryName "Build/system.txt"),
    eq "step entry name rejects non-numeric" Nothing (parseStepEntryName "Build/abc_x.txt"),
    eq
      "printable entries drop combined root files"
      ( Right
          [ "Build/1_Set up job.txt",
            "Build/2_Run tests.txt",
            "Build/3_Deploy.txt",
            "Build/system.txt",
            "Lint/1_Set up job.txt",
            "Lint/2_Run lint.txt"
          ]
      )
      (fmap (map leName . selectPrintableEntries) extractedLogs),
    eq
      "failed entries select failed steps only"
      (Right ["Build/2_Run tests.txt", "Lint/2_Run lint.txt"])
      ( do
          jobs <- parseRunJobs runJobsFixture
          map leName . selectFailedEntries jobs <$> extractedLogs
      ),
    eq
      "job failed entries scope to one job"
      (Right ["Build/2_Run tests.txt"])
      ( do
          job <- parseJob jobFixture
          map leName . selectJobFailedEntries job <$> extractedLogs
      ),
    eq
      "render entries frames each file"
      "===== Build/2_Run tests.txt =====\nbuild tests FAILED\n"
      (renderEntries [LogEntry "Build/2_Run tests.txt" "build tests FAILED"]),
    eq
      "printable entries keep everything in a degraded archive"
      ["0_Build.txt", "Build/system.txt"]
      ( map
          leName
          ( selectPrintableEntries
              [ LogEntry "0_Build.txt" "combined build",
                LogEntry "Build/system.txt" "build system"
              ]
          )
      ),
    eq
      "failed entries slice the combined file by step timestamps"
      ( Right
          [ LogEntry
              "Build/2_Run tests.txt"
              "2026-12-30T14:25:10.0000000Z test line one\ncontinuation line\n2026-12-30T14:25:20.0000000Z test FAILED here\n"
          ]
      )
      ( do
          jobs <- parseRunJobs runJobsFixture
          pure
            ( selectFailedEntries
                jobs
                [ LogEntry
                    "0_Build.txt"
                    "2026-12-30T14:24:50.0000000Z setup line\n2026-12-30T14:25:10.0000000Z test line one\ncontinuation line\n2026-12-30T14:25:20.0000000Z test FAILED here\n2026-12-30T14:26:00.0000000Z deploy line\n",
                  LogEntry "Build/system.txt" "build system"
                ]
            )
      ),
    -- QuickCheck properties for the pure core
    prop "property: repoRef parse/render round-trip" propRepoRefRoundTrip,
    prop "property: base64 encode/decode round-trip" propBase64RoundTrip,
    prop "property: contents response base64 round-trip" propContentsRoundTrip,
    prop "property: manifest parser is total" propManifestTotal,
    prop "property: registry parser is total" propRegistryParseTotal,
    prop "property: registry refusal is total" propRegistryRefusal
  ]

-- Registry accessor used by tests (kept tiny; Registry fields are the API)
regTokensForTest :: Registry -> [TokenEntry]
regTokensForTest = GhRest.Registry.registryTokens

-- ---------------------------------------------------------------------------
-- Client orchestration tests over a fake transport

fakeTransport :: IORef [RequestSpec] -> (RequestSpec -> (Int, ByteString)) -> HttpSend
fakeTransport record respond spec = do
  modifyIORef' record (++ [spec])
  let (status, body) = respond spec
  pure (Right (status, body))

clientTests :: IO [TestCase]
clientTests = do
  record <- newIORef []
  let respond spec
        | "/git/ref/heads/" `T.isInfixOf` reqUrl spec = (200, "{\"object\":{\"sha\":\"parent1\"}}")
        | "/git/commits/" `T.isInfixOf` reqUrl spec = (200, "{\"sha\":\"parent1\",\"tree\":{\"sha\":\"basetree\"}}")
        | "/git/blobs" `T.isInfixOf` reqUrl spec = (201, "{\"sha\":\"blob1\"}")
        | "/git/trees" `T.isInfixOf` reqUrl spec = (201, "{\"sha\":\"newtree\"}")
        | "/git/commits" `T.isInfixOf` reqUrl spec = (201, "{\"sha\":\"newcommit\"}")
        | "/git/refs/heads/" `T.isInfixOf` reqUrl spec = (200, "{\"ref\":\"refs/heads/dev\"}")
        | otherwise = (404, "{\"message\":\"unexpected\"}")
      send = fakeTransport record respond
  pure
    [ ( "push-files orchestration",
        case kvadrat of
          Left err -> pure (Fail (show err))
          Right r -> do
            result <- pushFiles send "hsurr:test" r "dev" "msg" [GhRest.Client.ResolvedFile "a.md" "hello"] ["gone.md"]
            reqs <- readIORef record
            pure $ case result of
              Left err -> Fail ("push failed: " ++ show err)
              Right value ->
                let urls = map reqUrl reqs
                    methods = map reqMethod reqs
                 in if length reqs == 6
                      && methods == [Get, Get, Post, Post, Post, Patch]
                      && field "commit" value == Just (String "newcommit")
                      then Pass
                      else Fail ("unexpected call sequence: " ++ show (zip methods urls))
      ),
      ( "push-files stops on first failure",
        case kvadrat of
          Left err -> pure (Fail (show err))
          Right r -> do
            let failing _ = pure (Right (500, "{\"message\":\"boom\"}"))
            result <- pushFiles failing "hsurr:test" r "dev" "msg" [GhRest.Client.ResolvedFile "a.md" "hello"] []
            pure $ case result of
              Left (HttpProblem 500 _) -> Pass
              other -> Fail ("expected HttpProblem 500, got " ++ show other)
      ),
      ( "runJson surfaces HTTP error",
        case kvadrat of
          Left err -> pure (Fail (show err))
          Right r -> do
            let unauthorized _ = pure (Right (401, "{\"message\":\"Bad credentials\"}"))
            result <- runJson unauthorized "hsurr:test" (repoRequest r)
            pure $ case result of
              Left (HttpProblem 401 _) -> Pass
              other -> Fail ("expected HttpProblem 401, got " ++ show other)
      ),
      ( "getRepo returns parsed JSON",
        case kvadrat of
          Left err -> pure (Fail (show err))
          Right r -> do
            let respond2 _ = pure (Right (200, "{\"full_name\":\"konsterna/kvadrat\"}"))
            result <- getRepo respond2 "hsurr:test" r
            pure $ case result of
              Right value | field "full_name" value == Just (String "konsterna/kvadrat") -> Pass
              other -> Fail ("unexpected: " ++ show other)
      ),
      ( "createBranch from sha posts ref directly",
        case kvadrat of
          Left err -> pure (Fail (show err))
          Right r -> do
            rec2 <- newIORef []
            let send2 = fakeTransport rec2 (\spec -> if "/git/refs" `T.isInfixOf` reqUrl spec then (201, "{\"ref\":\"refs/heads/x\"}") else (404, "{}"))
            result <- createBranch send2 "hsurr:test" r "x" (FromSha "0123456789abcdef0123456789abcdef01234567")
            reqs <- readIORef rec2
            pure $ case (result, reqs) of
              (Right _, [one]) | reqMethod one == Post -> Pass
              other -> Fail ("unexpected: " ++ show (void result, map reqUrl reqs) ++ show other)
      ),
      ( "createBranch from branch resolves first",
        case kvadrat of
          Left err -> pure (Fail (show err))
          Right r -> do
            rec3 <- newIORef []
            let send3 = fakeTransport rec3 (\spec -> if "/git/ref/" `T.isInfixOf` reqUrl spec then (200, "{\"object\":{\"sha\":\"sha9\"}}") else (201, "{\"ref\":\"refs/heads/y\"}"))
            result <- createBranch send3 "hsurr:test" r "y" (FromBranch "main")
            reqs <- readIORef rec3
            pure $ case (result, reqs) of
              (Right _, [getReq, postReq]) | reqMethod getReq == Get && reqMethod postReq == Post -> Pass
              other -> Fail ("unexpected sequence: " ++ show (map reqUrl reqs) ++ " / " ++ show other)
      ),
      ( "getFileBytes decodes content",
        case kvadrat of
          Left err -> pure (Fail (show err))
          Right r -> do
            let send4 _ = pure (Right (200, "{\"encoding\":\"base64\",\"content\":\"aGVsbG8=\"}"))
            result <- getFileBytes send4 "hsurr:test" r "a.md" Nothing
            pure $ case result of
              Right bytes | bytes == "hello" -> Pass
              other -> Fail ("unexpected: " ++ show other)
      ),
      ( "deleteBranch uses DELETE",
        case kvadrat of
          Left err -> pure (Fail (show err))
          Right r -> do
            rec5 <- newIORef []
            let send5 = fakeTransport rec5 (const (204, ""))
            result <- deleteBranch send5 "hsurr:test" r "muse-x"
            reqs <- readIORef rec5
            pure $ case (result, reqs) of
              (Right _, [one]) | reqMethod one == Delete -> Pass
              other -> Fail ("unexpected: " ++ show other)
      ),
      ( "closePull patches state",
        case kvadrat of
          Left err -> pure (Fail (show err))
          Right r -> do
            let send6 _ = pure (Right (200, "{\"number\":7,\"state\":\"closed\"}"))
            result <- closePull send6 "hsurr:test" r 7
            pure $ case result of
              Right value | field "state" value == Just (String "closed") -> Pass
              other -> Fail ("unexpected: " ++ show other)
      ),
      ( "updatePull patches and returns",
        case kvadrat of
          Left err -> pure (Fail (show err))
          Right r -> do
            recU <- newIORef []
            let sendU = fakeTransport recU (const (200, "{\"number\":7,\"title\":\"T2\"}"))
            result <- updatePull sendU "hsurr:test" r 7 (PullUpdate (Just "T2") Nothing Nothing Nothing)
            reqs <- readIORef recU
            pure $ case (result, reqs) of
              (Right value, [one])
                | reqMethod one == Patch && field "title" value == Just (String "T2") -> Pass
              other -> Fail ("unexpected: " ++ show other)
      ),
      ( "createIssue returns number",
        case kvadrat of
          Left err -> pure (Fail (show err))
          Right r -> do
            let send7 _ = pure (Right (201, "{\"number\":5}"))
            result <- createIssue send7 "hsurr:test" r (GhRest.Core.IssueDraft "T" Nothing)
            pure $ case result of
              Right value | field "number" value == Just (Number 5) -> Pass
              other -> Fail ("unexpected: " ++ show other)
      ),
      ( "createPull returns number",
        case kvadrat of
          Left err -> pure (Fail (show err))
          Right r -> do
            let send8 _ = pure (Right (201, "{\"number\":9}"))
            result <- createPull send8 "hsurr:test" r (PullDraft "T" "feat" "main" Nothing)
            pure $ case result of
              Right value | field "number" value == Just (Number 9) -> Pass
              other -> Fail ("unexpected: " ++ show other)
      ),
      ( "listRuns returns workflow_runs",
        case kvadrat of
          Left err -> pure (Fail (show err))
          Right r -> do
            let send9 _ = pure (Right (200, "{\"total_count\":0,\"workflow_runs\":[]}"))
            result <- listRuns send9 "hsurr:test" r
            pure $ case result of
              Right value | field "total_count" value == Just (Number 0) -> Pass
              other -> Fail ("unexpected: " ++ show other)
      ),
      ( "createRelease returns the created release",
        case kvadrat of
          Left err -> pure (Fail (show err))
          Right r -> do
            rec10 <- newIORef []
            let send10 = fakeTransport rec10 (const (201, "{\"id\":99,\"tag_name\":\"v1\",\"draft\":true}"))
            result <-
              createRelease
                send10
                "hsurr:test"
                r
                (ReleaseDraft "v1" Nothing Nothing Nothing (Just True) Nothing Nothing)
            reqs <- readIORef rec10
            pure $ case (result, reqs) of
              (Right value, [one])
                | field "id" value == Just (Number 99)
                    && reqMethod one == Post
                    && field "tag_name" (bodyJson one) == Just (String "v1") ->
                    Pass
              other -> Fail ("unexpected: " ++ show (void result, map reqUrl reqs) ++ show other)
      ),
      ( "listReleases returns the release array",
        case kvadrat of
          Left err -> pure (Fail (show err))
          Right r -> do
            let send11 _ = pure (Right (200, "[{\"id\":1,\"tag_name\":\"v1\"}]"))
            result <- listReleases send11 "hsurr:test" r
            pure $ case result of
              Right value | value == jsonValue "[{\"id\":1,\"tag_name\":\"v1\"}]" -> Pass
              other -> Fail ("unexpected: " ++ show other)
      ),
      ( "listReleaseAssets addresses the release",
        case kvadrat of
          Left err -> pure (Fail (show err))
          Right r -> do
            rec12 <- newIORef []
            let send12 = fakeTransport rec12 (const (200, "[{\"id\":7,\"name\":\"a.tar.gz\"}]"))
            result <- listReleaseAssets send12 "hsurr:test" r 42
            reqs <- readIORef rec12
            pure $ case (result, reqs) of
              (Right value, [one])
                | value == jsonValue "[{\"id\":7,\"name\":\"a.tar.gz\"}]"
                    && reqUrl one == "https://api.github.com/repos/konsterna/kvadrat/releases/42/assets?per_page=100" ->
                    Pass
              other -> Fail ("unexpected: " ++ show (void result, map reqUrl reqs) ++ show other)
      ),
      ( "downloadBytes follows one redirect and drops auth",
        case kvadrat of
          Left err -> pure (Fail (show err))
          Right r -> do
            rec6 <- newIORef []
            let dl = fakeDownload rec6 (logsDownloadResponder logsZipBytes)
            result <- downloadBytes dl "hsurr:test" (runLogsRequest r 99)
            reqs <- readIORef rec6
            pure $ case (result, reqs) of
              (Right bytes, [firstReq, secondReq])
                | bytes /= logsZipBytes -> Fail "payload bytes differ"
                | lookup "Authorization" (reqHeaders firstReq) /= Just ("Bearer " <> "hsurr:test") ->
                    Fail ("first request auth header: " ++ show (reqHeaders firstReq))
                | isJust (lookup "Authorization" (reqHeaders secondReq)) ->
                    Fail ("second request carried auth: " ++ show (reqHeaders secondReq))
                | otherwise -> Pass
              other -> Fail ("unexpected shape: " ++ show (fmap BS.length result, length reqs) ++ " / " ++ show (void other))
      ),
      ( "downloadBytes refuses redirect loops",
        case kvadrat of
          Left err -> pure (Fail (show err))
          Right r -> do
            let looping _ = pure (Right (302, [("Location", "https://signed.example/loop")], ""))
            result <- downloadBytes looping "hsurr:test" (runLogsRequest r 99)
            pure $ case result of
              Left (TransportProblem _) -> Pass
              other -> Fail ("expected TransportProblem, got " ++ show (fmap BS.length other))
      ),
      ( "downloadBytes surfaces HTTP error",
        case kvadrat of
          Left err -> pure (Fail (show err))
          Right r -> do
            let missing _ = pure (Right (404, [], "{\"message\":\"Not Found\"}"))
            result <- downloadBytes missing "hsurr:test" (runLogsRequest r 99)
            pure $ case result of
              Left (HttpProblem 404 _) -> Pass
              other -> Fail ("expected HttpProblem 404, got " ++ show (fmap BS.length other))
      ),
      ( "runLogs plain prints step files without combined files",
        case kvadrat of
          Left err -> pure (Fail (show err))
          Right r -> do
            rec7 <- newIORef []
            let dl = fakeDownload rec7 (logsDownloadResponder logsZipBytes)
                noSend _ = pure (Left (TransportProblem "runLogs plain must not call the JSON transport"))
            result <- runLogs dl noSend "hsurr:test" r 99 False
            pure $ case result of
              Right out
                | "build setup" `BS.isInfixOf` out
                    && "build system" `BS.isInfixOf` out
                    && not ("combined build" `BS.isInfixOf` out) ->
                    Pass
              other -> Fail ("unexpected: " ++ show (fmap (BS.take 120) other))
      ),
      ( "runLogs failed-only prints failed steps only",
        case kvadrat of
          Left err -> pure (Fail (show err))
          Right r -> do
            rec8 <- newIORef []
            let dl = fakeDownload rec8 (logsDownloadResponder logsZipBytes)
                jobsSend spec
                  | "/actions/runs/99/jobs" `T.isInfixOf` reqUrl spec =
                      pure (Right (200, BL.toStrict (encode runJobsFixture)))
                  | otherwise = pure (Right (404, "{}"))
            result <- runLogs dl jobsSend "hsurr:test" r 99 True
            pure $ case result of
              Right out
                | "build tests FAILED" `BS.isInfixOf` out
                    && "lint timed out" `BS.isInfixOf` out
                    && not ("build setup" `BS.isInfixOf` out)
                    && not ("combined build" `BS.isInfixOf` out) ->
                    Pass
              other -> Fail ("unexpected: " ++ show (fmap (BS.take 120) other))
      ),
      ( "jobLogs plain returns text payload unchanged",
        case kvadrat of
          Left err -> pure (Fail (show err))
          Right r -> do
            rec9 <- newIORef []
            let dl = fakeDownload rec9 (logsDownloadResponder "plain log text")
                noSend _ = pure (Left (TransportProblem "jobLogs plain must not call the JSON transport"))
            result <- jobLogs dl noSend "hsurr:test" r 55 False
            pure $ case result of
              Right out | out == "plain log text" -> Pass
              other -> Fail ("unexpected: " ++ show (fmap (BS.take 120) other))
      ),
      ( "jobLogs failed-only scopes the run zip to the job",
        case kvadrat of
          Left err -> pure (Fail (show err))
          Right r -> do
            recA <- newIORef []
            let dl = fakeDownload recA (logsDownloadResponder logsZipBytes)
                jobSend spec
                  | "/actions/jobs/55" `T.isInfixOf` reqUrl spec =
                      pure (Right (200, BL.toStrict (encode jobFixture)))
                  | otherwise = pure (Right (404, "{}"))
            result <- jobLogs dl jobSend "hsurr:test" r 55 True
            pure $ case result of
              Right out
                | "build tests FAILED" `BS.isInfixOf` out
                    && not ("lint timed out" `BS.isInfixOf` out)
                    && not ("build setup" `BS.isInfixOf` out) ->
                    Pass
              other -> Fail ("unexpected: " ++ show (fmap (BS.take 120) other))
      )
    ]

-- | A scripted 'HttpDownload': records every request, answers from
-- the given responder.
fakeDownload ::
  IORef [RequestSpec] ->
  (RequestSpec -> (Int, [(ByteString, ByteString)], ByteString)) ->
  HttpDownload
fakeDownload record respond spec = do
  modifyIORef' record (++ [spec])
  pure (Right (respond spec))

-- | Responder for the logs downloads: the API URL answers a
-- redirect to a signed URL, which serves the payload with no auth.
logsDownloadResponder ::
  ByteString ->
  RequestSpec ->
  (Int, [(ByteString, ByteString)], ByteString)
logsDownloadResponder payload spec
  | "https://signed.example/" `T.isPrefixOf` reqUrl spec = (200, [], payload)
  | "/logs" `T.isSuffixOf` reqUrl spec =
      (302, [("Location", "https://signed.example/download?sig=abc")], "")
  | otherwise = (404, [], "{}")

-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  dynamic <- clientTests
  let allTests = tests ++ dynamic
  results <- mapM runTest allTests
  let failures = [name | (name, Just _) <- results]
  forM_ results $ \(name, failure) -> case failure of
    Nothing -> putStrLn ("PASS " ++ name)
    Just msg -> putStrLn ("FAIL " ++ name ++ ": " ++ msg)
  putStrLn (show (length allTests - length failures) ++ "/" ++ show (length allTests) ++ " tests passed")
  unless (null failures) exitFailure
  where
    runTest (name, action) = do
      outcome <- action
      pure $ case outcome of
        Pass -> (name, Nothing)
        Fail msg -> (name, Just msg)
