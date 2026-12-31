{-# LANGUAGE OverloadedStrings #-}

module TestSupport (Outcome (..), TestCase, ok, eq, isLeft, jsonValue, field, bodyJson, kvadrat, withRepo, registryJson, regTokensForTest, fixtureZip, logsZipEntries, logsZipBytes, runJobsFixture, jobFixture, extractedLogs, isZipPayload, entryNames, fakeTransport, fakeDownload, logsDownloadResponder) where

-- Test suite for the gh-rest-client (custom.gh-rest connector).
-- Written BEFORE the implementation (strict TDD): the first run must
-- fail because the GhRest.* modules do not exist yet.
--
-- No test touches the network or a real credential: pure-core tests
-- plus client orchestration over a scripted fake transport.

import Data.Aeson (Value (..), eitherDecodeStrict)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, modifyIORef')
import Data.Text (Text)
import qualified Data.Text as T
import qualified Codec.Archive.Zip as Zip
import GhRest.Client (HttpDownload, HttpSend)
import GhRest.Core (RequestSpec (..))
import GhRest.Error (ClientError (..))
import GhRest.Logs (LogEntry (..), LogPayload (..), extractZipEntries)
import GhRest.Registry (Registry, RepoRef, TokenEntry (..), registryTokens, mkRepoRef)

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

registryJson :: ByteString
registryJson =
  "{\"version\":1,\"owner\":\"konsterna\",\"tokens\":[\
  \{\"repo\":\"konsterna/kvadrat\",\"token_name\":\"muse-kvadrat\",\"vault_provider\":\"custom.gh-rest-kvadrat\",\"status\":\"verified\",\"issued\":\"2026-12-30\",\"expires\":\"2027-03-30\"},\
  \{\"repo\":\"konsterna/stroke\",\"token_name\":\"muse-stroke\",\"vault_provider\":\"custom.gh-rest-stroke\",\"status\":\"pending\",\"issued\":null,\"expires\":null}]}"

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

regTokensForTest :: Registry -> [TokenEntry]
regTokensForTest = GhRest.Registry.registryTokens

fakeTransport :: IORef [RequestSpec] -> (RequestSpec -> (Int, ByteString)) -> HttpSend
fakeTransport record respond spec = do
  modifyIORef' record (++ [spec])
  let (status, body) = respond spec
  pure (Right (status, body))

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
