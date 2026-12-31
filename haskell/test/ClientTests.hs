{-# LANGUAGE OverloadedStrings #-}

module ClientTests (clientTests) where

-- Test suite for the gh-rest-client (custom.gh-rest connector).
-- Written BEFORE the implementation (strict TDD): the first run must
-- fail because the GhRest.* modules do not exist yet.
--
-- No test touches the network or a real credential: pure-core tests
-- plus client orchestration over a scripted fake transport.

import Control.Monad (void)
import Data.Aeson (Value (..), encode)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.IORef (newIORef, readIORef)
import Data.Maybe (isJust)
import qualified Data.Text as T
import GhRest.Client (ResolvedFile (..), closePull, createBranch, createIssue, createPull, createRelease, deleteBranch, downloadBytes, getFileBytes, getRepo, jobLogs, listReleaseAssets, listReleases, listRuns, pushFiles, runJson, runLogs, updatePull)
import GhRest.Core (IssueDraft (..), Method (..), PullDraft (..), PullUpdate (..), RefSource (..), ReleaseDraft (..), RequestSpec (..), runLogsRequest, repoRequest)
import GhRest.Error (ClientError (..))
import TestSupport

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
