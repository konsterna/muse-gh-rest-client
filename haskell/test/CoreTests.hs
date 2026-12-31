{-# LANGUAGE OverloadedStrings #-}

module CoreTests (coreTests) where

-- Test suite for the gh-rest-client (custom.gh-rest connector).
-- Written BEFORE the implementation (strict TDD): the first run must
-- fail because the GhRest.* modules do not exist yet.
--
-- No test touches the network or a real credential: pure-core tests
-- plus client orchestration over a scripted fake transport.

import Data.Aeson (Value (..), object, (.=))
import Data.Text (Text)
import qualified Data.Vector as V
import GhRest.Core (IssueDraft (..), ListState (..), Method (..), PullDraft (..), PullState (..), PullUpdate (..), RefSource (..), ReleaseDraft (..), RequestSpec (..), TreeEntry (..), apiBase, branchRefRequest, closePullRequest, createBlobRequest, createCommitRequest, createIssueRequest, createPullRequest, createRefRequest, createReleaseRequest, createTreeRequest, decodeContentsResponse, deleteRefRequest, fileContentsRequest, listIssuesRequest, listPullsRequest, listReleaseAssetsRequest, listReleasesRequest, listRunsRequest, parseCommitTreeSha, parseCreatedNumber, parseIssueDraft, parseListState, parseManifest, ManifestEntry (..), parseObjectSha, parsePullDraft, parsePullUpdate, parseRefSource, parseReleaseDraft, renderMethod, repoRequest, resolveRefRequest, updatePullRequest, updateRefRequest, withBearerAuth)
import TestSupport

coreTests :: [TestCase]
coreTests =
  [ -- Core: basic requests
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
      "bearer auth header"
  ]
