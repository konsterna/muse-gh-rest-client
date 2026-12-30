# gh-rest-client — SPEC

Haskell client for the `custom.gh-rest` connector: GitHub REST API
(`https://api.github.com`) with one fine-grained PAT per repository,
held in Muse's Secure Vault and reached through authd surrogates.

This project is intended for publication as the public repository
`konsterna/muse-gh-rest-client` (MIT, English only). The live token
registry (`tokens.json` with real entries) and the ad-hoc
verification scripts under `work/` are operator-local files and are
not part of the published tree.

## Design

- **Route**: REST, not MCP. Muse's connect page rejected the GitHub
  MCP host (`api.githubcopilot.com`) as a built-in service, both under
  a `github-*` provider slug and under a neutral slug, so a custom
  connector cannot hold a credential for that host. The same
  fine-grained PATs work against `api.github.com`, which the connect
  page accepted (provider slugs `gh-rest-<repo>`).
- **Per-repo credentials**: the Vault holds one credential per
  connection, so each repository has its own registration
  (`custom.gh-rest-<repo>`, `bearer_header` placement). The client
  resolves repo → vault provider from the registry file
  (`tokens.json`, path overridable via `GH_REST_REGISTRY`). A repo
  that is not in the registry, or whose token status is not
  `verified`, is refused before any credential fetch or network call
  (exit 2).
- **Modules** (pure core / imperative shell, errors as `Either`):
  - `GhRest.Error` — `ClientError` ADT (credential / transport /
    HTTP / parse / registry / usage).
  - `GhRest.Registry` — `RepoRef` parsing (Parse, Don't Validate)
    and `tokens.json` parsing + lookup with the refusal rules above.
  - `GhRest.Core` — pure request builders and response parsers for
    every endpoint, the Git Data API building blocks, the
    push-files manifest parser, and base64 contents decoding.
  - `GhRest.Credential` — authd surrogate fetch over the Unix
    socket, adapted from the Garmin connector's proven module; the
    credential name is a parameter, and only `bearer_header`
    placement is accepted. Surrogates are never logged.
  - `GhRest.Transport` — http-client with the environment proxy
    (the surrogate swap happens on the proxied egress path),
    redirects refused, adapted from the Garmin transport. A second
    path, `newHttpDownload`, reports a response (status, headers,
    body) without following redirects — handling both ways
    http-client signals an unfollowed redirect (the response
    itself, or a `TooManyRedirects` exception carrying the response
    history) — so the client can follow download redirects itself.
  - `GhRest.Logs` — pure core for Actions log downloads: ZIP
    extraction (via `zip-archive`), payload classification (a run's
    logs are a ZIP of per-step files; a job's logs are one
    plain-text file), jobs-response parsing, and failed-step
    selection.
  - `GhRest.Client` — orchestration over an injected `HttpSend`;
    `pushFiles` runs the Git Data sequence (branch ref → commit →
    base tree → blobs → tree → commit → non-force ref update) and
    stops at the first failure, leaving the branch untouched.
    `downloadBytes` follows the logs endpoints' redirect itself:
    only the first request (to `api.github.com`) carries the Bearer
    surrogate; the signed download URL is fetched with no
    Authorization header, over at most 5 hops.
  - `app/Main.hs` — hand-rolled CLI; exit codes 0 (success), 1
    (operational failure), 2 (usage error / registry refusal).
- **Commands**: `repo`, `get-file` (writes the decoded raw bytes to
  stdout), `list-issues`, `create-issue`, `list-pulls`,
  `create-pull`, `create-branch`, `push-files` (one commit, manifest
  entries `{path, contentFile}` / `{path, delete: true}`, content
  files resolved relative to the manifest), `list-runs`,
  `close-pull`, `update-pull`, `delete-branch`, `create-release`
  (arguments-file JSON: `tag_name` required, `target_commitish` /
  `name` / `body` / `draft` / `prerelease` /
  `generate_release_notes` passed through when present),
  `list-releases`, `list-release-assets`, `run-logs` / `job-logs`
  (download and print Actions logs; `--failed-only` prints only
  the failed steps' logs, mirroring `gh run view --log-failed`).

## Build notes

- GHC 9.10.3 + cabal 3.16 (ghcup). `-Wall -Werror` everywhere.
- `cabal.project` pins the dependency versions present in the local
  cabal store (the sandbox has no `libgmp.so` linker symlink;
  dependency rebuilds fail at link time, so versions are pinned to
  the cached ones). `cabal.project.local` (not published) adds
  `extra-lib-dirs` pointing at a local `.lib/` with a
  `libgmp.so -> libgmp.so.10` symlink, the same workaround the
  Garmin connector uses. Store builds of new dependencies (e.g.
  `digest`, pulled in by `zip-archive`) do not see that
  `extra-lib-dirs`; build once with
  `LIBRARY_PATH=<haskell dir>/.lib cabal build` so their link steps
  find `libgmp.so`. CI installs `libgmp-dev` and needs neither
  workaround.

## TDD record (RED → GREEN)

1. Test suite written first (75 tests: registry parsing and refusal
   rules, request builders, response parsers, manifest parsing,
   credential/surrogate parsing, and client orchestration over a
   scripted fake transport, including the full push-files call
   sequence and failure stop).
2. RED (verified): `cabal test` failed with
   `can't find source for GhRest/Error` — the test suite could not
   build because no `GhRest.*` modules existed. (An earlier attempt
   had failed while building dependencies with
   `cannot find -lgmp`; that environment issue was resolved as
   described under Build notes before the RED run.)
3. Implementation written module by module; compile errors fixed
   without weakening any test (one test-side arithmetic fix before
   implementation: the push-files sequence is 6 calls, not 7).
4. GREEN (verified): **75/75 tests passed**, library + executable +
   test suite all build clean under `-Wall -Werror`.

## Live verification (2026-12-30)

Reads (all through the built `bin/gh-rest-client`):

- `repo` for all six registered repositories
  (`konsterna/kvadrat`, `konsterna/stroke`, `konsterna/fc1500`,
  `konsterna/wardrobe`, `konsterna/my-wardrobe`,
  `konsterna/nephele`) → HTTP 200 JSON each.
- `get-file README.md`, `list-issues`, `list-pulls`, `list-runs` on
  `konsterna/kvadrat` → 200 each (file decoded correctly from
  base64).
- Unregistered repo → `registry: repository is not in the registry`,
  exit 2, no network call. Unknown command → exit 2.

## Release commands and the uploads.github.com probe (2026-12-31)

`create-release`, `list-releases`, and `list-release-assets` were
added for issues #19 and #16 (TDD: the new tests failed to build
with GHC-61689 "not exported" errors before the implementation;
the combined tree passes 108/108 tests and HLint reports no hints after).

**Asset upload is deliberately not implemented.** A live probe was
run before the design was settled: a throwaway harness using only
the client's own credential/transport stack created a draft release
on `konsterna/nephele` through `api.github.com` (draft id
504117214, tag `connector-smoke-0.4.0`), then attempted a tiny
asset upload against that release's `upload_url` on
`uploads.github.com` with the same Bearer surrogate. The upload was
rejected with **401 "Requires authentication"**: the Muse authd
surrogate substitution covers `api.github.com` only, so the client
cannot authenticate to the upload host, and no workaround that
sends the surrogate elsewhere is acceptable. Release asset uploads
therefore stay with an authenticated tool such as `gh` until the
surrogate coverage changes; this is the remaining gap in issue
#16, whose final acceptance criterion (one real release produced
end-to-end through the client) can only be proven at the next
release.

Live smoke of the shipped commands on `konsterna/nephele`:
`create-release` created draft id 504121201 (tag
`connector-smoke-0.4.0-cli`, draft), `list-releases` showed both
smoke drafts, `list-release-assets` on the probe draft returned
`[]`, and an unregistered repository was refused with exit 2
before any network call. Both drafts are left in place for the
operator to delete.

Write smoke on `konsterna/kvadrat` only, fully cleaned up:

1. `create-branch muse-connector-smoke --from main` → created at
   main head `fb498806f4da785c3b73923cdb3f05f8a44e833c`.
2. `push-files` one file `docs/muse-connector-smoke.md` → one
   commit `32c053c0cdfea4eb0acd2bed82cceb45795e469b`
   (tree `e01f815f96a40a89179dd37da998740fa93a012f`).
3. Read back the file on the branch → content matched.
4. `create-pull` → PR **#133** opened.
5. `close-pull 133` → state `closed` (never merged).
6. `delete-branch muse-connector-smoke` → deleted; a subsequent
   `get-file --ref muse-connector-smoke` returned HTTP 404
   ("No commit found for the ref"), and `list-pulls` showed no open
   PRs. No lasting changes remain in the repository.

## Actions logs (issue #20, 2026-12-31)

Probe first (throwaway harness over the client's own credential
stack, `konsterna/stroke` run `52769364464`):

1. `GET /repos/konsterna/stroke/actions/runs/52769364464/logs`
   with the surrogate → **302**, `Location` on
   `results-receiver.actions.githubusercontent.com` (signed
   `filename` + `signature` query parameters).
2. The signed URL fetched with **no** Authorization header →
   **200**, `application/zip`. The job-logs endpoint redirects to
   `productionresultssa8.blob.core.windows.net` and serves one
   plain-text file (UTF-8 BOM, timestamped lines) instead of a ZIP.

So the download path is viable under the connector's egress
policy; the surrogate is never sent to the redirect target.

Archive shapes observed live:

- Normal run archive: one combined file per job at the root
  (`0_<job name>.txt`, …), plus `<job name>/system.txt` and one
  `<job name>/<step number>_<step name>.txt` per step.
- The same endpoint for run `52769364464` later served a
  **degraded** archive with only the combined file and
  `system.txt` (48,049 bytes; the per-step form was 103,510 bytes
  when first probed). Failed-only selection therefore falls back
  to slicing the combined file by the failed step's
  `started_at`/`completed_at` window from the jobs API (second
  granularity, inclusive; untimestamped continuation lines follow
  the preceding timestamp). Plain `run-logs` on a degraded archive
  prints everything it contains.
- `job-logs --failed-only` selects the job's failed steps out of
  its run's archive (same selection as `run-logs --failed-only`,
  scoped to the one job): the plain-text job log has no reliable
  per-step boundaries to filter by.

Live smoke (built binary, `konsterna/stroke`):

- `run-logs --run 52769364464 --failed-only` → exactly step 23
  ("Verify the assembled site in a real browser", 49,223 bytes),
  including its `1 check(s) failed.` and
  `[ELIFECYCLE] Command failed with exit code 1.` lines.
- `run-logs --run 52781597738` (successful run) → 440,258 bytes of
  framed per-step files.
- `job-logs --job 163329890694` → the job's full 430,992-byte text
  log; `--failed-only` → the same step-23 slice as above.
- Unregistered repo → registry refusal, exit 2, before any network
  call. One transient `http 403` with an empty body was seen on the
  first smoke attempt and did not reproduce on retry.
