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
    redirects refused, adapted from the Garmin transport.
  - `GhRest.Client` — orchestration over an injected `HttpSend`;
    `pushFiles` runs the Git Data sequence (branch ref → commit →
    base tree → blobs → tree → commit → non-force ref update) and
    stops at the first failure, leaving the branch untouched.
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
  `list-releases`, `list-release-assets`.

## Build notes

- GHC 9.10.3 + cabal 3.16 (ghcup). `-Wall -Werror` everywhere.
- `cabal.project` pins the dependency versions present in the local
  cabal store (the sandbox has no `libgmp.so` linker symlink;
  dependency rebuilds fail at link time, so versions are pinned to
  the cached ones). `cabal.project.local` (not published) adds
  `extra-lib-dirs` pointing at a local `.lib/` with a
  `libgmp.so -> libgmp.so.10` symlink, the same workaround the
  Garmin connector uses.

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
