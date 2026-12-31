# muse-gh-rest-client

A small Haskell CLI that talks to the GitHub REST API
(`api.github.com`) with **one fine-grained personal access token per
repository**, stored in the Secure Vault of
[Muse](https://muse.ai) (Meta's personal AI agent) and used through
short-lived surrogates — built as a custom Muse connector so that
routine repository work (reading files, pushing commits, opening
pull requests) does not stop at an approval prompt every time.

## Why this connector exists

Muse's standard GitHub connector is convenient, but **every write
operation through it requires a fresh human approval**. That is a
reasonable default for a general-purpose integration, but it makes
any automated or multi-step workflow — create a branch, push files,
open a PR, repeat across several repositories — stall at each step
waiting for a click.

This connector removes that gate under a specific, deliberate set of
preconditions:

- The target repositories are **public**, and
- they are protected by **strict branch protection** (required pull
  requests, required status checks), so a token that can push to a
  working branch still cannot land anything on `main` unilaterally.

Under those preconditions, the residual risk of an unattended token
is bounded by the repository's own rules, and the approval gate adds
friction without adding much safety. If your repositories are
private or unprotected, this trade-off is probably **not** for you —
keep the standard connector.

Why REST and not GitHub's official MCP server? The natural design
was to connect Muse's custom-connector credential flow to the
hosted GitHub MCP server (`api.githubcopilot.com`). That route is
blocked: Muse's connect page refuses to register a custom
connector for a host that belongs to a built-in service ("this
service cannot be added as a custom connector; check the built-in
options under Settings → Connectors"), and the refusal happens by
host, not by provider name — a neutral provider slug was refused
too. The REST API host `api.github.com` is accepted by the same
flow, and the same fine-grained PATs work for both APIs, so this
client speaks REST directly. Everything the workflow needs —
contents, the Git Data API for atomic multi-file pushes, pull
requests, issues, Actions runs — is available over REST.

## Quickstart

You need a Muse environment with the Secure Vault custom-connector
flow. The client itself comes in two forms: a **prebuilt binary**
(fast path — all Muse VMs share the same Ubuntu 24.04 x86_64
image, so one build runs on all of them) or a **source build**
(GHC + cabal via [ghcup](https://www.haskell.org/ghcup/), developed
against GHC 9.10.3, cabal 3.16).

### Option A — prebuilt binary from the GitHub Release (fast path)

```bash
# 1. Download the release package and its checksum file
#    (https://github.com/konsterna/muse-gh-rest-client/releases/tag/v0.2.0)
gh release download v0.2.0 --repo konsterna/muse-gh-rest-client \
  --pattern 'muse-gh-rest-client-0.2.0-linux-x86_64*'

# 2. Verify BEFORE unpacking or running anything: the release
#    attestation, the asset attestation, and the checksums.
gh release verify v0.2.0 --repo konsterna/muse-gh-rest-client
gh release verify-asset v0.2.0 muse-gh-rest-client-0.2.0-linux-x86_64.tar.gz \
  --repo konsterna/muse-gh-rest-client
sha256sum -c muse-gh-rest-client-0.2.0-linux-x86_64.tar.gz.sha256

# 3. Unpack, verify the per-file checksums inside, place the binary
tar -xzf muse-gh-rest-client-0.2.0-linux-x86_64.tar.gz
cd muse-gh-rest-client-0.2.0-linux-x86_64
sha256sum -c SHA256SUMS
cp gh-rest-client ../bin/gh-rest-client   # or any stable location
```

If any verification step fails, stop — do not run the binary.
See [docs/setup.md](docs/setup.md) step 4 for details, including
how the binary was built and how to reproduce it from source.

### Option B — build from source

```bash
cd haskell
cabal build exe:gh-rest-client
cp "$(cabal list-bin exe:gh-rest-client)" ../bin/gh-rest-client
```

### Then, for both routes

```bash
# 1. Create a registry (see docs/setup.md for the full procedure:
#    one fine-grained PAT per repo, one Vault registration per repo)
$EDITOR ../tokens.json

# 2. Read a repository (uses that repo's own token)
../bin/gh-rest-client repo --repo owner/repo
```

The full, ordered setup — issuing the PATs, registering them in the
Vault, writing the registry, building — is in
[docs/setup.md](docs/setup.md). After setup, run the
[smoke test](docs/smoke-test.md) once per repository before trusting
the write path.

## Commands

| Command | What it does |
|---|---|
| `repo --repo owner/repo` | Repository metadata (GET /repos) |
| `get-file --repo owner/repo --path P [--ref R]` | File contents, decoded from base64, raw bytes to stdout |
| `list-issues --repo owner/repo [--state open\|closed\|all]` | List issues |
| `create-issue --repo owner/repo --arguments-file F` | Create an issue from `{"title", "body"?}` |
| `list-pulls --repo owner/repo [--state ...]` | List pull requests |
| `create-pull --repo owner/repo --arguments-file F` | Create a PR from `{"title", "head", "base", "body"?}` |
| `create-branch --repo owner/repo --branch B --from REF-or-SHA` | Create a branch |
| `push-files --repo owner/repo --branch B --message M --manifest F` | Push many files as **one commit** via the Git Data API |
| `list-runs --repo owner/repo` | Recent Actions workflow runs (read-only) |
| `run-logs --repo owner/repo --run ID [--failed-only]` | Print a run's logs (log text to stdout; `--failed-only` keeps only the failed steps) |
| `job-logs --repo owner/repo --job ID [--failed-only]` | Print one job's logs (log text to stdout; `--failed-only` keeps only that job's failed steps) |
| `close-pull --repo owner/repo --number N` | Close a pull request |
| `delete-branch --repo owner/repo --branch B` | Delete a branch |
| `update-pull --repo owner/repo --number N --arguments-file F` | Update a PR from `{"title"?, "body"?, "state"?, "base"?}` (at least one field) |
| `create-release --repo owner/repo --arguments-file F` | Create a release from `{"tag_name", "target_commitish"?, "name"?, "body"?, "draft"?, "prerelease"?, "generate_release_notes"?}` (only `tag_name` is required; present fields are passed through) |
| `list-releases --repo owner/repo` | List releases, including drafts visible to the token |
| `list-release-assets --repo owner/repo --release ID` | List a release's assets |

Release **asset upload is not supported**: uploads go to `uploads.github.com`, which the Muse credential-surrogate substitution does not cover (a live probe on 2026-12-31 returned 401 "Requires authentication" while the same surrogate worked against `api.github.com`). Create draft releases with `create-release`, then upload assets with an authenticated tool such as `gh`.

Exit codes: `0` success (result JSON on stdout, except `get-file`,
which writes raw bytes, and `run-logs`/`job-logs`, which write log
text), `1` operational failure, `2` usage error —
including a registry refusal, which happens **before** any network
call when a repository is not registered or its token is not
verified.

## Documentation

- [docs/install-with-muse.md](docs/install-with-muse.md) — let
  your own Muse install it for you: a ready-to-paste,
  supply-chain-hardened prompt.
- [docs/setup.md](docs/setup.md) — full installation: PAT issuance,
  Vault registration, the `tokens.json` registry format, building.
- [docs/smoke-test.md](docs/smoke-test.md) — the first smoke test,
  step by step with expected output: read → branch → push → PR →
  close → delete.
- [docs/security.md](docs/security.md) — the security model:
  surrogates, per-repo tokens, registry refusals, what is never
  stored or logged.
- [docs/troubleshooting.md](docs/troubleshooting.md) — 401s, the
  post-registration authd 403, the built-in-service refusal, and
  other failure modes.

## Layout

```text
bin/gh-rest-client   the built executable
haskell/             Haskell sources (library, CLI, tests, SPEC.md)
docs/                these guides
tokens.json          YOUR live registry — operator-local, never commit
                     real entries to a public tree (see docs/setup.md
                     for the format and an example)
```

## License

MIT
