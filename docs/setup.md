# Setup

The full installation, in order. You will repeat steps 1–2 **once
per repository**: the design uses one fine-grained PAT and one Vault
registration per repository, so a token can never reach a
repository it was not issued for.

## 0. Prerequisites

- For the prebuilt-binary route (step 4A): the `gh` CLI, signed in
  to GitHub, and a Muse VM (Ubuntu 24.04, x86_64) — the release
  binary dynamically links only `libc`, `libm`, `libz` and
  `libgmp.so.10`, all part of the standard VM image.
- For the build-from-source route (step 4B): GHC and cabal via
  [ghcup](https://www.haskell.org/ghcup/) (developed against
  GHC 9.10.3 / cabal 3.16).
- A GitHub account that owns (or administers) the target
  repositories.
- An environment running [Muse](https://muse.ai) (Muse is Meta's
  personal AI agent) with the Secure Vault custom-connector flow
  (`credentials.request_api_access`). The client itself runs
  anywhere the Vault's `authd` surrogate service is reachable from;
  it never sees a real token (see [security.md](security.md)).

> Prefer to have your Muse do the installation? Paste the prompt
> in [install-with-muse.md](install-with-muse.md) into it instead
> of following the steps below by hand.

## 1. Issue a fine-grained PAT (per repository)

On GitHub: **Settings → Developer settings → Personal access tokens
→ Fine-grained tokens → Generate new token**.

- **Token name**: `muse-<repo>` (e.g. `muse-myapp`). A uniform
  naming scheme pays off at renewal time, when several tokens
  expire together.
- **Description** (suggested template, so the token list stays
  self-explanatory):
  `Muse custom GitHub connector — REST access to <owner>/<repo> only (Contents/Pull requests/Issues/Workflows: write, Actions: read). Vault registration: custom.gh-rest-<repo>.`
- **Expiration**: pick a fixed horizon and renew on schedule —
  **90 days** is a workable default when you hold several tokens
  (30 days makes renewal a monthly chore per token). Note the date;
  it goes into the registry in step 3.
- **Resource owner**: the account that owns the repository.
- **Repository access**: **Only select repositories** → select
  exactly the one repository this token is for.
- **Permissions** (Repository permissions):
  - Metadata: Read-only (mandatory, auto-selected)
  - Contents: **Read and write** (read files, create blobs/trees/
    commits, move refs)
  - Pull requests: **Read and write**
  - Issues: **Read and write**
  - Workflows: **Read and write** (required to push files under
    `.github/workflows/`; Contents write alone is refused there)
  - Actions: **Read-only** (the client only lists workflow runs)

Generate the token and copy the `github_pat_...` value. It is shown
**once**. Do not paste it into chat, a file, or a shell command —
the next step is its only destination.

A fine-grained token is limited to a single resource owner. For
repositories owned by an organization you are not the owner of,
issue a separate token with that organization as resource owner
(it may need organization approval), or keep using the standard
connector for those.

## 2. Register the PAT in the Secure Vault (per repository)

Register each token as its own custom connector credential:

- Provider slug: `gh-rest-<repo>` (the connection is then named
  `custom.gh-rest-<repo>`)
- API host: `api.github.com`
- Auth scheme: API key, placement: **Bearer header**
  (`Authorization: Bearer <token>`)

Paste the token value on the hosted capture page. The value goes
straight into the Vault; it is never visible in the chat or to the
client process.

> Do not try to register the GitHub MCP host
> (`api.githubcopilot.com`) instead: Muse's connect page refuses
> hosts that belong to a built-in service. `api.github.com` is the
> host this connector is designed for. See
> [troubleshooting.md](troubleshooting.md).

Repeat steps 1–2 for every repository, changing only the repo name.

## 3. Write the registry (`tokens.json`)

The client resolves repository → Vault provider through a registry
file. Default location: `tokens.json` next to this connector's docs
(the client looks for
`~/workspace/custom-connectors/custom.gh-rest/tokens.json` unless
the `GH_REST_REGISTRY` environment variable points elsewhere).

Format (this example is illustrative — your live registry is an
operator-local file; never commit real registry entries to a public
tree):

```json
{
  "version": 1,
  "owner": "your-github-login",
  "tokens": [
    {
      "repo": "your-github-login/myapp",
      "token_name": "muse-myapp",
      "vault_provider": "custom.gh-rest-myapp",
      "status": "verified",
      "issued": "2026-01-01",
      "expires": "2026-04-01"
    }
  ]
}
```

Rules the client enforces:

- A repository not present in `tokens` is **refused** (exit 2)
  before any credential fetch or network call.
- A token whose `status` is not exactly `"verified"` is refused
  the same way. Set `"verified"` only after the read check in
  step 5 passes; use any other value (e.g. `"pending"`) while a
  token is unproven.
- There is no default or fallback token.

## 4. Install the client

### 4A. Prebuilt binary from the GitHub Release (fast path)

Releases are immutable and carry a GitHub-generated attestation,
so the binary route is safe **only if you verify before running
anything**. All Muse VMs run the same Ubuntu 24.04 x86_64 image,
which is why a single prebuilt binary works across them.

```bash
# Download the package and its external checksum file
gh release download v0.2.0 --repo konsterna/muse-gh-rest-client \
  --pattern 'muse-gh-rest-client-0.2.0-linux-x86_64*'

# Verify: release attestation, asset attestation, tarball checksum
gh release verify v0.2.0 --repo konsterna/muse-gh-rest-client
gh release verify-asset v0.2.0 muse-gh-rest-client-0.2.0-linux-x86_64.tar.gz \
  --repo konsterna/muse-gh-rest-client
sha256sum -c muse-gh-rest-client-0.2.0-linux-x86_64.tar.gz.sha256

# Unpack, verify the per-file checksums inside, install the binary
tar -xzf muse-gh-rest-client-0.2.0-linux-x86_64.tar.gz
cd muse-gh-rest-client-0.2.0-linux-x86_64
sha256sum -c SHA256SUMS
cp gh-rest-client <your connector bin directory>/gh-rest-client
chmod +x <your connector bin directory>/gh-rest-client
```

If any verification step fails or cannot be performed, stop and
use the source route instead — never run an unverified binary.
The package's `BUILD-INFO.txt` records the exact source commit,
compiler and library versions the binary was built from, so the
build is reproducible from the tagged source (route 4B).

### 4B. Build from source

```bash
cd haskell
cabal build exe:gh-rest-client
cp "$(cabal list-bin exe:gh-rest-client)" ../bin/gh-rest-client
cabal test   # 75 unit tests; no network, no real credentials
```

Build notes: the library, executable and tests compile under
`-Wall -Werror`. `cabal.project` pins dependency versions; if your
sandbox lacks a `libgmp.so` linker symlink (only `libgmp.so.10`
exists), dependency builds fail with `cannot find -lgmp`. The
workaround used in the reference environment is a local `.lib/`
directory containing a `libgmp.so -> libgmp.so.10` symlink, named
in a `cabal.project.local` (kept out of version control):

```text
extra-lib-dirs: /absolute/path/to/haskell/.lib
```

## 5. First read check (per repository)

```bash
bin/gh-rest-client repo --repo your-github-login/myapp
```

Expected: the repository's JSON metadata on stdout, exit 0. Only
now mark the token `"verified"` in the registry. Then run the full
[smoke test](smoke-test.md) once before relying on writes.

## 6. Renewal (per token, before expiry)

1. On GitHub, delete the expiring token and reissue it under the
   **same name and settings** (step 1).
2. Replace the Vault value: run the API-access registration again
   for the same provider slug with **reconnect** enabled, and paste
   the new token on the capture page.
3. Update `issued` / `expires` in `tokens.json`.
4. Re-run the read check (step 5).

Keeping a second copy of the token (password manager, notes) is
not necessary: reissuing is cheap, and fewer copies means a smaller
leak surface. The Vault is the single operational store.
