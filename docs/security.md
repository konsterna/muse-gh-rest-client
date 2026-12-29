# Security model

## What this connector deliberately trades away

The standard GitHub connector asks for a fresh approval on every
write. This connector removes that gate so scripted, multi-step
work can run unattended. That trade is only sound under the
preconditions in the README: target repositories are public and
protected by strict branch rules, tokens are scoped to a single
repository each, and `main` can never be pushed to directly by
anyone — the workflow lands changes through pull requests that a
human merges.

## Tokens

- **Fine-grained PATs only**, one per repository, repository access
  limited to that single repository, least permissions for the job
  (Contents / Pull requests / Issues / Workflows write, Actions
  read, Metadata read).
- **90-day expiry** with scheduled renewal. Several narrow tokens
  expiring quarterly are safer and easier to reason about than one
  broad, long-lived token.
- A token is shown by GitHub exactly once, at issuance. It goes
  from the issuance page to the Vault capture page and **nowhere
  else**: never into chat, a file, an environment variable, a
  command-line argument, or a log.
- No second copy is kept (no password-manager entry): a lost or
  leaked token is revoked on GitHub and reissued; the Vault value
  is replaced with a reconnect registration. Fewer copies, smaller
  leak surface.

## Surrogates: the client never holds a real token

Credentials live in Muse's Secure Vault, one per connection
(`custom.gh-rest-<repo>`). The client process only ever handles a
**surrogate**:

1. Before a call, the client asks the local `authd` service over a
   Unix socket for the surrogate of the exact connection the
   registry selected (`POST /v1/credentials/surrogate`).
2. `authd` returns an opaque `hsurr:...` value and its registered
   placement. The client checks the placement is `bearer_header`
   and refuses anything else.
3. The client sends `Authorization: Bearer hsurr:...` to
   `api.github.com` through the environment's egress proxy, where
   the platform swaps the surrogate for the real PAT — for that
   registered host only.
4. The surrogate is useless anywhere else and is never printed,
   logged, or included in error messages. Error text carries only
   GitHub's own error bodies (which never echo credentials) and
   HTTP status codes.

## Registry as a second wall

GitHub enforces the per-repo scope server-side; the client adds a
local wall in front of it:

- The repo → token mapping comes only from `tokens.json`. The
  caller names a repository; the client cannot be talked into
  using another repository's token, and there is no default or
  fallback credential.
- Repositories missing from the registry, and tokens whose status
  is not `verified`, are refused **before** any credential fetch
  or network traffic (exit 2).
- The registry contains no secrets — only names, provider slugs,
  statuses and dates — so it is safe to keep in a working tree.
  (The live registry file is still operator-local data; the public
  tree carries only the documented example.)

Isolation spot-check from the reference setup: with one
repository's token, an unselected **private** repository returns
404 — the token simply cannot see it. Public repositories are
readable with any authenticated token (that is GitHub's public
behaviour, not a scope leak); writes remain pinned by both the
fine-grained selection and the registry.

## Transport discipline

- HTTPS only, to the single fixed host `api.github.com`.
- Redirects are refused on authenticated requests
  (`redirectCount = 0`): a redirect could carry the Authorization
  header somewhere unexpected.
- No retries are built into the client. After an uncertain write
  (timeout mid-call), read the state back before deciding whether
  to repeat the operation.
- `push-files` moves the branch ref only in its final step and
  never force-updates, so a failed push leaves the branch
  untouched, and a push can never silently rewrite history.

## If a token leaks

1. Revoke it on GitHub (Settings → Developer settings → Personal
   access tokens → Fine-grained tokens). Revocation is immediate.
2. Review the repository's audit trail for the token's lifetime
   (branch protection limits what could have landed on `main`).
3. Reissue under the same name/settings and replace the Vault
   value via a reconnect registration.
