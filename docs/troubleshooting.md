# Troubleshooting

## `http 401: Bad credentials` from GitHub

GitHub rejected the token **value** itself. The request carried a
credential to the right host, so this is not a client bug. Usual
causes: the value was copied incompletely, the token was
regenerated after copying (the old value dies), or the token was
deleted.

Fix: delete the token on GitHub and reissue it under the same name
and settings ([setup.md](setup.md) step 1), then replace the Vault
value with a fresh registration using **reconnect** for the same
provider slug, and re-run the read check.

## `credential: authd ... returned HTTP 403` right after registering

Message shape: "this connector's credentials are not available to
the sandbox". Immediately after a Vault registration completes,
the connection may not have propagated to the surrogate service
yet.

Fix: **wait for the connection event and retry.** Do not
re-register, and do not treat it as a bad token. In the reference
setup this cleared on its own within a short time for every token
after the first.

## The connect page refuses: "this service cannot be added as a custom connector"

The registration host belongs to a service that already has a
built-in connector, and Muse will not let a custom connector
shadow it. This is decided **by host**, not by provider name — a
neutral provider slug against the same host is refused too.

This is exactly what happened with the GitHub MCP host
`api.githubcopilot.com`, and it is why this connector registers
`api.github.com` instead. There is no workaround from the client
side; use the host the flow accepts, or the built-in connector.

## `registry: repository is not in the registry` (exit 2)

The repository has no entry in `tokens.json`, by design. Add an
entry (after issuing and registering its token), or check for a
typo in `--repo`. Same for `token ... is not verified`: finish the
read check in [setup.md](setup.md) step 5 and set the status to
`"verified"`.

## `http 404` for a repository the token should reach

- Private repository + a token that selected a different
  repository: expected behaviour — fine-grained tokens cannot see
  unselected private repositories. You are using the wrong token,
  or the registry maps the repo to the wrong provider.
- Check the token's repository selection on GitHub
  (Settings → Developer settings → Personal access tokens).

## `http 403` from GitHub

- Pushing a file under `.github/workflows/` without the
  **Workflows: Read and write** permission is refused even with
  Contents write. Edit the token's permissions (note: changing
  permissions may require re-approval/reissue).
- Secondary rate limits can also surface as 403. The client does
  not retry; wait and re-run, after reading back any uncertain
  write.

## Push seems to have timed out

Do not immediately re-run. Read the state back first:

```bash
bin/gh-rest-client list-pulls --repo owner/repo
bin/gh-rest-client get-file --repo owner/repo --path <file> --ref <branch>
```

`push-files` only moves the branch ref in its last step, so if
the new content is not on the branch, the push did not land and a
retry is safe. If it is there, the call had actually completed.

## Build fails with `cannot find -lgmp`

Your environment has `libgmp.so.10` but no `libgmp.so` linker
symlink, so dependencies that need rebuilding fail at link time.
See the build notes in [setup.md](setup.md) step 4: pin the
dependency versions in `cabal.project` to what your package cache
already holds, and/or add a local `.lib/` with the symlink via
`cabal.project.local`.

## A command exits 2 and mentions usage

Argument problem (unknown command, missing `--repo`, invalid
`--state`, malformed repository name). The client validates before
touching the registry, credentials, or the network, so an exit 2
never has side effects.
