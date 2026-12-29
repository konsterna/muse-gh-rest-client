# First smoke test

Run this once per repository after [setup](setup.md), before
trusting the write path. It exercises the full write cycle —
branch, push, pull request — and then removes every trace of
itself. The procedure below is the one used for the reference
verification on `konsterna/kvadrat` (2026-12-30); substitute your
own repository.

Set `C` to the client binary to save typing:

```bash
C=bin/gh-rest-client
```

## 1. Read the repository

```bash
$C repo --repo konsterna/kvadrat
```

Expected: repository JSON on stdout, exit 0. This proves the
registry entry, the Vault surrogate, and the PAT's read access in
one step. (If this fails, stop and see
[troubleshooting.md](troubleshooting.md) — do not proceed to
writes.)

## 2. Create a test branch

```bash
$C create-branch --repo konsterna/kvadrat \
  --branch muse-connector-smoke --from main
```

Expected: the created ref JSON, with `"ref":
"refs/heads/muse-connector-smoke"` and `"object.sha"` equal to the
current `main` head. Exit 0.

## 3. Push one file

Prepare a scratch directory with the file and a manifest (content
files are resolved relative to the manifest):

```bash
mkdir -p /tmp/gh-rest-smoke
printf '# Muse connector smoke test\n\nPushed by gh-rest-client as a write smoke test.\n' \
  > /tmp/gh-rest-smoke/smoke-note.md
printf '[{"path":"docs/muse-connector-smoke.md","contentFile":"smoke-note.md"}]' \
  > /tmp/gh-rest-smoke/manifest.json

$C push-files --repo konsterna/kvadrat \
  --branch muse-connector-smoke \
  --message "Connector smoke test (gh-rest-client)" \
  --manifest /tmp/gh-rest-smoke/manifest.json
```

Expected: a summary JSON like
`{"branch":"muse-connector-smoke","commit":"<new sha>","tree":"<new sha>","files":["docs/muse-connector-smoke.md"],"deleted":[]}`,
exit 0. Checkpoints: exactly **one** new commit appears on the
branch, containing exactly that one file.

Read the file back through the API to be sure the bytes landed:

```bash
$C get-file --repo konsterna/kvadrat \
  --path docs/muse-connector-smoke.md --ref muse-connector-smoke
```

Expected: the file's text on stdout, byte-identical to the local
file.

## 4. Open a pull request

```bash
printf '{"title":"Connector smoke test (gh-rest-client) — will be closed","head":"muse-connector-smoke","base":"main","body":"Write smoke test. Closed and deleted immediately after verification."}' \
  > /tmp/gh-rest-smoke/pull.json

$C create-pull --repo konsterna/kvadrat \
  --arguments-file /tmp/gh-rest-smoke/pull.json
```

Expected: the created PR JSON; note its `"number"` (in the
reference run: PR #133) and `"state": "open"`. On GitHub, the PR
shows the single smoke commit and no changes to anything else.

## 5. Close the pull request (do not merge)

```bash
$C close-pull --repo konsterna/kvadrat --number <N>
```

Expected: the PR JSON with `"state": "closed"`.

## 6. Delete the branch

```bash
$C delete-branch --repo konsterna/kvadrat \
  --branch muse-connector-smoke
```

Expected: `{"deleted_branch":"muse-connector-smoke"}`, exit 0.

## 7. Verify nothing remains

```bash
$C get-file --repo konsterna/kvadrat --path README.md \
  --ref muse-connector-smoke
# Expected: exit 1, "http 404: No commit found for the ref ..."

$C list-pulls --repo konsterna/kvadrat
# Expected: []  (no open pull requests)
```

The repository is back to its original state: the smoke commit was
only ever on the deleted branch, and the PR was closed unmerged.
The write path — registry lookup, per-repo token, Git Data API
push, PR lifecycle — is now verified end to end for this
repository.
