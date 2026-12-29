# AGENTS.md

Instructions for any AI agent or contributor working in this repository. Read this file before making changes.

## What this project is

`muse-gh-rest-client` is a small Haskell command-line client for the GitHub REST API, built as a custom connector for [Muse](https://muse.ai) (Meta's personal AI agent). It uses one fine-grained personal access token per repository, held in Muse's Secure Vault and reached only through short-lived authd surrogates, so routine repository work (reading files, pushing commits, opening pull requests) does not stop at a per-write approval prompt. The design preconditions and threat model are in `docs/security.md`.

## Repository layout

- `haskell/` — the client source (library, CLI, tests) and `haskell/SPEC.md`, the design record.
- `docs/` — user and operator documentation (`setup.md`, `smoke-test.md`, `security.md`, `troubleshooting.md`, `install-with-muse.md`).
- `README.md` — the user-facing entry point.
- `tokens.example.json` — the shape of the operator's token registry.
- `tokens.json` and `work/` are **operator-local**: they live only on the operator's machine, are never committed, and must never be copied into this repository. The real registry names repositories, token names, and expiry dates; it never contains token values.

## Toolchain and build

- GHC 9.10.3 and cabal-install 3.16. Work from `haskell/`:
  - Build: `cabal build all`
  - Test: `cabal test`
- Muse VM quirk: the sandbox may lack a `libgmp.so` linker symlink, so linking fails even though `libgmp.so.10` is present. The workaround is a gitignored `cabal.project.local` in `haskell/` pointing at a local `.lib/libgmp.so` symlink to the system `libgmp.so.10`. Never commit `cabal.project.local` or `.lib/`; the details and rationale are recorded in `haskell/SPEC.md`.

## Hard rules

- Strict TDD: write the failing test first, watch it fail (RED), then implement (GREEN). No change lands without test coverage.
- The build must stay clean under `-Wall -Werror`, and the code must be HLint-clean.
- No partial functions (`head`, `fromJust`, `error`, incomplete patterns). Model failures as ADTs / `Either` values and handle them exhaustively.
- Pure core, imperative shell: request building, parsing, and planning are pure and tested; network and filesystem effects live at the edges.
- No casual regular expressions for parsing structured data; write a real parser.
- Never print, log, or commit a credential value. Credentials flow only through the authd surrogate mechanism; code may handle credential *names* (registry entries) but never token values.
- The client must refuse any repository that is not in the registry **before** making any network call. Do not weaken this check.
- English only in all files: code, comments, documentation, commit messages, issues, and pull requests.

## Workflow rules

- **No direct pushes to `main`.** Every change goes through a pull request and is squash-merged.
- One topic per pull request; keep PRs small and independently reviewable.
- The branch ruleset requires the `verify` status check to pass before merging. Do not bypass it as a matter of routine; if a bypass is genuinely necessary, say so in the PR.
- Commit messages state what changed and why, in English.

## Release rules

- GitHub releases for this project are **immutable**. The order of operations is fixed and must not be improvised:
  1. Create the release as a **draft**.
  2. Upload **all** assets to the draft.
  3. Verify the asset list on the draft (names and sizes) before publishing.
  4. Only then publish.
- A published immutable release can **never** gain assets, and its tag name can never be reused. A botched release means a new version number, never a fix-up of the published one.
- Binary packages are built from the tagged commit. Every package must include `SHA256SUMS` covering all shipped files and a `BUILD-INFO.txt` naming the source commit, tag, toolchain versions, and dynamic dependencies.
- The version in `haskell/gh-rest-client.cabal`, the git tag, and the package name must agree.

## Pointers

- Users: start at `README.md`.
- Installing with the help of your own Muse: `docs/install-with-muse.md` contains a supply-chain-hardened prompt; follow it as written.
- Security model, preconditions, and residual risks: `docs/security.md`.
- Design decisions and verification history: `haskell/SPEC.md`.
