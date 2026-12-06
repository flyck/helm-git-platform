# Setup

The [README](../README.md) has the recommended configuration for Emacs 30+. This page covers the
alternatives and the credentials in detail.

## Other ways to install

**Emacs 29 or earlier** — the same form as in the README, but with [straight.el](https://github.com/radian-software/straight.el):
swap `:vc (...)` for `:straight (helm-git-platform :host github :repo "flyck/helm-git-platform")`.

**Updating** — with `:vc`, run `M-x package-vc-upgrade RET helm-git-platform RET`
to pull the latest pushed commit and rebuild it.

**Manual clone** — clone anywhere (e.g. `~/.emacs.d/lisp/helm-git-platform`)
and replace the recipe line with `:load-path "~/.emacs.d/lisp/helm-git-platform"`.

A fuller, annotated example is in [`examples/use-package.el`](../examples/use-package.el).

## Dependencies

Installing the package pulls in everything it needs:

- `helm` — the `gp-helm` PR browser, the main entry point
- `magit` — PR diffs, checkouts, and comments in magit diffs (`gp-magit-mode`)
- `markdown-mode` — the Markdown compose buffer and preview
- `emojify` — `:emoji:` shortcodes and completion

## Credentials

**Bitbucket** (the default backend): set three environment variables (an API token, not your password):

```sh
export BITBUCKET_WORKSPACE="your-workspace"
export BITBUCKET_USER_EMAIL="you@example.com"
export BITBUCKET_API_TOKEN="…"   # https://id.atlassian.com/manage-profile/security/api-tokens
```

They can also be set via the `bitbucket-workspace` / `bitbucket-user-email` /
`bitbucket-api-token` customs, and the token falls back to `auth-source`.

Grant the token these scopes:

| Scope | Needed for |
|---|---|
| **Account: Read** | resolve your own identity (split mine vs needs-my-review); list workspace members as reviewer candidates |
| **Repositories: Read** | list repos, read diffs and commit messages |
| **Pull requests: Read** | list PRs and read details/comments |
| **Pipelines: Read** | show the PR's CI pipelines and step logs |
| **Pull requests: Write** | *(optional)* post / reply / resolve comments from Emacs |
| **Pipelines: Write** | *(optional)* stop / trigger / run-manual on pipelines |

Everything except the two **Write** scopes works read-only — omit them for a strictly read-only
setup (the write actions simply 403).

**GitHub**: set `git-platform-default-backend` to `'github` and provide a token via `GITHUB_TOKEN`,
`github-api-token`, or `auth-source` (host `api.github.com`). Without a token, public repos are
read-only. For a fine-grained PAT, grant:

| Permission | Access | Needed for |
|---|---|---|
| Contents | Read and write | files and diffs; pushing branches when creating a PR |
| Pull requests | Read and write | PRs, reviews, comments (resolution via GraphQL needs nothing extra) |
| Issues | Read and write | general PR comments and labels |
| Actions | Read and write | workflow runs and logs, re-running and dispatching |
| Commit statuses | Read | build-state badges |
| Metadata | Read | always required |

With a classic PAT, use the `repo` and `workflow` scopes.

> **macOS GUI Emacs** doesn't source your shell rc, so exports in `~/.zshrc`
> are invisible. The optional `bitbucket-env` helper reads them out without
> running the shell — it is **not loaded by default**; opt in with
> `(require 'bitbucket-env)` then `(bitbucket-env-load)`. See
> [`examples/use-package.el`](../examples/use-package.el).
