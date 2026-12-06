# Platforms and limitations

## Extensibility

It talks to a forge through a backend protocol (`git-platform`).  **Bitbucket Cloud and GitHub are
both implemented**; the UI, overlays, checkout service and Helm front-end are all
platform-agnostic — adding another forge (GitLab, …) is a matter of writing one backend.

> Nothing is hardcoded to a workspace or host — every value is a `defcustom`, and credentials come
> from the environment or `auth-source`.

The one thing GitHub's API genuinely cannot do, at all, regardless of implementation: a queryable
repo-level "default reviewers" list (closest is CODEOWNERS, which isn't one).

Everything else — comment resolution, withdrawing a review, converting a PR back to draft,
re-running a CI step — works, just routed through whatever GitHub API actually supports it
(REST where it can, GraphQL where REST has no equivalent — see `github-api.el`'s Commentary for
specifics), with the UI adapting itself to what's available rather than guessing.

## Limitations

- **Bitbucket Cloud and GitHub are supported today**; the code sits behind a backend protocol
  (`git-platform`) so another forge (GitLab, …) could be added the same way. GitHub has a handful
  of documented gaps relative to Bitbucket (see [Extensibility](#extensibility) above) stemming
  from real product/API differences, not missing implementation effort.
- **Bitbucket's merge-conflict warning is derived, not authoritative.** Bitbucket Cloud's PR payload
  has no mergeability field, and its dedicated conflicts endpoint does not accept the Atlassian
  API-token auth this package uses (see [`todo.md`](../todo.md) for the confirmed details). The warning is instead
  inferred from the per-file `status` in the PR's diffstat (a `"merge conflict"` entry), which is
  reachable with this package's credentials but not independently verified against a live conflicted
  PR -- treat it as a best-effort hint rather than as reliable as GitHub's own "Cannot merge" state.
