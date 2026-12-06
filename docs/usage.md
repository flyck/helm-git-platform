# Usage

## The PR list

`C-c b` (`gp-helm`) lists the open PRs across your workspace in groups: waiting for your review,
your own, drafts. `RET` opens one; `b` in the detail view comes back. In a split frame the list
takes over only the selected window (`gp-helm-full-frame`), and a PR you pick opens there too.

The title column takes all spare width; lower `gp-helm-repo-width` (38) to give it more. Every
buffer is named `*gp: …*` (`gp-buffer-name-prefix`), so one filter finds them all.

## Commands

| Command | What it does |
|---|---|
| `gp-helm` | List PRs across the workspace (needs-my-review / mine / drafts), drill into files or comments, check out, open, browse |
| `gp-list` | Same list as a magit-section detail buffer |
| `gp-helm-repo` | List open PRs in one repository |
| `gp-watch-mode` | Global: live per-repo PR count + auto comment overlays |
| `gp-magit-mode` | PR comments inside magit-diff buffers |

## Comments in a magit diff

With `(gp-magit-mode 1)` *and* `(gp-watch-mode 1)` on, any magit diff of a branch that has an open
PR shows that PR's inline comments as overlays, drawn as soon as the diff renders. Inside such a
buffer:

| Key | What it does |
|---|---|
| `C-c B n` | Add an inline PR comment on the file:line at point |
| `C-c B g` | Refetch and redraw the comments |

Both keys are no-ops outside a PR-branch diff, so ordinary magit use (status, log, rebase) is
untouched. Comments are cached for `gp-magit-comments-cache-ttl` seconds (60) so redraws on every
magit refresh stay off the network; `C-c B g` always refetches.

## Batching a review

New inline comments (`C-c B n` in a magit diff, or on the line at point in an overlay buffer) join a
pending review by default (`gp-review-batch-default`), so they stay invisible to others until you
submit. `C-c C-b` while composing flips it for that one comment. Pending comments are marked
"pending review" and can only be edited or removed. In the detail buffer, `S` submits the batch
(with an optional approve / request-changes verdict) and `C-c C-k` discards it.

GitHub submits a real PENDING review in one call. Bitbucket Cloud's public API cannot un-pend a
comment, so on submit each pending comment is reposted as a normal comment and the original
deleted. The reposted comment gets a new id and timestamp; nothing else can reference it while it's
pending, so nothing is lost.

## The PR detail buffer

Actions show their key in `[brackets]` and buttons are clickable. Comments are Markdown, posted with
`C-c C-c`. Actions that write to the PR sit on **capital** letters (`R` reply, `X` resolve, `K`
delete, `V` reviewers, `L` labels), so a stray lowercase key can't mutate anything.

- **Reviewers** (`V`): checkboxes from workspace members (Bitbucket) or collaborators (GitHub).
  Anyone who has already reviewed is locked, since removing them can't withdraw the review.
- **Labels** (`L`, GitHub only): shown in GitHub's colours in the picker, list and header. Tunables:
  `gp-helm-labels-width` (0 hides the column), `gp-label-colors`.
- **Filtering by label**: the helm search takes `field:value` tokens that combine
  (`label:bug repo:portal author:ada branch:fix`). `C-c l` in the picker adds the row's label, and
  clicking a label (or `C-c C-c` on it) in the list or detail buffer opens the picker with
  `label:NAME` already typed.
- **CI pipelines**: finished ones start collapsed (`TAB` expands). `s` stops, `T` triggers or starts
  a manual step, `P` re-runs one step where supported, `l` opens a step's log (polled while
  running). Stop/trigger are whole-pipeline only. Deploy steps are covered in
  [deploys](deploys.md).
- **Commits**: `RET` or `v` opens one in Magit. Tunables: `gp-detail-max-commits` (50),
  `gp-detail-commits-collapsed`.

Every key is listed in the [key reference](keys.md).
