# Optional features

Most features are on by default and easy to switch off.

| Feature | Turn on | Turn off |
|---|---|---|
| **Inline comment overlays** — review comments drawn on the code | on by default | `(setq gp-overlay-enabled nil)` or `M-x gp-overlay-toggle-globally` |
| **Wrapping of long comment text** — overlay text is hard-wrapped to the window | on by default | `(setq gp-overlay-wrap-width nil)`, or an integer for a fixed column |
| **Auto-overlay + mode-line counts** — per-repo PR count and comments while you visit files | `(gp-watch-mode 1)` | omit it, or `(gp-watch-mode -1)` |
| **Comments in magit diffs** | `(gp-magit-mode 1)` (also needs `gp-watch-mode`) | omit it |
| **CI pipelines in the detail view** — the PR branch's pipelines, tabbable, with stop / trigger / manual-run / logs | on by default | `(setq gp-detail-show-pipelines nil)` |
| **External deploy hook** — run your own script to advance a gated manual step ([deploys](deploys.md)) | `(setq gp-pipeline-deploy-script '("~/bin/gp-deploy"))` | omit it (default) |
| **OS notifications** — desktop alert when long-running work finishes | on by default | `(setq gp-notify nil)` |
| **Review quorum** — PRs other reviewers already settled move out of the pending list | 2 approvals / 2 rejections | `(setq gp-helm-min-approvals 0)` / `gp-helm-min-rejections` |
| **New PRs start as drafts** — the create mask's "Create as draft" box starts ticked | on by default | `(setq gp-create-draft nil)`, or untick the box per PR |
| **Comment reactions** — 👍 and the rest on PR comments (`+` / `!`) | GitHub only, on by default | nothing to turn off; hidden entirely on Bitbucket, whose API has none |
| **Shell-rc env import** (macOS convenience) | `(require 'bitbucket-env)` + `(bitbucket-env-load)` | omit it (default) |
| **Send a PR comment to an AI terminal session** (iTerm2 or Ghostty) | `(setq gp-helm-terminal-backend 'iterm2)` or `'ghostty` | omit it (default) |
| **Your own PR actions** — each entry of `gp-pr-actions` becomes a button, a key and a choice in the `x` menu of the PR detail buffer; its function gets a plist with `:dir` (the checkout on the PR branch), `:repo`, `:id`, `:title`, `:url`, `:source-branch`, `:destination-branch`. Shipped: `$` shell in the terminal, `z` new Stealth session with the PR context drafted (needs a Stealth build that accepts `.stealth-session` files) | `(add-to-list 'gp-pr-actions '(:key "Y" :label "Mine" :function my-fn :checkout t) t)` | `(setopt gp-pr-actions nil)` |
| **New inline comments join a review batch** — invisible to others until you submit the review | on by default | `(setq gp-review-batch-default nil)`, or `C-c C-b` per comment while composing it |
| **Recover a checkout whose branch name was reused** — offers to back up and recreate a local branch that has diverged from a same-named remote branch (typically: the old one merged, a colleague pushed a new one under the same name) instead of a raw `pull --ff-only` failure | on by default | `(setq gp-checkout-recover-diverged-branch nil)` |

The core browsing (`gp-helm`, `gp-list`, checkout) works with none of these on.
