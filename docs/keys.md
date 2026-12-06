# Key reference

## The PR list

`C-c b` (`gp-helm`) opens it. In a split frame it takes over only the selected window; see
`gp-helm-full-frame`.

| Key | Action |
|---|---|
| `RET` | Open the PR's detail view (`TAB` shows the other actions) |
| `C-c m` | Show or hide merged and declined PRs |
| `C-c l` | Narrow to the label of the PR at point |
| `C-c g` | Reload |
| `C-c G` | Clear every cache, then reload |

The search takes `field:value` tokens that combine: `label:bug repo:portal author:ada branch:fix`.

## The PR detail buffer

Read-only actions are lowercase, actions that change something are uppercase, and buttons are
clickable:

| Key | Action |
|---|---|
| `RET` | Open the changed file / show the commit / jump to comment line / fold |
| `TAB` | Fold or unfold the section at point |
| `b` | Back to the PR list |
| `o` | Open the local repo without changing branches |
| `O` | Autostash & checkout the PR branch, then open the repo |
| `d` | Show the branch diff in Magit (no checkout) |
| `x` | Menu of PR actions (`gp-pr-actions`, user-extensible; each also gets a button and its own key) |
| `$` | PR action: autostash & checkout the PR branch, then open a plain shell there in the terminal (`gp-helm-terminal-backend`) |
| `z` | PR action: autostash & checkout the PR branch, then start a Stealth session there with the PR's repo, number, branch and folder drafted, unsent (`gp-stealth`) |
| `v` | Show just the commit at point in Magit (single-commit revision buffer) |
| `w` | View the PR in the browser |
| `i` | Overlay this PR's inline comments onto its local files |
| `e` | Edit your own comment at point |
| `g` | Refresh (non-blocking) |
| `D` | Convert to draft / mark ready (your own PRs) |
| `s` `T` `m` `l` | Pipeline: stop · trigger/run-manual · toggle mark · step log |
| `A` | Run the manual step at point as soon as the build reaches it ([deploys](deploys.md)) |
| `C-c A` | List every armed deploy watcher |
| `P` | Re-run the finished pipeline step at point (GitHub Actions only) |

Actions that **write** to the PR sit on capital letters, so a stray lowercase keypress while
reading can't mutate anything:

| Key | Action |
|---|---|
| `R` | Reply to the comment at point |
| `X` | Resolve / reopen the comment at point |
| `K` | Delete the comment at point (see below) |
| `V` | Add / remove reviewers on this PR |
| `N` | Edit this PR's title (minibuffer; empty aborts) |
| `E` | Edit this PR's description (opens a compose buffer; empty clears it) |
| `C` | Add a general (non-inline) comment on the PR |
| `+` | Toggle your 👍 on the comment at point (GitHub; hidden on Bitbucket) |
| `!` | Pick any reaction for the comment at point (GitHub) |
| `L` | Add / remove labels (GitHub) |
| `a` / `c` | Approve / request changes (others' PRs; press again to withdraw) |
| `M` | Merge (`C-u M` picks the merge strategy) |
| `C-c M` | Merge, then deploy the merge build ([deploys](deploys.md)) |
| `S` / `C-c C-k` | Submit / discard your pending review batch |

`K` offers itself on your own comments always. Deleting *other* people's
comments needs elevated repository permissions that the APIs don't advertise,
so it is opt-in via `gp-comment-delete-others` — nil (default), `t`, or a list
of backend symbols:

```elisp
(setq gp-comment-delete-others '(bitbucket))
```

Where it doesn't apply, the delete action stays hidden rather than failing on
click. Editing is always own-only regardless: no API lets you rewrite someone
else's text.

## Comment overlays and magit diffs

On an inline comment **overlay** (in a checked-out file), under the `C-c B`
prefix so they don't collide with the file's own bindings:

| Key | Action |
|---|---|
| `C-c B R` | Reply to the comment at point |
| `C-c B X` | Resolve it (round-trips to the PR) |
| `C-c B k` | Reopen a resolved comment |
| `C-c B K` | Delete the comment at point |
| `C-c B n` | New inline comment on the line at point |
| `C-c B TAB` | Minimise / expand this comment |
| `C-c B g` | Refetch and redraw overlays |
| `C-c B ]` `C-c B [` | Next / previous commented line |

## Composing

In the Markdown compose buffer: `C-c C-c` post · `C-c C-p` preview · `C-c C-k` cancel ·
`C-c C-b` toggle whether the comment joins the review batch.
