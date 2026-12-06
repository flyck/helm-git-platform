# Deploys

The PR detail view shows the PR's CI pipelines. For a merged PR it also shows the build of the
merge commit under **After merge**, which is usually where the deploy steps run. Both refresh every
`gp-detail-pipeline-poll-interval` seconds (5) while a build is unfinished.

| Key | |
|---|---|
| `T` | Run the waiting manual step at point now |
| `A` | Run it as soon as the build reaches it (press again to disarm) |
| `C-c M` | Merge the PR, then deploy its merge build |
| `C-c A` | List every armed watcher |

## The deploy script

Bitbucket Cloud can't advance a single halted manual step
([BCLOUD-20050](https://jira.atlassian.com/browse/BCLOUD-20050)): without help, `T` on a waiting
gate can only open the web UI or start a new run, which re-executes every earlier step. To press the
gate in place, point `gp-pipeline-deploy-script` at a script that can, typically browser automation
on a logged-in session:

```elisp
(setq gp-pipeline-deploy-script '("~/bin/gp-deploy"))
```

`T` then runs it asynchronously, with output in `*gp-deploy*`. The script gets its context from
`GP_*` environment variables (`GP_FULL_NAME`, `GP_BRANCH`, `GP_PIPELINE_ID`, `GP_STEP_NAME`,
`GP_PR_ID`, …); unresolved values are left unset. Prefer `GP_STEP_NAME` over `GP_STEP_UUID`, since
uuids change on every re-run. See [`deploy-hook-example.sh`](deploy-hook-example.sh).

## Deploy watcher

`A` on a manual step arms a watcher. It polls in the background and fires the step once its gate is
open, pressing any earlier gates on the way: arm `Deploy to LIVE` and it presses `Deploy to DEV`
first. If the deploy script refuses an earlier gate, the gate is pressed again on a later poll, up
to `gp-deploy-watch-gate-attempts` times. If a step ahead of the target fails, the watcher stops and
names it.

After firing, the watcher keeps following the target's job until it finishes.

## Merge & deploy

`C-c M` (or the 🚀 **Merge & deploy** button) asks which manual step to run, offering the steps of
the destination branch's pipeline, then merges and arms a watcher for that step on the merge
commit's build. If the forge does not report the merge commit, nothing is armed — the watcher could
otherwise press a gate of an older build — and a red notification says so.

## Notifications

A notification means the deployment itself is over, never just that a button was pressed:

- 🟢 **Deployed** — the job finished successfully.
- 🔴 **Deploy failed** — the job failed or was stopped.
- 🔴 **Deploy blocked** — a watcher gave up before firing (a step ahead failed, or the build
  finished without reaching the gate).
- 🔴 **Deploy trigger failed** — the deploy script could not trigger the step.

Notifications go through `gp-notify` (nil silences everything), routed by `gp-notify-function`.

## Managing watchers

Watchers are global and in-memory only; closing the PR buffer does not cancel them. `C-c A` lists
them (`RET` shows a watcher's log, `k` cancels it, `C` clears the finished ones). The mode line
shows the active ones.

Without a deploy script, firing falls back to re-triggering the whole pipeline, and the result of
that new run is not followed. Tunables: `gp-deploy-watch-interval`, `gp-deploy-watch-timeout`,
`gp-deploy-watch-confirm`, `gp-deploy-watch-log-max`, `gp-deploy-watch-gate-attempts`.
