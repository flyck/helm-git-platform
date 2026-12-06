;;; gp-deploy-watch-test.el --- Tests for the deploy watcher -*- lexical-binding: t; -*-

;;; Commentary:
;; Drives the watcher's decision loop with hand-built pipeline data, so the
;; step ordering it must respect is exercised without a live backend: the
;; watcher may only fire once the backend itself reports the gate open.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'gp-deploy-watch)
(require 'gp-pipeline)
(require 'gp-ui)
(require 'git-platform-bitbucket)
(require 'git-platform-github)
(require 'bitbucket-mock)

;;;; Fixtures --------------------------------------------------------------------

(defconst gp-dw-test--pr
  '((id . 42) (title . "Add the widget toggle")
    (source (branch (name . "feature/widget"))
            (commit (hash . "abc123")))
    (destination (branch (name . "main"))
                 (repository (full_name . "acme/web") (slug . "web"))))
  "A Bitbucket-shaped PR the watcher can read repo/branch/commit off.")

(defconst gp-dw-test--merged-pr
  '((id . 42) (title . "Add the widget toggle") (state . "MERGED")
    (source (branch (name . "feature/widget"))
            (commit (hash . "abc123")))
    (merge_commit (hash . "deadbeef99"))
    (destination (branch (name . "main"))
                 (repository (full_name . "acme/web") (slug . "web"))))
  "GP-DW-TEST--PR after merge: source branch is gone, merge_commit is set.")

(defun gp-dw-test--step (name &rest kv)
  "Return a manual step called NAME, with KV merged over the defaults."
  (append kv
          `((name . ,name)
            (trigger (type . "pipeline_step_trigger_manual")))))

(defun gp-dw-test--gate (name)
  "Return a manual step NAME that is waiting and startable."
  (gp-dw-test--step name '(state (name . "PENDING") (stage (name . "PAUSED")))))

(defun gp-dw-test--unreached-gate (name)
  "Return a manual step NAME the build has not reached yet.
This is what Bitbucket really reports for an untouched manual step:
NOT_RUN.  NOT_RUN alone is ambiguous between \"ready to press\" and
\"not reached yet\", so `gp-deploy-watch--consider' only trusts it once
every earlier step has COMPLETED (`nothing-blocking-before-target'
there).  A test using this helper must therefore put something
unfinished ahead of it, or the gate reads as open."
  (gp-dw-test--step name '(state (name . "NOT_RUN"))))

(defun gp-dw-test--pending-auto (name)
  "Return an automatic step NAME that has not finished yet."
  `((name . ,name)
    (state (name . "IN_PROGRESS"))
    (trigger (type . "pipeline_step_trigger_automatic"))))

(defun gp-dw-test--data (pipeline steps)
  "Return fetch-shaped data for PIPELINE with STEPS as the current run."
  (list :current (list (cons pipeline steps)) :recent nil))

(defconst gp-dw-test--running-pipeline
  '((build_number . 728) (uuid . "{p728}")
    (state (name . "IN_PROGRESS") (stage (name . "RUNNING"))))
  "A pipeline still executing.")

(defconst gp-dw-test--finished-pipeline
  '((build_number . 728) (uuid . "{p728}")
    (state (name . "COMPLETED") (result (name . "SUCCESSFUL"))))
  "A pipeline that has finished.")

(defmacro gp-dw-test--with-clean-registry (&rest body)
  "Run BODY with an empty watcher registry, restoring it afterwards.
Watchers are global by design, so a test must not leak one into the
next -- a stray timer would keep polling for the rest of the run."
  (declare (indent 0))
  `(let ((gp-deploy-watch--registry (make-hash-table :test 'equal))
         ;; never let a test schedule a real timer or ask a real question
         (gp-deploy-watch-confirm nil)
         (git-platform-current-backend (git-platform-bitbucket)))
     (cl-letf (((symbol-function 'gp-deploy-watch--rearm) #'ignore)
               ((symbol-function 'gp-deploy-watch--tick) #'ignore))
       ,@body)))

(defun gp-dw-test--arm (&optional step-name)
  "Arm a watcher on STEP-NAME (default \"deploy-dev\") and return it."
  (gp-deploy-watch-arm "acme/web" "feature/widget" "abc123"
                       (or step-name "deploy-dev") gp-dw-test--pr))

;;;; Identity and registry ---------------------------------------------------------

(ert-deftest gp-test-dw-key-is-repo-branch-step ()
  "A watcher is identified by what the user armed -- repo, branch, step
name -- not by a pipeline or step id, because the trigger can start a
new run in which every id is different."
  (should (equal (gp-deploy-watch--key "acme/web" "feature/x" "deploy-dev")
                 "acme/web@feature/x#deploy-dev"))
  ;; distinct steps on one branch do not collide
  (should-not (equal (gp-deploy-watch--key "acme/web" "feature/x" "deploy-dev")
                     (gp-deploy-watch--key "acme/web" "feature/x" "deploy-prod"))))

(ert-deftest gp-test-dw-arm-registers-and-logs ()
  (gp-dw-test--with-clean-registry
    (let ((w (gp-dw-test--arm)))
      (should (eq w (gp-deploy-watch-get "acme/web" "feature/widget" "deploy-dev")))
      (should (eq (gp-deploy-watch-state w) 'waiting))
      (should (gp-deploy-watch-active-p w))
      ;; the arming itself is the first thing in the log
      (should (= 1 (length (gp-deploy-watch-log w))))
      (should (string-match-p "armed" (cdar (gp-deploy-watch-log w)))))))

(ert-deftest gp-test-dw-arming-twice-is-refused ()
  "Two watchers on one gate would both fire it."
  (gp-dw-test--with-clean-registry
    (gp-dw-test--arm)
    (should-error (gp-dw-test--arm) :type 'user-error)))

(ert-deftest gp-test-dw-rearming-a-finished-watcher-is-allowed ()
  "Once a watcher is done the gate is free again, so the step can be
armed for the next build without having to clear the old one first."
  (gp-dw-test--with-clean-registry
    (let ((w (gp-dw-test--arm)))
      (gp-deploy-watch-cancel-watcher w)
      (should-not (gp-deploy-watch-active-p w))
      (let ((w2 (gp-dw-test--arm)))
        (should (gp-deploy-watch-active-p w2))
        (should-not (eq w w2))))))

;;;; The waiting rule -- step order is respected ------------------------------------

(ert-deftest gp-test-dw-not-run-gate-behind-a-running-step-does-not-fire ()
  "Regression: the gate genuinely reports NOT_RUN while an earlier
AUTOMATIC step is still running -- this is exactly what a live build
looks like before it reaches the gate, and it must not be read as
open.  Before this fix, arming `A' on a step behind a running build
fired (and then failed) within under a second, because Bitbucket's
NOT_RUN is ambiguous between \"ready to press\" and \"not reached
yet\" and only checking the target step's own state could not tell
those apart -- see `gp-pipeline--manual-gate-open-p', which solves
the identical ambiguity for the pipeline-label ⏸ glyph.
The automatic step in the way is just work still to do, not a button:
nothing is triggered at all."
  (gp-dw-test--with-clean-registry
    (bitbucket-mock-with-service
      (let ((w (gp-dw-test--arm))
            (gp-pipeline-deploy-script nil))
        (gp-deploy-watch--consider
         w (gp-dw-test--data
            gp-dw-test--running-pipeline
            (list (gp-dw-test--pending-auto "build")
                  (gp-dw-test--unreached-gate "deploy-dev"))))
        ;; neither the target fired nor the automatic step "pressed"
        (should-not (assoc "POST" bitbucket-mock-calls))
        (should (eq (gp-deploy-watch-state w) 'waiting))))))

(ert-deftest gp-test-dw-fires-when-the-gate-opens ()
  "Once the backend reports the manual step waiting, it fires."
  (gp-dw-test--with-clean-registry
    (let ((w (gp-dw-test--arm))
          (fired nil))
      (cl-letf (((symbol-function 'gp-deploy-watch--fire)
                 (lambda (_w _p step) (setq fired (alist-get 'name step)))))
        (gp-deploy-watch--consider
         w (gp-dw-test--data gp-dw-test--running-pipeline
                             (list (gp-dw-test--gate "deploy-dev")))))
      (should (equal fired "deploy-dev"))
      (should (eq (gp-deploy-watch-state w) 'firing)))))

(ert-deftest gp-test-dw-fires-only-its-own-step ()
  "Another step's gate opening is not this watcher's cue."
  (gp-dw-test--with-clean-registry
    (let ((w (gp-dw-test--arm "deploy-dev"))
          (fired nil))
      (cl-letf (((symbol-function 'gp-deploy-watch--fire)
                 (lambda (&rest _) (setq fired t))))
        (gp-deploy-watch--consider
         w (gp-dw-test--data gp-dw-test--running-pipeline
                             (list (gp-dw-test--gate "deploy-prod")))))
      (should-not fired)
      (should (eq (gp-deploy-watch-state w) 'waiting)))))

(ert-deftest gp-test-dw-ignores-an-unrelated-run-once-a-run-is-adopted ()
  "Once the watcher has followed a run, a DIFFERENT pipeline on the same
branch/commit with a name-matching step must not be mistaken for it --
e.g. a stray post-merge run Bitbucket fires on the same commit after
the PR that armed the watcher has already merged."
  (gp-dw-test--with-clean-registry
    (let ((w (gp-dw-test--arm "deploy-dev"))
          (other-pipeline '((build_number . 999) (uuid . "{p999}")
                            (state (name . "IN_PROGRESS") (stage (name . "RUNNING")))))
          (fired nil))
      (cl-letf (((symbol-function 'gp-deploy-watch--fire)
                 (lambda (&rest _) (setq fired t))))
        ;; first sighting: adopts {p728} as the run to follow
        (gp-deploy-watch--consider
         w (gp-dw-test--data gp-dw-test--running-pipeline
                             (list (gp-dw-test--pending-auto "build")
                                   (gp-dw-test--unreached-gate "deploy-dev"))))
        (should-not fired)
        (should (equal (gp-deploy-watch-pipeline-id w) "{p728}"))
        ;; a later poll surfaces an unrelated run, {p999}, with an open
        ;; gate of the same name -- must be ignored, not fired on
        (gp-deploy-watch--consider
         w (gp-dw-test--data other-pipeline
                             (list (gp-dw-test--gate "deploy-dev"))))
        (should-not fired)
        (should (eq (gp-deploy-watch-state w) 'waiting))
        (should (equal (gp-deploy-watch-pipeline-id w) "{p728}"))))))

(ert-deftest gp-test-dw-fire-blocking-clears-lineage-for-the-new-run ()
  "Re-triggering to press an earlier gate starts a NEW pipeline run on
Bitbucket, so the watcher's lineage must be free to adopt whatever run
appears next, not keep waiting for the id that just became stale: the
next poll adopts the new run and fires the target once it opens there."
  (gp-dw-test--with-clean-registry
    (bitbucket-mock-with-service
      (let ((w (gp-dw-test--arm "deploy-live"))
            (gp-pipeline-deploy-script nil)
            (new-run '((build_number . 729) (uuid . "{p729}")
                       (state (name . "IN_PROGRESS") (stage (name . "RUNNING"))))))
        (cl-letf (((symbol-function 'gp-deploy-watch--notify) #'ignore))
          ;; first poll: {p728} adopted, deploy-dev open in front of live
          (gp-deploy-watch--consider
           w (gp-dw-test--data gp-dw-test--running-pipeline
                               (list (gp-dw-test--gate "deploy-dev")
                                     (gp-dw-test--unreached-gate "deploy-live"))))
          ;; pressing dev re-triggered the pipeline and dropped {p728}
          (should (= 1 (cl-count "POST" bitbucket-mock-calls
                                 :key #'car :test #'equal)))
          (should-not (gp-deploy-watch-pipeline-id w))
          (should (eq (gp-deploy-watch-state w) 'waiting))
          ;; next poll: the new run {p729}, dev done and live now open
          (gp-deploy-watch--consider
           w (gp-dw-test--data
              new-run
              (list (gp-dw-test--step
                     "deploy-dev"
                     '(state (name . "COMPLETED") (result (name . "SUCCESSFUL"))))
                    (gp-dw-test--gate "deploy-live")))))
        (should (equal (gp-deploy-watch-pipeline-id w) "{p729}"))
        (should (= 2 (cl-count "POST" bitbucket-mock-calls
                               :key #'car :test #'equal)))
        (should (eq (gp-deploy-watch-state w) 'done))))))

(ert-deftest gp-test-dw-gives-up-when-the-build-finishes-unfired ()
  "A finished run will never open the gate again, so waiting on it is
over -- e.g. someone pressed the gate by hand and the build completed
before the watcher got to it."
  (gp-dw-test--with-clean-registry
    (let ((w (gp-dw-test--arm)))
      (gp-deploy-watch--consider
       w (gp-dw-test--data
          gp-dw-test--finished-pipeline
          (list (gp-dw-test--step
                 "deploy-dev"
                 '(state (name . "COMPLETED") (result (name . "SUCCESSFUL")))))))
      (should (eq (gp-deploy-watch-state w) 'failed))
      (should (string-match-p "without opening the gate"
                              (gp-deploy-watch-detail w))))))

(ert-deftest gp-test-dw-empty-fetch-does-not-end-the-wait ()
  "A failed fetch reports nil exactly as a run-less branch does, so it
must not be read as \"the build vanished\"."
  (gp-dw-test--with-clean-registry
    (let ((w (gp-dw-test--arm)))
      (gp-deploy-watch--consider w nil)
      (should (eq (gp-deploy-watch-state w) 'waiting))
      (should (string-match-p "no pipeline data"
                              (cdar (gp-deploy-watch-log w)))))))

(ert-deftest gp-test-dw-step-absent-from-the-run-keeps-waiting ()
  "The step may not exist yet in a run that is still starting up."
  (gp-dw-test--with-clean-registry
    (let ((w (gp-dw-test--arm)))
      (gp-deploy-watch--consider
       w (gp-dw-test--data gp-dw-test--running-pipeline
                           (list (gp-dw-test--pending-auto "build"))))
      (should (eq (gp-deploy-watch-state w) 'waiting)))))

(ert-deftest gp-test-dw-cancelled-watcher-ignores-later-polls ()
  "An in-flight fetch can land after a cancel; it must not resurrect it."
  (gp-dw-test--with-clean-registry
    (let ((w (gp-dw-test--arm))
          (fired nil))
      (gp-deploy-watch-cancel-watcher w)
      (cl-letf (((symbol-function 'gp-deploy-watch--fire)
                 (lambda (&rest _) (setq fired t))))
        (gp-deploy-watch--consider
         w (gp-dw-test--data gp-dw-test--running-pipeline
                             (list (gp-dw-test--gate "deploy-dev")))))
      (should-not fired)
      (should (eq (gp-deploy-watch-state w) 'cancelled)))))

(defvar gp-dw-test--real-tick (symbol-function 'gp-deploy-watch--tick)
  "The real tick, captured before any test stubs it out.")

(ert-deftest gp-test-dw-times-out-rather-than-polling-forever ()
  "A build that never reaches the gate must not poll until Emacs exits."
  (gp-dw-test--with-clean-registry
    (let ((w (gp-dw-test--arm)))
      ;; armed one second past the limit
      (setf (gp-deploy-watch-started w)
            (- (float-time) (1+ gp-deploy-watch-timeout)))
      (should (gp-deploy-watch--timed-out-p w))
      ;; the real tick, not the macro's stub -- and it must retire the
      ;; watcher without asking the API anything
      (cl-letf (((symbol-function 'gp-pipeline-fetch-for-branch-async)
                 (lambda (&rest _) (error "must not fetch after timing out"))))
        (funcall gp-dw-test--real-tick w))
      (should (eq (gp-deploy-watch-state w) 'failed))
      (should (string-match-p "gave up" (gp-deploy-watch-detail w))))))

;;;; Firing routes -------------------------------------------------------------------

(ert-deftest gp-test-dw-fires-via-the-deploy-script-when-configured ()
  "A configured script is the only route that advances THIS build's gate.

Spawning the script, or even its clean exit, only means the step was
TRIGGERED: the watcher must stay active (`deploying') and silent until
the job itself has finished, and only then land on `done'."
  (gp-dw-test--with-clean-registry
    (let ((w (gp-dw-test--arm))
          (script-run nil)
          (on-exit nil)
          (notes nil))
      (cl-letf (((symbol-function 'gp-pipeline--deploy-run)
                 (lambda (_full-name _branch _pipeline _step _pr callback)
                   (setq script-run t on-exit callback)))
                ((symbol-function 'gp-pipeline-run-manual-step)
                 (lambda (&rest _) (error "must not re-trigger with a script set")))
                ((symbol-function 'gp-notify)
                 (lambda (title &rest _) (push title notes))))
        (let ((gp-pipeline-deploy-script '("/bin/true")))
          (gp-deploy-watch--consider
           w (gp-dw-test--data gp-dw-test--running-pipeline
                               (list (gp-dw-test--gate "deploy-dev"))))
          (should script-run)
          (should-not (eq (gp-deploy-watch-state w) 'done))
          (funcall on-exit t)
          ;; triggered is not deployed: still active, nothing notified
          (should (eq (gp-deploy-watch-state w) 'deploying))
          (should-not notes)
          (gp-deploy-watch--consider
           w (gp-dw-test--data gp-dw-test--running-pipeline
                               (list (gp-dw-test--step
                                      "deploy-dev" '(state (name . "IN_PROGRESS"))))))
          (should (eq (gp-deploy-watch-state w) 'deploying))
          (should-not notes)
          (gp-deploy-watch--consider
           w (gp-dw-test--data
              gp-dw-test--running-pipeline
              (list (gp-dw-test--step
                     "deploy-dev"
                     '(state (name . "COMPLETED") (result (name . "SUCCESSFUL"))))))))
        (should (eq (gp-deploy-watch-state w) 'done))
        (should (equal notes '("🟢 Deployed: deploy-dev")))))))

(ert-deftest gp-test-dw-failed-deploy-job-notifies-red ()
  "A job that was triggered fine but then FAILED is a failed deployment,
reported as such -- not as a blocked gate."
  (gp-dw-test--with-clean-registry
    (let ((w (gp-dw-test--arm))
          (notes nil))
      (cl-letf (((symbol-function 'gp-pipeline--deploy-run)
                 (lambda (_full-name _branch _pipeline _step _pr callback)
                   (funcall callback t)))
                ((symbol-function 'gp-notify)
                 (lambda (title &rest _) (push title notes))))
        (let ((gp-pipeline-deploy-script '("/bin/true")))
          (gp-deploy-watch--consider
           w (gp-dw-test--data gp-dw-test--running-pipeline
                               (list (gp-dw-test--gate "deploy-dev"))))
          (gp-deploy-watch--consider
           w (gp-dw-test--data
              gp-dw-test--running-pipeline
              (list (gp-dw-test--step
                     "deploy-dev"
                     '(state (name . "COMPLETED") (result (name . "FAILED"))))))))
        (should (eq (gp-deploy-watch-state w) 'failed))
        (should (string-match-p "failed on build 728" (gp-deploy-watch-detail w)))
        (should (equal notes '("🔴 Deploy failed: deploy-dev")))))))

(ert-deftest gp-test-dw-redeploy-waits-for-the-new-run-of-the-step ()
  "A redeployed step was already COMPLETED when triggered; that old
result must not be read as the new job's.  Only a re-run (new step id)
concludes it."
  (gp-dw-test--with-clean-registry
    (let* ((old '((uuid . "{s1}") (state (name . "COMPLETED")
                                         (result (name . "SUCCESSFUL")))))
           (w (gp-deploy-watch-track
               "acme/web" "main" gp-dw-test--running-pipeline
               (apply #'gp-dw-test--step "deploy-live" old)
               nil)))
      (cl-letf (((symbol-function 'gp-deploy-watch--notify) #'ignore))
        (gp-deploy-watch--consider
         w (gp-dw-test--data gp-dw-test--running-pipeline
                             (list (apply #'gp-dw-test--step "deploy-live" old))))
        (should (eq (gp-deploy-watch-state w) 'deploying))
        (gp-deploy-watch--consider
         w (gp-dw-test--data
            gp-dw-test--running-pipeline
            (list (gp-dw-test--step "deploy-live" '(uuid . "{s2}")
                                    '(state (name . "COMPLETED")
                                            (result (name . "SUCCESSFUL")))))))
        (should (eq (gp-deploy-watch-state w) 'done))))))

(ert-deftest gp-test-dw-track-follows-a-step-triggered-by-hand ()
  "`T' hands its triggered step to `gp-deploy-watch-track', which follows
the pipeline's own branch (the merge build runs on main, not on the PR
branch) and reuses an active watcher instead of reporting twice."
  (gp-dw-test--with-clean-registry
    (let* ((pipeline '((build_number . 123) (uuid . "{p123}")
                       (target (ref_name . "main") (commit (hash . "m1")))
                       (state (name . "IN_PROGRESS"))))
           (w (gp-deploy-watch-track "acme/web" "feature/widget" pipeline
                                     (gp-dw-test--gate "deploy-dev") nil)))
      (should (eq (gp-deploy-watch-state w) 'deploying))
      (should (equal (gp-deploy-watch-branch w) "main"))
      (should (equal (gp-deploy-watch-commit w) "m1"))
      (should (eq w (gp-deploy-watch-track "acme/web" "feature/widget" pipeline
                                           (gp-dw-test--gate "deploy-dev") nil))))))

(ert-deftest gp-test-dw-deploy-script-failure-is-recorded-not-a-success ()
  "A script that runs but exits non-zero (a guardrail refusing a
production step, say) must land the watcher on `failed', not `done' --
the watcher only knows the process was spawned until ON-EXIT says
otherwise."
  (gp-dw-test--with-clean-registry
    (let ((w (gp-dw-test--arm))
          (on-exit nil))
      (cl-letf (((symbol-function 'gp-pipeline--deploy-run)
                 (lambda (_full-name _branch _pipeline _step _pr callback)
                   (setq on-exit callback)))
                ((symbol-function 'gp-deploy-watch--notify) #'ignore))
        (let ((gp-pipeline-deploy-script '("/bin/true")))
          (gp-deploy-watch--fire w gp-dw-test--running-pipeline
                                 (gp-dw-test--gate "deploy-dev"))))
      (should-not (eq (gp-deploy-watch-state w) 'failed))
      (funcall on-exit nil)
      (should (eq (gp-deploy-watch-state w) 'failed)))))

(ert-deftest gp-test-dw-failed-gate-script-presses-the-gate-again ()
  "The deploy script can refuse an earlier gate the API already reports
open (\"No runnable manual step found\" while the build page catches
up).  That press did not happen, so the gate must not stay counted as
pressed: the next poll presses it again, and the watcher keeps
following the same run, which the script advances in place."
  (gp-dw-test--with-clean-registry
    (let ((w (gp-dw-test--arm "deploy-live"))
          (presses nil)
          (data (gp-dw-test--data gp-dw-test--running-pipeline
                                  (list (gp-dw-test--gate "deploy-dev")
                                        (gp-dw-test--unreached-gate "deploy-live")))))
      (cl-letf (((symbol-function 'gp-pipeline--deploy-run)
                 (lambda (_full-name _branch _pipeline step _pr callback)
                   (push (cons (alist-get 'name step) callback) presses)))
                ((symbol-function 'gp-deploy-watch--notify) #'ignore))
        (let ((gp-pipeline-deploy-script '("/bin/false")))
          (gp-deploy-watch--consider w data)
          (should (= 1 (length presses)))
          (should (equal (gp-deploy-watch-pipeline-id w) "{p728}"))
          ;; a poll while the script still runs must not press twice
          (gp-deploy-watch--consider w data)
          (should (= 1 (length presses)))
          ;; the script fails: the gate is free to be pressed again
          (funcall (cdar presses) nil)
          (should (eq (gp-deploy-watch-state w) 'waiting))
          (gp-deploy-watch--consider w data)
          (should (= 2 (length presses)))
          (should (equal (caar presses) "deploy-dev")))))))

(ert-deftest gp-test-dw-gives-up-after-repeated-gate-script-failures ()
  "A gate the script keeps refusing must not be pressed forever: after
`gp-deploy-watch-gate-attempts' failures the watcher fails."
  (gp-dw-test--with-clean-registry
    (let ((w (gp-dw-test--arm "deploy-live"))
          (presses 0)
          (gp-deploy-watch-gate-attempts 2)
          (data (gp-dw-test--data gp-dw-test--running-pipeline
                                  (list (gp-dw-test--gate "deploy-dev")
                                        (gp-dw-test--unreached-gate "deploy-live")))))
      (cl-letf (((symbol-function 'gp-pipeline--deploy-run)
                 (lambda (_full-name _branch _pipeline _step _pr callback)
                   (cl-incf presses)
                   (funcall callback nil)))
                ((symbol-function 'gp-deploy-watch--notify) #'ignore))
        (let ((gp-pipeline-deploy-script '("/bin/false")))
          (gp-deploy-watch--consider w data)
          (should (eq (gp-deploy-watch-state w) 'waiting))
          (gp-deploy-watch--consider w data)
          (should (eq (gp-deploy-watch-state w) 'failed))
          (should (string-match-p "failed 2 times" (gp-deploy-watch-detail w)))
          ;; a late poll after giving up presses nothing
          (gp-deploy-watch--consider w data)
          (should (= 2 presses)))))))

(ert-deftest gp-test-dw-gate-script-success-is-pressed-once ()
  "A gate whose script succeeded still reads open for a moment; it must
not be pressed a second time."
  (gp-dw-test--with-clean-registry
    (let ((w (gp-dw-test--arm "deploy-live"))
          (presses 0)
          (data (gp-dw-test--data gp-dw-test--running-pipeline
                                  (list (gp-dw-test--gate "deploy-dev")
                                        (gp-dw-test--unreached-gate "deploy-live")))))
      (cl-letf (((symbol-function 'gp-pipeline--deploy-run)
                 (lambda (_full-name _branch _pipeline _step _pr callback)
                   (cl-incf presses)
                   (funcall callback t))))
        (let ((gp-pipeline-deploy-script '("/bin/true")))
          (gp-deploy-watch--consider w data)
          (gp-deploy-watch--consider w data)
          (should (= 1 presses))
          (should (eq (gp-deploy-watch-state w) 'waiting)))))))

(ert-deftest gp-test-dw-falls-back-to-the-api-without-a-script ()
  "With no script it uses the backend's manual-step API -- and says that
this re-runs the earlier steps, rather than reporting a plain success."
  (gp-dw-test--with-clean-registry
    (bitbucket-mock-with-service
      (let ((w (gp-dw-test--arm)))
        (cl-letf (((symbol-function 'gp-deploy-watch--notify) #'ignore))
          (let ((gp-pipeline-deploy-script nil))
            (gp-deploy-watch--fire w gp-dw-test--running-pipeline
                                   (gp-dw-test--gate "deploy-dev"))))
        ;; exactly one re-trigger of this repo's pipeline, on the branch
        (let ((posts (cl-remove "POST" bitbucket-mock-calls
                                :key #'car :test-not #'equal)))
          (should (= 1 (length posts)))
          (should (equal (nth 1 (car posts)) "/repositories/acme/web/pipelines"))
          (should (equal (alist-get 'ref_name (alist-get 'target (nth 3 (car posts))))
                         "feature/widget")))
        (should (eq (gp-deploy-watch-state w) 'done))
        (should (string-match-p "re-runs" (gp-deploy-watch-detail w)))))))

(ert-deftest gp-test-dw-trigger-failure-is-recorded-not-swallowed ()
  (gp-dw-test--with-clean-registry
    (bitbucket-mock-with-service
      (let ((w (gp-dw-test--arm))
            (bitbucket-mock-overrides
             `(("/pipelines/?\\'" . ,(lambda (method &rest _)
                                        (if (equal method "POST")
                                            (error "403 forbidden")
                                          '((values))))))))
        (cl-letf (((symbol-function 'gp-deploy-watch--notify) #'ignore))
          (let ((gp-pipeline-deploy-script nil))
            (gp-deploy-watch--fire w gp-dw-test--running-pipeline
                                   (gp-dw-test--gate "deploy-dev"))))
        (should (assoc "POST" bitbucket-mock-calls))
        (should (eq (gp-deploy-watch-state w) 'failed))
        (should (string-match-p "403 forbidden" (gp-deploy-watch-detail w)))))))

;;;; Log ------------------------------------------------------------------------------

(ert-deftest gp-test-dw-log-is-bounded ()
  "A long-lived watcher must not grow an unbounded log."
  (gp-dw-test--with-clean-registry
    (let ((w (gp-dw-test--arm))
          (gp-deploy-watch-log-max 5))
      (dotimes (i 20) (gp-deploy-watch--log w "event %d" i))
      (should (= 5 (length (gp-deploy-watch-log w))))
      ;; newest kept, oldest dropped
      (should (string-match-p "event 19" (cdar (gp-deploy-watch-log w)))))))

(ert-deftest gp-test-dw-log-buffer-renders-events-oldest-first ()
  "A log reads forwards, even though it is stored newest-first."
  (gp-dw-test--with-clean-registry
    (let ((w (gp-dw-test--arm)))
      (gp-deploy-watch--log w "first thing")
      (gp-deploy-watch--log w "second thing")
      (with-temp-buffer
        (gp-deploy-watch--render-log w)
        (let ((text (substring-no-properties (buffer-string))))
          (should (string-match-p "deploy-dev" text))
          (should (< (string-match "first thing" text)
                     (string-match "second thing" text))))))))

;;;; Step marker and the list ------------------------------------------------------

(ert-deftest gp-test-dw-step-marker-only-on-watched-steps ()
  "The watcher's state shows on the step it was armed on, and nowhere
else: another step, or the same step on another branch, gets only the
plain unarmed hint."
  (gp-dw-test--with-clean-registry
    (gp-dw-test--arm "deploy-dev")
    (let ((marker (lambda (step-name branch)
                    (substring-no-properties
                     (gp-deploy-watch-step-marker
                      (gp-dw-test--gate step-name) "acme/web" branch)))))
      (should (string-match-p "waiting"
                              (funcall marker "deploy-dev" "feature/widget")))
      (should (equal (funcall marker "deploy-prod" "feature/widget") "  [▸ A]"))
      (should (equal (funcall marker "deploy-dev" "other-branch") "  [▸ A]")))))

(ert-deftest gp-test-dw-step-marker-hints-unarmed-schedulable-steps ()
  "A schedulable step with no watcher yet still gets a plain `▸ A' hint
\(unconditionally, like `[manual ▸ T]'/`[rerun ▸ P]' on the other
pipeline commands) -- without this, `A' had no visible sign it
existed until the user already knew to press it once."
  (gp-dw-test--with-clean-registry
    (should (string-match-p
             "▸ A"
             (substring-no-properties
              (gp-deploy-watch-step-marker
               (gp-dw-test--gate "deploy-dev") "acme/web" "feature/widget"))))))

(ert-deftest gp-test-dw-step-marker-nil-on-non-schedulable-step ()
  "A step that is not a manual gate at all (nothing `A' could ever
arm) gets no marker -- not even the unarmed hint."
  (gp-dw-test--with-clean-registry
    (should-not (gp-deploy-watch-step-marker
                 '((name . "build") (state (name . "COMPLETED")))
                 "acme/web" "feature/widget"))))

(ert-deftest gp-test-dw-step-marker-shows-the-state ()
  (gp-dw-test--with-clean-registry
    (let ((w (gp-dw-test--arm "deploy-dev")))
      (should (string-match-p
               "waiting"
               (substring-no-properties
                (gp-deploy-watch-step-marker
                 (gp-dw-test--gate "deploy-dev") "acme/web" "feature/widget"))))
      (gp-deploy-watch-cancel-watcher w)
      (should (string-match-p
               "cancelled"
               (substring-no-properties
                (gp-deploy-watch-step-marker
                 (gp-dw-test--gate "deploy-dev") "acme/web" "feature/widget")))))))

(ert-deftest gp-test-dw-list-renders-and-carries-its-watchers ()
  "Each row carries its watcher, so the row commands need no lookup."
  (gp-dw-test--with-clean-registry
    (gp-dw-test--arm "deploy-dev")
    (with-temp-buffer
      (gp-deploy-watch--render-list)
      (let ((text (substring-no-properties (buffer-string))))
        (should (string-match-p "deploy-dev" text))
        (should (string-match-p "waiting" text)))
      (goto-char (point-min))
      (should (search-forward "deploy-dev" nil t))
      (should (gp-deploy-watch--at-point)))))

(ert-deftest gp-test-dw-list-columns-do-not-collide ()
  "The state is a symbol; `%-Ns' pads strings, so it has to be formatted
before padding or the state and step name run together."
  (gp-dw-test--with-clean-registry
    (let ((w (gp-dw-test--arm "deploy-dev")))
      (gp-deploy-watch-cancel-watcher w)
      (with-temp-buffer
        (gp-deploy-watch--render-list)
        (should (string-match-p "cancelled +deploy-dev"
                                (substring-no-properties (buffer-string))))))))

(ert-deftest gp-test-dw-status-glyph-is-shared-across-the-ui ()
  "One glyph per state, used by the notification, the step marker, the
list and the log header, so an outcome looks the same wherever it is read."
  (should (equal (gp-deploy-watch--state-glyph 'done) "🟢"))
  (should (equal (gp-deploy-watch--state-glyph 'failed) "🔴"))
  (should (equal (gp-deploy-watch--state-glyph 'waiting) "⏳"))
  (gp-dw-test--with-clean-registry
    (let ((w (gp-dw-test--arm "deploy-dev")))
      ;; the step line
      (should (string-match-p
               "⏳" (substring-no-properties
                    (gp-deploy-watch-step-marker
                     (gp-dw-test--gate "deploy-dev") "acme/web" "feature/widget"))))
      ;; the list
      (with-temp-buffer
        (gp-deploy-watch--render-list)
        (should (string-match-p "⏳" (substring-no-properties (buffer-string)))))
      ;; the log header
      (gp-deploy-watch-cancel-watcher w)
      (with-temp-buffer
        (gp-deploy-watch--render-log w)
        (should (string-match-p "⚪" (substring-no-properties (buffer-string))))))))

;;;; Mode-line ------------------------------------------------------------------

(ert-deftest gp-test-dw-mode-line-empty-without-active-watchers ()
  "Nothing armed means nothing shown -- no persistent zero-count clutter."
  (gp-dw-test--with-clean-registry
    (should (equal (gp-deploy-watch--mode-line) ""))))

(ert-deftest gp-test-dw-mode-line-ignores-finished-watchers ()
  "A watcher that has already finished is not \"active\" any more."
  (gp-dw-test--with-clean-registry
    (let ((w (gp-dw-test--arm)))
      (gp-deploy-watch-cancel-watcher w)
      (should (equal (gp-deploy-watch--mode-line) "")))))

(ert-deftest gp-test-dw-mode-line-shows-the-sole-watcher-by-name ()
  (gp-dw-test--with-clean-registry
    (gp-dw-test--arm "deploy-dev")
    (should (string-match-p "deploy-dev"
                            (substring-no-properties (gp-deploy-watch--mode-line))))))

(ert-deftest gp-test-dw-mode-line-shows-a-count-with-more-than-one ()
  (gp-dw-test--with-clean-registry
    (gp-deploy-watch-arm "acme/web" "feature/widget" "abc123" "deploy-dev" gp-dw-test--pr)
    (gp-deploy-watch-arm "acme/web" "feature/other" "abc123" "deploy-live" gp-dw-test--pr)
    (should (string-match-p "2" (substring-no-properties (gp-deploy-watch--mode-line))))))

(ert-deftest gp-test-dw-mode-line-cancel-cancels-the-sole-watcher ()
  (gp-dw-test--with-clean-registry
    (let ((w (gp-dw-test--arm "deploy-dev")))
      (gp-deploy-watch-mode-line-cancel)
      (should (eq (gp-deploy-watch-state w) 'cancelled)))))

(ert-deftest gp-test-dw-mode-line-cancel-opens-the-list-with-several ()
  (gp-dw-test--with-clean-registry
    (let ((w1 (gp-deploy-watch-arm "acme/web" "feature/widget" "abc123"
                                   "deploy-dev" gp-dw-test--pr))
          (w2 (gp-deploy-watch-arm "acme/web" "feature/other" "abc123"
                                   "deploy-live" gp-dw-test--pr))
          (listed nil))
      (cl-letf (((symbol-function 'gp-deploy-watch-list-show)
                 (lambda () (setq listed t))))
        (gp-deploy-watch-mode-line-cancel))
      (should listed)
      (should (gp-deploy-watch-active-p w1))
      (should (gp-deploy-watch-active-p w2)))))

(ert-deftest gp-test-dw-list-is-empty-without-watchers ()
  (gp-dw-test--with-clean-registry
    (with-temp-buffer
      (gp-deploy-watch--render-list)
      (should (string-match-p "(none armed)"
                              (substring-no-properties (buffer-string)))))))

(ert-deftest gp-test-dw-clear-finished-keeps-active-ones ()
  (gp-dw-test--with-clean-registry
    (let ((live (gp-dw-test--arm "deploy-dev"))
          (dead (gp-dw-test--arm "deploy-prod")))
      (gp-deploy-watch-cancel-watcher dead)
      (gp-deploy-watch-clear-finished)
      (should (eq live (gp-deploy-watch-get "acme/web" "feature/widget" "deploy-dev")))
      (should-not (gp-deploy-watch-get "acme/web" "feature/widget" "deploy-prod")))))

;;;; Arming from the detail view --------------------------------------------------

(ert-deftest gp-test-dw-toggle-refuses-a-non-manual-step ()
  "There is no gate to wait for on an automatic step."
  (gp-dw-test--with-clean-registry
    (let ((gp--pr gp-dw-test--pr))
      (cl-letf (((symbol-function 'gp-pipeline--step-at-point)
                 (lambda () (gp-dw-test--pending-auto "build"))))
        (should-error (gp-deploy-watch-toggle-at-point) :type 'user-error)))))

(ert-deftest gp-test-dw-toggle-arms-then-cancels ()
  "`A' is a toggle: the second press on an armed step cancels it."
  (gp-dw-test--with-clean-registry
    (let ((gp--pr gp-dw-test--pr))
      (cl-letf (((symbol-function 'gp-pipeline--step-at-point)
                 (lambda () (gp-dw-test--gate "deploy-dev")))
                ((symbol-function 'gp-detail-refresh) #'ignore))
        (gp-deploy-watch-toggle-at-point)
        (let ((w (gp-deploy-watch-get "acme/web" "feature/widget" "deploy-dev")))
          (should (gp-deploy-watch-active-p w))
          (gp-deploy-watch-toggle-at-point)
          (should (eq (gp-deploy-watch-state w) 'cancelled)))))))

(ert-deftest gp-test-dw-toggle-on-merged-pr-arms-destination-not-dead-source ()
  "A merged PR's source branch is typically deleted and its old
pipeline has already finished one way or the other -- there is
nothing left to watch there.  Arming must target the DESTINATION
branch and the merge commit, the run that actually deploys, not the
(dead) source branch and its now-historical commit."
  (gp-dw-test--with-clean-registry
    (let ((gp--pr gp-dw-test--merged-pr))
      (cl-letf (((symbol-function 'gp-pipeline--step-at-point)
                 (lambda () (gp-dw-test--gate "deploy-dev")))
                ((symbol-function 'gp-detail-refresh) #'ignore))
        (gp-deploy-watch-toggle-at-point)
        (let ((w (gp-deploy-watch-get "acme/web" "main" "deploy-dev")))
          (should w)
          (should (gp-deploy-watch-active-p w))
          (should (equal (gp-deploy-watch-branch w) "main"))
          (should (equal (gp-deploy-watch-commit w) "deadbeef99"))
          ;; nothing was armed against the dead source branch
          (should-not (gp-deploy-watch-get "acme/web" "feature/widget"
                                           "deploy-dev")))))))

(ert-deftest gp-test-dw-only-triggerable-steps-are-schedulable ()
  "Only a step somebody could press can be scheduled -- waiting for a
step that runs itself would be waiting for nothing."
  (let ((git-platform-current-backend (git-platform-bitbucket)))
    (should (gp-deploy-watch-schedulable-p (gp-dw-test--gate "deploy-dev")))
    (should-not (gp-deploy-watch-schedulable-p
                 (gp-dw-test--pending-auto "build")))
    (should-not (gp-deploy-watch-schedulable-p nil))))

(ert-deftest gp-test-dw-backend-support-is-asked-not-hardcoded ()
  "Bitbucket has triggerable steps; GitHub Actions has none in this
model, and the difference is asked of the backend rather than branching
on which forge is in use."
  (let ((git-platform-current-backend (git-platform-bitbucket)))
    (should (gp-deploy-watch-backend-supports-p)))
  (let ((git-platform-current-backend (git-platform-github)))
    (should-not (gp-deploy-watch-backend-supports-p))
    ;; and so nothing on GitHub is schedulable
    (should-not (gp-deploy-watch-schedulable-p (gp-dw-test--gate "deploy-dev")))))

;;;; Chained gates -- deploy-live behind deploy-dev ----------------------------------

(ert-deftest gp-test-dw-steps-before-is-run-order ()
  "\"Earlier\" means earlier in the run's own step list -- the only
ordering the backend gives us, and the only one that matters."
  (gp-dw-test--with-clean-registry
    (let ((w (gp-dw-test--arm "deploy-live"))
          (steps (list (gp-dw-test--pending-auto "lint")
                       (gp-dw-test--pending-auto "build")
                       (gp-dw-test--gate "deploy-dev")
                       (gp-dw-test--gate "deploy-live")
                       (gp-dw-test--gate "deploy-after"))))
      (should (equal (mapcar (lambda (s) (alist-get 'name s))
                             (gp-deploy-watch--steps-before w steps))
                     '("lint" "build" "deploy-dev")))
      ;; a gate AFTER the target is not in the way
      (should-not (member "deploy-after"
                          (mapcar (lambda (s) (alist-get 'name s))
                                  (gp-deploy-watch--steps-before w steps)))))))

(ert-deftest gp-test-dw-presses-an-earlier-gate-then-keeps-waiting ()
  "Scheduling deploy-live auto-approves the deploy-dev gate in its way,
and does NOT finish -- pressing dev is a step on the road to live."
  (gp-dw-test--with-clean-registry
    (bitbucket-mock-with-service
      (let ((w (gp-dw-test--arm "deploy-live"))
            (gp-pipeline-deploy-script nil))
        (gp-deploy-watch--consider
         w (gp-dw-test--data
            gp-dw-test--running-pipeline
            (list (gp-dw-test--gate "deploy-dev")
                  (gp-dw-test--unreached-gate "deploy-live"))))
        ;; one re-trigger, and it was for the dev gate
        (should (= 1 (cl-count "POST" bitbucket-mock-calls
                               :key #'car :test #'equal)))
        (should (equal (gp-deploy-watch-fired-gates w) '("deploy-dev")))
        ;; still waiting for the target it was actually armed on
        (should (eq (gp-deploy-watch-state w) 'waiting))))))

(ert-deftest gp-test-dw-presses-each-earlier-gate-only-once ()
  "A gate keeps reporting open for a moment after it is triggered;
pressing it every poll would launch it again and again."
  (gp-dw-test--with-clean-registry
    (bitbucket-mock-with-service
      (let ((w (gp-dw-test--arm "deploy-live"))
            (gp-pipeline-deploy-script nil)
            (data (gp-dw-test--data
                   gp-dw-test--running-pipeline
                   (list (gp-dw-test--gate "deploy-dev")
                         (gp-dw-test--unreached-gate "deploy-live")))))
        (gp-deploy-watch--consider w data)
        (gp-deploy-watch--consider w data)
        (gp-deploy-watch--consider w data)
        (should (= 1 (cl-count "POST" bitbucket-mock-calls
                               :key #'car :test #'equal)))
        (should (eq (gp-deploy-watch-state w) 'waiting))))))

(ert-deftest gp-test-dw-unpressed-earlier-gate-blocks-the-target-even-if-open ()
  "Regression: Bitbucket can report an untouched earlier manual gate as
open/PAUSED at the same time as the target -- e.g. deploy-live's own
NOT_RUN reads as runnable while deploy-dev sits paused, never pressed.
The target must NOT fire in that case: it has to press deploy-dev
first, exactly as it would if only deploy-dev were open.  Before this
fix, an armed `deploy-live' could fire straight past an untouched
`deploy-dev' and immediately fail (Bitbucket refuses to run a step
behind one that was never triggered)."
  (gp-dw-test--with-clean-registry
    (bitbucket-mock-with-service
      (let ((w (gp-dw-test--arm "deploy-live"))
            (gp-pipeline-deploy-script nil))
        (gp-deploy-watch--consider
         w (gp-dw-test--data gp-dw-test--running-pipeline
                             (list (gp-dw-test--gate "deploy-dev")
                                   (gp-dw-test--unreached-gate "deploy-live"))))
        ;; one trigger, spent on dev; firing live would have ended the
        ;; watcher (`done'), so `waiting' proves live was not fired
        (should (= 1 (cl-count "POST" bitbucket-mock-calls
                               :key #'car :test #'equal)))
        (should (equal (gp-deploy-watch-fired-gates w) '("deploy-dev")))
        (should (eq (gp-deploy-watch-state w) 'waiting))))))

(ert-deftest gp-test-dw-fired-gate-still-blocks-target-until-completed ()
  "Regression: pressing deploy-dev only starts it -- it does not wait
for it to finish.  Being in `fired-gates' must stop it being pressed
AGAIN, never exempt it from the completion check: deploy-dev genuinely
running (not just reporting stale-open) must still block deploy-live,
or an armed deploy-live could fire while dev's own deploy is still
in flight."
  (gp-dw-test--with-clean-registry
    (bitbucket-mock-with-service
      (let ((w (gp-dw-test--arm "deploy-live"))
            (gp-pipeline-deploy-script nil))
        (setf (gp-deploy-watch-fired-gates w) '("deploy-dev"))
        (gp-deploy-watch--consider
         w (gp-dw-test--data gp-dw-test--running-pipeline
                             (list (gp-dw-test--step
                                    "deploy-dev" '(state (name . "IN_PROGRESS")))
                                   (gp-dw-test--gate "deploy-live"))))
        ;; neither live fired nor dev pressed again
        (should-not (assoc "POST" bitbucket-mock-calls))
        (should (eq (gp-deploy-watch-state w) 'waiting))))))

(ert-deftest gp-test-dw-aborts-when-a-step-before-the-gate-fails ()
  "A failed earlier step makes the target unreachable, so the watcher
stops and names the step that broke rather than waiting out the timeout."
  (gp-dw-test--with-clean-registry
    (let ((w (gp-dw-test--arm "deploy-live")))
      (gp-deploy-watch--consider
       w (gp-dw-test--data
          gp-dw-test--running-pipeline
          (list `((name . "build")
                  (state (name . "COMPLETED") (result (name . "FAILED")))
                  (trigger (type . "pipeline_step_trigger_automatic")))
                (gp-dw-test--unreached-gate "deploy-live"))))
      (should (eq (gp-deploy-watch-state w) 'failed))
      (should (string-match-p "build" (gp-deploy-watch-detail w)))
      (should (string-match-p "unreachable" (gp-deploy-watch-detail w))))))

(ert-deftest gp-test-dw-terminal-states-notify ()
  "A watcher runs unattended, so an outcome must reach the user outside
the frame -- above all a failure.  Cancelling does not notify: the user
just did it."
  (gp-dw-test--with-clean-registry
    (let ((notes nil))
      (cl-letf (((symbol-function 'gp-notify)
                 (lambda (title _body &optional urgent)
                   (push (cons title urgent) notes))))
        (let ((w (gp-dw-test--arm "deploy-live")))
          (gp-deploy-watch--set-state w 'failed "build broke")
          (should (= 1 (length notes)))
          (should (cdar notes))                      ; urgent
          (should (string-match-p "blocked" (caar notes))))
        (setq notes nil)
        (let ((w (gp-dw-test--arm "deploy-dev")))
          (gp-deploy-watch--set-state w 'done "fired")
          (should (= 1 (length notes)))
          (should-not (cdar notes)))
        (setq notes nil)
        (let ((w (gp-dw-test--arm "deploy-other")))
          (gp-deploy-watch-cancel-watcher w)
          (should (null notes)))))))

(provide 'gp-deploy-watch-test)
;;; gp-deploy-watch-test.el ends here
