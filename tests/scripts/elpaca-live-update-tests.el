;;; tests/scripts/elpaca-live-update-tests.el --- live update driver specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)
(require 'spec-test)
(require 'test-check)

(load-module-file "scripts/elpaca-live-update.el")

;; Elpaca is absent from the buttercup sandbox, and must stay absent outside
;; each spec: other suites assert on that absence, and every suite loads into
;; the one shared process.  So the entry points the driver reaches for are
;; stubbed per-spec via `cl-letf', never with global defuns.
(defmacro with-elpaca-stubs (&rest body)
  "Run BODY with the driver's elpaca entry points stubbed inert."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'elpaca-subscribe) (lambda (&rest _) nil))
             ((symbol-function 'elpaca-unsubscribe) (lambda (&rest _) nil))
             ((symbol-function 'elpaca--queued) (lambda (&optional _) nil))
             ((symbol-function 'elpaca-update-all) (lambda (&optional _) nil))
             ((symbol-function 'elpaca-remote-sync-origins) (lambda (&rest _) nil))
             ((symbol-function 'elpaca-remote-reattach-unpinned) (lambda (&rest _) nil))
             ((symbol-function 'elpaca-local-update-remotes) (lambda (&rest _) nil))
             ((symbol-function 'elpaca-remote-retarget-renamed) (lambda (&rest _) nil))
             ((symbol-function 'elpaca-remote-reset-diverged) (lambda (&rest _) nil))
             ((symbol-function 'elpaca-local-rebuild-changed) (lambda (&rest _) nil))
             ((symbol-function 'rebuild-broken-elpaca-builds) (lambda (&rest _) nil))
             ((symbol-function 'broken-elpaca-builds) (lambda () nil))
             ;; keep specs out of the real persistent append-log
             ((symbol-function 'elpaca-update-report-open-session)
              (lambda (_label) nil)))
     (let ((elpaca-log-functions nil)
           (native-comp-jit-compilation (bound-and-true-p native-comp-jit-compilation)))
       ,@body)))
(defvar elpaca-log-functions)
(defvar native-comp-jit-compilation)

(defun elpaca-live-update-tests--reset ()
  "Cancel any timers a spec armed and null the driver's run state."
  (dolist (timer (list elpaca-live-update--poll elpaca-live-update--watchdog))
    (when (timerp timer) (cancel-timer timer)))
  (setq elpaca-live-update--poll nil
        elpaca-live-update--watchdog nil
        elpaca-live-update--log nil
        elpaca-live-update--persist nil
        elpaca-live-update--batcher nil
        elpaca-live-update--failed nil
        elpaca-live-update--saved-log-fns 'unset
        elpaca-live-update--saved-jit 'unset
        elpaca-update-report-color nil
        elpaca-live-update--last-emit nil
        elpaca-live-update--retargeted nil
        elpaca-live-update--diverged-reset nil
        elpaca-live-update--locals-rebuilt nil
        elpaca-live-update--integrity-rebuilt nil))

(defun elpaca-live-update-tests--slurp (file)
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(defmacro elpaca-live-update-tests--with-log (&rest body)
  "Run BODY under the elpaca stubs with a fresh progress file bound to `logfile'.
The driver's state starts reset, with a fresh batcher, and is reset after."
  (declare (indent 0))
  `(let ((logfile (make-temp-file "elpaca-live-update-tests")))
     (unwind-protect
         (with-elpaca-stubs
           (elpaca-live-update-tests--reset)
           (setq elpaca-live-update--log logfile
                 elpaca-live-update--batcher (elpaca-update-report-batcher))
           ,@body)
       (elpaca-live-update-tests--reset)
       (delete-file logfile))))

(defun elpaca-live-update-tests--lines (file)
  "FILE's lines."
  (split-string (elpaca-live-update-tests--slurp file) "\n" t))

(defun elpaca-live-update-tests--in (timer)
  "Seconds until TIMER fires."
  (- (float-time (timer--time timer)) (float-time)))

(describe "elpaca-live-update-start"
  (it "hands back the in-flight run's progress file instead of starting anew"
    (unwind-protect
        (let (started)
          (with-elpaca-stubs
            (cl-letf (((symbol-function 'elpaca-update-all)
                       (lambda (&optional _) (setq started t))))
              (setq elpaca-live-update--poll (run-at-time 3600 nil #'ignore)
                    elpaca-live-update--log "/tmp/in-flight.log")
              (expect (elpaca-live-update-start "/tmp/fresh.log")
                      :to-equal "/tmp/in-flight.log")
              (expect started :to-be nil))))
      (elpaca-live-update-tests--reset)))

  (it "dismantles a stale wreck, starts fresh, and returns the new logfile"
    (let ((stale (run-at-time 3600 nil #'ignore))
          (logfile (make-temp-file "elpaca-live-update-tests")))
      (cancel-timer stale) ; non-nil poll, timer no longer armed = the wreck
      (unwind-protect
          (with-elpaca-stubs
            (setq elpaca-live-update--poll stale)
            (expect (elpaca-live-update-start logfile) :to-equal logfile)
            (expect (memq elpaca-live-update--poll timer-list) :to-be-truthy)
            (let ((content (elpaca-live-update-tests--slurp logfile)))
              (expect content :to-match "0 package(s) queued")
              (expect content :to-match "fetching \\+ merging")))
        (elpaca-live-update-tests--reset)
        (delete-file logfile))))

  (it "re-arms every post-update phase"
    (let ((logfile (make-temp-file "elpaca-live-update-tests")))
      (unwind-protect
          (with-elpaca-stubs
            (setq elpaca-live-update--retargeted t
                  elpaca-live-update--diverged-reset t
                  elpaca-live-update--locals-rebuilt t
                  elpaca-live-update--integrity-rebuilt t)
            (elpaca-live-update-start logfile)
            (expect (list elpaca-live-update--retargeted
                          elpaca-live-update--diverged-reset
                          elpaca-live-update--locals-rebuilt
                          elpaca-live-update--integrity-rebuilt)
                    :to-equal '(nil nil nil nil)))
        (with-elpaca-stubs (elpaca-live-update--cleanup))
        (elpaca-live-update-tests--reset)
        (delete-file logfile))))

  (it "puts clones a dropped pin left detached back on their branch before the update"
    (let ((logfile (make-temp-file "elpaca-live-update-tests"))
          calls)
      (unwind-protect
          (with-elpaca-stubs
            (cl-letf (((symbol-function 'elpaca-remote-reattach-unpinned)
                       (lambda (&rest _) (push 'reattach calls) nil))
                      ((symbol-function 'elpaca-local-update-remotes)
                       (lambda (&rest _) (push 'update calls) nil)))
              (elpaca-live-update-start logfile)
              (expect calls :to-equal '(update reattach))))
        (with-elpaca-stubs (elpaca-live-update--cleanup))
        (elpaca-live-update-tests--reset)
        (delete-file logfile))))

  (it "returns nil and lands UPDATE-ERROR in the logfile when kickoff signals"
    (let ((logfile (make-temp-file "elpaca-live-update-tests")))
      (unwind-protect
          (with-elpaca-stubs
            (cl-letf (((symbol-function 'elpaca-update-report-snapshot)
                       (lambda () (error "boom"))))
              (expect (elpaca-live-update-start logfile) :to-be nil)
              (expect (elpaca-live-update-tests--slurp logfile)
                      :to-match "^UPDATE-ERROR boom")))
        (elpaca-live-update-tests--reset)
        (delete-file logfile)))))

(describe "elpaca-live-update--emit"
  (it "never signals on an unwritable progress file"
    (unwind-protect
        (progn
          (setq elpaca-live-update--log "/nonexistent-dir/nowhere/progress.log"
                elpaca-live-update--persist nil)
          (expect (elpaca-live-update--emit "hello %s" "world")
                  :not :to-throw))
      (elpaca-live-update-tests--reset))))

(describe "elpaca-live-update failed set"
  (it "reports the reason and drops the package once a later phase finishes it"
    (let ((logfile (make-temp-file "elpaca-live-update-tests")))
      (unwind-protect
          (cl-letf (((symbol-function 'elpaca<-id) (lambda (e) e))
                    ((symbol-function 'elpaca<-current-step) (lambda (_e) 'elpaca-git--merge))
                    ((symbol-function 'elpaca-update-report-package-events)
                     (lambda (_id) '((output . "fatal: Not possible to fast-forward, aborting.")))))
            (setq elpaca-live-update--log logfile
                  elpaca-live-update--persist nil
                  elpaca-live-update--batcher (elpaca-update-report-batcher)
                  elpaca-update-report-color nil)
            (elpaca-live-update--on-failed 'expreg)
            (expect elpaca-live-update--failed :to-equal '(expreg))
            (expect (elpaca-live-update-tests--slurp logfile)
                    :to-match "^failed: expreg at elpaca-git--merge: fatal: Not possible to fast-forward")
            (elpaca-live-update--on-finished 'expreg)
            (expect elpaca-live-update--failed :to-be nil))
        (elpaca-live-update-tests--reset)
        (delete-file logfile))))

  (it "lands UPDATE-DONE once every failure was healed, UPDATE-FAILED while one stands"
    (let ((logfile (make-temp-file "elpaca-live-update-tests")))
      (unwind-protect
          (with-elpaca-stubs
            (cl-letf (((symbol-function 'broken-elpaca-builds) (lambda () nil)))
              (dolist (case '((nil . "^UPDATE-DONE 3 package(s) processed, 0 updated, 0 failed")
                              ((paredit) . "^UPDATE-FAILED 3 package(s) processed, 0 updated, 1 failed")))
                (write-region "" nil logfile nil 'silent)
                (setq elpaca-live-update--log logfile
                      elpaca-live-update--persist nil
                      elpaca-live-update--failed (car case)
                      elpaca-live-update--total 3
                      elpaca-live-update--reported (make-hash-table :test 'equal)
                      elpaca-live-update--batcher (elpaca-update-report-batcher))
                (elpaca-live-update--finish)
                (expect (elpaca-live-update-tests--slurp logfile) :to-match (cdr case)))))
        (elpaca-live-update-tests--reset)
        (delete-file logfile)))))

(describe "elpaca-live-update--advance"
  (it "moves renamed-branch clones before it resets diverged ones"
    (let (calls)
      (unwind-protect
          (with-elpaca-stubs
            (cl-letf (((symbol-function 'elpaca-update-report-pending) (lambda () nil))
                      ((symbol-function 'elpaca-remote-retarget-renamed)
                       (lambda (&rest _) (push 'retarget calls) nil))
                      ((symbol-function 'elpaca-remote-reset-diverged)
                       (lambda (&rest _) (push 'diverged calls) nil)))
              (setq elpaca-live-update--batcher (elpaca-update-report-batcher))
              (elpaca-live-update--advance)
              (expect calls :to-equal '(retarget))
              (elpaca-live-update--advance)
              (expect calls :to-equal '(diverged retarget))))
        (elpaca-live-update-tests--reset))))

  (it "lands the terminal UPDATE-ERROR marker and stops the poll on a tick error"
    (let ((logfile (make-temp-file "elpaca-live-update-tests"))
          (poll (run-at-time 3600 nil #'ignore))
          (watchdog (run-at-time 3600 nil #'ignore)))
      (unwind-protect
          (with-elpaca-stubs
            (cl-letf (((symbol-function 'elpaca-update-report-pending)
                       (lambda () (error "heal phase exploded"))))
              (setq elpaca-live-update--log logfile
                    elpaca-live-update--poll poll
                    elpaca-live-update--watchdog watchdog
                    elpaca-live-update--persist nil
                    elpaca-live-update--batcher (elpaca-update-report-batcher))
              (elpaca-live-update--advance)
              (expect (elpaca-live-update-tests--slurp logfile)
                      :to-match "^UPDATE-ERROR heal phase exploded")
              (expect elpaca-live-update--poll :to-be nil)
              (expect (memq poll timer-list) :to-be nil)))
        (elpaca-live-update-tests--reset)
        (when (timerp poll) (cancel-timer poll))
        (when (timerp watchdog) (cancel-timer watchdog))
        (delete-file logfile)))))

;;; More cases and properties

(describe "elpaca-live-update--emit, more"
  (it "restarts the silence clock"
    (elpaca-live-update-tests--with-log
      (elpaca-live-update--emit "hello")
      (expect (numberp elpaca-live-update--last-emit) :to-be-truthy)
      (expect (abs (- (float-time) elpaca-live-update--last-emit)) :to-be-less-than 5)))

  (it "tees each line into the persistent log, colors stripped"
    (let ((persist (make-temp-file "elpaca-live-update-persist")))
      (unwind-protect
          (elpaca-live-update-tests--with-log
            (setq elpaca-live-update--persist persist)
            (elpaca-live-update--emit "pulled: %s" (concat (string 27) "[1mmagit" (string 27) "[0m"))
            (expect (elpaca-live-update-tests--slurp persist) :to-equal "pulled: magit\n"))
        (delete-file persist)))))

(describe "elpaca-live-update--on-finished, more"
  (it "flushes the batched names, then breaks out a changed package with its commits"
    (elpaca-live-update-tests--with-log
      (cl-letf (((symbol-function 'elpaca<-id) #'identity)
                ((symbol-function 'elpaca-update-report-block-once)
                 (lambda (&rest _) "    abc..def  1 commit")))
        (setq elpaca-update-report-color t)
        (elpaca-update-report-note elpaca-live-update--batcher #'ignore "dash")
        (elpaca-live-update--on-finished 'magit)
        (expect (elpaca-live-update-tests--slurp logfile)
                :to-equal (concat "pulled: dash\npulled: " (string 27) "[1mmagit"
                                  (string 27) "[0m\n    abc..def  1 commit\n")))))

  (it "batches an unchanged package without writing a line"
    (elpaca-live-update-tests--with-log
      (cl-letf (((symbol-function 'elpaca<-id) #'identity)
                ((symbol-function 'elpaca-update-report-block-once) #'ignore))
        (elpaca-live-update--on-finished 'magit)
        (expect (car elpaca-live-update--batcher) :to-equal '("magit"))
        (expect (elpaca-live-update-tests--slurp logfile) :to-equal "")))))

(describe "elpaca-live-update--on-failed, more"
  (it "flushes the batched names before the failed line"
    (elpaca-live-update-tests--with-log
      (cl-letf (((symbol-function 'elpaca<-id) #'identity)
                ((symbol-function 'elpaca-update-report-failed-line)
                 (lambda (e) (format "failed: %s" e))))
        (elpaca-update-report-note elpaca-live-update--batcher #'ignore "dash")
        (elpaca-live-update--on-failed 'magit)
        (expect (elpaca-live-update-tests--lines logfile)
                :to-equal '("pulled: dash" "failed: magit"))))))

(describe "elpaca-live-update--cleanup"
  (it "cancels both timers, unsubscribes, and restores what the run rebound"
    (elpaca-live-update-tests--with-log
      (let ((poll (run-at-time 3600 nil #'ignore))
            (watchdog (run-at-time 3600 nil #'ignore))
            unsubscribed)
        (cl-letf (((symbol-function 'elpaca-unsubscribe)
                   (lambda (&rest args) (push args unsubscribed))))
          (setq elpaca-live-update--poll poll
                elpaca-live-update--watchdog watchdog
                elpaca-live-update--saved-log-fns '(saved-log)
                elpaca-log-functions '(run-log)
                elpaca-live-update--saved-jit t
                native-comp-jit-compilation nil
                elpaca-update-report-color t)
          (elpaca-live-update--cleanup)
          (expect (memq poll timer-list) :to-be nil)
          (expect (memq watchdog timer-list) :to-be nil)
          (expect (list elpaca-live-update--poll elpaca-live-update--watchdog) :to-equal '(nil nil))
          (expect unsubscribed :to-equal '((failed elpaca-live-update--on-failed)
                                           (finished elpaca-live-update--on-finished)))
          (expect elpaca-log-functions :to-equal '(saved-log))
          (expect elpaca-live-update--saved-log-fns :to-be 'unset)
          (expect native-comp-jit-compilation :to-be t)
          (expect elpaca-live-update--saved-jit :to-be 'unset)
          (expect elpaca-update-report-color :to-be nil)
          (expect elpaca-live-update--batcher :to-be nil)))))

  (it "leaves the settings alone when the run saved none"
    (elpaca-live-update-tests--with-log
      (setq elpaca-log-functions '(run-log)
            native-comp-jit-compilation nil)
      (elpaca-live-update--cleanup)
      (expect elpaca-log-functions :to-equal '(run-log))
      (expect native-comp-jit-compilation :to-be nil))))

(describe "elpaca-live-update--finish, more"
  (it "counts the packages whose changelog went out"
    (elpaca-live-update-tests--with-log
      (setq elpaca-live-update--total 2
            elpaca-live-update--reported (make-hash-table :test 'equal))
      (puthash "/a" t elpaca-live-update--reported)
      (puthash "/b" t elpaca-live-update--reported)
      (elpaca-live-update--finish)
      (expect (elpaca-live-update-tests--lines logfile)
              :to-equal '("UPDATE-DONE 2 package(s) processed, 2 updated, 0 failed"))))

  (it "counts none updated when the run never took its baseline"
    (elpaca-live-update-tests--with-log
      (setq elpaca-live-update--total 1 elpaca-live-update--reported nil)
      (elpaca-live-update--finish)
      (expect (elpaca-live-update-tests--lines logfile)
              :to-equal '("UPDATE-DONE 1 package(s) processed, 0 updated, 0 failed"))))

  (it "flushes the batch, names a build still broken, fails the run and cleans up"
    (elpaca-live-update-tests--with-log
      (cl-letf (((symbol-function 'broken-elpaca-builds)
                 (lambda () '((magit . "no build dir")))))
        (setq elpaca-live-update--total 1
              elpaca-live-update--poll (run-at-time 3600 nil #'ignore))
        (elpaca-update-report-note elpaca-live-update--batcher #'ignore "dash")
        (elpaca-live-update--finish)
        (expect (elpaca-live-update-tests--lines logfile)
                :to-equal '("pulled: dash"
                            "STILL BROKEN magit (no build dir) - run bb repair, then restart Emacs"
                            "UPDATE-FAILED 1 package(s) processed, 0 updated, 0 failed"))
        (expect elpaca-live-update--poll :to-be nil)
        (expect elpaca-live-update--batcher :to-be nil)))))

(describe "elpaca-live-update post-update phases"
  (dolist (case '((elpaca-live-update--run-retargets elpaca-remote-retarget-renamed
                   (a b) "waiting for 2 re-merge(s): a, b")
                  (elpaca-live-update--run-diverged-resets elpaca-remote-reset-diverged
                   (a b) "waiting for 2 re-merge(s): a, b")
                  (elpaca-live-update--run-local-rebuilds elpaca-local-rebuild-changed
                   (a b) "waiting for 2 local rebuild(s): a, b")
                  (elpaca-live-update--run-integrity-rebuilds rebuild-broken-elpaca-builds
                   ((a . "stale") (b . "half-built")) "waiting for 2 integrity rebuild(s): a, b")))
    (pcase-let ((`(,runner ,helper ,queued ,waiting) case))
      (it (format "%s flushes the batch before the helper's lines and says what it waits on" runner)
        (elpaca-live-update-tests--with-log
          (cl-letf (((symbol-function helper)
                     (lambda (emit &rest _) (funcall emit "moved %s" 'a) queued)))
            (elpaca-update-report-note elpaca-live-update--batcher #'ignore "dash")
            (funcall runner)
            (expect (elpaca-live-update-tests--lines logfile)
                    :to-equal (list "pulled: dash" "moved a" waiting)))))

      (it (format "%s waits on nothing when the helper queued nothing" runner)
        (elpaca-live-update-tests--with-log
          (cl-letf (((symbol-function helper) #'ignore))
            (funcall runner)
            (expect (elpaca-live-update-tests--slurp logfile) :to-equal "")))))))

(describe "elpaca-live-update--advance, more"
  (it "seeds the silence clock when a reload left it unset"
    (elpaca-live-update-tests--with-log
      (cl-letf (((symbol-function 'elpaca-update-report-pending)
                 (lambda () '((magit . cloning)))))
        (elpaca-live-update--advance)
        (expect (numberp elpaca-live-update--last-emit) :to-be-truthy)
        (expect (elpaca-live-update-tests--slurp logfile) :to-equal ""))))

  (it "flushes a batch that sat unseen past the stale interval"
    (elpaca-live-update-tests--with-log
      (cl-letf (((symbol-function 'elpaca-update-report-pending)
                 (lambda () '((magit . cloning)))))
        (setq elpaca-live-update--last-emit (- (float-time) 10))
        (elpaca-update-report-note elpaca-live-update--batcher #'ignore "dash")
        (elpaca-live-update--advance)
        (expect (elpaca-live-update-tests--lines logfile) :to-equal '("pulled: dash")))))

  (it "says what is pending after a silent stretch"
    (elpaca-live-update-tests--with-log
      (cl-letf (((symbol-function 'elpaca-update-report-pending)
                 (lambda () '((magit . cloning)))))
        (setq elpaca-live-update--last-emit (- (float-time) 10)
              elpaca-live-update--heartbeat-interval 5)
        (elpaca-live-update--advance)
        (expect (elpaca-live-update-tests--lines logfile)
                :to-equal '("still working (10s, 1 pending): magit=cloning")))))

  (it "runs each phase once, in order, then lands the marker"
    (elpaca-live-update-tests--with-log
      (let (calls)
        (cl-letf (((symbol-function 'elpaca-update-report-pending) #'ignore)
                  ((symbol-function 'elpaca-remote-retarget-renamed)
                   (lambda (&rest _) (push 'retarget calls) nil))
                  ((symbol-function 'elpaca-remote-reset-diverged)
                   (lambda (&rest _) (push 'diverged calls) nil))
                  ((symbol-function 'elpaca-local-rebuild-changed)
                   (lambda (&rest _) (push 'locals calls) nil))
                  ((symbol-function 'rebuild-broken-elpaca-builds)
                   (lambda (&rest _) (push 'integrity calls) nil)))
          (setq elpaca-live-update--total 0)
          (dolist (expected '((retarget)
                              (diverged retarget)
                              (locals diverged retarget)
                              (integrity locals diverged retarget)))
            (elpaca-live-update--advance)
            (expect calls :to-equal expected)
            (expect (elpaca-live-update-tests--slurp logfile) :not :to-match "UPDATE-"))
          (elpaca-live-update--advance)
          (expect (length calls) :to-equal 4)
          (expect (elpaca-live-update-tests--lines logfile)
                  :to-equal '("UPDATE-DONE 0 package(s) processed, 0 updated, 0 failed")))))))

(describe "elpaca-live-update-start, more"
  (it "counts the packages it was given, else every queued one"
    (elpaca-live-update-tests--with-log
      (elpaca-live-update-start logfile '(a b c))
      (expect (car (elpaca-live-update-tests--lines logfile))
              :to-equal "update: 3 package(s) queued"))
    (elpaca-live-update-tests--with-log
      (cl-letf (((symbol-function 'elpaca--queued) (lambda (&optional _) '((x . 1) (y . 2)))))
        (elpaca-live-update-start logfile)
        (expect (car (elpaca-live-update-tests--lines logfile))
                :to-equal "update: 2 package(s) queued"))))

  (it "truncates a progress file left from an earlier run"
    (elpaca-live-update-tests--with-log
      (write-region "stale junk\n" nil logfile nil 'silent)
      (elpaca-live-update-start logfile)
      (expect (car (elpaca-live-update-tests--lines logfile))
              :to-equal "update: 0 package(s) queued")))

  (it "starts from a clean failed set, suppresses the log buffer and jit, and subscribes"
    (elpaca-live-update-tests--with-log
      (let (labels subscribed)
        (cl-letf (((symbol-function 'elpaca-update-report-open-session)
                   (lambda (label) (push label labels) nil))
                  ((symbol-function 'elpaca-subscribe)
                   (lambda (&rest args) (push args subscribed))))
          (setq elpaca-live-update--failed '(stale)
                elpaca-log-functions '(run-log)
                native-comp-jit-compilation t)
          (elpaca-live-update-start logfile nil t)
          (expect elpaca-live-update--failed :to-be nil)
          (expect labels :to-equal '("live"))
          (expect elpaca-log-functions :to-be nil)
          (expect elpaca-live-update--saved-log-fns :to-equal '(run-log))
          (expect native-comp-jit-compilation :to-be nil)
          (expect elpaca-live-update--saved-jit :to-be t)
          (expect elpaca-update-report-color :to-be t)
          (expect subscribed :to-equal '((failed elpaca-live-update--on-failed)
                                         (finished elpaca-live-update--on-finished)))))))

  (it "reads the heartbeat interval from the environment, at least 1 s, 5 s by default"
    (dolist (case '(("ELPACA_UPDATE_HEARTBEAT=0" . 1)
                    ("ELPACA_UPDATE_HEARTBEAT=9" . 9)
                    ("ELPACA_UPDATE_HEARTBEAT" . 5)))
      (elpaca-live-update-tests--with-log
        (let ((process-environment (cons (car case) process-environment)))
          (elpaca-live-update-start logfile)
          (expect elpaca-live-update--heartbeat-interval :to-equal (cdr case))))))

  (it "arms the watchdog from the environment, 1800 s by default"
    (dolist (case '(("ELPACA_UPDATE_WATCHDOG=1234" . 1234)
                    ("ELPACA_UPDATE_WATCHDOG" . 1800)))
      (elpaca-live-update-tests--with-log
        (let ((process-environment (cons (car case) process-environment)))
          (elpaca-live-update-start logfile)
          (expect (abs (- (cdr case) (elpaca-live-update-tests--in elpaca-live-update--watchdog)))
                  :to-be-less-than 5)))))

  (it "lands UPDATE-TIMEOUT and dismantles the run when the watchdog fires"
    (elpaca-live-update-tests--with-log
      (elpaca-live-update-start logfile)
      (funcall (timer--function elpaca-live-update--watchdog))
      (expect (car (last (elpaca-live-update-tests--lines logfile))) :to-equal "UPDATE-TIMEOUT")
      (expect elpaca-live-update--poll :to-be nil)))

  (it "polls once a second, starting a second from now"
    (elpaca-live-update-tests--with-log
      (elpaca-live-update-start logfile)
      (expect (timer--repeat-delay elpaca-live-update--poll) :to-equal 1)
      (expect (elpaca-live-update-tests--in elpaca-live-update--poll) :to-be-greater-than 0.5)))

  (it "syncs origins and updates the given packages through the progress file"
    (elpaca-live-update-tests--with-log
      (let (calls)
        (cl-letf (((symbol-function 'elpaca-remote-sync-origins)
                   (lambda (&rest args) (push (cons 'sync args) calls)))
                  ((symbol-function 'elpaca-local-update-remotes)
                   (lambda (&rest args) (push (cons 'update args) calls))))
          (elpaca-live-update-start logfile '(magit))
          (expect calls :to-equal '((update (magit) t elpaca-live-update--emit)
                                    (sync (magit) elpaca-live-update--emit)))))))

  (it "dismantles a wreck's watchdog, and never cleans up when no run was going"
    (elpaca-live-update-tests--with-log
      (let ((stale (run-at-time 3600 nil #'ignore))
            (old-watchdog (run-at-time 3600 nil #'ignore)))
        (cancel-timer stale)
        (setq elpaca-live-update--poll stale
              elpaca-live-update--watchdog old-watchdog)
        (elpaca-live-update-start logfile)
        (expect (memq old-watchdog timer-list) :to-be nil)))
    (elpaca-live-update-tests--with-log
      (let (unsubscribed)
        (cl-letf (((symbol-function 'elpaca-unsubscribe)
                   (lambda (&rest args) (push args unsubscribed))))
          (elpaca-live-update-start logfile)
          (expect unsubscribed :to-be nil)))))

  (it "restores the color and drops the batcher when kickoff signals"
    (elpaca-live-update-tests--with-log
      (cl-letf (((symbol-function 'elpaca-update-report-snapshot) (lambda () (error "boom"))))
        (expect (elpaca-live-update-start logfile nil t) :to-be nil)
        (expect elpaca-update-report-color :to-be nil)
        (expect elpaca-live-update--batcher :to-be nil)))))

;;; The progress log as a whole

(s/def :elpaca-live-update/line
  (s/or :pulled (lambda (l) (string-match-p "\\`pulled: [^ ,]+\\(?:, [^ ,]+\\)*\\'" l))
        :changes (lambda (l) (string-match-p "\\`    [^ ]" l))
        :failed (lambda (l) (string-match-p "\\`failed: [^ ]+\\'" l))
        :marker (lambda (l) (string-match-p "\\`UPDATE-\\(?:DONE\\|FAILED\\) [0-9]+ package(s) processed, [0-9]+ updated, [0-9]+ failed\\'" l))))
(s/def :elpaca-live-update/log (s/coll-of :elpaca-live-update/line :min-count 1))

(defvar elpaca-live-update-tests--changing nil
  "Non-nil while the package being finished moved its HEAD.")

(defconst elpaca-live-update-tests--events
  (gen/list (gen/fmap (lambda (pair) (append pair nil))
                      (gen/tuple (gen/elements '(dash magit s f a-rather-long-package-name-for-wrapping))
                                 (gen/elements '(unchanged changed failed)))))
  "Generator of (PACKAGE KIND) events in the order elpaca reports them.")

(defun elpaca-live-update-tests--replay (events logfile)
  "Feed EVENTS through the subscribers and finish; return LOGFILE's lines."
  (cl-letf (((symbol-function 'elpaca<-id) #'identity)
            ((symbol-function 'elpaca-update-report-failed-line)
             (lambda (e) (format "failed: %s" e)))
            ((symbol-function 'elpaca-update-report-block-once)
             (lambda (e _snapshot seen &rest _)
               (when (and elpaca-live-update-tests--changing (not (gethash e seen)))
                 (puthash e t seen)
                 (format "    %s-old..%s-new  1 commit" e e)))))
    (setq elpaca-live-update--total (length events)
          elpaca-live-update--reported (make-hash-table :test 'equal))
    (pcase-dolist (`(,name ,kind) events)
      (if (eq kind 'failed)
          (elpaca-live-update--on-failed name)
        (let ((elpaca-live-update-tests--changing (eq kind 'changed)))
          (elpaca-live-update--on-finished name))))
    (elpaca-live-update--finish)
    (elpaca-live-update-tests--lines logfile)))

(describe "elpaca-live-update progress log"
  (it "reports every finished package once, in order, and ends on a marker that counts the run"
    (tc/checking "progress log" (:num-tests 60 :max-size 15) [events elpaca-live-update-tests--events]
      (elpaca-live-update-tests--with-log
        (let* ((lines (elpaca-live-update-tests--replay events logfile))
               (finished (seq-keep (pcase-lambda (`(,name ,kind))
                                     (unless (eq kind 'failed) (symbol-name name)))
                                   events))
               (pulled (mapcan (lambda (line)
                                 (when (string-prefix-p "pulled: " line)
                                   (split-string (substring line 8) ", ")))
                               lines))
               (failed (seq-filter (lambda (name)
                                     (eq 'failed (cadr (car (last (seq-filter
                                                                   (lambda (ev) (eq (car ev) name))
                                                                   events))))))
                                   (seq-uniq (mapcar #'car events))))
               (updated (seq-uniq (seq-keep (pcase-lambda (`(,name ,kind))
                                              (when (eq kind 'changed) name))
                                            events))))
          (expect lines :to-conform-to :elpaca-live-update/log)
          (expect pulled :to-equal finished)
          (expect (seq-count (lambda (l) (string-prefix-p "UPDATE-" l)) lines) :to-equal 1)
          (expect (car (last lines))
                  :to-equal (format "%s %d package(s) processed, %d updated, %d failed"
                                    (if failed "UPDATE-FAILED" "UPDATE-DONE")
                                    (length events) (length updated) (length failed))))))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:

;;; tests/scripts/elpaca-live-update-tests.el ends here
