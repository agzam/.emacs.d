;;; tests/scripts/smoke-check-tests.el --- smoke verdict specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)
(require 'spec-test)
(require 'test-check)

(defvar elpaca--event-log)

;; Loading the probe is safe here: elpaca is absent from the sandbox, so the
;; result-writing path only installs a hook that never fires, and the batch
;; process exits long before the watchdog timer could.
(load-module-file "scripts/smoke-check.el")

(describe "smoke-report"
  (it "passes a clean boot"
    (pcase-let ((`(,ok . ,text)
                 (smoke-report '((evil . finished) (magit . finished)) nil nil nil)))
      (expect ok :to-be-truthy)
      (expect text :to-match "\\`SMOKE-OK\n")
      (expect text :to-match "packages: 2 queued, 0 failed/blocked\n")))

  (it "fails on a failed package with an empty tolerance list"
    (pcase-let ((`(,ok . ,text)
                 (smoke-report '((evil . finished) (khalendario . failed)) nil nil nil)))
      (expect ok :to-be nil)
      (expect text :to-match "\\`SMOKE-FAILED\n")
      (expect text :to-match "packages: 2 queued, 1 failed/blocked\n")
      (expect text :to-match "  khalendario: failed\n")))

  (it "tolerates a listed private package, keeping the verdict green"
    (pcase-let ((`(,ok . ,text)
                 (smoke-report '((evil . finished) (khalendario . failed))
                               nil nil '(khalendario))))
      (expect ok :to-be-truthy)
      (expect text :to-match "\\`SMOKE-OK\n")
      (expect text :to-match "packages: 2 queued, 0 failed/blocked, 1 tolerated (private)\n")
      (expect text :to-match "  khalendario: failed (tolerated)\n")))

  (it "still fails when an unlisted package breaks alongside a tolerated one"
    (pcase-let ((`(,ok . ,text)
                 (smoke-report '((evil . blocked) (khalendario . failed))
                               nil nil '(khalendario))))
      (expect ok :to-be nil)
      (expect text :to-match "\\`SMOKE-FAILED\n")
      (expect text :to-match "packages: 2 queued, 1 failed/blocked, 1 tolerated (private)\n")
      (expect text :to-match "  evil: blocked\n")
      (expect text :to-match "  khalendario: failed (tolerated)\n")))

  (it "treats an init error as fatal even with all failures tolerated"
    (pcase-let ((`(,ok . ,text)
                 (smoke-report '((khalendario . failed)) t nil '(khalendario))))
      (expect ok :to-be nil)
      (expect text :to-match "\\`SMOKE-FAILED\n")
      (expect text :to-match "init\\.el signaled an error during startup\n")))

  (it "appends the *Warnings* text verbatim"
    (pcase-let ((`(,_ . ,text)
                 (smoke-report '((evil . finished)) nil "boom happened\n" nil)))
      (expect text :to-match "\\*Warnings\\*:\nboom happened\n")))

  (it "fails on a half-built package even when every status is finished"
    ;; finished status can hide a link-only build dir (interrupted update);
    ;; the half-built list must flip the verdict on its own
    (pcase-let ((`(,ok . ,text)
                 (smoke-report '((evil . finished) (vulpea . finished))
                               nil nil nil '((vulpea . "/builds/vulpea")))))
      (expect ok :to-be nil)
      (expect text :to-match "\\`SMOKE-FAILED\n")
      (expect text :to-match "packages: 2 queued, 0 failed/blocked, 1 half-built\n")
      (expect text :to-match "  vulpea: half-built (no autoloads in /builds/vulpea)\n")))

  (it "stays green with a nil half-built list"
    (pcase-let ((`(,ok . ,_)
                 (smoke-report '((evil . finished)) nil nil nil nil)))
      (expect ok :to-be-truthy)))

  (it "prints event log lines indented under the matching fatal package"
    ;; a bare "consult-gh: failed" forced log archaeology to learn the
    ;; clone died mid-transfer; the reason must ride along in the marker
    (pcase-let ((`(,ok . ,text)
                 (smoke-report '((consult-gh . failed)) nil nil nil nil
                               '((consult-gh . ("$git clone --depth 1 ..."
                                                "fatal: early EOF"))))))
      (expect ok :to-be nil)
      (expect text :to-match "  consult-gh: failed\n")
      (expect text :to-match "      \\$git clone --depth 1 \\.\\.\\.\n")
      (expect text :to-match "      fatal: early EOF\n")))

  (it "omits log lines for tolerated packages"
    (pcase-let ((`(,_ . ,text)
                 (smoke-report '((khalendario . failed)) nil nil '(khalendario) nil
                               '((khalendario . ("fatal: could not read Username"))))))
      (expect text :not :to-match "could not read Username")))

  (it "ships an empty default tolerance list - private repos authenticate in CI"
    (expect smoke-tolerated-packages :to-be nil)))

(describe "smoke-package-events"
  (it "returns nil when elpaca never loaded"
    ;; the sandbox has no elpaca - the bootstrap-abort path must not
    ;; blow up collecting logs for a report that has no packages anyway
    (expect (smoke-package-events 'anything) :to-be nil)))

(describe "smoke-queue-snapshot"
  (it "is nil when elpaca never loaded"
    (expect (smoke-queue-snapshot) :to-be nil)))

(describe "smoke-render-queue-state"
  (it "says so when nothing is queued"
    (expect (smoke-render-queue-state nil) :to-equal "no packages queued\n"))

  ;; the orphaned-wait class: magit-gha-badge blocked on a ghub that had
  ;; already failed; the marker has to show both, or the timeout says nothing
  (it "prints a blocked package with what it waits on, and a failed one with its log"
    (let ((text (smoke-render-queue-state
                 '((:id magit-gha-badge :status blocked :step elpaca-queue-dependencies
                    :conditions ((finished . ghub)))
                   (:id ghub :status failed :step elpaca-check-version
                    :events ("Outdated dependency. treepy version 0.1.3 installed, 1.0.0 required"))))))
      (expect text :to-match "\\`2 packages not finished\n")
      (expect text :to-match "  magit-gha-badge: blocked at elpaca-queue-dependencies waiting on ((finished \\. ghub))\n")
      (expect text :to-match "  ghub: failed at elpaca-check-version\n      Outdated dependency\\. treepy version 0\\.1\\.3 installed, 1\\.0\\.0 required\n")))

  (it "leaves step and conditions off a package that has neither"
    (expect (smoke-render-queue-state '((:id evil :status queued)))
            :to-equal "1 packages not finished\n  evil: queued\n")))

(describe "smoke-should-report-now-p"
  (it "reports immediately once elpaca has settled"
    (expect (smoke-should-report-now-p t nil t) :to-be-truthy))

  (it "reports immediately when init died before the queue was armed"
    ;; the poisoned-cache class: bootstrap error aborts init.el before
    ;; elpaca-process-queues reaches after-init-hook, so nothing ever
    ;; fires elpaca-after-init-hook and only the watchdog would end it
    (expect (smoke-should-report-now-p nil t nil) :to-be-truthy))

  (it "waits when init errored but queues are armed and settling"
    ;; killing mid-processing would leave half-built dirs; the settle
    ;; hook still reports the init error as fatal
    (expect (smoke-should-report-now-p nil t t) :to-be nil))

  (it "waits during a normal cold boot"
    (expect (smoke-should-report-now-p nil nil t) :to-be nil)))

(describe "smoke-write-result"
  (it "writes a failed marker without elpaca when init errored before queuing"
    ;; elpaca is absent in this sandbox - exactly the state after a
    ;; bootstrap abort; the marker must still appear, verdict failed
    (let* ((marker (make-temp-file "smoke-marker"))
           (smoke-result-file marker)
           (init-file-had-error t)
           (exit-code nil))
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'kill-emacs)
                       (lambda (&optional code) (setq exit-code code))))
              (smoke-write-result))
            (let ((text (with-temp-buffer
                          (insert-file-contents marker)
                          (buffer-string))))
              (expect text :to-match "\\`SMOKE-FAILED\n")
              (expect text :to-match "packages: 0 queued, 0 failed/blocked\n")
              (expect text :to-match "init\\.el signaled an error during startup\n"))
            (expect exit-code :to-be 1))
        (delete-file marker)))))

(defmacro smoke-check-tests--with-fns (bindings &rest body)
  "Run BODY with each (NAME FN) of BINDINGS as NAME's definition, unbinding new ones after."
  (declare (indent 1))
  `(let ((unbound (seq-remove #'fboundp ',(mapcar #'car bindings))))
     (unwind-protect
         (cl-letf ,(mapcar (lambda (b) `((symbol-function ',(car b)) ,(cadr b))) bindings)
           ,@body)
       (mapc #'fmakunbound unbound))))

(defconst smoke-check-tests--names '(a b c d e))

(describe "smoke-report property"
  (it "renders the verdict and one line per fact, in the documented order"
    (tc/checking "smoke report" (:num-tests 100)
        [names (gen/set (gen/elements smoke-check-tests--names))
         codes (gen/vector (gen/elements '(finished failed blocked queued)) 5)
         tolerated (gen/set (gen/elements smoke-check-tests--names))
         half (gen/set (gen/elements smoke-check-tests--names))
         init gen/boolean
         warnings (gen/elements '(nil "w1\n" "w1\nw2\n"))
         log-counts (gen/vector (gen/choose 0 2) 5)]
      (let* ((statuses (seq-map-indexed (lambda (n i) (cons n (aref codes i))) names))
             (half-built (mapcar (lambda (n) (cons n (format "/b/%s" n))) half))
             (logs (seq-map-indexed
                    (lambda (n i) (cons n (mapcar (lambda (k) (format "%s-log-%d" n k))
                                                  (number-sequence 1 (aref log-counts i)))))
                    names))
             (broken (seq-filter (lambda (s) (memq (cdr s) '(failed blocked))) statuses))
             (fatal (seq-remove (lambda (s) (memq (car s) tolerated)) broken))
             (waved (seq-filter (lambda (s) (memq (car s) tolerated)) broken))
             (result (smoke-report statuses init warnings tolerated half-built logs))
             (lines (split-string (cdr result) "\n")))
        (expect (and (car result) t)
                :to-equal (and (null fatal) (null half-built) (not init)))
        (expect (pop lines) :to-equal (if (car result) "SMOKE-OK" "SMOKE-FAILED"))
        (let ((counts (pop lines)))
          (expect counts :to-match
                  (format "\\`packages: %d queued, %d failed/blocked" (length statuses)
                          (length fatal)))
          (expect (and (string-match-p ", [0-9]+ tolerated (private)" counts) t)
                  :to-equal (and waved t))
          (expect (and (string-match-p ", [0-9]+ half-built\\'" counts) t)
                  :to-equal (and half-built t))
          (expect (length (split-string counts ", ")) :to-equal
                  (+ 2 (if waved 1 0) (if half-built 1 0))))
        (when init
          (expect (pop lines) :to-equal "init.el signaled an error during startup"))
        (dolist (f fatal)
          (expect (pop lines) :to-equal (format "  %s: %s" (car f) (cdr f)))
          (dolist (line (alist-get (car f) logs))
            (expect (pop lines) :to-equal (concat "      " line))))
        (dolist (w waved)
          (expect (pop lines) :to-equal (format "  %s: %s (tolerated)" (car w) (cdr w))))
        (dolist (b half-built)
          (expect (pop lines) :to-equal (format "  %s: half-built (no autoloads in /b/%s)"
                                                (car b) (car b))))
        (when warnings
          (expect (pop lines) :to-equal "*Warnings*:")
          (dolist (w (split-string warnings "\n" t))
            (expect (pop lines) :to-equal w)))
        (expect lines :to-equal '(""))))))

(describe "smoke-package-events with an event log"
  (let ((log '((:id x :payload (:info "x6"))
               (:id y :payload (:info "y5"))
               (:id x :payload (:info "x5 one\n\nx5 two\n"))
               (:id x :payload (:other t))
               (:id x :payload (:info "x4"))
               (:id x :payload (:info "x3"))
               (:id x :payload (:info "x2")))))
    (it "reads the newest four infos of the package, oldest first, one line each"
      (let ((elpaca--event-log log))
        (smoke-check-tests--with-fns
            ((elpaca-event<-id (lambda (ev) (plist-get ev :id)))
             (elpaca-event<-payload (lambda (ev) (plist-get ev :payload))))
          (expect (smoke-package-events 'x)
                  :to-equal '("x3" "x4" "x5 one" "x5 two" "x6")))))

    (it "is nil while the log exists but elpaca's event accessors do not"
      (let ((elpaca--event-log log))
        (expect (fboundp 'elpaca-event<-id) :to-be nil)
        (expect (smoke-package-events 'x) :to-be nil)))

    (it "reads only as many infos as asked for"
      (let ((elpaca--event-log log))
        (smoke-check-tests--with-fns
            ((elpaca-event<-id (lambda (ev) (plist-get ev :id)))
             (elpaca-event<-payload (lambda (ev) (plist-get ev :payload))))
          (expect (smoke-package-events 'x 1) :to-equal '("x6"))
          (expect (smoke-package-events 'y) :to-equal '("y5")))))))

(describe "smoke-write-result with a queue"
  (it "reports each package by name, with the failed one's log and the warnings"
    (let* ((marker (file-truename (make-temp-file "smoke-marker")))
           (smoke-result-file marker)
           (init-file-had-error nil)
           (created (not (get-buffer "*Warnings*")))
           (warnings (get-buffer-create "*Warnings*"))
           exit-code)
      (unwind-protect
          (progn
            (when created (with-current-buffer warnings (insert "boom happened\n")))
            (smoke-check-tests--with-fns
                ((elpaca--queued (lambda () '((evil . evil-e) (ghub . ghub-e))))
                 (elpaca<-status (lambda (e) (if (eq e 'ghub-e) 'failed 'finished)))
                 (smoke-package-events (lambda (id &optional _n) (list (format "%s died" id))))
                 (half-built-elpaca-packages (lambda () nil))
                 (kill-emacs (lambda (&optional code) (setq exit-code code))))
              (smoke-write-result))
            (let ((text (with-temp-buffer (insert-file-contents marker) (buffer-string))))
              (expect text :to-match "\\`SMOKE-FAILED\npackages: 2 queued, 1 failed/blocked\n")
              (expect text :to-match "^  ghub: failed\n      ghub died\n")
              (expect text :to-match
                      (concat "\\*Warnings\\*:\n"
                              (regexp-quote (with-current-buffer warnings (buffer-string))))))
            (expect exit-code :to-be 1))
        (when created (kill-buffer warnings))
        (delete-file marker))))

  (it "exits 0 when every package finished"
    (let* ((marker (file-truename (make-temp-file "smoke-marker")))
           (smoke-result-file marker)
           (init-file-had-error nil)
           exit-code)
      (unwind-protect
          (smoke-check-tests--with-fns
              ((elpaca--queued (lambda () '((evil . evil-e))))
               (elpaca<-status (lambda (_e) 'finished))
               (half-built-elpaca-packages (lambda () nil))
               (kill-emacs (lambda (&optional code) (setq exit-code code))))
            (smoke-write-result)
            (expect exit-code :to-be 0))
        (delete-file marker)))))

(s/def :smoke/id '(evil ghub magit))
(s/def :smoke/status '(queued blocked failed))
(s/def :smoke/step '(nil elpaca-clone elpaca-check-version))
(s/def :smoke/conditions '(nil ((finished . ghub))))
(s/def :smoke/events '(nil ("a") ("a" "b c")))
(s/def :smoke/package
       (s/keys :req-un [:smoke/id :smoke/status]
               :opt-un [:smoke/step :smoke/conditions :smoke/events]))
(s/def :smoke/snapshot (s/coll-of :smoke/package))
(s/fdef smoke-render-queue-state :args (s/cat :snapshot :smoke/snapshot) :ret stringp)

(describe "smoke-queue-snapshot with a queue"
  (it "lists each unfinished package with its step and conditions, and a failed one's log"
    (smoke-check-tests--with-fns
        ((elpaca--queued (lambda () '((evil . evil-e) (ghub . ghub-e) (magit . magit-e))))
         (elpaca<-status (lambda (e) (alist-get e '((evil-e . finished) (ghub-e . failed)
                                                    (magit-e . blocked)))))
         (elpaca<-current-step (lambda (e) (if (eq e 'ghub-e) 'elpaca-check-version 'elpaca-clone)))
         (elpaca<-conditions (lambda (e) (when (eq e 'magit-e) '((finished . ghub)))))
         (smoke-package-events (lambda (id &optional _n) (when (eq id 'ghub) '("a" "b c")))))
      (let ((snapshot (smoke-queue-snapshot)))
        (expect snapshot :to-equal
                '((:id ghub :status failed :step elpaca-check-version :conditions nil
                   :events ("a" "b c"))
                  (:id magit :status blocked :step elpaca-clone
                   :conditions ((finished . ghub)) :events nil)))
        (expect snapshot :to-conform-to :smoke/snapshot)))))

(describe "smoke-render-queue-state property"
  (it "returns a string for every snapshot"
    (stest/checking 'smoke-render-queue-state '(:spec-test-check/opts (:num-tests 100))))

  (it "prints a count line, then a line per package followed by its log lines"
    (tc/checking "queue state lines" (:num-tests 100)
        [snapshot (gen/not-empty (s/gen :smoke/snapshot))]
      (let* ((snapshot (append snapshot nil))
             (lines (split-string (smoke-render-queue-state snapshot) "\n")))
        (expect (pop lines) :to-equal (format "%d packages not finished" (length snapshot)))
        (dolist (p snapshot)
          (expect (pop lines) :to-equal
                  (concat (format "  %s: %s" (plist-get p :id) (plist-get p :status))
                          (if (plist-get p :step) (format " at %s" (plist-get p :step)) "")
                          (if (plist-get p :conditions)
                              (format " waiting on %S" (plist-get p :conditions))
                            "")))
          (dolist (event (plist-get p :events))
            (expect (pop lines) :to-equal (concat "      " event))))
        (expect lines :to-equal '("")))))

  (it "renders two packages and their log lines exactly"
    (expect (smoke-render-queue-state '((:id ghub :status failed :events ("a" "b"))
                                        (:id evil :status queued)))
            :to-equal "2 packages not finished\n  ghub: failed\n      a\n      b\n  evil: queued\n")))

;;; tests/scripts/smoke-check-tests.el ends here

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
