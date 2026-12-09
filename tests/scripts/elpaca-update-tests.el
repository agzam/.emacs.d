;;; tests/scripts/elpaca-update-tests.el --- headless update driver specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)

;; The driver runs the update at load time.  Here elpaca is a fake feature,
;; no timer starts, persistence is off, and the first `elpaca-wait' signals:
;; the driver's own handler takes that, and its `kill-emacs' is inert.
(with-fake-feature 'elpaca
  (cl-letf (((symbol-function 'elpaca-wait) (lambda () (error "No update in tests")))
            ((symbol-function 'run-at-time) #'ignore)
            ((symbol-function 'kill-emacs) #'ignore)
            ((symbol-function 'princ) #'ignore))
    (let ((process-environment (cons "ELPACA_UPDATE_LOG_FILE=" process-environment)))
      (load-module-file "scripts/elpaca-update.el"))))

(unless (fboundp 'elpaca<-id) (defun elpaca<-id (_e) nil))
(unless (fboundp 'elpaca<-status) (defun elpaca<-status (_e) nil))

(defmacro elpaca-update-tests--with-queue (queue &rest body)
  "Run BODY with `elpaca--queued' answering QUEUE, leaving it unbound after."
  (declare (indent 1))
  `(let ((bound (fboundp 'elpaca--queued)))
     (unwind-protect
         (cl-letf (((symbol-function 'elpaca--queued) (lambda () ,queue)))
           ,@body)
       (unless bound (fmakunbound 'elpaca--queued)))))

(defmacro elpaca-update-tests--capturing (&rest body)
  "Run BODY with stdout, stderr and the persistent log in a temp file.
Return (STDOUT STDERR LOG)."
  (declare (indent 0))
  `(let* ((log (file-truename (make-temp-file "eu-log")))
          (elpaca-update--persist log)
          (elpaca-update-report-color nil)
          (stderr ""))
     (unwind-protect
         (with-temp-buffer
           (let ((standard-output (current-buffer)))
             (cl-letf (((symbol-function 'external-debugging-output)
                        (lambda (ch) (setq stderr (concat stderr (string ch))))))
               ,@body))
           (list (buffer-string) stderr
                 (with-temp-buffer (insert-file-contents log) (buffer-string))))
       (delete-file log))))

(describe "elpaca-update--out"
  (it "prints to stdout and logs the text without its trailing newlines"
    (expect (elpaca-update-tests--capturing (elpaca-update--out "a\nb\n\n"))
            :to-equal '("a\nb\n\n" "" "a\nb\n"))))

(describe "elpaca-update--emit"
  (it "streams a line to stderr, logs it and restarts the silence clock"
    (let ((elpaca-update--last-emit 0.0))
      (expect (elpaca-update-tests--capturing (elpaca-update--emit "x %s %d" "y" 3))
              :to-equal '("" "x y 3\n" "x y 3\n"))
      (expect (< (- (float-time) 60) elpaca-update--last-emit) :to-be t))))

(describe "elpaca-update--changelog"
  (it "prints one header, then a block per changed package, and counts them"
    (let ((elpaca-update--snapshot (make-hash-table :test 'equal))
          calls)
      (elpaca-update-tests--with-queue '((a . ea) (b . eb) (c . ec))
        (cl-letf (((symbol-function 'elpaca<-id) (lambda (e) (intern (substring (symbol-name e) 1))))
                  ((symbol-function 'elpaca-update-report-block-once)
                   (lambda (e snapshot seen &rest _)
                     (push (list e (eq snapshot elpaca-update--snapshot) (hash-table-p seen)) calls)
                     (unless (eq e 'eb) (format "    %s block" e)))))
          (let (n)
            (expect (car (elpaca-update-tests--capturing (setq n (elpaca-update--changelog))))
                    :to-equal "\nupdated packages:\n  a\n    ea block\n  c\n    ec block\n")
            (expect n :to-equal 2))))
      (expect (nreverse calls) :to-equal '((ea t t) (eb t t) (ec t t)))))
  (it "paints the package name bold when color is on"
    (let ((elpaca-update--snapshot nil))
      (elpaca-update-tests--with-queue '((a . ea))
        (cl-letf (((symbol-function 'elpaca<-id) (lambda (_e) 'a))
                  ((symbol-function 'elpaca-update-report-block-once) (lambda (&rest _) "    b")))
          (expect (car (elpaca-update-tests--capturing
                         (let ((elpaca-update-report-color t)) (elpaca-update--changelog))))
                  :to-equal (concat "\nupdated packages:\n  " (string 27) "[1ma" (string 27) "[0m\n    b\n"))))))
  (it "prints nothing when no package changed"
    (let ((elpaca-update--snapshot nil) n)
      (elpaca-update-tests--with-queue '((a . ea))
        (expect (car (elpaca-update-tests--capturing (setq n (elpaca-update--changelog))))
                :to-equal ""))
      (expect n :to-equal 0))))

(describe "elpaca-update--report"
  (it "passes a clean run with a one-line summary"
    (elpaca-update-tests--with-queue '((a . ea) (b . eb))
      (cl-letf (((symbol-function 'elpaca<-status) (lambda (_e) 'finished)))
        (let (ok)
          (expect (car (elpaca-update-tests--capturing (setq ok (elpaca-update--report 1 nil nil))))
                  :to-equal "\nupdate: 2 processed, 1 updated, 0 failed/blocked\n")
          (expect ok :to-be t)))))
  (it "lists failures with their reasons, heals and what stays broken, and fails"
    (elpaca-update-tests--with-queue '((a . ea) (b . eb) (c . ec))
      (cl-letf (((symbol-function 'elpaca<-status)
                 (lambda (e) (alist-get e '((ea . failed) (eb . blocked) (ec . finished)))))
                ((symbol-function 'elpaca-update-report-package-events)
                 (lambda (id) (and (eq id 'a) '((output . "fatal: boom"))))))
        (let (ok)
          (expect (car (elpaca-update-tests--capturing
                         (setq ok (elpaca-update--report 0 '((x . stale) (y . half-built))
                                                         '((y . half-built))))))
                  :to-equal (concat "\nupdate: 3 processed, 0 updated, 2 failed/blocked, 2 healed\n"
                                    "  a: failed - fatal: boom\n"
                                    "  b: blocked\n"
                                    "  healed x (stale)\n"
                                    "  healed y (half-built)\n"
                                    "  STILL BROKEN y (half-built) - run bb repair\n"))
          (expect ok :to-be nil)))))
  (it "fails on a build still broken even when every package finished"
    (elpaca-update-tests--with-queue '((a . ea))
      (cl-letf (((symbol-function 'elpaca<-status) (lambda (_e) 'finished)))
        (let (ok)
          (elpaca-update-tests--capturing (setq ok (elpaca-update--report 0 nil '((a . stale)))))
          (expect ok :to-be nil))))))

(describe "elpaca-update--on-finished"
  (it "adds the package's name to the pulled batch"
    (let ((elpaca-update--batcher (elpaca-update-report-batcher)))
      (cl-letf (((symbol-function 'elpaca<-id) (lambda (e) (and (eq e 'ea) 'a))))
        (elpaca-update--on-finished 'ea))
      (expect (car elpaca-update--batcher) :to-equal '("a")))))

(describe "elpaca-update--on-failed"
  (it "flushes the pulled batch, then reports the failure"
    (let ((elpaca-update--batcher (elpaca-update-report-batcher))
          (elpaca-update--last-emit 0.0))
      (push "a" (car elpaca-update--batcher))
      (cl-letf (((symbol-function 'elpaca-update-report-failed-line)
                 (lambda (e) (format "failed: %s" e))))
        (expect (cadr (elpaca-update-tests--capturing (elpaca-update--on-failed 'eb)))
                :to-equal "pulled: a\nfailed: eb\n"))
      (expect (car elpaca-update--batcher) :to-be nil))))

(describe "elpaca-update--heartbeat"
  (it "reports pending work after a silence"
    (let ((elpaca-update--batcher (elpaca-update-report-batcher))
          (elpaca-update--last-emit (- (float-time) 100))
          (elpaca-update--hb-interval 10))
      (cl-letf (((symbol-function 'elpaca-update-report-pending) (lambda () '((a . building)))))
        (expect (cadr (elpaca-update-tests--capturing (elpaca-update--heartbeat)))
                :to-match "\\`still working (10[0-9]s, 1 pending): a=building\n\\'"))))
  (it "flushes a stale batch instead, which restarts the clock"
    (let ((elpaca-update--batcher (elpaca-update-report-batcher))
          (elpaca-update--last-emit (- (float-time) 100))
          (elpaca-update--hb-interval 10))
      (push "a" (car elpaca-update--batcher))
      (cl-letf (((symbol-function 'elpaca-update-report-pending) (lambda () '((b . building)))))
        (expect (cadr (elpaca-update-tests--capturing (elpaca-update--heartbeat)))
                :to-equal "pulled: a\n"))))
  (it "stays quiet with nothing pending"
    (let ((elpaca-update--batcher (elpaca-update-report-batcher))
          (elpaca-update--last-emit (- (float-time) 100))
          (elpaca-update--hb-interval 10))
      (cl-letf (((symbol-function 'elpaca-update-report-pending) #'ignore))
        (expect (elpaca-update-tests--capturing (elpaca-update--heartbeat))
                :to-equal '("" "" ""))))))
