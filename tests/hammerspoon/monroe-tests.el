;;; tests/hammerspoon/monroe-tests.el --- hammerspoon/autoload/monroe.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)
(require 'spec-test)

(load-module-file "modules/hammerspoon/autoload/monroe.el")

(defvar monroe-default-host "localhost:7888")

(describe "hammerspoon-monroe--cleanup"
  ;; buffer-list is stubbed: a mutant matching every name kills only these
  (it "kills only monroe buffers"
    (let ((monroe-buf (generate-new-buffer "*monroe: localhost:7888*"))
          (other (generate-new-buffer "not-a-repl")))
      (unwind-protect
          (cl-letf (((symbol-function 'buffer-list) (lambda (&rest _) (list monroe-buf other)))
                    ((symbol-function 'process-list) #'ignore))
            (hammerspoon-monroe--cleanup)
            (expect (buffer-live-p monroe-buf) :to-be nil)
            (expect (buffer-live-p other) :to-be-truthy))
        (dolist (b (list monroe-buf other))
          (when (buffer-live-p b) (kill-buffer b))))))

  (it "deletes only processes whose name starts with monroe"
    (let ((names '((p1 . "monroe/localhost:7888") (p2 . "shell") (p3 . "xmonroe")))
          deleted)
      (cl-letf (((symbol-function 'buffer-list) #'ignore)
                ((symbol-function 'process-list) (lambda () (mapcar #'car names)))
                ((symbol-function 'process-name) (lambda (p) (alist-get p names)))
                ((symbol-function 'delete-process) (lambda (p) (push p deleted))))
        (hammerspoon-monroe--cleanup))
      (expect deleted :to-equal '(p1)))))

(describe "hammerspoon-monroe-sentinel-a"
  (it "schedules a reconnect when a monroe process dies"
    (let (timer-args orig-ran msg)
      (setq hammerspoon-monroe--reconnect-timer nil)
      (cl-letf (((symbol-function 'message) (lambda (&rest args) (setq msg (apply #'format args))))
                ((symbol-function 'process-name) (lambda (_) "monroe/nrepl"))
                ((symbol-function 'process-live-p) #'ignore)
                ((symbol-function 'run-with-timer)
                 (lambda (&rest args) (setq timer-args args) 'fake-timer)))
        (hammerspoon-monroe-sentinel-a
         (lambda (&rest _) (setq orig-ran t)) 'proc "finished")
        (expect orig-ran :to-be t)
        (expect msg :to-equal "Hammerspoon nREPL: connection lost, reconnecting...")
        (expect (seq-take timer-args 2) :to-equal '(1.5 nil))
        (expect (caddr timer-args) :to-be #'hammerspoon-monroe--try-reconnect)
        (expect hammerspoon-monroe--reconnect-timer :to-equal 'fake-timer))))

  (it "leaves live or foreign processes alone"
    (let (timer-set)
      (setq hammerspoon-monroe--reconnect-timer nil)
      (cl-letf (((symbol-function 'process-name) (lambda (_) "some-other"))
                ((symbol-function 'process-live-p) #'ignore)
                ((symbol-function 'run-with-timer)
                 (lambda (&rest _) (setq timer-set t))))
        (hammerspoon-monroe-sentinel-a #'ignore 'proc "finished")
        (expect timer-set :to-be nil)))))

(describe "hammerspoon-monroe-connect"
  (it "cleans up stale state, then connects to the configured endpoint"
    (let (connected cleaned)
      (cl-letf (((symbol-function 'hammerspoon-monroe--cleanup)
                 (lambda () (setq cleaned t)))
                ((symbol-function 'monroe)
                 (lambda (host) (setq connected host))))
        (hammerspoon-monroe-connect)
        (expect cleaned :to-be t)
        (expect connected :to-equal "localhost:7888"))))

  ;; monroe carries host and port in one option, and names its buffers
  ;; after the string it was handed - so every endpoint here reads that
  ;; option instead of assembling its own
  (it "takes the endpoint from monroe-default-host"
    (let ((monroe-default-host "elsewhere:1234")
          connected)
      (cl-letf (((symbol-function 'hammerspoon-monroe--cleanup) #'ignore)
                ((symbol-function 'monroe)
                 (lambda (host) (setq connected host))))
        (hammerspoon-monroe-connect)
        (expect connected :to-equal "elsewhere:1234")))))

(describe "hammerspoon-monroe--repl-buffer"
  (it "finds the repl monroe named after the configured endpoint"
    (let* ((monroe-default-host "elsewhere:1234")
           (repl (generate-new-buffer "*monroe: elsewhere:1234*")))
      (unwind-protect
          (cl-letf (((symbol-function 'get-buffer-process) (lambda (_) 'proc))
                    ((symbol-function 'process-live-p) (lambda (_) t)))
            (expect (hammerspoon-monroe--repl-buffer) :to-be repl))
        (kill-buffer repl))))

  (it "asks the connection buffer for the process and needs it live"
    (let* ((monroe-default-host "elsewhere:1234")
           (repl (generate-new-buffer "*monroe: elsewhere:1234*"))
           asked)
      (unwind-protect
          (cl-letf (((symbol-function 'get-buffer-process)
                     (lambda (b) (setq asked b) 'proc))
                    ((symbol-function 'process-live-p) #'ignore))
            (expect (hammerspoon-monroe--repl-buffer) :to-be nil)
            (expect asked :to-equal "*monroe-connection: elsewhere:1234*"))
        (kill-buffer repl))))

  (it "reports nothing when the endpoint has no repl buffer"
    (let ((monroe-default-host "nowhere:1"))
      (expect (hammerspoon-monroe--repl-buffer) :to-be nil))))

(describe "hammerspoon-monroe-eval-sync"
  (it "user-errors when no connection is live"
    (cl-letf (((symbol-function 'hammerspoon-monroe--repl-buffer) #'ignore))
      (expect (hammerspoon-monroe-eval-sync "(+ 1 2)") :to-throw 'user-error)))

  (it "accumulates value, out and err across response chunks until done"
    (cl-letf (((symbol-function 'hammerspoon-monroe--repl-buffer)
               (lambda () (current-buffer)))
              ((symbol-function 'monroe-send-eval-string)
               (lambda (_form callback)
                 (funcall callback '(("out" . "hel")))
                 (funcall callback '(("out" . "lo") ("err" . "warn")))
                 (funcall callback '(("value" . "3") ("status" . ("done")))))))
      (expect (hammerspoon-monroe-eval-sync "(+ 1 2)")
              :to-equal '(:value "3" :out "hello" :err "warn"))))

  (it "errors when done never arrives within the timeout"
    (cl-letf (((symbol-function 'hammerspoon-monroe--repl-buffer)
               (lambda () (current-buffer)))
              ((symbol-function 'monroe-send-eval-string)
               (lambda (_form _callback))))
      (expect (hammerspoon-monroe-eval-sync "(+ 1 2)" 0.1) :to-throw 'error))))

(describe "hammerspoon-monroe-eval-async"
  (it "sends the form with a discard callback on a live connection"
    (let (sent)
      (cl-letf (((symbol-function 'hammerspoon-monroe--repl-buffer)
                 (lambda () (current-buffer)))
                ((symbol-function 'monroe-send-eval-string)
                 (lambda (form callback) (setq sent (list form callback)))))
        (hammerspoon-monroe-eval-async "(print :hi)")
        (expect (car sent) :to-equal "(print :hi)")
        (expect (cadr sent) :to-be #'ignore))))

  (it "silently does nothing when disconnected"
    (let (sent)
      (cl-letf (((symbol-function 'hammerspoon-monroe--repl-buffer) #'ignore)
                ((symbol-function 'monroe-send-eval-string)
                 (lambda (&rest args) (setq sent args))))
        (hammerspoon-monroe-eval-async "(print :hi)")
        (expect sent :to-be nil)))))

(s/def :hammerspoon-eval/value (s/nilable stringp))
(s/def :hammerspoon-eval/out (s/nilable stringp))
(s/def :hammerspoon-eval/err (s/nilable stringp))
(s/def :hammerspoon/eval-result
  (s/keys :req-un [:hammerspoon-eval/value :hammerspoon-eval/out :hammerspoon-eval/err]))

(defun monroe-tests-eval (chunks &optional timeout)
  "Run `hammerspoon-monroe-eval-sync', delivering one of CHUNKS per wait.
A fake clock moves 0.25 s per wait.  Return (RESULT-OR-ERROR WAITS)."
  (let ((clock 0.0) (pending chunks) waits callback)
    (cl-letf (((symbol-function 'hammerspoon-monroe--repl-buffer) (lambda () (current-buffer)))
              ((symbol-function 'monroe-send-eval-string) (lambda (_form cb) (setq callback cb)))
              ((symbol-function 'float-time) (lambda (&rest _) clock))
              ((symbol-function 'accept-process-output)
               (lambda (&rest args)
                 (setq waits (cons args waits) clock (+ clock 0.25))
                 (when pending
                   (funcall callback (car pending))
                   (setq pending (cdr pending))))))
      (list (condition-case err
                (hammerspoon-monroe-eval-sync "(form)" timeout)
              (error err))
            (reverse waits)))))

(defconst monroe-tests-chunk-gen
  (gen/let [value (gen/one-of [(gen/return nil) gen/string-alphanumeric])
            out (gen/one-of [(gen/return nil) gen/string-alphanumeric])
            err (gen/one-of [(gen/return nil) gen/string-alphanumeric])]
    (list value out err))
  "Value, out and err of one nREPL response, each maybe absent.")

(defun monroe-tests-response (chunk &optional done)
  "nREPL response alist of CHUNK, a (VALUE OUT ERR) list, DONE when last."
  (append (seq-keep (lambda (pair) (when (cdr pair) pair))
                    (cl-mapcar #'cons '("value" "out" "err") chunk))
          (when done '(("status" "done")))))

(describe "hammerspoon-monroe-eval-sync waiting"
  (it "keeps waiting for done across responses"
    (pcase-let ((`(,result ,waits)
                 (monroe-tests-eval '((("out" . "hel"))
                                      (("out" . "lo") ("err" . "w"))
                                      (("value" . "3") ("status" "done"))))))
      (expect result :to-equal '(:value "3" :out "hello" :err "w"))
      (expect result :to-conform-to :hammerspoon/eval-result)
      (expect waits :to-equal '((nil 0.05) (nil 0.05) (nil 0.05)))))

  (it "gives up once the timeout has passed"
    (pcase-let ((`(,result ,waits) (monroe-tests-eval nil 1)))
      (expect result :to-equal '(error "Hammerspoon eval timed out: (form)"))
      (expect (length waits) :to-equal 4)))

  (it "waits ten seconds by default"
    (expect (length (cadr (monroe-tests-eval nil))) :to-equal 40))

  (it "joins the parts of any sequence of responses"
    (tc/checking "chunks" (:num-tests 50 :max-size 10)
        [chunks (gen/list monroe-tests-chunk-gen)
         last-chunk monroe-tests-chunk-gen]
      (let* ((all (append chunks (list last-chunk)))
             (joined (lambda (n)
                       (when-let* ((parts (delq nil (mapcar (lambda (c) (nth n c)) all))))
                         (apply #'concat parts))))
             (result (car (monroe-tests-eval
                           (append (mapcar #'monroe-tests-response chunks)
                                   (list (monroe-tests-response last-chunk t)))))))
        (expect result :to-conform-to :hammerspoon/eval-result)
        (expect result :to-equal (list :value (funcall joined 0)
                                       :out (funcall joined 1)
                                       :err (funcall joined 2)))))))

(defun monroe-tests-reconnect (connect &optional shown)
  "Run `hammerspoon-monroe--try-reconnect' with monroe-connect as CONNECT.
SHOWN, a buffer, is displayed in the selected window first.
Return (CALLS TIMER-ARGS WINDOW-BUFFER MESSAGE)."
  (let (calls timer-args msg)
    (save-window-excursion
      (when shown (set-window-buffer (selected-window) shown))
      (cl-letf (((symbol-function 'hammerspoon-monroe--cleanup)
                 (lambda () (push 'cleanup calls)))
                ((symbol-function 'monroe-connect)
                 (lambda (host)
                   (push (list 'connect host (buffer-name)) calls)
                   (funcall connect)))
                ((symbol-function 'monroe-mode)
                 (lambda () (push (list 'mode (buffer-name) (eobp)) calls)))
                ((symbol-function 'run-with-timer)
                 (lambda (&rest args) (setq timer-args args) 'retry-timer))
                ((symbol-function 'message)
                 (lambda (&rest args) (setq msg (apply #'format args)))))
        (hammerspoon-monroe--try-reconnect))
      (list (reverse calls) timer-args (window-buffer (selected-window)) msg))))

(describe "hammerspoon-monroe--try-reconnect"
  :var (repl-name)
  (before-each (setq repl-name "*monroe: localhost:7888*"))
  (after-each (when (get-buffer repl-name) (kill-buffer repl-name)))

  (it "reconnects in the repl buffer and shows it where the old one was"
    (let ((old (generate-new-buffer "*monroe: stale*"))
          (hammerspoon-monroe--reconnect-timer (run-with-timer 1000 nil #'ignore)))
      (unwind-protect
          (let ((timer hammerspoon-monroe--reconnect-timer))
            (with-current-buffer (get-buffer-create repl-name)
              (insert "old output")
              (goto-char (point-min)))
            (pcase-let ((`(,calls ,timer-args ,shown ,msg)
                         (monroe-tests-reconnect #'ignore old)))
              (expect calls :to-equal
                      `(cleanup (connect "localhost:7888" ,repl-name) (mode ,repl-name t)))
              (expect timer-args :to-be nil)
              (expect shown :to-be (get-buffer repl-name))
              (expect msg :to-equal "Hammerspoon nREPL: reconnected")
              (expect (memq timer timer-list) :to-be nil)
              (expect hammerspoon-monroe--reconnect-timer :to-be nil)))
        (kill-buffer old))))

  (it "leaves the windows alone when no monroe buffer is shown"
    (let ((other (generate-new-buffer "plain"))
          (hammerspoon-monroe--reconnect-timer nil))
      (unwind-protect
          (expect (nth 2 (monroe-tests-reconnect #'ignore other)) :to-be other)
        (kill-buffer other))))

  (it "skips a monroe window that cleanup deleted"
    (let ((old (generate-new-buffer "*monroe: stale*"))
          (hammerspoon-monroe--reconnect-timer nil)
          timer-args msg)
      (unwind-protect
          (save-window-excursion
            (let ((win (split-window)))
              (set-window-buffer win old)
              (cl-letf (((symbol-function 'hammerspoon-monroe--cleanup)
                         (lambda () (delete-window win)))
                        ((symbol-function 'monroe-connect) #'ignore)
                        ((symbol-function 'monroe-mode) #'ignore)
                        ((symbol-function 'run-with-timer)
                         (lambda (&rest args) (setq timer-args args)))
                        ((symbol-function 'message)
                         (lambda (&rest args) (setq msg (apply #'format args)))))
                (hammerspoon-monroe--try-reconnect))))
        (kill-buffer old))
      (expect timer-args :to-be nil)
      (expect msg :to-equal "Hammerspoon nREPL: reconnected")))

  (it "retries in a second when the connection fails"
    (let ((hammerspoon-monroe--reconnect-timer nil))
      (pcase-let ((`(,_ ,timer-args ,_ ,msg)
                   (monroe-tests-reconnect (lambda () (error "Refused")))))
        (expect timer-args :to-equal (list 1 nil #'hammerspoon-monroe--try-reconnect))
        (expect hammerspoon-monroe--reconnect-timer :to-be 'retry-timer)
        (expect msg :to-be nil)))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
