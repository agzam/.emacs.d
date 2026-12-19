;;; tests/e2e/dired-transit-keys.el --- C and R through the dired-transit queue -*- lexical-binding: t; -*-
;; Loaded by scripts/e2e-check.el in a booted Emacs; the name stays clear of
;; *-tests.el so buttercup skips it.  Evil's normal state binds C and R in
;; dired, and the queue buffer's keys live under normal state too: only the
;; booted config shows that the mode's remap and the config's keys win.

(require 'dired)

(defun dired-transit-keys--case (label ok got want)
  "Result plist for LABEL: OK, with GOT shown against WANT."
  (list :label (format "dired-transit: %s" label)
        :ok (and ok t) :got (format "%S" got) :want want))

(defun dired-transit-keys--wait (predicate)
  "Handle process events until PREDICATE holds or 10 s pass."
  (let ((deadline (+ (float-time) 10)))
    ;; sentinels only run while Emacs waits for process output
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (funcall predicate)))

(defun dired-transit-keys--read (file)
  "Contents of FILE, or nil when it is missing."
  (when (file-exists-p file)
    (with-temp-buffer (insert-file-contents file) (buffer-string))))

(defun dired-transit-keys-e2e ()
  "Drive C, R and the queue keys of a booted config."
  (require 'dired-transit)
  (let* ((root (file-name-as-directory
                (file-truename (expand-file-name "dired-transit/" e2e-work-dir))))
         (src (expand-file-name "src/" root))
         (dst (expand-file-name "dst/" root))
         (dired-transit--jobs nil)
         results)
    (when (file-directory-p root) (delete-directory root t))
    (make-directory src t)
    (make-directory dst t)
    (with-temp-file (expand-file-name "a.txt" src) (insert "hello"))
    (with-temp-file (expand-file-name "b.txt" src) (insert "moved"))
    (unwind-protect
        (let ((listing (dired-noselect src)))
          (switch-to-buffer listing)
          (delete-other-windows)
          (evil-normal-state)
          (dolist (key '(("C" . dired-transit-copy) ("R" . dired-transit-move)))
            (push (dired-transit-keys--case
                   (format "%s in a dired buffer runs %s" (car key) (cdr key))
                   (eq (key-binding (kbd (car key))) (cdr key))
                   (key-binding (kbd (car key))) (format "%s" (cdr key)))
                  results))
          (cl-letf (((symbol-function 'dired-mark-read-file-name) (lambda (&rest _) dst)))
            (dired-goto-file (expand-file-name "a.txt" src))
            (execute-kbd-macro (kbd "C"))
            (let ((done (dired-transit-keys--wait
                         (lambda () (and dired-transit--jobs
                                         (eq 'done (dired-transit-job-state
                                                    (car dired-transit--jobs))))))))
              (push (dired-transit-keys--case
                     "C copies the file at point through the queue"
                     (and done (equal (dired-transit-keys--read (expand-file-name "a.txt" dst))
                                      "hello"))
                     (dired-transit-keys--read (expand-file-name "a.txt" dst)) "\"hello\"")
                    results))
            (with-current-buffer listing
              (revert-buffer)
              (dired-goto-file (expand-file-name "b.txt" src))
              (execute-kbd-macro (kbd "R")))
            (push (dired-transit-keys--case
                   "R renames within one filesystem at once, outside the queue"
                   (and (= 1 (length dired-transit--jobs))
                        (equal (dired-transit-keys--read (expand-file-name "b.txt" dst)) "moved"))
                   (list (length dired-transit--jobs)
                         (dired-transit-keys--read (expand-file-name "b.txt" dst)))
                   "(1 \"moved\")")
                  results))
          (dired-transit-list)
          (evil-normal-state)
          (dolist (key '(("P" . dired-transit-pause) ("x" . dired-transit-cancel)
                         ("r" . dired-transit-retry) ("d" . dired-transit-remove)
                         ("c" . dired-transit-clear) ("o" . dired-transit-show-log)
                         ("M-k" . dired-transit-move-up) ("M-j" . dired-transit-move-down)
                         ("RET" . dired-transit-visit) ("j" . evil-next-line)
                         ("k" . evil-previous-line) ("q" . quit-window)))
            (push (dired-transit-keys--case
                   (format "%s in the queue buffer runs %s" (car key) (cdr key))
                   (eq (key-binding (kbd (car key))) (cdr key))
                   (key-binding (kbd (car key))) (format "%s" (cdr key)))
                  results))
          (nreverse results))
      (dolist (job dired-transit--jobs)
        (when-let* ((process (dired-transit-job-process job)))
          (delete-process process))
        (when (buffer-live-p (dired-transit-job-log job))
          (kill-buffer (dired-transit-job-log job))))
      (dolist (buffer (buffer-list))
        (with-current-buffer buffer
          (when (or (derived-mode-p 'dired-transit-list-mode)
                    (and (derived-mode-p 'dired-mode)
                         (string-prefix-p root (expand-file-name default-directory))))
            (kill-buffer buffer))))
      (delete-directory root t))))

(add-to-list 'e2e-scenarios #'dired-transit-keys-e2e)
