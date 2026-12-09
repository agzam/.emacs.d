;;; tests/email/sync-tests.el --- mail sync specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)
(require 'spec-test)
;; the end of a sync asks Gnus whether it runs
(require 'gnus)

;; config.el and server.el define these; the specs bind them
(defvar gmail-maildir)
(defvar mail-from-address)
(defvar mail-inbox-address)
(defvar gnus-search-notmuch-config-file)
(defvar server-process)

(load-module-file "modules/email/autoload/sync.el")
;; a sync no spec set up must not reach Gmail
(setq mbsync-program "/nonexistent/mbsync"
      notmuch-program "/nonexistent/notmuch")

(defun sync-tests--program (dir name answers)
  "Write the stand-in program NAME into DIR/bin/, which logs each call to DIR/calls.
ANSWERS maps the arguments after the config, joined by spaces, to (EXIT
OUTPUT), EXIT `hang' for a run that sleeps and `read' for one that reads
a line; any other call exits 0.  While DIR/hold exists the program waits."
  (let ((file (expand-file-name (concat "bin/" name) dir)))
    (make-directory (file-name-directory file) t)
    (with-temp-file file
      (insert "#!/bin/sh\n"
              (format "printf '%%s\\n' \"%s $*\" >> %s\n"
                      name (shell-quote-argument (expand-file-name "calls" dir)))
              (format "while [ -f %s ]; do sleep 0.02; done\n"
                      (shell-quote-argument (expand-file-name "hold" dir)))
              "[ \"$1\" = -c ] && shift 2\n"
              "case \"$1\" in --config=*) shift;; esac\n"
              "case \"$*\" in\n"
              (sync-tests--answers answers)
              "esac\n"))
    (set-file-modes file #o755)
    file))

(defun sync-tests--answers (answers)
  "The branches of a stand-in's `case' that give ANSWERS."
  (mapconcat (pcase-lambda (`(,args ,exit ,output))
               (format "  %s) %s;;\n" (shell-quote-argument args)
                       (pcase exit
                         ('hang "exec sleep 10")
                         ;; 3 once the input ended, as a prompt would see it
                         ('read "read answer; exit 3")
                         (_ (format "printf '%%s' %s; exit %d"
                                    (shell-quote-argument output) exit)))))
             answers ""))

(defun sync-tests--curl (dir answers)
  "Write a stand-in curl into DIR/bin/ that logs `curl URL REQUEST' to DIR/calls.
Its arguments go to DIR/curl-args and its input to DIR/curl-input, a
line a run.  ANSWERS maps a request as `sync-tests--program' maps
arguments.  While DIR/hold exists the program waits."
  (let ((file (expand-file-name "bin/curl" dir)))
    (make-directory (file-name-directory file) t)
    (with-temp-file file
      (insert "#!/bin/sh\n"
              (format "printf '%%s\\n' \"$*\" >> %s\n"
                      (shell-quote-argument (expand-file-name "curl-args" dir)))
              (format "cat >> %s\n" (shell-quote-argument (expand-file-name "curl-input" dir)))
              "while [ $# -gt 0 ]; do\n"
              "  case \"$1\" in --url) url=$2; shift;; --request) request=$2; shift;; esac\n"
              "  shift\n"
              "done\n"
              (format "printf '%%s\\n' \"curl $url $request\" >> %s\n"
                      (shell-quote-argument (expand-file-name "calls" dir)))
              (format "while [ -f %s ]; do sleep 0.02; done\n"
                      (shell-quote-argument (expand-file-name "hold" dir)))
              "case \"$request\" in\n"
              (sync-tests--answers answers)
              "esac\n"))
    (set-file-modes file #o755)
    file))

(defun sync-tests--call-guarded (dir fn)
  "Call FN with file deletes, renames and rm refused for any path outside DIR."
  (let* ((real-delete-directory (symbol-function 'delete-directory))
         (real-delete-file (symbol-function 'delete-file))
         (real-rename-file (symbol-function 'rename-file))
         (real-make-process (symbol-function 'make-process))
         (check (lambda (file)
                  ;; stubbing a primitive compiles a trampoline in a temp file
                  (unless (or (string-prefix-p "emacs-int-comp-" (file-name-nondirectory file))
                              (string-prefix-p dir (expand-file-name file)))
                    (error "Refusing to touch %s outside %s" file dir)))))
    (cl-letf (((symbol-function 'delete-directory)
               (lambda (path &rest args) (funcall check path) (apply real-delete-directory path args)))
              ((symbol-function 'delete-file)
               (lambda (path &rest args) (funcall check path) (apply real-delete-file path args)))
              ((symbol-function 'rename-file)
               (lambda (file new &rest args)
                 (funcall check file)
                 (funcall check new)
                 (apply real-rename-file file new args)))
              ((symbol-function 'make-process)
               (lambda (&rest args)
                 (let ((command (plist-get args :command)))
                   (when (equal (car command) "rm")
                     (mapc check (cdr (member "--" command)))))
                 (apply real-make-process args))))
      (funcall fn))))

(defun sync-tests--wait ()
  "Wait up to 8 s for the running sync to end; a loaded machine is slow."
  (with-timeout (8)
    (while (mail-sync-running-p)
      (accept-process-output nil 0.02))))

(defmacro sync-tests--with (answers &rest body)
  "Run BODY over an empty store, stand-in mbsync, notmuch and curl answering ANSWERS.
`dir' names the temp dir: the store is DIR/mail/gmail/, the sync keeps
its state in DIR/state/, and DIR/calls lists the programs' calls.  The
isyncrc's account prints the login ann and the password app-password."
  (declare (indent 1))
  `(let* ((dir (file-name-as-directory (make-temp-file "sync-tests" t)))
          (gmail-maildir (expand-file-name "mail/gmail/" dir))
          (mail-sync-directory (expand-file-name "state/" dir))
          (mail-sync-config (expand-file-name "isyncrc" dir))
          (gnus-search-notmuch-config-file (expand-file-name "notmuch/config" dir))
          (mail-from-address "ann@example.com")
          (mail-inbox-address "inbox@example.com")
          (mbsync-program (sync-tests--program dir "mbsync" ,answers))
          (notmuch-program (sync-tests--program dir "notmuch" ,answers))
          (mail-imap-program (sync-tests--curl dir ,answers))
          (mail-sync-log-buffer-name (generate-new-buffer-name "*sync-tests log*"))
          (mail-sync-log-bury-delay 0.3)
          (mail-sync-log-window nil)
          (mail-sync-log-timer nil)
          (mail-sync-process nil)
          (mail-sync-report nil)
          (mail-sync-hook nil)
          (running-label-change nil)
          (waiting-label-changes nil))
     (make-directory gmail-maildir t)
     (make-directory mail-sync-directory t)
     ;; quoted as mbsync reads them
     (write-region (concat "IMAPAccount gmail\nHost imap.example.com\n"
                           "UserCmd \"echo \\\"ann\\\"\"\n"
                           "PassCmd \"printf '%s' \\\"app-password\\\"\"\n")
                   nil mail-sync-config nil 'silent)
     ;; , u shows the log in a window of its own
     (save-window-excursion
       (unwind-protect (sync-tests--call-guarded dir (lambda () ,@body))
         (ignore-errors (delete-file (expand-file-name "hold" dir)))
         (sync-tests--wait)
         (when (process-live-p mail-sync-process)
           (delete-process mail-sync-process))
         (when (timerp mail-sync-log-timer)
           (cancel-timer mail-sync-log-timer))
         (when-let* ((buffer (get-buffer mail-sync-log-buffer-name)))
           (kill-buffer buffer))
         (delete-directory dir t)))))

(defun sync-tests--calls (dir)
  "Each call the stand-ins under DIR logged, in order."
  (let ((file (expand-file-name "calls" dir)))
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (split-string (buffer-string) "\n" t)))))

(defun sync-tests--mbsync (args)
  "The call of the stand-in mbsync with ARGS, as it logs it."
  (format "mbsync -c %s %s" mail-sync-config args))

(defun sync-tests--notmuch ()
  "The call of the stand-in notmuch that indexes the store, as it logs it."
  (format "notmuch --config=%s new --quiet" gnus-search-notmuch-config-file))

(defun sync-tests--marker (name age)
  "Make the marker NAME of the sync's directory AGE seconds old."
  (let ((file (expand-file-name name mail-sync-directory)))
    (write-region "" nil file nil 'silent)
    (set-file-times file (time-subtract nil age))))

(defun sync-tests--fresh-markers ()
  "Make both markers a minute old, so a sync takes the inbox tier."
  (sync-tests--marker "last-full" 60)
  (sync-tests--marker "last-fast" 60))

(defun sync-tests--age (name)
  "Seconds since the marker NAME moved, or nil without it."
  (when-let* ((time (file-attribute-modification-time
                     (file-attributes (expand-file-name name mail-sync-directory)))))
    (float-time (time-since time))))

(defun sync-tests--log ()
  "What the sync's log holds."
  (let ((file (expand-file-name "mail-sync.log" mail-sync-directory)))
    (if (file-exists-p file)
        (with-temp-buffer
          (insert-file-contents file)
          (buffer-string))
      "")))

(defun sync-tests--folder (name &optional synced)
  "Make the label folder NAME in the store; SYNCED gives it mbsync's state file."
  (let ((folder (expand-file-name name gmail-maildir)))
    (dolist (sub '("cur" "new" "tmp"))
      (make-directory (expand-file-name sub folder) t))
    (when synced
      (write-region "" nil (expand-file-name ".mbsyncstate" folder) nil 'silent))))

(defun sync-tests--store ()
  "The folders of the store, sorted."
  (sort (directory-files gmail-maildir nil "\\`[^.]") #'string<))

(defun sync-tests--removed ()
  "What the sync's removed directory holds, sorted."
  (let ((removed (expand-file-name "removed/" mail-sync-directory)))
    (and (file-directory-p removed)
         (sort (directory-files removed nil "\\`[^.]") #'string<))))

(defun sync-tests--curl-call (request)
  "The call of the stand-in curl with REQUEST, as it logs it."
  (format "curl imaps://imap.example.com/ %s" request))

(defun sync-tests--file (dir name)
  "What the file NAME of DIR holds, or nil without it."
  (let ((file (expand-file-name name dir)))
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (buffer-string)))))

(defun sync-tests--change (change)
  "Run the label CHANGE to its end; return what it called back, or `none'."
  (let ((got 'none))
    (start-gmail-label-change change (lambda (problem) (setq got problem)))
    (sync-tests--wait)
    got))

(defun sync-tests--sync (&optional full)
  "Run one sync, FULL or by the markers, to its end."
  (prog1 (start-mail-sync full)
    (sync-tests--wait)))

(defun sync-tests--after (seconds)
  "Run timers and process output for SECONDS."
  (let ((end (+ (float-time) seconds)))
    (while (< (float-time) end)
      (accept-process-output nil 0.02))))

(defun sync-tests--log-window ()
  "The window that shows the log, or nil."
  (get-buffer-window mail-sync-log-buffer-name))

(defun sync-tests--faces ()
  "The face at the start of each line of the log, once fontified."
  (with-current-buffer mail-sync-log-buffer-name
    (font-lock-ensure)
    (save-excursion
      (goto-char (point-min))
      (let (faces)
        (while (not (eobp))
          (push (get-text-property (point) 'face) faces)
          (forward-line 1))
        (nreverse faces)))))

(defun sync-tests--said (fn)
  "Call FN; return what it said in the echo area, oldest first."
  (let (said)
    (cl-letf (((symbol-function 'message)
               (lambda (format &rest args)
                 (when format
                   (push (apply #'format format args) said)))))
      (funcall fn))
    (nreverse said)))

(describe "mail-sync-tier"
  (it "takes the full tier once its marker is a day old, or missing"
    (sync-tests--with nil
      (sync-tests--marker "last-fast" 60)
      (expect (mail-sync-tier) :to-be 'full)
      (sync-tests--marker "last-full" (* 25 3600))
      (expect (mail-sync-tier) :to-be 'full)))
  (it "takes the fast tier once its marker is half an hour old, or missing"
    (sync-tests--with nil
      (sync-tests--marker "last-full" 60)
      (expect (mail-sync-tier) :to-be 'fast)
      (sync-tests--marker "last-fast" (* 31 60))
      (expect (mail-sync-tier) :to-be 'fast)))
  (it "syncs the inbox alone while both markers are younger than that"
    (sync-tests--with nil
      (sync-tests--marker "last-full" (* 23 3600))
      (sync-tests--marker "last-fast" (* 29 60))
      (expect (mail-sync-tier) :to-be 'inbox)))
  (it "takes the full tier when asked, whatever the markers say"
    (sync-tests--with nil
      (sync-tests--fresh-markers)
      (expect (mail-sync-tier t) :to-be 'full))))

(describe "start-mail-sync"
  (it "syncs the inbox alone through the module's isyncrc, then indexes the store"
    (sync-tests--with nil
      (sync-tests--fresh-markers)
      (expect (sync-tests--sync) :to-be-truthy)
      (expect (sync-tests--calls dir)
              :to-equal (list (sync-tests--mbsync "inbox") (sync-tests--notmuch)))
      ;; neither marker moved
      (expect (< 59 (sync-tests--age "last-fast")) :to-be t)
      (expect (< 59 (sync-tests--age "last-full")) :to-be t)))
  (it "lists Gmail's labels first on the fast tier, syncs the small boxes, then the bulk ones' news"
    (sync-tests--with nil
      (sync-tests--marker "last-full" 60)
      (sync-tests--sync)
      (expect (sync-tests--calls dir)
              :to-equal (list (sync-tests--mbsync "-ls gmail-remote")
                              (sync-tests--mbsync "fast")
                              (sync-tests--mbsync "--pull-new --push-flags bulk")
                              (sync-tests--notmuch)))
      ;; the clean pass moved the fast marker alone
      (expect (< (sync-tests--age "last-fast") 5) :to-be t)
      (expect (< 59 (sync-tests--age "last-full")) :to-be t)))
  (it "skips the bulk boxes after a failed fast run, indexes still, and moves no marker"
    (sync-tests--with '(("fast" 1 ""))
      (sync-tests--marker "last-full" 60)
      (sync-tests--sync)
      (expect (sync-tests--calls dir)
              :to-equal (list (sync-tests--mbsync "-ls gmail-remote")
                              (sync-tests--mbsync "fast")
                              (sync-tests--notmuch)))
      (expect (sync-tests--age "last-fast") :to-be nil)))
  (it "moves no marker when the bulk boxes fail"
    (sync-tests--with '(("--pull-new --push-flags bulk" 1 ""))
      (sync-tests--marker "last-full" 60)
      (sync-tests--marker "last-fast" 3600)
      (sync-tests--sync)
      (expect (< 3599 (sync-tests--age "last-fast")) :to-be t)
      (expect (car (last (sync-tests--calls dir))) :to-equal (sync-tests--notmuch))))
  (it "syncs every box at once on the full tier and moves both markers"
    (sync-tests--with nil
      (sync-tests--sync)
      (expect (sync-tests--calls dir)
              :to-equal (list (sync-tests--mbsync "-ls gmail-remote")
                              (sync-tests--mbsync "fast bulk")
                              (sync-tests--notmuch)))
      (expect (< (sync-tests--age "last-fast") 5) :to-be t)
      (expect (< (sync-tests--age "last-full") 5) :to-be t)))
  (it "moves no marker when the full run fails"
    (sync-tests--with '(("fast bulk" 1 ""))
      (sync-tests--sync)
      (expect (list (sync-tests--age "last-fast") (sync-tests--age "last-full"))
              :to-equal '(nil nil))))
  (it "runs the full tier on request, though both markers are fresh"
    (sync-tests--with nil
      (sync-tests--fresh-markers)
      (sync-tests--sync t)
      (expect (sync-tests--calls dir) :to-contain (sync-tests--mbsync "fast bulk"))))
  (it "returns while mbsync runs, and starts no second sync until it ends"
    (sync-tests--with nil
      (sync-tests--fresh-markers)
      (write-region "" nil (expand-file-name "hold" dir))
      (let ((start (float-time)))
        (expect (start-mail-sync) :to-be-truthy)
        (expect (< (- (float-time) start) 0.2) :to-be t))
      (expect (mail-sync-running-p) :to-be-truthy)
      (expect (start-mail-sync) :to-be nil)
      (delete-file (expand-file-name "hold" dir))
      (sync-tests--wait)
      (expect (mail-sync-running-p) :to-be nil)
      (expect (sync-tests--calls dir)
              :to-equal (list (sync-tests--mbsync "inbox") (sync-tests--notmuch)))))
  (it "runs until its step's sentinel ran, though the step's process reads as exited"
    (sync-tests--with nil
      (sync-tests--fresh-markers)
      (start-mail-sync)
      (let ((process mail-sync-process)
            (deadline (+ (float-time) 5)))
        ;; a wait that runs no sentinel, while the status catches up
        (while (and (process-live-p process) (< (float-time) deadline)))
        (expect (process-live-p process) :to-be nil)
        (expect (mail-sync-running-p) :to-be-truthy)
        (expect (start-mail-sync) :to-be nil))
      (sync-tests--wait)
      (expect (sync-tests--calls dir)
              :to-equal (list (sync-tests--mbsync "inbox") (sync-tests--notmuch)))))
  (it "keeps going when a step's program exits before the sync closes its input"
    (sync-tests--with nil
      (sync-tests--fresh-markers)
      (let ((exit-first
             (lambda (_symbol process operation _where)
               ;; holds the step back until its program is gone, running no sentinel
               (when (and (eq operation 'set) (processp process))
                 (let ((deadline (+ (float-time) 5)))
                   (while (and (process-live-p process) (< (float-time) deadline))))))))
        (add-variable-watcher 'mail-sync-process exit-first)
        (unwind-protect (expect (start-mail-sync) :to-be-truthy)
          (remove-variable-watcher 'mail-sync-process exit-first)))
      (sync-tests--wait)
      (expect (sync-tests--calls dir)
              :to-equal (list (sync-tests--mbsync "inbox") (sync-tests--notmuch)))))
  (it "starts nothing while a label change runs"
    (sync-tests--with '(("-ls gmail-remote" 0 "INBOX\ntravel\n"))
      (sync-tests--folder "travel" t)
      (write-region "" nil (expand-file-name "hold" dir))
      (expect (start-gmail-label-change '(delete "travel") #'ignore) :to-be-truthy)
      (expect (mail-sync-running-p) :to-be-truthy)
      (expect (start-mail-sync) :to-be nil)
      (delete-file (expand-file-name "hold" dir))
      (sync-tests--wait)
      (expect (sync-tests--calls dir)
              :to-equal (list (sync-tests--mbsync "-ls gmail-remote")
                              (sync-tests--curl-call "DELETE \"travel\"")
                              (sync-tests--notmuch)))))
  (it "goes on when a program cannot start, and logs why"
    (sync-tests--with nil
      (sync-tests--fresh-markers)
      (let ((mbsync-program (expand-file-name "missing" dir)))
        (sync-tests--sync))
      (expect (sync-tests--calls dir) :to-equal (list (sync-tests--notmuch)))
      (expect (sync-tests--log) :to-match "/missing -c [^\n]* inbox: exit 127 in ")
      (expect (sync-tests--log) :to-match "status 127 ---\n\\'")))
  (it "counts a run a signal ended as failed"
    (sync-tests--with '(("fast" hang ""))
      (sync-tests--marker "last-full" 60)
      (sync-tests--marker "last-fast" 3600)
      (start-mail-sync)
      ;; the listing went through, and the fast run sleeps
      (with-timeout (5)
        (while (< (length (sync-tests--calls dir)) 2)
          (accept-process-output nil 0.02)))
      (signal-process mail-sync-process 'TERM)
      (sync-tests--wait)
      (expect (sync-tests--log) :to-match " fast: exit 143 in ")
      (expect (sync-tests--calls dir) :not :to-contain
              (sync-tests--mbsync "--pull-new --push-flags bulk"))
      (expect (< 3599 (sync-tests--age "last-fast")) :to-be t)))
  (it "counts a run that was stopped and went on as one run"
    (sync-tests--with '(("inbox" hang ""))
      (sync-tests--fresh-markers)
      (start-mail-sync)
      (with-timeout (5)
        (while (null (sync-tests--calls dir))
          (accept-process-output nil 0.02)))
      (signal-process mail-sync-process 'STOP)
      (accept-process-output nil 0.2)
      (signal-process mail-sync-process 'CONT)
      (accept-process-output nil 0.2)
      (expect (mail-sync-running-p) :to-be-truthy)
      (signal-process mail-sync-process 'TERM)
      (sync-tests--wait)
      (expect (sync-tests--calls dir)
              :to-equal (list (sync-tests--mbsync "inbox") (sync-tests--notmuch)))
      (expect (sync-tests--log) :to-match " inbox: exit 143 in ")))
  (it "closes each run's input, so a question fails the run instead of waiting"
    (sync-tests--with '(("inbox" read ""))
      (sync-tests--fresh-markers)
      (sync-tests--sync)
      (expect (sync-tests--log) :to-match " inbox: exit 3 in ")))
  (it "counts a failed index as a failed sync"
    (sync-tests--with '(("new --quiet" 1 ""))
      (sync-tests--fresh-markers)
      (sync-tests--sync)
      (expect (sync-tests--log) :to-match "status 1 ---\n\\'")))
  (it "logs the start with its tier, each run's report, exit status and time, and the end"
    (sync-tests--with '(("inbox" 0 "Channels: 1    Boxes: 1\n"))
      (sync-tests--fresh-markers)
      (sync-tests--sync)
      ;; no blank line for the index, which said nothing
      (expect (length (split-string (sync-tests--log) "\n")) :to-equal 6)
      (let ((lines (split-string (sync-tests--log) "\n" t)))
        (expect (length lines) :to-equal 5)
        (expect (nth 0 lines)
                :to-match "\\`--- [0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\} [0-9:]\\{8\\} inbox sync ---\\'")
        (expect (nth 1 lines) :to-equal "Channels: 1    Boxes: 1")
        (expect (nth 2 lines)
                :to-match (concat "\\`" (regexp-quote (string-join (mbsync-command "inbox") " "))
                                  ": exit 0 in [0-9]+\\.[0-9]s\\'"))
        (expect (nth 3 lines) :to-match ": exit 0 in [0-9]+\\.[0-9]s\\'")
        (expect (nth 4 lines) :to-match "\\`--- done in [0-9]+s, status 0 ---\\'"))))
  (it "keeps a good label listing out of the log, and a failed one in it"
    (sync-tests--with '(("-ls gmail-remote" 0 "===== gmail-remote:\nINBOX\nsomelabel\n"))
      (sync-tests--sync)
      (expect (sync-tests--log) :not :to-match "somelabel"))
    (sync-tests--with '(("-ls gmail-remote" 1 "IMAP command LIST returned an error\n"))
      (sync-tests--sync)
      (expect (sync-tests--log) :to-match "IMAP command LIST returned an error"))))

(describe "the log buffer"
  (it "holds what the log file holds, syncs and label changes alike, and no window shows it"
    (sync-tests--with '(("inbox" 0 "Channels: 1    Boxes: 1\n")
                        ("-ls gmail-remote" 0 "===== gmail-remote:\nINBOX\ntravel\n"))
      (sync-tests--fresh-markers)
      (sync-tests--folder "travel" t)
      (expect (get-buffer mail-sync-log-buffer-name) :to-be nil)
      (sync-tests--sync)
      (sync-tests--change '(delete "travel"))
      (let ((buffer (get-buffer mail-sync-log-buffer-name)))
        (expect (buffer-live-p buffer) :to-be t)
        (expect (get-buffer-window buffer t) :to-be nil)
        (with-current-buffer buffer
          (expect (buffer-string) :to-equal (sync-tests--log))
          (expect (buffer-string) :to-match "Channels: 1    Boxes: 1\n")
          (expect (buffer-string) :to-match "imap DELETE \"travel\": exit 0 in ")
          (expect major-mode :to-be 'mail-sync-log-mode)
          (expect (derived-mode-p 'special-mode) :to-be-truthy)
          (expect buffer-read-only :to-be t)
          (expect buffer-undo-list :to-be t)))))
  (it "shows what failed in the face error, and the rest as it is"
    (sync-tests--with '(("inbox" 1 "Socket error on imap.example.com: timeout.\n")
                        ("-ls gmail-remote" 1 "IMAP command LIST returned an error\n"))
      (sync-tests--fresh-markers)
      (sync-tests--sync)
      (sync-tests--change '(delete "travel"))
      ;; the sync: its start, mbsync's report and exit, the index, its end;
      ;; the change: its start, the listing's report and exit, its end
      (expect (sync-tests--faces)
              :to-equal '(nil error error nil error nil error error error))))
  (it "keeps a window at its end following new lines, and one elsewhere in place"
    (sync-tests--with nil
      (sync-tests--fresh-markers)
      (sync-tests--sync)
      (save-window-excursion
        (let ((other (split-window)))
          (switch-to-buffer mail-sync-log-buffer-name)
          (set-window-buffer other (current-buffer))
          ;; the selected window at the end, the other at the start
          (goto-char (point-max))
          (set-window-point other (point-min))
          (let ((before (point-max)))
            (sync-tests--sync)
            (expect (< before (point-max)) :to-be t))
          (expect (window-point) :to-equal (point-max))
          (expect (window-point other) :to-equal (point-min))
          ;; and the other way round
          (goto-char (point-min))
          (set-window-point other (point-max))
          (sync-tests--sync)
          (expect (window-point) :to-equal (point-min))
          (expect (window-point other) :to-equal (point-max)))))))

(describe "the log on screen"
  (it "shows in another window on , u, keeps the focus, and goes a while after the sync ends"
    (sync-tests--with nil
      (sync-tests--fresh-markers)
      (delete-other-windows)
      (let ((selected (selected-window))
            (shown (window-buffer)))
        (write-region "" nil (expand-file-name "hold" dir))
        (sync-tests--said #'sync-mail)
        (expect (window-live-p (sync-tests--log-window)) :to-be t)
        (expect (selected-window) :to-be selected)
        (expect (window-buffer selected) :to-be shown)
        (delete-file (expand-file-name "hold" dir))
        (sync-tests--said #'sync-tests--wait)
        ;; the sync ended, and the log stays for the delay
        (expect (window-live-p (sync-tests--log-window)) :to-be t)
        (sync-tests--after 0.5)
        (expect (sync-tests--log-window) :to-be nil)
        (expect (count-windows) :to-equal 1)
        (expect (car (last (buffer-list))) :to-be (get-buffer mail-sync-log-buffer-name)))))
  (it "goes a while after a sync that ended before , u returned"
    (sync-tests--with nil
      (sync-tests--fresh-markers)
      (delete-other-windows)
      (let ((mbsync-program (expand-file-name "missing" dir))
            (notmuch-program (expand-file-name "missing" dir)))
        (sync-tests--said #'sync-mail))
      (expect (mail-sync-running-p) :to-be nil)
      (expect (window-live-p (sync-tests--log-window)) :to-be t)
      (sync-tests--after 0.5)
      (expect (sync-tests--log-window) :to-be nil)))
  (it "gives a window it borrowed its buffer back"
    (sync-tests--with nil
      (sync-tests--fresh-markers)
      (delete-other-windows)
      (let ((other (split-window))
            (buffer (get-buffer-create "*sync-tests other*")))
        (unwind-protect
            (progn
              (set-window-buffer other buffer)
              (sync-tests--said (lambda () (sync-mail) (sync-tests--wait)))
              (expect (sync-tests--log-window) :to-be other)
              (sync-tests--after 0.5)
              (expect (window-live-p other) :to-be t)
              (expect (window-buffer other) :to-be buffer))
          (kill-buffer buffer)))))
  (it "stays while its window is selected"
    (sync-tests--with nil
      (sync-tests--fresh-markers)
      (delete-other-windows)
      (write-region "" nil (expand-file-name "hold" dir))
      (sync-tests--said #'sync-mail)
      (let ((window (sync-tests--log-window)))
        (select-window window)
        (delete-file (expand-file-name "hold" dir))
        (sync-tests--said #'sync-tests--wait)
        (sync-tests--after 0.5)
        (expect (window-live-p window) :to-be t)
        (expect (window-buffer window) :to-be (get-buffer mail-sync-log-buffer-name)))))
  (it "stays through a sync , u asks for before it goes, and through one already running"
    (sync-tests--with nil
      (sync-tests--fresh-markers)
      (delete-other-windows)
      (let ((hold (expand-file-name "hold" dir)))
        ;; a sync the timer started, which , u then shows
        (write-region "" nil hold)
        (start-mail-sync)
        (expect (sync-tests--log-window) :to-be nil)
        (sync-tests--said #'sync-mail)
        (expect (window-live-p (sync-tests--log-window)) :to-be t)
        (delete-file hold)
        (sync-tests--said #'sync-tests--wait)
        ;; , u again before the log goes
        (write-region "" nil hold)
        (sync-tests--said #'sync-mail)
        (sync-tests--after 0.5)
        (expect (window-live-p (sync-tests--log-window)) :to-be t)
        (delete-file hold)
        (sync-tests--said #'sync-tests--wait)
        (sync-tests--after 0.5)
        (expect (sync-tests--log-window) :to-be nil)))))

(describe "labels Gmail dropped"
  (it "moves the folder of a synced label Gmail no longer lists out of the store"
    (sync-tests--with '(("-ls gmail-remote" 0
                         "===== gmail-remote:\nINBOX\njob\nwork/qlik\n[Gmail]/All Mail\n"))
      (dolist (name '("inbox" "job" "work.qlik" "gone"))
        (sync-tests--folder name t))
      ;; made here, and no sync took it to Gmail yet
      (sync-tests--folder "fresh")
      (sync-tests--sync t)
      (expect (sync-tests--store) :to-equal '("fresh" "inbox" "job" "work.qlik"))
      (expect (length (sync-tests--removed)) :to-equal 1)
      (expect (car (sync-tests--removed)) :to-match "\\`gone-[0-9]\\{8\\}-[0-9]\\{6\\}\\'")
      (expect (file-exists-p (expand-file-name (concat "removed/" (car (sync-tests--removed))
                                                       "/.mbsyncstate")
                                               mail-sync-directory))
              :to-be t)
      (expect (sync-tests--log) :to-match "label gone is gone from Gmail, its folder moved to ")
      ;; before mbsync runs, which would fail on the vanished box
      (expect (sync-tests--calls dir)
              :to-equal (list (sync-tests--mbsync "-ls gmail-remote")
                              (sync-tests--mbsync "fast bulk")
                              (sync-tests--notmuch)))))
  (it "moves it on the fast tier too"
    (sync-tests--with '(("-ls gmail-remote" 0 "===== gmail-remote:\nINBOX\n"))
      (sync-tests--marker "last-full" 60)
      (sync-tests--folder "gone" t)
      (sync-tests--sync)
      (expect (sync-tests--store) :to-be nil)))
  (it "keeps the inbox, sent, trash and archive, whose boxes Gmail names otherwise"
    (sync-tests--with '(("-ls gmail-remote" 0 "===== gmail-remote:\nINBOX\n"))
      (dolist (name '("inbox" "sent" "trash" "archive"))
        (sync-tests--folder name t))
      (sync-tests--sync t)
      (expect (sync-tests--store) :to-equal '("archive" "inbox" "sent" "trash"))))
  (it "moves nothing when the listing fails or lacks the inbox, and syncs anyway"
    (dolist (answer '(("-ls gmail-remote" 1 "IMAP error\n")
                      ;; cut off after the inbox
                      ("-ls gmail-remote" 1 "===== gmail-remote:\nINBOX\n")
                      ("-ls gmail-remote" 0 "===== gmail-remote:\njob\n")))
      (sync-tests--with (list answer)
        (sync-tests--folder "gone" t)
        (sync-tests--sync t)
        (expect (sync-tests--store) :to-equal '("gone"))
        (expect (sync-tests--log) :to-match "could not list Gmail's labels, no folder moved")
        (expect (sync-tests--calls dir) :to-contain (sync-tests--mbsync "fast bulk")))))
  (it "leaves the label folders alone on the inbox tier"
    (sync-tests--with nil
      (sync-tests--fresh-markers)
      (sync-tests--folder "gone" t)
      (sync-tests--sync)
      (expect (sync-tests--store) :to-equal '("gone"))))
  (it "logs a folder that cannot move, and syncs anyway"
    (sync-tests--with '(("-ls gmail-remote" 0 "===== gmail-remote:\nINBOX\n"))
      (sync-tests--folder "gone" t)
      ;; a file where the removed directory goes
      (write-region "" nil (expand-file-name "removed" mail-sync-directory))
      (sync-tests--sync t)
      (expect (sync-tests--store) :to-equal '("gone"))
      (expect (sync-tests--log) :to-match "could not move the folder of label gone: ")
      (expect (sync-tests--calls dir) :to-contain (sync-tests--mbsync "fast bulk"))))
  (it "deletes the folders set aside over 30 days ago, in a process of its own"
    (sync-tests--with '(("-ls gmail-remote" 0 "===== gmail-remote:\nINBOX\n"))
      (let ((removed (expand-file-name "removed/" mail-sync-directory)))
        (dolist (entry '(("old-20260901-000000" . 31) ("recent-20261001-000000" . 29)))
          (make-directory (expand-file-name (concat (car entry) "/cur") removed) t)
          (set-file-times (expand-file-name (car entry) removed)
                          (time-subtract nil (* (cdr entry) 86400))))
        ;; the folder of a big label takes long to delete
        (cl-letf (((symbol-function 'delete-directory)
                   (lambda (&rest _) (error "Deleted in the main thread"))))
          (sync-tests--sync t))
        (with-timeout (5)
          (while (member "old-20260901-000000" (sync-tests--removed))
            (accept-process-output nil 0.02)))
        (expect (sync-tests--removed) :to-equal '("recent-20261001-000000")))))
  (it "keeps a folder 30 days from its move, however old the folder"
    (sync-tests--with '(("-ls gmail-remote" 0 "===== gmail-remote:\nINBOX\n"))
      (sync-tests--folder "gone" t)
      (set-file-times (expand-file-name "gone" gmail-maildir) (time-subtract nil (* 40 86400)))
      (sync-tests--sync t)
      ;; a delete the prune started has gone through by now
      (accept-process-output nil 0.3)
      (expect (length (sync-tests--removed)) :to-equal 1))))

(describe "the notmuch config"
  (it "is written before the first index, with the stores' root and both addresses"
    (sync-tests--with nil
      (sync-tests--fresh-markers)
      (let ((user-full-name "Ann Example"))
        (sync-tests--sync))
      (expect (with-temp-buffer
                (insert-file-contents gnus-search-notmuch-config-file)
                (buffer-string))
              :to-equal
              (concat "[database]\nmail_root=" (expand-file-name "mail" dir) "\n"
                      "[user]\nname=Ann Example\n"
                      "primary_email=ann@example.com\n"
                      "other_email=inbox@example.com\n"
                      "[new]\nignore=.nnmaildir;.mbsyncstate;.mbsyncstate.new;"
                      ".mbsyncstate.journal;.mbsyncstate.lock;.uidvalidity\n"
                      "[maildir]\nsynchronize_flags=true\n"
                      "[index]\nheader.List=List-Id\n"))))
  (it "is written without other_email while custom.el sets no inbox address"
    (sync-tests--with nil
      (sync-tests--fresh-markers)
      (let ((mail-inbox-address nil))
        (sync-tests--sync))
      (expect (with-temp-buffer
                (insert-file-contents gnus-search-notmuch-config-file)
                (buffer-string))
              :to-match "\nprimary_email=ann@example.com\n\\[new\\]\n")))
  (it "is left alone once it exists"
    (sync-tests--with nil
      (sync-tests--fresh-markers)
      (make-directory (file-name-directory gnus-search-notmuch-config-file) t)
      (write-region "[database]\nmail_root=/elsewhere\n" nil gnus-search-notmuch-config-file)
      (sync-tests--sync)
      (expect (with-temp-buffer
                (insert-file-contents gnus-search-notmuch-config-file)
                (buffer-string))
              :to-equal "[database]\nmail_root=/elsewhere\n"))))

(describe "sync-mail"
  (it "starts the mail sync in the background, then runs mail-sync-hook"
    (sync-tests--with nil
      (sync-tests--fresh-markers)
      (write-region "" nil (expand-file-name "hold" dir))
      (let* ((ran nil)
             (mail-sync-hook (list (lambda () (push (and (mail-sync-running-p) t) ran)))))
        (sync-tests--said (lambda ()
                            (sync-mail)
                            (delete-file (expand-file-name "hold" dir))
                            (sync-tests--wait)))
        (expect ran :to-equal '(t)))))
  (it "says in the echo area how the mail sync ended, a failure in the face error"
    (sync-tests--with nil
      (sync-tests--fresh-markers)
      (let ((said (sync-tests--said (lambda () (sync-mail) (sync-tests--wait)))))
        (expect said :to-equal '("Mail synced"))
        (expect (get-text-property 0 'face (car said)) :to-be nil)))
    (sync-tests--with '(("inbox" 1 ""))
      (sync-tests--fresh-markers)
      (let ((said (sync-tests--said (lambda () (sync-mail) (sync-tests--wait)))))
        (expect said
                :to-equal (list (format "Mail sync failed, status 1 (see %s)"
                                        (abbreviate-file-name
                                         (expand-file-name "mail-sync.log" mail-sync-directory)))))
        (expect (get-text-property 0 'face (car said)) :to-be 'error))))
  (it "says nothing of a sync the timer started"
    (sync-tests--with '(("inbox" 1 ""))
      (sync-tests--fresh-markers)
      (expect (sync-tests--said (lambda () (start-mail-sync) (sync-tests--wait))) :to-be nil)))
  (it "has a sync that runs already say when it ends"
    (sync-tests--with nil
      (sync-tests--fresh-markers)
      (write-region "" nil (expand-file-name "hold" dir))
      (start-mail-sync)
      (expect (sync-tests--said
               (lambda ()
                 (sync-mail)
                 (delete-file (expand-file-name "hold" dir))
                 (sync-tests--wait)))
              :to-equal '("A mail sync runs already; it says when it is done" "Mail synced"))
      (expect (length (sync-tests--calls dir)) :to-equal 2)))
  (it "says a label change holds the mail sync back, and fetches the rest"
    (sync-tests--with '(("-ls gmail-remote" 0 "INBOX\n"))
      (write-region "" nil (expand-file-name "hold" dir))
      (start-gmail-label-change '(delete "travel") #'ignore)
      (let* ((ran nil)
             (mail-sync-hook (list (lambda () (setq ran t)))))
        (expect (sync-tests--said #'sync-mail)
                :to-equal '("A label change runs; sync once it is done"))
        (expect ran :to-be t)
        (expect (sync-tests--log-window) :to-be nil))
      (delete-file (expand-file-name "hold" dir))
      (sync-tests--wait)
      (expect (sync-tests--calls dir) :to-equal (list (sync-tests--mbsync "-ls gmail-remote")))))
  (it "syncs when a label change died and left its mark"
    (sync-tests--with nil
      (sync-tests--fresh-markers)
      (let ((running-label-change '(delete "travel")))
        (sync-tests--said (lambda () (sync-mail) (sync-tests--wait))))
      (expect (sync-tests--calls dir)
              :to-equal (list (sync-tests--mbsync "inbox") (sync-tests--notmuch)))))
  (it "runs the full tier with a prefix argument"
    (sync-tests--with nil
      (sync-tests--fresh-markers)
      (sync-tests--said (lambda () (sync-mail '(4)) (sync-tests--wait)))
      (expect (sync-tests--calls dir) :to-contain (sync-tests--mbsync "fast bulk")))))

(describe "the end of a sync"
  (it "reads again what the sync changed, once the store is indexed, while Gnus runs"
    (sync-tests--with nil
      (sync-tests--fresh-markers)
      (let ((before (current-time))
            (refreshed nil))
        (cl-letf (((symbol-function 'gnus-alive-p) (lambda () t))
                  ((symbol-function 'refresh-synced-mail-groups)
                   (lambda (since)
                     (push (list since (length (sync-tests--calls dir))) refreshed))))
          (sync-tests--sync))
        (expect (length refreshed) :to-equal 1)
        (pcase-let ((`(,since ,calls) (car refreshed)))
          ;; since the sync's start, after both runs
          (expect (time-less-p since before) :to-be nil)
          (expect (time-less-p (current-time) since) :to-be nil)
          (expect calls :to-equal 2)))))
  (it "reads nothing while Gnus is down"
    (sync-tests--with nil
      (sync-tests--fresh-markers)
      (let (refreshed)
        (cl-letf (((symbol-function 'gnus-alive-p) #'ignore)
                  ((symbol-function 'refresh-synced-mail-groups)
                   (lambda (since) (push since refreshed))))
          (sync-tests--sync))
        (expect refreshed :to-be nil)))))

(describe "start-gmail-label-change"
  (it "deletes a synced label in Gmail with one IMAP command, sets its folder aside, then indexes"
    (sync-tests--with '(("-ls gmail-remote" 0 "===== gmail-remote:\nINBOX\ntravel\n"))
      (sync-tests--folder "travel" t)
      (expect (sync-tests--change '(delete "travel")) :to-be nil)
      (expect (sync-tests--calls dir)
              :to-equal (list (sync-tests--mbsync "-ls gmail-remote")
                              (sync-tests--curl-call "DELETE \"travel\"")
                              (sync-tests--notmuch)))
      (expect (sync-tests--store) :to-be nil)
      (expect (length (sync-tests--removed)) :to-equal 1)
      (expect (car (sync-tests--removed)) :to-match "\\`travel-[0-9]\\{8\\}-[0-9]\\{6\\}\\'")))
  (it "deletes a nested label by the name of its box in Gmail"
    (sync-tests--with '(("-ls gmail-remote" 0 "INBOX\nwork/qlik\n"))
      (sync-tests--folder "work.qlik" t)
      (expect (sync-tests--change '(delete "work.qlik")) :to-be nil)
      (expect (sync-tests--calls dir) :to-contain (sync-tests--curl-call "DELETE \"work/qlik\""))
      (expect (sync-tests--store) :to-be nil)))
  (it "keeps the folder when Gmail keeps the label, and indexes nothing"
    (sync-tests--with '(("-ls gmail-remote" 0 "INBOX\ntravel\n")
                        ("DELETE \"travel\"" 78 "curl: (78) Remote file not found"))
      (sync-tests--folder "travel" t)
      (expect (sync-tests--change '(delete "travel")) :to-equal "Gmail kept label travel")
      (expect (sync-tests--calls dir)
              :to-equal (list (sync-tests--mbsync "-ls gmail-remote")
                              (sync-tests--curl-call "DELETE \"travel\"")))
      (expect (sync-tests--store) :to-equal '("travel"))
      (expect (sync-tests--removed) :to-be nil)
      (expect (sync-tests--log) :to-match "^--- failed in [0-9]+s: Gmail kept label travel ---$")))
  (it "sets aside the folder of a label no sync took to Gmail yet, sending Gmail nothing"
    (sync-tests--with '(("-ls gmail-remote" 0 "INBOX\n"))
      (sync-tests--folder "travel")
      (expect (sync-tests--change '(delete "travel")) :to-be nil)
      (expect (sync-tests--calls dir)
              :to-equal (list (sync-tests--mbsync "-ls gmail-remote") (sync-tests--notmuch)))
      (expect (sync-tests--store) :to-be nil)
      (expect (length (sync-tests--removed)) :to-equal 1)))
  (it "fails on a label that neither Gmail nor the store has"
    (sync-tests--with '(("-ls gmail-remote" 0 "INBOX\n"))
      (expect (sync-tests--change '(delete "travel")) :to-equal "no label travel")
      (expect (sync-tests--calls dir) :to-equal (list (sync-tests--mbsync "-ls gmail-remote")))))
  (it "changes nothing when Gmail's labels cannot be listed"
    (sync-tests--with '(("-ls gmail-remote" 1 "IMAP error: authentication failed"))
      (sync-tests--folder "travel" t)
      (dolist (change '((delete "travel") (rename "travel" "trips")))
        (expect (sync-tests--change change) :to-equal "could not list Gmail's labels"))
      (expect (sync-tests--store) :to-equal '("travel"))
      (expect (seq-uniq (sync-tests--calls dir))
              :to-equal (list (sync-tests--mbsync "-ls gmail-remote")))))
  (it "renames a synced label in Gmail and keeps its folder while Gmail keeps the label's UIDVALIDITY"
    (sync-tests--with '(("-ls gmail-remote" 0 "INBOX\ntravel\n")
                        ("STATUS \"trips\" (UIDVALIDITY)" 0
                         "* STATUS \"trips\" (UIDVALIDITY 42)\r\n"))
      (sync-tests--folder "travel" t)
      (write-region "FarUidValidity 42\nNearUidValidity 7\n" nil
                    (expand-file-name "travel/.mbsyncstate" gmail-maildir) nil 'silent)
      (expect (sync-tests--change '(rename "travel" "trips")) :to-be nil)
      (expect (sync-tests--calls dir)
              :to-equal (list (sync-tests--mbsync "-ls gmail-remote")
                              (sync-tests--curl-call "RENAME \"travel\" \"trips\"")
                              (sync-tests--curl-call "STATUS \"trips\" (UIDVALIDITY)")
                              (sync-tests--notmuch)))
      (expect (sync-tests--store) :to-equal '("trips"))
      (expect (sync-tests--file gmail-maildir "trips/.mbsyncstate")
              :to-equal "FarUidValidity 42\nNearUidValidity 7\n")
      (expect (sync-tests--removed) :to-be nil)
      (expect (sync-tests--log) :to-match "^--- [-0-9]+ [:0-9]+ rename label travel to trips ---$")))
  (it "renames a nested label from its box in Gmail"
    (sync-tests--with '(("-ls gmail-remote" 0 "INBOX\nwork/qlik\n")
                        ("STATUS \"qlik\" (UIDVALIDITY)" 0
                         "* STATUS \"qlik\" (UIDVALIDITY 42)\r\n"))
      (sync-tests--folder "work.qlik" t)
      (write-region "FarUidValidity 42\n" nil
                    (expand-file-name "work.qlik/.mbsyncstate" gmail-maildir) nil 'silent)
      (expect (sync-tests--change '(rename "work.qlik" "qlik")) :to-be nil)
      (expect (sync-tests--calls dir)
              :to-contain (sync-tests--curl-call "RENAME \"work/qlik\" \"qlik\""))
      (expect (sync-tests--store) :to-equal '("qlik"))))
  (it "sets the folder aside when Gmail gave the renamed label new UIDs, or named none"
    (dolist (status '((0 "* STATUS \"trips\" (UIDVALIDITY 43)\r\n") (7 "")))
      (sync-tests--with `(("-ls gmail-remote" 0 "INBOX\ntravel\n")
                          ("STATUS \"trips\" (UIDVALIDITY)" ,@status))
        (sync-tests--folder "travel" t)
        (write-region "FarUidValidity 42\n" nil
                      (expand-file-name "travel/.mbsyncstate" gmail-maildir) nil 'silent)
        (expect (sync-tests--change '(rename "travel" "trips")) :to-be nil)
        (expect (sync-tests--store) :to-be nil)
        (expect (car (sync-tests--removed)) :to-match "\\`travel-[0-9]\\{8\\}-[0-9]\\{6\\}\\'")
        (expect (car (last (sync-tests--calls dir))) :to-equal (sync-tests--notmuch)))))
  (it "renames the folder of a label no sync took to Gmail yet, sending Gmail nothing"
    (sync-tests--with '(("-ls gmail-remote" 0 "INBOX\n"))
      (sync-tests--folder "travel")
      (expect (sync-tests--change '(rename "travel" "trips")) :to-be nil)
      (expect (sync-tests--calls dir)
              :to-equal (list (sync-tests--mbsync "-ls gmail-remote") (sync-tests--notmuch)))
      (expect (sync-tests--store) :to-equal '("trips"))))
  (it "refuses a new name that Gmail or the store has already"
    (sync-tests--with '(("-ls gmail-remote" 0 "INBOX\ntravel\ntrips\n"))
      (sync-tests--folder "travel" t)
      (expect (sync-tests--change '(rename "travel" "trips")) :to-equal "label trips exists"))
    (sync-tests--with '(("-ls gmail-remote" 0 "INBOX\ntravel\n"))
      (sync-tests--folder "travel" t)
      (sync-tests--folder "trips")
      (expect (sync-tests--change '(rename "travel" "trips")) :to-equal "label trips exists")
      (expect (sync-tests--calls dir) :to-equal (list (sync-tests--mbsync "-ls gmail-remote")))
      (expect (sync-tests--store) :to-equal '("travel" "trips"))))
  (it "fails on a synced label that Gmail lacks"
    (sync-tests--with '(("-ls gmail-remote" 0 "INBOX\n"))
      (sync-tests--folder "travel" t)
      (expect (sync-tests--change '(rename "travel" "trips")) :to-equal "no label travel in Gmail")
      (expect (sync-tests--store) :to-equal '("travel"))))
  (it "keeps the folder when Gmail keeps the label's name"
    (sync-tests--with '(("-ls gmail-remote" 0 "INBOX\ntravel\n")
                        ("RENAME \"travel\" \"trips\"" 78 ""))
      (sync-tests--folder "travel" t)
      (expect (sync-tests--change '(rename "travel" "trips")) :to-equal "Gmail kept label travel")
      (expect (sync-tests--calls dir)
              :to-equal (list (sync-tests--mbsync "-ls gmail-remote")
                              (sync-tests--curl-call "RENAME \"travel\" \"trips\"")))
      (expect (sync-tests--store) :to-equal '("travel"))))
  (it "hands curl the login and the password on its input, as the isyncrc's commands print them"
    (sync-tests--with '(("-ls gmail-remote" 0 "INBOX\ntravel\n"))
      (sync-tests--folder "travel" t)
      (sync-tests--change '(delete "travel"))
      (expect (sync-tests--file dir "curl-input") :to-equal "user = \"ann:app-password\"\n")
      (expect (sync-tests--file dir "curl-args") :to-match "--config - ")
      ;; neither an argument nor the log, which others can read
      (expect (sync-tests--file dir "curl-args") :not :to-match "app-password")
      (expect (sync-tests--log) :not :to-match "app-password")))
  (it "logs an IMAP step by its request, not by the commands that print the password"
    (sync-tests--with '(("-ls gmail-remote" 0 "INBOX\ntravel\n"))
      (sync-tests--folder "travel" t)
      (sync-tests--change '(delete "travel"))
      (expect (sync-tests--log) :to-match "^--- [-0-9]+ [:0-9]+ delete label travel ---$")
      (expect (sync-tests--log) :to-match "^imap DELETE \"travel\": exit 0 in [.0-9]+s$")
      (expect (sync-tests--log) :to-match "^--- done in [0-9]+s ---$")
      (expect (sync-tests--log) :not :to-match "printf")))
  (it "waits for a running sync, then runs, oldest first"
    (sync-tests--with '(("-ls gmail-remote" 0 "INBOX\ntravel\nwork\n"))
      (sync-tests--fresh-markers)
      (sync-tests--folder "travel" t)
      (sync-tests--folder "work" t)
      (write-region "" nil (expand-file-name "hold" dir))
      (start-mail-sync)
      (let (done)
        (dolist (name '("travel" "work"))
          (expect (start-gmail-label-change (list 'delete name)
                                            (lambda (problem) (push (list name problem) done)))
                  :to-be nil))
        ;; the held mbsync logs its call as it starts
        (with-timeout (5)
          (while (null (sync-tests--calls dir))
            (accept-process-output nil 0.02)))
        (expect (sync-tests--calls dir) :to-equal (list (sync-tests--mbsync "inbox")))
        (delete-file (expand-file-name "hold" dir))
        (sync-tests--wait)
        (expect (nreverse done) :to-equal '(("travel" nil) ("work" nil))))
      (expect (sync-tests--calls dir)
              :to-equal (list (sync-tests--mbsync "inbox") (sync-tests--notmuch)
                              (sync-tests--mbsync "-ls gmail-remote")
                              (sync-tests--curl-call "DELETE \"travel\"") (sync-tests--notmuch)
                              (sync-tests--mbsync "-ls gmail-remote")
                              (sync-tests--curl-call "DELETE \"work\"") (sync-tests--notmuch))))))

(describe "start-mail-sync-timer"
  (it "syncs every five minutes, the first half a minute on, in the Emacs that owns the server"
    (let ((mail-sync-timer nil)
          (noninteractive nil)
          (server-process (make-process :name "sync-tests-server" :command '("sleep" "10")
                                        :noquery t)))
      (unwind-protect
          (progn
            (start-mail-sync-timer)
            (start-mail-sync-timer)
            (expect (timerp mail-sync-timer) :to-be t)
            (expect (timer--repeat-delay mail-sync-timer) :to-equal 300)
            (expect (timer--function mail-sync-timer) :to-be #'start-mail-sync)
            (expect (< 25 (float-time (time-subtract (timer--time mail-sync-timer) nil)) 31)
                    :to-be t)
            (expect (seq-count (lambda (timer) (eq (timer--function timer) #'start-mail-sync))
                               timer-list)
                    :to-equal 1))
        (when (timerp mail-sync-timer)
          (cancel-timer mail-sync-timer))
        (delete-process server-process))))
  (it "starts none in batch, in an Emacs without the server, or after its server died"
    (let ((mail-sync-timer nil)
          (server-process (make-process :name "sync-tests-server" :command '("sleep" "10")
                                        :noquery t)))
      (unwind-protect
          (progn
            (start-mail-sync-timer)
            (let ((noninteractive nil))
              (let ((server-process nil))
                (start-mail-sync-timer))
              (delete-process server-process)
              (start-mail-sync-timer))
            (expect mail-sync-timer :to-be nil))
        (when (timerp mail-sync-timer)
          (cancel-timer mail-sync-timer))
        (when (process-live-p server-process)
          (delete-process server-process))))))

(describe "the sync and the main thread"
  (it "waits on nothing: each step is a process whose sentinel starts the next"
    (with-temp-buffer
      (insert-file-contents (expand-file-name "modules/email/autoload/sync.el" test-config-root))
      (dolist (fn '("call-process" "call-process-region" "process-file" "process-lines"
                    "shell-command" "shell-command-to-string" "accept-process-output"
                    "sleep-for" "sit-for"))
        (goto-char (point-min))
        (expect (and (re-search-forward (format "\\_<%s\\_>" (regexp-quote fn)) nil t) fn)
                :to-be nil))))
  (it "never asks Emacs for the password; mbsync and curl get it from gpg"
    (with-temp-buffer
      (insert-file-contents (expand-file-name "modules/email/autoload/sync.el" test-config-root))
      (expect (buffer-string) :not :to-match "auth-source"))))

(defun sync-tests--isyncrc-values (keyword)
  "Values of every KEYWORD line of the module's isyncrc, in order."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "modules/email/isyncrc" test-config-root))
    (let (values)
      (while (re-search-forward (format "^%s +\\(.*\\)$" keyword) nil t)
        (push (match-string 1) values))
      (nreverse values))))

(describe "the module's isyncrc"
  (it "defines every channel and group a tier runs, and the store a listing reads"
    (let ((names (append (sync-tests--isyncrc-values "Channel")
                         (mapcar (lambda (value) (car (split-string value)))
                                 (sync-tests--isyncrc-values "Group")))))
      (pcase-dolist (`(,_tier ,runs ,_markers) mail-sync-tiers)
        (dolist (run runs)
          (dolist (arg (seq-remove (lambda (arg) (string-prefix-p "-" arg)) run))
            (expect names :to-contain arg))))
      (expect (sync-tests--isyncrc-values "IMAPStore") :to-equal '("gmail-remote"))))
  (it "keeps the mail where Gnus reads it"
    (expect (sync-tests--isyncrc-values "Path") :to-equal '("~/.mail/gmail/"))
    (expect (sync-tests--isyncrc-values "Inbox") :to-equal '("~/.mail/gmail/inbox")))
  (it "names no account: the login and the app password come from ~/.authinfo.gpg"
    (expect (sync-tests--isyncrc-values "User") :to-be nil)
    (expect (with-temp-buffer
              (insert-file-contents (expand-file-name "modules/email/isyncrc" test-config-root))
              (buffer-string))
            :not :to-match "@")
    (dolist (keyword '("UserCmd" "PassCmd"))
      (expect (car (sync-tests--isyncrc-values keyword))
              :to-match "\\`\"gpg -q --batch -d ~/\\.authinfo\\.gpg | awk '")))
  (it "prints the login and the password of the imap.gmail.com line, its pairs in any order"
    (dolist (line '("machine imap.gmail.com login ann port imaps password app-password"
                    "machine imap.gmail.com login ann password app-password"
                    "machine imap.gmail.com password app-password port imaps login ann"))
      (let ((authinfo (make-temp-file
                       "sync-tests-authinfo" nil nil
                       (concat "machine smtp.example.com login ann@example.com"
                               " password other-password port 587\n"
                               line "\n"))))
        (unwind-protect
            (pcase-dolist (`(,keyword ,printed) '(("UserCmd" "ann\n") ("PassCmd" "app-password\n")))
              ;; the command as mbsync runs it: quotes gone, escapes undone
              (let* ((value (car (sync-tests--isyncrc-values keyword)))
                     (command (replace-regexp-in-string "\\\\\\(.\\)" "\\1"
                                                        (substring value 1 -1))))
                (expect (with-temp-buffer
                          (call-process "/bin/sh" nil t nil "-c"
                                        (string-replace "gpg -q --batch -d ~/.authinfo.gpg"
                                                        (concat "cat " authinfo) command))
                          (buffer-string))
                        :to-equal printed)))
          (delete-file authinfo))))))

;;; More cases and properties

(s/def :mail-sync/tier
  (s/cat :name '(inbox fast full)
         :runs (s/coll-of (s/coll-of stringp :min-count 1) :min-count 1)
         :markers (s/coll-of '("last-fast" "last-full"))))
(s/def :mail-sync/tiers (s/coll-of :mail-sync/tier :min-count 3))

(describe "mail-sync-tiers"
  (it "gives each tier its mbsync runs and the markers mail-sync-tier reads"
    (expect mail-sync-tiers :to-conform-to :mail-sync/tiers)
    (expect (mapcar #'car mail-sync-tiers) :to-equal '(inbox fast full))))

(describe "the log window's state"
  (it "forgets the bury timer it cancels when the log shows again"
    (sync-tests--with nil
      (let ((timer (run-with-timer 60 nil #'ignore)))
        (setq mail-sync-log-timer timer)
        (show-mail-sync-log)
        (expect mail-sync-log-timer :to-be nil)
        (expect (memq timer timer-list) :to-be nil))))
  (it "forgets its window and timer when it buries, even a log it leaves on screen"
    (sync-tests--with nil
      (setq mail-sync-log-window (selected-window)
            mail-sync-log-timer (timer-create))
      (bury-mail-sync-log)
      (expect (list mail-sync-log-window mail-sync-log-timer) :to-equal '(nil nil)))))

(describe "mail-sync-due-p"
  (it "holds once the marker is more than INTERVAL seconds old"
    (sync-tests--with nil
      (sync-tests--marker "last-fast" 60)
      (cl-letf (((symbol-function 'float-time) (lambda (&optional _) 300.0)))
        (expect (mail-sync-due-p "last-fast" 300) :to-be nil))
      (cl-letf (((symbol-function 'float-time) (lambda (&optional _) 300.5)))
        (expect (mail-sync-due-p "last-fast" 300) :to-be t)))))

(describe "run-mail-sync-step"
  (it "starts a named pipe process that asks nothing on exit, and closes its input"
    (sync-tests--with nil
      (let (made closed)
        (cl-letf (((symbol-function 'make-process) (lambda (&rest args) (setq made args) 'step))
                  ((symbol-function 'process-send-eof) (lambda (process) (push process closed))))
          (run-mail-sync-step '("true") #'ignore))
        (expect (list (plist-get made :name) (plist-get made :connection-type)
                      (plist-get made :noquery))
                :to-equal '("mail-sync" pipe t))
        (expect (list mail-sync-process closed) :to-equal '(step (step)))
        (setq mail-sync-process nil))))
  (it "keeps no process for a command that cannot start"
    (sync-tests--with nil
      (setq mail-sync-process 'before)
      (let (got)
        (run-mail-sync-step (list (expand-file-name "missing" dir))
                            (lambda (status _) (setq got status) 'then))
        (expect got :to-equal 127)
        (expect mail-sync-process :to-be 'before))
      (setq mail-sync-process nil)))
  (it "hands on no output once its buffer is gone"
    (sync-tests--with '(("x" 0 "hello"))
      (let (got)
        (write-region "" nil (expand-file-name "hold" dir))
        (run-mail-sync-step (list mbsync-program "x") (lambda (_ output) (setq got output)))
        (kill-buffer " *mail-sync*")
        (delete-file (expand-file-name "hold" dir))
        (sync-tests--wait)
        (expect got :to-equal "")))))

(describe "gmail-boxes"
  (it "gives the listing's lines, blank ones dropped, when the inbox is among them"
    (tc/checking "gmail boxes" (:num-tests 100 :max-size 20)
        [lines (gen/list (gen/elements '("INBOX" "job" "work/qlik" "[Gmail]/All Mail" "")))]
      (let ((boxes (remove "" lines)))
        (expect (gmail-boxes (mapconcat (lambda (line) (concat line "\n")) lines ""))
                :to-equal (and (member "INBOX" boxes) boxes))))))

(describe "gmail-label-box"
  (it "finds a box by the folder mbsync keeps it in"
    (tc/checking "label box" (:num-tests 100 :max-size 20)
        [parts (gen/not-empty (gen/list (gen/not-empty gen/string-alphanumeric)))]
      (let ((box (string-join parts "/")))
        (expect (gmail-label-box (string-join parts ".") (list "INBOX" box)) :to-equal box)))))

(describe "dropped-label-folders"
  (it "takes no dot folder for a label"
    (sync-tests--with nil
      (sync-tests--folder ".hidden" t)
      (sync-tests--folder "gone" t)
      (expect (dropped-label-folders '("INBOX")) :to-equal '("gone")))))

(describe "set-aside-label-folder"
  (it "returns why a folder could not move"
    (sync-tests--with nil
      (expect (set-aside-label-folder "missing" "deleted")
              :to-match "\\`could not move the folder of label missing: "))))

(describe "set-aside-dropped-labels pruning"
  (it "deletes, in a quiet process of its own, only the folders set aside over 30 days ago"
    (sync-tests--with nil
      (let ((removed (expand-file-name "removed/" mail-sync-directory))
            made)
        (make-directory (expand-file-name "old-20260901-000000" removed) t)
        (cl-letf (((symbol-function 'make-process) (lambda (&rest args) (push args made))))
          (cl-letf (((symbol-function 'float-time) (lambda (&optional _) (* 30 86400.0))))
            (set-aside-dropped-labels 1 ""))
          (expect made :to-be nil)
          (cl-letf (((symbol-function 'float-time) (lambda (&optional _) (1+ (* 30 86400.0)))))
            (set-aside-dropped-labels 1 "")))
        (expect (mapcar (lambda (args) (list (plist-get args :name) (plist-get args :command)
                                             (plist-get args :connection-type)
                                             (plist-get args :noquery)))
                        made)
                :to-equal `(("mail-sync-prune"
                             ("rm" "-rf" "--" ,(expand-file-name "old-20260901-000000" removed))
                             pipe t)))))))

(describe "ensure-notmuch-config more"
  (it "makes every missing directory above the config"
    (sync-tests--with nil
      (let ((gnus-search-notmuch-config-file (expand-file-name "notmuch/a/b/config" dir)))
        (ensure-notmuch-config)
        (expect (file-exists-p gnus-search-notmuch-config-file) :to-be t)))))

(describe "run-mail-sync-tier markers"
  (it "moves each marker of a clean pass to now, leaving it empty"
    (sync-tests--with nil
      (sync-tests--marker "last-fast" (* 2 86400))
      (run-mail-sync-tier nil '("last-fast") (current-time))
      (sync-tests--wait)
      (expect (< (sync-tests--age "last-fast") 60) :to-be t)
      (expect (sync-tests--file mail-sync-directory "last-fast") :to-equal ""))))

(describe "start-mail-sync directory"
  (it "makes the sync's directory when it is missing"
    (sync-tests--with nil
      (delete-directory mail-sync-directory t)
      (sync-tests--sync)
      (expect (file-directory-p mail-sync-directory) :to-be t))))

(describe "mail-sync-config-value"
  (it "reads a bare value without trailing blanks, and nil for a keyword the file lacks"
    (sync-tests--with nil
      (write-region "Host imap.example.com  \n" nil mail-sync-config nil 'silent)
      (expect (mail-sync-config-value "Host") :to-equal "imap.example.com")
      (expect (mail-sync-config-value "PassCmd") :to-be nil)))
  (it "gives back any value quoted as mbsync reads it"
    (sync-tests--with nil
      (tc/checking "config quoting" (:num-tests 100 :max-size 20)
          [value gen/string-ascii]
        (write-region (format "UserCmd \"%s\"\n"
                              (replace-regexp-in-string "[\\\"]" "\\\\\\&" value))
                      nil mail-sync-config nil 'silent)
        (expect (mail-sync-config-value "UserCmd") :to-equal value)))))

(describe "imap-command"
  (it "passes the shell its name and the isyncrc's commands, curl, host and request"
    (sync-tests--with nil
      (expect (seq-drop (imap-command "NOOP") 3)
              :to-equal (list "imap" "echo \"ann\"" "printf '%s' \"app-password\""
                              mail-imap-program "imap.example.com" "NOOP")))))

(describe "run-imap-step"
  (it "logs the output of every request, named by the request"
    (let (args)
      (cl-letf (((symbol-function 'run-mail-sync-step) (lambda (&rest given) (setq args given)))
                ((symbol-function 'imap-command) (lambda (request) (list "imap" request))))
        (run-imap-step "NOOP" #'ignore))
      (expect args :to-equal '(("imap" "NOOP") ignore nil "imap NOOP")))))

(describe "move-label-folder"
  (it "logs a move, and returns why one failed"
    (sync-tests--with nil
      (sync-tests--folder "travel")
      (expect (move-label-folder "travel" "trips") :to-be nil)
      (expect (sync-tests--log) :to-match "^label travel renamed to trips, its folder with it$")
      (expect (move-label-folder "missing" "other")
              :to-match "\\`could not move the folder of label missing: "))))

(describe "label changes in the log"
  (it "says why a folder went aside"
    (sync-tests--with '(("-ls gmail-remote" 0 "INBOX\ntravel\n")
                        ("STATUS \"trips\" (UIDVALIDITY)" 0 "* STATUS \"trips\" (UIDVALIDITY 43)\r\n"))
      (sync-tests--folder "travel" t)
      (sync-tests--folder "fresh")
      (write-region "" nil (expand-file-name "travel/.mbsyncstate" gmail-maildir) nil 'silent)
      (sync-tests--change '(rename "travel" "trips"))
      (expect (sync-tests--log) :to-match "^label travel renamed to trips, its folder moved to ")
      (sync-tests--change '(delete "fresh"))
      (expect (sync-tests--log) :to-match "^label fresh deleted, its folder moved to ")))
  (it "says why a synced label's folder went aside after Gmail deleted the label"
    (sync-tests--with '(("-ls gmail-remote" 0 "INBOX\ntravel\n"))
      (sync-tests--folder "travel" t)
      (sync-tests--change '(delete "travel"))
      (expect (sync-tests--log) :to-match "^label travel deleted, its folder moved to ")))
  (it "keeps a good listing out of the log, makes the sync's directory and ends idle"
    (sync-tests--with '(("-ls gmail-remote" 0 "INBOX\nsomelabel\n"))
      (sync-tests--folder "fresh")
      (delete-directory mail-sync-directory t)
      (let (running)
        (expect (start-gmail-label-change '(delete "fresh")
                                          (lambda (_) (setq running running-label-change)))
                :to-be t)
        (sync-tests--wait)
        (expect (list running running-label-change) :to-equal '(nil nil)))
      (expect (file-directory-p mail-sync-directory) :to-be t)
      (expect (sync-tests--log) :not :to-match "somelabel"))))

;;; sync-tests.el ends here

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
