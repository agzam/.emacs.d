;;; tests/email/load-tests.el --- background group loading specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)
(require 'spec-test)

(defvar mail-inbox-group "nnmaildir+gmail:inbox")
(defvar mail-archive-group "nnmaildir+gmail:archive")

;; load.el takes the table format from the batch script
(load-module-file "scripts/mail-load.el")
(load-module-file "modules/email/autoload/load.el")
(load-module-file "modules/email/autoload/news.el")

(defun load-tests--call-guarded (prefix fn)
  "Call FN with file deletes and renames refused outside temp dirs named PREFIX*."
  (let* ((real-delete-directory (symbol-function 'delete-directory))
         (real-delete-file (symbol-function 'delete-file))
         (real-rename-file (symbol-function 'rename-file))
         (root (file-name-as-directory (expand-file-name temporary-file-directory)))
         (check (lambda (file)
                  (let ((path (expand-file-name file)))
                    ;; stubbing a primitive compiles a trampoline in a temp file
                    (unless (or (string-prefix-p "emacs-int-comp-" (file-name-nondirectory path))
                                (and (string-prefix-p root path)
                                     (string-prefix-p prefix (substring path (length root)))))
                      (error "Refusing to touch %s outside the spec's temp dirs" path))))))
    (cl-letf (((symbol-function 'delete-directory)
               (lambda (dir &rest args) (funcall check dir) (apply real-delete-directory dir args)))
              ((symbol-function 'delete-file)
               (lambda (file &rest args) (funcall check file) (apply real-delete-file file args)))
              ((symbol-function 'rename-file)
               (lambda (file new &rest args)
                 (funcall check file)
                 (funcall check new)
                 (apply real-rename-file file new args))))
      (funcall fn))))

(defmacro load-tests--with-state (bindings &rest body)
  "Run BODY with the loader's state empty and BINDINGS, then clean up after it.
nnmaildir's servers, the newsrc and every timer, buffer and process the
loader made are the spec's own."
  (declare (indent 1))
  `(let* ((mail-load-queue nil)
          (mail-load-running nil)
          (mail-load-process nil)
          (mail-load-tables nil)
          (mail-load-job nil)
          (mail-load-timer nil)
          (mail-load-waiters nil)
          (mail-load-said-at 0.0)
          (mail-load-gc-threshold nil)
          (gc-cons-threshold gc-cons-threshold)
          (nnmaildir-status-string "")
          (nnmaildir--servers nil)
          (nnmaildir--cur-server nil)
          (gnus-newsrc-hashtb (gnus-make-hashtable))
          (gnus-active-hashtb (gnus-make-hashtable))
          (gnus-verbose 0)
          (gnus-secondary-select-methods
           '((nnmaildir "gmail" (directory "/mail/gmail/"))
             (nnmaildir "news" (directory "/mail/news/"))
             (nntp "news.example.org")))
          ,@bindings)
     (unwind-protect (load-tests--call-guarded "load-tests" (lambda () ,@body))
       (when (timerp mail-load-timer)
         (cancel-timer mail-load-timer))
       (cancel-function-timers #'mail-load-collect)
       (when mail-load-job
         (kill-buffer (mail-load-job-buffer mail-load-job))))))

(defun load-tests--server (&rest names)
  "Register an nnmaildir server gmail holding groups NAMES, as a Gnus start does."
  (let ((server (make-nnmaildir--srv :address "gmail" :dir "/mail/gmail/"
                                     :groups (make-hash-table :test #'equal))))
    (dolist (name names)
      (puthash name (make-nnmaildir--grp :name name) (nnmaildir--srv-groups server)))
    (setq nnmaildir--servers (list (cons "gmail" server)))
    server))

(defun load-tests--store (count)
  "Temp store whose inbox holds COUNT messages, the odd ones read."
  (let ((store (file-name-as-directory (make-temp-file "load-tests" t))))
    (dolist (sub '("cur" "new" "tmp"))
      (make-directory (expand-file-name (concat "inbox/" sub) store) t))
    (dotimes (i count)
      (with-temp-file (expand-file-name (format "inbox/cur/17000%05d.%d.fixture:2,%s"
                                                i i (if (cl-oddp i) "S" ""))
                                        store)
        (insert "From: Ann <ann@example.com>\n"
                "Subject: message " (number-to-string i) "\n"
                "Date: Mon, 21 Sep 2026 10:00:00 +0000\n"
                "Message-ID: <" (number-to-string i) "@fixture.example>\n\n"
                "body\n")))
    store))

(defun load-tests--table (store tables)
  "Read STORE's inbox the way the batch Emacs does; return the table file."
  (prog1 (mail-load-group tables "nnmaildir+gmail:inbox" store nil)
    ;; the batch Emacs is gone, and so is what it held
    (setq nnmaildir--servers nil
          nnmaildir--cur-server nil)))

(defun load-tests--open (store)
  "Open the session's nnmaildir server gmail over STORE; return its struct."
  (nnmaildir-open-server "gmail" `((directory ,store) (get-new-mail nil)))
  (setf (nnmaildir--srv-method nnmaildir--cur-server)
        `(nnmaildir "gmail" (directory ,store) (get-new-mail nil)))
  nnmaildir--cur-server)

(defun load-tests--apply-all ()
  "Run apply turns until no table waits; return how many ran."
  (let ((turns 0))
    (while (and (or mail-load-job mail-load-tables) (< turns 10000))
      (mail-load-step)
      (cl-incf turns))
    (when (timerp mail-load-timer)
      (cancel-timer mail-load-timer)
      (setq mail-load-timer nil))
    turns))

(defun load-tests--rows (group)
  "(NUMBER PREFIX SUFFIX MESSAGE-ID) of each article of nnmaildir GROUP, sorted."
  (sort (mapcar (lambda (entry)
                  (let ((article (cdr entry)))
                    (list (car entry) (nnmaildir--art-prefix article)
                          (nnmaildir--art-suffix article) (nnmaildir--art-msgid article))))
                (nnmaildir--grp-nlist group))
        (lambda (a b) (< (car a) (car b)))))

(defmacro load-tests--with-gnus-stubs (calls &rest body)
  "Run BODY with the Gnus calls of a finished load logged into CALLS."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'gnus-find-method-for-group) (lambda (_) '(nnmaildir "gmail")))
             ((symbol-function 'gnus-activate-group)
              (lambda (group &rest args) (push (cl-list* 'activate group args) ,calls)))
             ((symbol-function 'gnus-get-unread-articles-in-group)
              (lambda (info &rest _) (push (list 'count (gnus-info-group info)) ,calls)))
             ((symbol-function 'gnus-group-update-group)
              (lambda (group &rest args) (push (cl-list* 'redraw group args) ,calls)))
             ((symbol-function 'refresh-mail-labels-soon)
              (lambda () (push '(labels) ,calls))))
     ,@body))

(defun load-tests--info (group)
  "Put an info for GROUP into the newsrc, nothing read; return it."
  (let ((info (gnus-info-make group 3 nil nil '(nnmaildir "gmail"))))
    (puthash group (list nil info) gnus-newsrc-hashtb)
    info))

;;; The queue and the batch

(describe "load-mail-groups"
  (it "starts one batch on the maildir groups, each once, in order"
    (load-tests--with-state ((made nil))
      (cl-letf (((symbol-function 'gnus-alive-p) (lambda () t))
                ((symbol-function 'make-process)
                 (lambda (&rest args) (push (plist-get args :command) made) 'batch))
                ((symbol-function 'process-send-eof) #'ignore))
        (load-mail-groups '("nnmaildir+gmail:inbox" "nntp+news.example.org:gmane.test"
                            "nnmaildir+gmail:sent" "nnmaildir+gmail:inbox")))
      (expect mail-load-running :to-equal '("nnmaildir+gmail:inbox" "nnmaildir+gmail:sent"))
      (expect mail-load-queue :to-be nil)
      (expect (length made) :to-equal 1)
      ;; neither group is in memory, so both tables come back
      (expect (car (last (car made)))
              :to-match (regexp-quote "((\"nnmaildir+gmail:inbox\" \"/mail/gmail/\" t) (\"nnmaildir+gmail:sent\" \"/mail/gmail/\" t))"))))

  (it "puts groups asked for first ahead, stopping a batch busy with others"
    (load-tests--with-state ((mail-load-process 'batch)
                             (mail-load-running (list "nnmaildir+gmail:sent" "nnmaildir+gmail:job"))
                             (mail-load-queue (list "nnmaildir+gmail:kids"))
                             (deleted nil)
                             (made nil))
      (cl-letf (((symbol-function 'gnus-alive-p) (lambda () t))
                ((symbol-function 'process-live-p) (lambda (process) (eq process 'batch)))
                ((symbol-function 'delete-process) (lambda (process) (push process deleted)))
                ((symbol-function 'make-process)
                 (lambda (&rest args) (push (plist-get args :command) made) 'next))
                ((symbol-function 'process-send-eof) #'ignore))
        (load-mail-groups '("nnmaildir+gmail:emacs") t))
      (expect deleted :to-equal '(batch))
      (expect mail-load-process :to-be 'next)
      (expect mail-load-running
              :to-equal '("nnmaildir+gmail:emacs" "nnmaildir+gmail:sent"
                          "nnmaildir+gmail:job" "nnmaildir+gmail:kids"))))

  (it "leaves a batch alone that reads such a group for the first time right now"
    (load-tests--with-state ((mail-load-process 'batch)
                             (mail-load-running (list "nnmaildir+gmail:emacs" "nnmaildir+gmail:job"))
                             (deleted nil))
      (cl-letf (((symbol-function 'gnus-alive-p) (lambda () t))
                ((symbol-function 'process-live-p) (lambda (process) (eq process 'batch)))
                ((symbol-function 'delete-process) (lambda (process) (push process deleted))))
        (load-mail-groups '("nnmaildir+gmail:emacs") t))
      (expect deleted :to-be nil)
      (expect mail-load-queue :to-be nil)))

  (it "reads a group again that the running batch has already read"
    (load-tests--with-state ((mail-load-process 'batch)
                             (mail-load-running (list "nnmaildir+gmail:inbox")))
      (load-tests--server "inbox")
      (cl-letf (((symbol-function 'gnus-alive-p) (lambda () t))
                ((symbol-function 'process-live-p) (lambda (process) (eq process 'batch))))
        (load-mail-groups '("nnmaildir+gmail:inbox")))
      (expect mail-load-queue :to-equal '("nnmaildir+gmail:inbox"))))

  (it "holds a news group back while a news fetch delivers into it"
    (load-tests--with-state ((news-fetch-process 'fetch)
                             (mail-load-parked-functions (list #'news-group-parked-p))
                             (made nil))
      (cl-letf (((symbol-function 'gnus-alive-p) (lambda () t))
                ((symbol-function 'process-live-p) (lambda (process) (eq process 'fetch)))
                ((symbol-function 'make-process)
                 (lambda (&rest args) (push (plist-get args :command) made) 'batch))
                ((symbol-function 'process-send-eof) #'ignore))
        (load-mail-groups '("nnmaildir+news:gmane.test" "nnmaildir+gmail:inbox")))
      (expect mail-load-running :to-equal '("nnmaildir+gmail:inbox"))
      (expect mail-load-queue :to-equal '("nnmaildir+news:gmane.test"))))

  (it "keeps a news group waiting for its fetch pending, and nothing else waiting on it"
    ;; a search would wait the whole fetch otherwise
    (load-tests--with-state ((news-fetch-process 'fetch)
                             (mail-load-parked-functions (list #'news-group-parked-p))
                             (mail-load-queue (list "nnmaildir+news:gmane.test")))
      (cl-letf (((symbol-function 'process-live-p) (lambda (process) (eq process 'fetch))))
        (expect (mail-group-pending-p "nnmaildir+news:gmane.test") :to-be-truthy)
        (expect (mail-load-busy-p) :to-be nil)
        (setq mail-load-queue (list "nnmaildir+news:gmane.test" "nnmaildir+gmail:inbox"))
        (expect (mail-load-busy-p) :to-be-truthy))))

  (it "holds back a group any parked function names, and only that one"
    (load-tests--with-state ((gnus-secondary-select-methods
                              '((nnmaildir "gmail" (directory "/mail/gmail/"))
                                (nnmaildir "news" (directory "/mail/news/"))))
                             (mail-load-parked-functions
                              (list #'ignore (lambda (group) (string-suffix-p ":gmane.test" group))))
                             (made nil))
      (cl-letf (((symbol-function 'gnus-alive-p) (lambda () t))
                ((symbol-function 'make-process)
                 (lambda (&rest args) (push (plist-get args :command) made) 'batch))
                ((symbol-function 'process-send-eof) #'ignore))
        (load-mail-groups '("nnmaildir+news:gmane.test" "nnmaildir+gmail:inbox")))
      (expect mail-load-running :to-equal '("nnmaildir+gmail:inbox"))
      (expect mail-load-queue :to-equal '("nnmaildir+news:gmane.test"))))

  (it "starts nothing while Gnus is down"
    (load-tests--with-state ((made nil))
      (cl-letf (((symbol-function 'gnus-alive-p) #'ignore)
                ((symbol-function 'make-process) (lambda (&rest _) (push t made))))
        (load-mail-groups '("nnmaildir+gmail:inbox")))
      (expect made :to-be nil)
      (expect mail-load-gc-threshold :to-be nil)
      (expect mail-load-queue :to-equal '("nnmaildir+gmail:inbox"))))

  (it "stops a busy batch for groups asked for first even while Gnus is down"
    (load-tests--with-state ((mail-load-process 'batch)
                             (mail-load-running (list "nnmaildir+gmail:sent" "nnmaildir+gmail:job"))
                             (mail-load-queue (list "nnmaildir+gmail:kids"))
                             (deleted nil))
      (cl-letf (((symbol-function 'gnus-alive-p) #'ignore)
                ((symbol-function 'process-live-p) (lambda (process) (eq process 'batch)))
                ((symbol-function 'delete-process) (lambda (process) (push process deleted))))
        (load-mail-groups '("nnmaildir+gmail:emacs") t))
      (expect deleted :to-equal '(batch))
      (expect (list mail-load-process mail-load-running) :to-equal '(nil nil))
      (expect mail-load-queue
              :to-equal '("nnmaildir+gmail:emacs" "nnmaildir+gmail:sent"
                          "nnmaildir+gmail:job" "nnmaildir+gmail:kids"))))

  (it "holds garbage collection off while Gnus reads maildir groups, and only then"
    (load-tests--with-state ((gc-cons-threshold 800000))
      (cl-letf (((symbol-function 'gnus-alive-p) (lambda () t))
                ((symbol-function 'start-mail-load) #'ignore))
        (load-mail-groups '("nntp+news.example.org:gmane.test"))
        (expect mail-load-gc-threshold :to-be nil)
        (load-mail-groups '("nnmaildir+gmail:inbox"))
        (expect mail-load-gc-threshold :to-equal 800000)
        (expect gc-cons-threshold :to-equal (* 128 1024 1024))))))

(describe "start-mail-load"
  (it "starts the batch on a pipe that asks nothing, its init directory made"
    (load-tests--with-state ((root (make-temp-file "load-tests" t))
                             (mail-load-directory (expand-file-name "batch/" root))
                             (mail-load-queue (list "nnmaildir+gmail:inbox"))
                             (made nil)
                             (eof nil))
      (unwind-protect
          (cl-letf (((symbol-function 'gnus-alive-p) (lambda () t))
                    ((symbol-function 'make-process) (lambda (&rest args) (setq made args) 'batch))
                    ((symbol-function 'process-send-eof) (lambda (process) (push process eof))))
            (start-mail-load)
            (expect (file-directory-p mail-load-directory) :to-be t)
            (expect (list (plist-get made :name) (buffer-name (plist-get made :buffer))
                          (plist-get made :connection-type) (plist-get made :noquery)
                          (plist-get made :filter) (plist-get made :sentinel))
                    :to-equal '("mail-load" " *mail-load*" pipe t
                                mail-load-filter mail-load-sentinel))
            (expect eof :to-equal '(batch)))
        (delete-directory root t)))))

(describe "mail-load-command"
  (it "runs a bare batch Emacs on the script, asking a table of each group nnmaildir lacks"
    (load-tests--with-state ((mail-load-directory "/c/mail-load/")
                             (mail-load-script "/c/mail-load.el")
                             (mail-table-directory "/c/tables/"))
      (load-tests--server "inbox")
      (expect (cdr (mail-load-command '("nnmaildir+gmail:inbox" "nnmaildir+news:gmane.test")))
              :to-equal
              '("-Q" "--batch" "--init-directory" "/c/mail-load/" "-l" "/c/mail-load.el"
                "--eval" "(mail-load-main \"/c/tables/\" '((\"nnmaildir+gmail:inbox\" \"/mail/gmail/\" nil) (\"nnmaildir+news:gmane.test\" \"/mail/news/\" t)))")))))

(describe "mail-group-store"
  (it "finds the directory of the group's own server, and none for an unknown server"
    (load-tests--with-state ()
      (expect (mail-group-store "nnmaildir+news:gmane.test") :to-equal "/mail/news/")
      (expect (mail-group-store "nnmaildir+work:inbox") :to-be nil))))

(describe "mail-full-group-name"
  (it "names the group on the current server, and nothing without one"
    (load-tests--with-state ()
      (expect (mail-full-group-name "inbox" nil) :to-be nil)
      (setq nnmaildir--cur-server (make-nnmaildir--srv :address "gmail"))
      (expect (mail-full-group-name "inbox" nil) :to-equal "nnmaildir+gmail:inbox")))

  (it "builds names the table code splits back into server and group"
    (tc/checking "group name round trip" (:num-tests 100 :max-size 20)
        [server (gen/not-empty gen/string-alphanumeric)
         name (gen/not-empty gen/string-ascii)]
      (expect (mail-table-group-parts (mail-full-group-name name server))
              :to-equal (cons server name)))))

(describe "mail-group-reading-p"
  (it "holds for a group the running batch has yet to report, not a queued one"
    (load-tests--with-state ((mail-load-running (list "nnmaildir+gmail:inbox"))
                             (mail-load-queue (list "nnmaildir+gmail:sent")))
      (expect (mail-group-reading-p "nnmaildir+gmail:inbox") :to-be-truthy)
      (expect (mail-group-reading-p "nnmaildir+gmail:sent") :to-be nil))))

(describe "mail-load-filter"
  (it "acts on each whole report, even one split across two reads"
    (load-tests--with-state ((mail-load-process (start-process "load-tests" nil "true"))
                             (mail-load-running (list "nnmaildir+gmail:inbox" "nnmaildir+gmail:sent"))
                             (said nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (push (apply #'format fmt args) said))))
        (mail-load-filter mail-load-process
                          "Loading nnmaildir...\n(mail-load loaded \"nnmaildir+gmail:inbox\" \"/t/in")
        (expect mail-load-tables :to-be nil)
        (mail-load-filter mail-load-process
                          "box\")\n(mail-load failed \"nnmaildir+gmail:sent\" \"No such directory\")\n"))
      (expect mail-load-tables :to-equal '(("nnmaildir+gmail:inbox" . "/t/inbox")))
      (expect mail-load-running :to-be nil)
      (expect said :to-equal '("Could not read nnmaildir+gmail:sent: No such directory"))))

  (it "lets a newer table of a group replace one not applied yet"
    (load-tests--with-state ((mail-load-tables (list (cons "nnmaildir+gmail:inbox" "/old")
                                                     (cons "nnmaildir+gmail:sent" "/sent"))))
      (mail-load-note '(loaded "nnmaildir+gmail:inbox" "/new"))
      (expect mail-load-tables :to-equal '(("nnmaildir+gmail:sent" . "/sent")
                                           ("nnmaildir+gmail:inbox" . "/new"))))))

(describe "mail-load-sentinel"
  (it "runs mail-load-finished-hook once the batch is forgotten, so a fetch can start"
    (load-tests--with-state ((mail-load-process (start-process "load-tests" nil "true"))
                             (mail-load-running (list "nnmaildir+gmail:inbox"))
                             (seen nil)
                             (mail-load-finished-hook
                              (list (lambda () (push (list mail-load-process mail-load-running)
                                                     seen)))))
      (let ((process mail-load-process))
        (with-timeout (10)
          (while (process-live-p process)
            (accept-process-output nil 0.05)))
        (cl-letf (((symbol-function 'message) #'ignore))
          (mail-load-sentinel process "finished\n")))
      (expect seen :to-equal '((nil nil))))))

;;; Applying a table

(describe "mail-load-step"
  (it "builds the group nnmaildir would, a slice at a time, and hands it over whole"
    (load-tests--with-state ((store (load-tests--store 250))
                             (tables (make-temp-file "load-tests-tables" t))
                             (mail-load-slice 0)
                             (calls nil))
      (unwind-protect
          (let ((file (load-tests--table store tables))
                (server (load-tests--open store)))
            (load-tests--info "nnmaildir+gmail:inbox")
            (mail-load-note (list 'loaded "nnmaildir+gmail:inbox" file))
            (load-tests--with-gnus-stubs calls
              ;; a turn reads the table, the next ones a hundred rows each
              (mail-load-step)
              (mail-load-step)
              (expect mail-load-job :not :to-be nil)
              (expect (gethash "inbox" (nnmaildir--srv-groups server)) :to-be nil)
              (let ((buffer (mail-load-job-buffer mail-load-job)))
                (expect (load-tests--apply-all) :to-be-greater-than 1)
                (expect (buffer-live-p buffer) :to-be nil)))
            (let ((loaded (gethash "inbox" (nnmaildir--srv-groups server))))
              (expect (nnmaildir--grp-count loaded) :to-equal 250)
              (expect (nnmaildir--grp-name loaded) :to-equal "inbox")
              ;; nnmaildir's own read of the same folder
              (nnmaildir-open-server "check" `((directory ,store) (get-new-mail nil)))
              (setf (nnmaildir--srv-method nnmaildir--cur-server)
                    `(nnmaildir "check" (directory ,store) (get-new-mail nil)))
              (nnmaildir-request-scan "inbox" "check")
              (expect (load-tests--rows loaded)
                      :to-equal (load-tests--rows (nnmaildir--prepare "check" "inbox"))))
            ;; the summaries draw the labels of the group read again
            (expect (nreverse calls)
                    :to-equal '((activate "nnmaildir+gmail:inbox" nil nil (nnmaildir "gmail"))
                                (count "nnmaildir+gmail:inbox")
                                (redraw "nnmaildir+gmail:inbox" t)
                                (labels))))
        (delete-directory store t)
        (delete-directory tables t))))

  (it "starts no garbage collection inside a slice"
    ;; one takes about 0.1 s in a large session
    (load-tests--with-state ((store (load-tests--store 3))
                             (tables (make-temp-file "load-tests-tables" t))
                             (gc-cons-threshold 800000)
                             (thresholds nil)
                             (calls nil))
      (unwind-protect
          (let ((file (load-tests--table store tables)))
            (load-tests--open store)
            (mail-load-note (list 'loaded "nnmaildir+gmail:inbox" file))
            (cl-letf* ((rows (symbol-function 'mail-load-rows))
                       ((symbol-function 'mail-load-rows)
                        (lambda (&rest args)
                          (push gc-cons-threshold thresholds)
                          (apply rows args))))
              (load-tests--with-gnus-stubs calls
                (load-tests--apply-all)))
            (expect thresholds :not :to-be nil)
            (expect (seq-every-p (lambda (threshold) (<= (* 128 1024 1024) threshold)) thresholds)
                    :to-be t)
            ;; nor between slices; the collection waits for an idle Emacs
            (expect gc-cons-threshold :to-be-greater-than 800000)
            (expect (seq-some (lambda (timer) (eq (timer--function timer) 'mail-load-collect))
                              timer-idle-list)
                    :to-be-truthy)
            (mail-load-collect)
            (expect gc-cons-threshold :to-equal 800000)
            (expect mail-load-gc-threshold :to-be nil))
        (delete-directory store t)
        (delete-directory tables t))))

  (it "gives a group read the first time the read ranges and stars its flags hold"
    (load-tests--with-state ((store (load-tests--store 4))
                             (tables (make-temp-file "load-tests-tables" t))
                             (calls nil))
      (unwind-protect
          (let* ((file (load-tests--table store tables))
                 (server (load-tests--open store))
                 (info (load-tests--info "nnmaildir+gmail:inbox")))
            ;; the newsrc said everything was read
            (setf (gnus-info-read info) '((1 . 100)))
            (mail-load-note (list 'loaded "nnmaildir+gmail:inbox" file))
            (load-tests--with-gnus-stubs calls
              (load-tests--apply-all))
            (let* ((loaded (gethash "inbox" (nnmaildir--srv-groups server)))
                   (numbers (mapcar #'car (nnmaildir--grp-nlist loaded)))
                   (read (seq-filter (lambda (entry)
                                       (string-suffix-p "S" (nnmaildir--art-suffix (cdr entry))))
                                     (nnmaildir--grp-nlist loaded))))
              (expect (seq-intersection (range-uncompress (gnus-info-read info)) numbers)
                      :to-have-same-items-as (mapcar #'car read))
              (expect (hash-table-count (nnmaildir--grp-mmth loaded)) :to-be-greater-than 0)))
        (delete-directory store t)
        (delete-directory tables t))))

  (it "reads a folder again that changed while the batch read it, and leaves the marks be"
    (load-tests--with-state ((store (load-tests--store 2))
                             (tables (make-temp-file "load-tests-tables" t))
                             (calls nil))
      (unwind-protect
          (let* ((file (load-tests--table store tables))
                 (server (load-tests--open store))
                 (info (load-tests--info "nnmaildir+gmail:inbox")))
            ;; the session holds the group from an earlier table
            (puthash "inbox" (mail-load-table-group
                              "inbox" (mail-load-read-table file (expand-file-name
                                                                  "inbox/.nnmaildir/num/" store)))
                     (nnmaildir--srv-groups server))
            (setf (gnus-info-read info) '((1 . 100)))
            ;; the phone read the unread message after the batch listed it
            (let ((unread (car (directory-files (expand-file-name "inbox/cur" store) t
                                                ":2,\\'"))))
              (rename-file unread (concat unread "S"))
              ;; a rename inside the same second leaves the mtime alone
              (set-file-times (expand-file-name "inbox/cur" store) (time-add nil 5)))
            (mail-load-note (list 'loaded "nnmaildir+gmail:inbox" file))
            (cl-letf (((symbol-function 'gnus-alive-p) #'ignore))
              (load-tests--with-gnus-stubs calls
                (load-tests--apply-all)))
            (expect (gnus-info-read info) :to-equal '((1 . 100)))
            (expect mail-load-queue :to-equal '("nnmaildir+gmail:inbox")))
        (delete-directory store t)
        (delete-directory tables t))))

  (it "opens the group's server when no start opened it, as with news"
    (load-tests--with-state ((store (load-tests--store 1))
                             (tables (make-temp-file "load-tests-tables" t))
                             (checked nil)
                             (calls nil))
      (unwind-protect
          (let ((file (load-tests--table store tables)))
            (load-tests--info "nnmaildir+gmail:inbox")
            (mail-load-note (list 'loaded "nnmaildir+gmail:inbox" file))
            (cl-letf (((symbol-function 'gnus-check-server)
                       ;; Gnus answers whether it opened the server, not with it
                       (lambda (method) (push method checked) (load-tests--open store) t)))
              (load-tests--with-gnus-stubs calls
                (load-tests--apply-all)))
            (expect checked :to-equal '((nnmaildir "gmail")))
            (expect (mail-group-loaded-p "nnmaildir+gmail:inbox") :not :to-be nil))
        (delete-directory store t)
        (delete-directory tables t))))

  (it "drops a table whose folder went while the batch read it"
    ;; a sync set the folder aside, and its group is gone
    (load-tests--with-state ((store (load-tests--store 2))
                             (tables (make-temp-file "load-tests-tables" t))
                             (calls nil))
      (unwind-protect
          (let ((file (load-tests--table store tables))
                (server (load-tests--open store)))
            (load-tests--info "nnmaildir+gmail:inbox")
            (mail-load-note (list 'loaded "nnmaildir+gmail:inbox" file))
            (delete-directory (expand-file-name "inbox" store) t)
            (load-tests--with-gnus-stubs calls
              (load-tests--apply-all))
            (expect (gethash "inbox" (nnmaildir--srv-groups server)) :to-be nil)
            (expect calls :to-be nil)
            ;; nor read again
            (expect mail-load-queue :to-be nil))
        (delete-directory store t)
        (delete-directory tables t))))

  (it "drops a table whose server Gnus closed meanwhile"
    (load-tests--with-state ((store (load-tests--store 1))
                             (tables (make-temp-file "load-tests-tables" t))
                             (calls nil))
      (unwind-protect
          (let ((file (load-tests--table store tables)))
            (load-tests--open store)
            (mail-load-note (list 'loaded "nnmaildir+gmail:inbox" file))
            (mail-load-step)
            ;; Gnus quit and started again
            (setq nnmaildir--servers nil)
            (let ((fresh (load-tests--open store)))
              (load-tests--with-gnus-stubs calls
                (load-tests--apply-all))
              (expect (gethash "inbox" (nnmaildir--srv-groups fresh)) :to-be nil)
              (expect calls :to-be nil)))
        (delete-directory store t)
        (delete-directory tables t)))))

(describe "mail-load-apply-marks"
  (it "keeps a mark whose files kept their time and takes the table's for the rest"
    (let* ((then '(26000 1 0 0))
           (now '(26000 2 0 0))
           (before (make-hash-table))
           (info (gnus-info-make "nnmaildir+gmail:inbox" 3 '((1 . 5)) '((tick 2) (reply 3)))))
      (puthash 'read then before)
      (puthash 'tick then before)
      (puthash 'reply then before)
      (mail-load-apply-marks info
                             `(:read ((1 . 9)) :marks ((tick 7) (reply 8))
                               :mmth ((read . ,then) (tick . ,now) (reply . ,then)))
                             before)
      (expect (gnus-info-read info) :to-equal '((1 . 5)))
      (expect (alist-get 'tick (gnus-info-marks info)) :to-equal '(7))
      (expect (alist-get 'reply (gnus-info-marks info)) :to-equal '(3))))

  (it "takes every mark from the table on a group's first read"
    (let ((info (gnus-info-make "nnmaildir+gmail:inbox" 3 '((1 . 100)) '((tick 2)))))
      (mail-load-apply-marks info '(:read ((1 . 9)) :marks nil
                                    :mmth ((read 26000 1 0 0) (tick 26000 1 0 0)))
                             nil)
      (expect (gnus-info-read info) :to-equal '((1 . 9)))
      (expect (gnus-info-marks info) :to-be nil))))

(describe "mail-load-keep-newer"
  (it "keeps a flag this session saved and a message it delivered after the table"
    (let* ((dir (file-name-as-directory (make-temp-file "load-tests-dir" t)))
           (old (make-nnmaildir--grp :name "inbox" :flist (make-hash-table :test #'equal)
                                     :mlist (make-hash-table :test #'equal)))
           (group (make-nnmaildir--grp :name "inbox" :flist (make-hash-table :test #'equal)
                                       :mlist (make-hash-table :test #'equal)))
           (entries nil))
      (unwind-protect
          (progn
            (make-directory (expand-file-name "cur" dir))
            (dolist (row '((1 "d" ":2," "<d>") (2 "a" ":2,S" "<a>") (3 "b" ":2," "<b>")
                           (4 "c" ":2," "<c>") (5 "f" ":2," "<f>") (6 "e" ":2," "<e>")))
              (push (mail-table-add-row old row) entries))
            (mail-table-finish-group old entries)
            (setq entries nil)
            (dolist (row '((2 "a" ":2," "<a>") (3 "b" ":2," "<b>")))
              (push (mail-table-add-row group row) entries))
            (mail-table-finish-group group entries)
            ;; the session read a and delivered d, c and f after the batch
            ;; listed; e went since
            (dolist (name '("a:2,S" "b:2," "c:2," "d:2," "f:2,"))
              (write-region "" nil (expand-file-name (concat "cur/" name) dir) nil 'silent))
            (mail-load-keep-newer group old dir)
            (expect (mapcar #'car (nnmaildir--grp-nlist group)) :to-equal '(5 4 3 2 1))
            (expect (load-tests--rows group)
                    :to-equal '((1 "d" ":2," "<d>") (2 "a" ":2,S" "<a>") (3 "b" ":2," "<b>")
                                (4 "c" ":2," "<c>") (5 "f" ":2," "<f>")))
            (expect (nnmaildir--grp-count group) :to-equal 5)
            (expect (nnmaildir--art-num (gethash "d" (nnmaildir--grp-flist group))) :to-equal 1)
            (expect (nnmaildir--art-num (gethash "<f>" (nnmaildir--grp-mlist group))) :to-equal 5)
            (expect (gethash "e" (nnmaildir--grp-flist group)) :to-be nil))
        (delete-directory dir t))))

  (it "ends with the table's articles and the old ones still on disk, highest first"
    (tc/checking "keep newer" (:num-tests 50 :max-size 20)
        [kinds (gen/vector (gen/elements '(none table both flagged old-file old-gone)) 0 10)]
      (let* ((dir (file-name-as-directory (make-temp-file "load-tests-dir" t)))
             (old (make-nnmaildir--grp :name "inbox" :flist (make-hash-table :test #'equal)
                                       :mlist (make-hash-table :test #'equal)))
             (group (make-nnmaildir--grp :name "inbox" :flist (make-hash-table :test #'equal)
                                         :mlist (make-hash-table :test #'equal)))
             (numbered (seq-map-indexed (lambda (kind i) (cons (1+ i) kind)) kinds))
             (in (lambda (&rest wanted)
                   (seq-keep (lambda (entry) (and (memq (cdr entry) wanted) (car entry)))
                             numbered))))
        (unwind-protect
            (progn
              (make-directory (expand-file-name "cur" dir))
              (pcase-dolist (`(,num . ,kind) numbered)
                (let ((prefix (format "m%d" num)))
                  (when (memq kind '(both flagged old-file old-gone))
                    (mail-table-add-row old (list num prefix (if (eq kind 'flagged) ":2,S" ":2,")
                                                  (format "<%d>" num))))
                  (when (memq kind '(table both flagged))
                    (mail-table-add-row group (list num prefix ":2," (format "<%d>" num))))
                  (unless (memq kind '(none old-gone))
                    (write-region "" nil (expand-file-name
                                          (concat "cur/" prefix (if (eq kind 'flagged) ":2,S" ":2,"))
                                          dir)
                                  nil 'silent))))
              (mail-table-finish-group
               group (thread-last (funcall in 'table 'both 'flagged)
                                  (mapcar (lambda (num)
                                            (cons num (gethash (format "m%d" num)
                                                               (nnmaildir--grp-flist group)))))
                                  (reverse)))
              (mail-load-keep-newer group old dir)
              (expect (mapcar #'car (nnmaildir--grp-nlist group))
                      :to-equal (reverse (funcall in 'table 'both 'flagged 'old-file)))
              (expect (nnmaildir--grp-count group)
                      :to-equal (length (funcall in 'table 'both 'flagged 'old-file)))
              (expect (seq-filter (lambda (entry)
                                    (equal ":2,S" (nnmaildir--art-suffix (cdr entry))))
                                  (nnmaildir--grp-nlist group))
                      :to-equal (mapcar (lambda (num)
                                          (assq num (nnmaildir--grp-nlist group)))
                                        (reverse (funcall in 'flagged)))))
          (delete-directory dir t))))))

;;; Work waiting for loads

(describe "wait-for-mail-group-a"
  (it "opens a group nnmaildir holds at once"
    (load-tests--with-state ((opened nil))
      (load-tests--server "inbox")
      (expect (wait-for-mail-group-a (lambda (group &rest _) (push group opened) 'shown)
                                     "nnmaildir+gmail:inbox")
              :to-be 'shown)
      (expect opened :to-equal '("nnmaildir+gmail:inbox"))))

  (it "loads a group nnmaildir lacks first and opens it once loaded, Gnus on screen"
    (load-tests--with-state ((gnus-group-buffer (buffer-name (generate-new-buffer " *load-tests group*")))
                             (server (load-tests--server "inbox"))
                             (asked nil)
                             (opened nil))
      (unwind-protect
          (cl-letf (((symbol-function 'load-mail-groups)
                     (lambda (groups &optional first)
                       (push (list groups first) asked)
                       (setq mail-load-queue groups)))
                    ((symbol-function 'gnus-shown-p) (lambda () t)))
            (expect (wait-for-mail-group-a (lambda (group &rest args) (push (cons group args) opened))
                                           "nnmaildir+gmail:emacs" nil t)
                    :to-be nil)
            (expect asked :to-equal '((("nnmaildir+gmail:emacs") t)))
            (expect opened :to-be nil)
            (expect (seq-take (car mail-load-waiters) 2) :to-equal '(open "to open emacs"))
            (puthash "emacs" (make-nnmaildir--grp :name "emacs") (nnmaildir--srv-groups server))
            (setq mail-load-queue nil)
            (mail-load-run-waiters)
            (expect opened :to-equal '(("nnmaildir+gmail:emacs" nil t)))
            (expect mail-load-waiters :to-be nil))
        (kill-buffer gnus-group-buffer))))

  (it "says the group is ready instead when Gnus left the screen"
    (load-tests--with-state ((gnus-group-buffer (buffer-name (generate-new-buffer " *load-tests group*")))
                             (server (load-tests--server))
                             (said nil)
                             (opened nil))
      (unwind-protect
          (cl-letf (((symbol-function 'load-mail-groups)
                     (lambda (groups &rest _) (setq mail-load-queue groups)))
                    ((symbol-function 'gnus-shown-p) #'ignore)
                    ((symbol-function 'message)
                     (lambda (fmt &rest args) (push (apply #'format fmt args) said))))
            (wait-for-mail-group-a (lambda (&rest _) (push t opened)) "nnmaildir+gmail:emacs")
            (puthash "emacs" (make-nnmaildir--grp :name "emacs") (nnmaildir--srv-groups server))
            (setq mail-load-queue nil)
            (mail-load-run-waiters))
        (kill-buffer gnus-group-buffer))
      (expect opened :to-be nil)
      (expect (car said) :to-equal "emacs is ready")))

  (it "says a group that failed to load did not"
    (load-tests--with-state ((said nil))
      (load-tests--server)
      (cl-letf (((symbol-function 'load-mail-groups) #'ignore)
                ((symbol-function 'message)
                 (lambda (fmt &rest args) (push (apply #'format fmt args) said))))
        (wait-for-mail-group-a #'ignore "nnmaildir+gmail:emacs")
        (mail-load-run-waiters))
      (expect (car said) :to-equal "emacs did not load"))))

(describe "wait-for-mail-loads-a"
  (it "searches at once when nothing loads"
    (load-tests--with-state ()
      (expect (wait-for-mail-loads-a (lambda (&rest args) args) 'query) :to-equal '(query))))

  (it "searches once the loads are done, in the buffer it was asked from"
    (load-tests--with-state ((mail-load-running (list "nnmaildir+gmail:archive"))
                             (searched nil))
      (with-temp-buffer
        (let ((asked-in (current-buffer)))
          (expect (wait-for-mail-loads-a (lambda (query)
                                           (push (list query (current-buffer)) searched))
                                         'query)
                  :to-be nil)
          (expect searched :to-be nil)
          (expect (seq-take (car mail-load-waiters) 2) :to-equal '(search "for the search"))
          (with-temp-buffer
            (setq mail-load-running nil)
            (mail-load-run-waiters))
          (expect searched :to-equal (list (list 'query asked-in))))))))

(describe "wait-for-mail-load"
  (it "lets a second wait of the same kind replace the first"
    (load-tests--with-state ((ran nil))
      (setq mail-load-queue (list "nnmaildir+gmail:inbox"))
      (wait-for-mail-load 'open "to open a" #'mail-load-idle-for-tests (lambda () (push 'a ran)))
      (wait-for-mail-load 'open "to open b" #'mail-load-idle-for-tests (lambda () (push 'b ran)))
      (setq mail-load-queue nil)
      (mail-load-run-waiters)
      (expect ran :to-equal '(b))))

  (it "says what waits and how far the load got"
    (load-tests--with-state ((said nil))
      (let ((buffer (generate-new-buffer " *load-tests table*")))
        (with-current-buffer buffer
          (insert (make-string 100 ?x))
          (goto-char 41))
        (setq mail-load-job (make-mail-load-job :group "nnmaildir+gmail:archive" :buffer buffer))
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (push (apply #'format fmt args) said))))
          (wait-for-mail-load 'search "for the search" #'ignore #'ignore))
        (expect said :to-equal '("Loading archive (40%) for the search..."))))))

(defun mail-load-idle-for-tests ()
  "Non-nil when no group loads."
  (not (mail-load-busy-p)))

(describe "refuse-unloaded-mail-group-a"
  (it "passes a request for a group nnmaildir holds"
    (load-tests--with-state ()
      (load-tests--server "inbox")
      (expect (refuse-unloaded-mail-group-a (lambda (&rest args) args) "inbox" "gmail" t)
              :to-equal '("inbox" "gmail" t))))

  (it "refuses a group still loading, says why and loads it first"
    (load-tests--with-state ((asked nil))
      (let ((server (load-tests--server)))
        (cl-letf (((symbol-function 'load-mail-groups)
                   (lambda (groups &optional first) (push (list groups first) asked))))
          (expect (refuse-unloaded-mail-group-a (lambda (&rest _) t) "emacs" "gmail") :to-be nil))
        (expect asked :to-equal '((("nnmaildir+gmail:emacs") t)))
        (expect (nnmaildir--srv-error server) :to-equal "emacs is still loading")
        ;; where a failed move looks for the reason
        (expect (nnheader-get-report-string 'nnmaildir) :to-equal "emacs is still loading")))))

(describe "load-all-mail-groups"
  (it "loads the inbox first, then the routine groups, the rest, and All Mail last"
    (load-tests--with-state ((gnus-activate-level 3)
                             (asked nil))
      (dolist (spec '(("nnmaildir+gmail:archive" 4) ("nnmaildir+gmail:emacs" 4)
                      ("nnmaildir+gmail:sent" 3) ("nnatom+www.example.org/feed:feed" 4)
                      ("nnmaildir+gmail:inbox" 3)))
        (puthash (car spec) (list nil (gnus-info-make (car spec) (cadr spec) nil nil nil))
                 gnus-newsrc-hashtb))
      (let ((gnus-group-list '("nnmaildir+gmail:archive" "nnmaildir+gmail:emacs"
                               "nnmaildir+gmail:sent" "nnatom+www.example.org/feed:feed"
                               "nnmaildir+gmail:inbox")))
        (cl-letf (((symbol-function 'load-mail-groups) (lambda (groups) (push groups asked))))
          (load-all-mail-groups)))
      (expect (car asked)
              :to-equal '("nnmaildir+gmail:inbox" "nnmaildir+gmail:sent"
                          "nnmaildir+gmail:emacs" "nnmaildir+gmail:archive")))))

(describe "load-unloaded-mail-groups"
  (it "reads each maildir group nnmaildir lacks and nothing reads"
    (load-tests--with-state ((asked nil)
                             (mail-load-queue (list "nnmaildir+gmail:job"))
                             (gnus-group-list '("nnmaildir+gmail:inbox" "nnmaildir+gmail:job"
                                                "nnmaildir+gmail:new-label"
                                                "nnatom+www.example.org/feed:feed")))
      (load-tests--server "inbox")
      (cl-letf (((symbol-function 'load-mail-groups) (lambda (groups) (push groups asked))))
        (load-unloaded-mail-groups))
      (expect asked :to-equal '(("nnmaildir+gmail:new-label"))))))

(describe "forget-mail-group"
  (it "drops the group from nnmaildir's server, the loads waiting and the saved tables"
    (load-tests--with-state ((mail-table-directory
                              (file-name-as-directory (make-temp-file "load-tests-tables" t))))
      (unwind-protect
          (let* ((server (load-tests--server "gone" "kept"))
                 (table (mail-table-file mail-table-directory "nnmaildir+gmail:gone"))
                 (kept (mail-table-file mail-table-directory "nnmaildir+gmail:kept"))
                 (buffer (generate-new-buffer " *load-tests table*")))
            (setf (nnmaildir--srv-curgrp server) (gethash "gone" (nnmaildir--srv-groups server)))
            (make-directory (file-name-directory table) t)
            (write-region "" nil table)
            (write-region "" nil kept)
            (setq mail-load-queue (list "nnmaildir+gmail:gone" "nnmaildir+gmail:kept")
                  mail-load-tables (list (cons "nnmaildir+gmail:gone" table)
                                         (cons "nnmaildir+gmail:kept" kept))
                  mail-load-job (make-mail-load-job :group "nnmaildir+gmail:gone" :buffer buffer))
            (forget-mail-group "nnmaildir+gmail:gone")
            (expect (hash-table-keys (nnmaildir--srv-groups server)) :to-equal '("kept"))
            (expect (nnmaildir--srv-curgrp server) :to-be nil)
            (expect mail-load-queue :to-equal '("nnmaildir+gmail:kept"))
            (expect (mapcar #'car mail-load-tables) :to-equal '("nnmaildir+gmail:kept"))
            (expect (list mail-load-job (buffer-live-p buffer)) :to-equal '(nil nil))
            (expect (list (file-exists-p table) (file-exists-p kept)) :to-equal '(nil t)))
        (delete-directory mail-table-directory t))))
  (it "keeps the server's current group when another group goes"
    (load-tests--with-state ((mail-table-directory
                              (file-name-as-directory (make-temp-file "load-tests-tables" t))))
      (unwind-protect
          (let* ((server (load-tests--server "gone" "kept"))
                 (current (gethash "kept" (nnmaildir--srv-groups server))))
            (setf (nnmaildir--srv-curgrp server) current)
            (forget-mail-group "nnmaildir+gmail:gone")
            (expect (nnmaildir--srv-curgrp server) :to-be current))
        (delete-directory mail-table-directory t)))))

(describe "stop-mail-load"
  (it "drops every load, the batch and the work waiting"
    (load-tests--with-state ((mail-load-process (start-process "load-tests" nil "sleep" "10"))
                             (mail-load-queue (list "nnmaildir+gmail:inbox"))
                             (mail-load-tables (list (cons "nnmaildir+gmail:sent" "/t")))
                             (mail-load-waiters (list (list 'open "x" #'ignore #'ignore))))
      (let ((process mail-load-process))
        (stop-mail-load)
        (expect (process-live-p process) :to-be nil)
        (expect (list mail-load-process mail-load-queue mail-load-tables mail-load-waiters)
                :to-equal '(nil nil nil nil)))))

  (it "cancels the apply timer, drops the table being applied and gives back the GC threshold"
    (load-tests--with-state ((mail-load-timer (run-with-timer 60 nil #'ignore))
                             (buffer (generate-new-buffer " *load-tests table*"))
                             (mail-load-running (list "nnmaildir+gmail:inbox"))
                             (mail-load-gc-threshold 800000)
                             (gc-cons-threshold (* 128 1024 1024)))
      (let ((timer mail-load-timer))
        (setq mail-load-job (make-mail-load-job :group "nnmaildir+gmail:inbox" :buffer buffer))
        (stop-mail-load)
        (expect (memq timer timer-list) :to-be nil)
        (expect (buffer-live-p buffer) :to-be nil)
        (expect gc-cons-threshold :to-equal 800000)
        (expect (list mail-load-running mail-load-job mail-load-timer mail-load-gc-threshold)
                :to-equal '(nil nil nil nil))))))

;;; More of the queue, the batch and the apply turns

(defun load-tests--job (store tables)
  "Open the session's server over STORE and begin applying a fresh table of its inbox."
  (let ((file (load-tests--table store tables)))
    (load-tests--open store)
    (setq mail-load-job (mail-load-begin "nnmaildir+gmail:inbox" file))))

(defun load-tests--mail-table-buffers ()
  "Live table buffers the apply turns made."
  (seq-filter (lambda (buffer) (string-prefix-p " *mail-table*" (buffer-name buffer)))
              (buffer-list)))

(describe "mail-load-filter log"
  (it "appends each line at the end of the batch's log, wherever point is"
    (let* ((buffer (generate-new-buffer " *load-tests log*"))
           (process (make-pipe-process :name "load-tests" :buffer buffer :noquery t)))
      (unwind-protect
          (load-tests--with-state ()
            (with-current-buffer buffer
              (insert "earlier\n")
              (goto-char (point-min)))
            (mail-load-filter process "one\ntw")
            (mail-load-filter process "o\n")
            (expect (with-current-buffer buffer (buffer-string)) :to-equal "earlier\none\ntwo\n"))
        (delete-process process)
        (kill-buffer buffer))))

  (it "logs and acts the same however the output is cut into reads"
    (let ((output (concat "Loading nnmaildir...\n"
                          "(mail-load loaded \"nnmaildir+gmail:inbox\" \"/t/inbox\")\n"
                          "(mail-load failed \"nnmaildir+gmail:sent\" \"gone\")\n"
                          "done\n")))
      (tc/checking "filter cuts" (:num-tests 50 :max-size 20)
          [cuts (gen/list (gen/choose 0 (length output)))]
        (let* ((buffer (generate-new-buffer " *load-tests log*"))
               (process (make-pipe-process :name "load-tests" :buffer buffer :noquery t))
               (cuts (seq-uniq (sort (append cuts (list 0 (length output))) #'<))))
          (unwind-protect
              (load-tests--with-state ((mail-load-process process)
                                       (mail-load-running (list "nnmaildir+gmail:inbox"
                                                                "nnmaildir+gmail:sent")))
                (cl-letf (((symbol-function 'message) #'ignore))
                  (seq-mapn (lambda (from to) (mail-load-filter process (substring output from to)))
                            cuts (cdr cuts)))
                (expect (with-current-buffer buffer (buffer-string)) :to-equal output)
                (expect mail-load-tables :to-equal '(("nnmaildir+gmail:inbox" . "/t/inbox")))
                (expect mail-load-running :to-be nil))
            (delete-process process)
            (kill-buffer buffer)))))))

(describe "mail-load-note"
  (it "drops the table being applied when a newer one of its group comes, and schedules a turn"
    (load-tests--with-state ((buffer (generate-new-buffer " *load-tests table*")))
      (setq mail-load-job (make-mail-load-job :group "nnmaildir+gmail:inbox" :buffer buffer))
      (mail-load-note '(loaded "nnmaildir+gmail:inbox" "/new"))
      (expect mail-load-job :to-be nil)
      (expect (buffer-live-p buffer) :to-be nil)
      (expect mail-load-tables :to-equal '(("nnmaildir+gmail:inbox" . "/new")))
      (expect (timerp mail-load-timer) :to-be t))))

(describe "mail-load-sentinel more"
  (it "reports the groups an ended batch never read, starts the next and schedules a turn"
    (load-tests--with-state ((mail-load-process (start-process "load-tests" nil "true"))
                             (mail-load-running (list "nnmaildir+gmail:inbox"))
                             (mail-load-queue (list "nnmaildir+gmail:sent"))
                             (root (make-temp-file "load-tests" t))
                             (mail-load-directory (expand-file-name "batch/" root))
                             (said nil))
      (unwind-protect
          (let ((process mail-load-process))
            (accept-process-output-until (lambda () (not (process-live-p process))) 10)
            (cl-letf (((symbol-function 'message)
                       (lambda (fmt &rest args) (push (apply #'format fmt args) said)))
                      ((symbol-function 'gnus-alive-p) (lambda () t))
                      ((symbol-function 'make-process) (lambda (&rest _) 'next))
                      ((symbol-function 'process-send-eof) #'ignore))
              (mail-load-sentinel process "finished\n"))
            (expect said :to-equal '("Could not read nnmaildir+gmail:inbox: finished"))
            (expect (list mail-load-process mail-load-running) :to-equal '(next ("nnmaildir+gmail:sent")))
            (expect (timerp mail-load-timer) :to-be t))
        (delete-directory root t))))

  (it "ignores the end of a batch it no longer runs"
    (load-tests--with-state ((process (start-process "load-tests" nil "true"))
                             (mail-load-process 'other)
                             (mail-load-running (list "nnmaildir+gmail:inbox"))
                             (said nil))
      (accept-process-output-until (lambda () (not (process-live-p process))) 10)
      (cl-letf (((symbol-function 'message) (lambda (&rest args) (push args said))))
        (mail-load-sentinel process "finished\n"))
      (expect said :to-be nil)
      (expect (list mail-load-process mail-load-running)
              :to-equal '(other ("nnmaildir+gmail:inbox"))))))

(describe "mail-load-schedule"
  (it "asks for a turn at once, and only when none is due"
    (load-tests--with-state ((asked nil))
      (cl-letf (((symbol-function 'run-with-timer)
                 (lambda (&rest args) (push args asked) (timer-create))))
        (mail-load-schedule)
        (let ((timer mail-load-timer))
          (expect (timerp timer) :to-be t)
          (mail-load-schedule)
          (expect mail-load-timer :to-be timer))
        (expect asked :to-equal '((0 nil mail-load-step)))))))

(describe "mail-load-begin"
  (it "reads the table header into a unibyte buffer on the open server, running no buffer hooks"
    (load-tests--with-state ((store (load-tests--store 2))
                             (tables (make-temp-file "load-tests-tables" t))
                             (checked nil)
                             (hooked nil))
      (unwind-protect
          (let ((file (load-tests--table store tables))
                (server (load-tests--open store)))
            (cl-letf (((symbol-function 'gnus-check-server) (lambda (&rest args) (push args checked))))
              (let ((buffer-list-update-hook (list (lambda () (push t hooked)))))
                (setq mail-load-job (mail-load-begin "nnmaildir+gmail:inbox" file))))
            (expect checked :to-be nil)
            (expect hooked :to-be nil)
            (expect (mail-load-job-server mail-load-job) :to-be server)
            (expect (nnmaildir--grp-name (mail-load-job-grp mail-load-job)) :to-equal "inbox")
            (expect (plist-get (mail-load-job-header mail-load-job) :count) :to-equal 2)
            (expect (buffer-local-value 'enable-multibyte-characters
                                        (mail-load-job-buffer mail-load-job))
                    :to-be nil))
        (delete-directory store t)
        (delete-directory tables t)))))

(describe "mail-load-rows"
  (it "adds a hundred rows a pass, passes until the deadline, and says when all are in"
    (load-tests--with-state ((store (load-tests--store 250))
                             (tables (make-temp-file "load-tests-tables" t)))
      (unwind-protect
          (let ((job (load-tests--job store tables)))
            (cl-letf (((symbol-function 'float-time) (lambda (&optional _) 100.0)))
              (expect (mail-load-rows job 100.0) :to-be nil))
            (expect (length (mail-load-job-nlist job)) :to-equal 100)
            (expect (mail-load-rows job (+ (float-time) 600)) :to-be t)
            (expect (length (mail-load-job-nlist job)) :to-equal 250))
        (delete-directory store t)
        (delete-directory tables t)))))

(describe "mail-table-fresh-p"
  (it "holds while cur/ keeps the time the table header recorded"
    (let* ((dir (file-name-as-directory (make-temp-file "load-tests-dir" t)))
           (cur (expand-file-name "cur" dir)))
      (unwind-protect
          (progn
            (make-directory cur)
            (let ((time (file-attribute-modification-time (file-attributes cur))))
              (expect (mail-table-fresh-p dir (list :cur time)) :to-be-truthy)
              (expect (mail-table-fresh-p dir (list :cur (time-add time 1))) :to-be nil)))
        (delete-directory dir t)))))

(describe "mail-load-finish"
  (it "keeps what the session's group learned since, takes the table's marks and stays current"
    (load-tests--with-state ((store (load-tests--store 2))
                             (tables (make-temp-file "load-tests-tables" t))
                             (calls nil))
      (unwind-protect
          (let* ((file (load-tests--table store tables))
                 (server (load-tests--open store))
                 (info (load-tests--info "nnmaildir+gmail:inbox"))
                 (curdir (expand-file-name "inbox/cur/" store))
                 (table (mail-load-read-table file (expand-file-name "inbox/.nnmaildir/num/" store)))
                 (old (mail-load-table-group "inbox" table))
                 (unread (car (directory-files curdir nil ":2,\\'")))
                 (prefix (string-remove-suffix ":2," unread)))
            (puthash "inbox" old (nnmaildir--srv-groups server))
            (setf (nnmaildir--srv-curgrp server) old)
            (setf (gnus-info-read info) '((1 . 100)))
            ;; the session flagged a message after the batch read the folder
            (setf (nnmaildir--art-suffix (gethash prefix (nnmaildir--grp-flist old))) ":2,F")
            (rename-file (concat curdir unread) (concat curdir prefix ":2,F"))
            (set-file-times curdir (plist-get (car table) :cur))
            (mail-load-note (list 'loaded "nnmaildir+gmail:inbox" file))
            (load-tests--with-gnus-stubs calls
              (load-tests--apply-all))
            (let ((loaded (gethash "inbox" (nnmaildir--srv-groups server))))
              (expect loaded :not :to-be old)
              (expect (nnmaildir--srv-curgrp server) :to-be loaded)
              (expect (nnmaildir--art-suffix (gethash prefix (nnmaildir--grp-flist loaded)))
                      :to-equal ":2,F")
              (expect (hash-table-count (nnmaildir--grp-mmth loaded)) :to-be-greater-than 0))
            (expect (gnus-info-read info) :not :to-equal '((1 . 100)))
            (expect mail-load-queue :to-be nil))
        (delete-directory store t)
        (delete-directory tables t)))))

(describe "mail-load-step turns"
  (it "forgets its own timer and asks an idle collection once nothing waits"
    (load-tests--with-state ((mail-load-timer (timer-create))
                             (idle nil))
      (cl-letf (((symbol-function 'run-with-idle-timer) (lambda (&rest args) (push args idle))))
        (mail-load-step))
      (expect mail-load-timer :to-be nil)
      (expect idle :to-equal '((1 nil mail-load-collect)))))

  (it "works a whole slice, then asks the next turn at once"
    (load-tests--with-state ((store (load-tests--store 3))
                             (tables (make-temp-file "load-tests-tables" t))
                             (mail-load-slice 60)
                             (asked nil))
      (unwind-protect
          (let ((file (load-tests--table store tables)))
            (load-tests--open store)
            (mail-load-note (list 'loaded "nnmaildir+gmail:inbox" file))
            (cancel-timer mail-load-timer)
            (setq mail-load-timer nil)
            (cl-letf (((symbol-function 'run-with-timer)
                       (lambda (&rest args) (push args asked) (timer-create))))
              (mail-load-step))
            ;; the rows are in; the finish takes a turn of its own
            (expect (mail-load-job-ready mail-load-job) :to-be t)
            (expect asked :to-equal '((0 nil mail-load-step))))
        (delete-directory store t)
        (delete-directory tables t))))

  (it "stops at the deadline, and waits a little while keys are pending"
    (load-tests--with-state ((store (load-tests--store 3))
                             (tables (make-temp-file "load-tests-tables" t))
                             (mail-load-slice 0)
                             (asked nil))
      (unwind-protect
          (let ((file (load-tests--table store tables)))
            (load-tests--open store)
            (setq mail-load-tables (list (cons "nnmaildir+gmail:inbox" file)))
            (cl-letf (((symbol-function 'float-time) (lambda (&optional _) 100.0))
                      ((symbol-function 'run-with-timer)
                       (lambda (&rest args) (push args asked) (timer-create))))
              (mail-load-step)
              (expect (mail-load-job-ready mail-load-job) :to-be nil)
              (setq mail-load-timer nil)
              (cl-letf (((symbol-function 'input-pending-p) (lambda (&rest _) t)))
                (mail-load-step)))
            (expect (mail-load-job-ready mail-load-job) :to-be nil)
            (expect asked :to-equal '((0.05 nil mail-load-step) (0 nil mail-load-step))))
        (delete-directory store t)
        (delete-directory tables t))))

  (it "drops a table it cannot read, saying so"
    (load-tests--with-state ((store (load-tests--store 3))
                             (tables (make-temp-file "load-tests-tables" t))
                             (before (load-tests--mail-table-buffers))
                             (said nil)
                             (calls nil))
      (unwind-protect
          (let ((file (load-tests--table store tables)))
            (load-tests--open store)
            (write-region ")\n" nil file 'append 'silent)
            (setq mail-load-tables (list (cons "nnmaildir+gmail:inbox" file)))
            (cl-letf (((symbol-function 'message)
                       (lambda (fmt &rest args) (push (apply #'format fmt args) said))))
              ;; the turn that reads the table also meets the bad row
              (let ((mail-load-slice 60))
                (mail-load-step)))
            (expect (length said) :to-equal 1)
            (expect (car said) :to-match "\\`Could not apply a mail table: Invalid read syntax")
            (expect mail-load-job :to-be nil)
            (expect (seq-difference (load-tests--mail-table-buffers) before) :to-be nil))
        (delete-directory store t)
        (delete-directory tables t))))

  (it "runs the work whose loads are done and says what the rest waits for"
    (load-tests--with-state ((ran nil)
                             (said nil))
      (setq mail-load-waiters (list (list 'open "to open a" (lambda () t) (lambda () (push 'a ran)))
                                    (list 'search "for the search" #'ignore #'ignore)))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (push (apply #'format fmt args) said)))
                ((symbol-function 'run-with-idle-timer) #'ignore))
        (mail-load-step))
      (expect ran :to-equal '(a))
      (expect said :to-equal '("Loading the mail for the search...")))))

(describe "mail-load-hold-gc"
  (it "raises the threshold to 128 MB once, keeping the one it found"
    (load-tests--with-state ((gc-cons-threshold 800000))
      (mail-load-hold-gc)
      (expect gc-cons-threshold :to-equal 134217728)
      (setq gc-cons-threshold 900000)
      (mail-load-hold-gc)
      (expect mail-load-gc-threshold :to-equal 800000))))

(describe "mail-load-collect"
  (it "gives back the threshold and collects only once the loads raised it and are done"
    (load-tests--with-state ((gc-cons-threshold 900000)
                             (collected 0))
      (cl-letf (((symbol-function 'garbage-collect) (lambda () (cl-incf collected))))
        (mail-load-collect)
        (expect (list gc-cons-threshold collected) :to-equal '(900000 0))
        (setq mail-load-gc-threshold 800000
              mail-load-tables (list (cons "nnmaildir+gmail:inbox" "/t")))
        (mail-load-collect)
        (expect (list gc-cons-threshold collected) :to-equal '(900000 0))
        (setq mail-load-tables nil)
        (mail-load-collect)
        (expect (list gc-cons-threshold mail-load-gc-threshold collected)
                :to-equal '(800000 nil 1))))))

(describe "mail-load-status"
  (it "names the folder the batch reads, or the mail"
    (load-tests--with-state ()
      (expect (mail-load-status) :to-equal "the mail")
      (setq mail-load-running (list "nnmaildir+gmail:archive" "nnmaildir+gmail:sent"))
      (expect (mail-load-status) :to-equal "archive (reading its folder)"))))

(describe "mail-load-progress"
  (it "speaks after more than a quarter second, unlogged, and notes when"
    (load-tests--with-state ((said nil)
                             (now 100.25))
      (setq mail-load-waiters (list (list 'search "for the search" #'ignore #'ignore))
            mail-load-said-at 100.0)
      (cl-letf (((symbol-function 'float-time) (lambda (&optional _) now))
                ((symbol-function 'message)
                 (lambda (fmt &rest args) (push (list message-log-max (apply #'format fmt args)) said))))
        (mail-load-progress)
        (expect said :to-be nil)
        (setq now 100.5)
        (mail-load-progress))
      (expect said :to-equal '((nil "Loading the mail for the search...")))
      (expect mail-load-said-at :to-equal 100.5))))

;;; What the batch hands the session

(defun load-tests--time-p (value)
  "Non-nil when VALUE is a Lisp time other than nil."
  (and (consp value) (ignore-errors (time-convert value 'list))))

(defun load-tests--mark-time-p (value)
  "Non-nil when VALUE is a (MARK . TIME) of a table header."
  (and (symbolp (car-safe value)) (load-tests--time-p (cdr value))))

(s/def :mail-table/version natnump)
(s/def :mail-table/num-dir integerp)
(s/def :mail-table/new load-tests--time-p)
(s/def :mail-table/cur load-tests--time-p)
(s/def :mail-table/count natnump)
(s/def :mail-table/cache natnump)
(s/def :mail-table/read listp)
(s/def :mail-table/marks (s/coll-of consp))
(s/def :mail-table/mmth (s/coll-of load-tests--mark-time-p))
(s/def :mail-table/header
  (s/keys :req-un [:mail-table/version :mail-table/num-dir :mail-table/new :mail-table/cur
                   :mail-table/count :mail-table/cache :mail-table/read :mail-table/marks
                   :mail-table/mmth]))
(s/def :mail-table/row (s/cat :num natnump :prefix stringp :suffix stringp :msgid stringp))
(s/def :mail-load/report
  (s/or :loaded (s/cat :tag '(loaded) :group stringp :file stringp)
        :unchanged (s/cat :tag '(unchanged) :group stringp)
        :failed (s/cat :tag '(failed) :group stringp :reason stringp)))

(describe "the batch's tables and reports"
  (it "writes a header and rows of the shape the apply turns read"
    (load-tests--with-state ((store (load-tests--store 3))
                             (tables (make-temp-file "load-tests-tables" t)))
      (unwind-protect
          (progn
            (with-temp-buffer
              (insert-file-contents-literally (load-tests--table store tables))
              (let ((header (read (current-buffer))))
                (expect header :to-conform-to :mail-table/header)
                (expect (plist-get header :count) :to-equal 3)
                (expect (plist-get header :mmth) :not :to-be nil))
              (dotimes (_ 3)
                (expect (read (current-buffer)) :to-conform-to :mail-table/row))))
        (delete-directory store t)
        (delete-directory tables t))))

  (it "reports each group in a form the filter reads back"
    (let (said)
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (push (apply #'format fmt args) said))))
        (mail-load-report 'loaded "nnmaildir+gmail:inbox" "/t/inbox")
        (mail-load-report 'unchanged "nnmaildir+gmail:sent")
        (mail-load-report 'failed "nnmaildir+gmail:job" "No such directory"))
      (dolist (line said)
        (expect line :to-match "\\`(mail-load ")
        (expect (cdr (car (read-from-string line))) :to-conform-to :mail-load/report)))))

(describe "gnus-shown-p"
  (it "holds while the selected window shows a Gnus buffer"
    (let ((buffer (generate-new-buffer " *load-tests summary*")))
      (unwind-protect
          (save-window-excursion
            (set-window-buffer (selected-window) buffer)
            (expect (gnus-shown-p) :to-be nil)
            (with-current-buffer buffer
              (setq major-mode 'gnus-summary-mode))
            (expect (gnus-shown-p) :to-be-truthy))
        (kill-buffer buffer)))))

;;; load-tests.el ends here

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
