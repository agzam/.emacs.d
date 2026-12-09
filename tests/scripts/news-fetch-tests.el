;;; tests/scripts/news-fetch-tests.el --- news fetch specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'spec-test)
(require 'test-check)

(load-module-file "scripts/news-fetch.el")

(defvar news-fetch-tests--script
  (expand-file-name "scripts/news-fetch.el" test-config-root)
  "The script a child Emacs runs.")

;;; A stand-in NNTP server, answering from this Emacs

(defvar news-fetch-tests--posts nil
  "Posts of gmane.test on the stand-in, each (NUMBER ID DAYS-AGO REFERENCES BODY).")

(defvar news-fetch-tests--by-id nil
  "Posts the stand-in finds only by Message-ID, shaped like `news-fetch-tests--posts'.")

(defvar news-fetch-tests--log nil
  "Commands the stand-in received, newest first.")

(defvar news-fetch-tests--broken nil
  "Command the stand-in answers with a fault.")

(defvar news-fetch-tests--now nil
  "Clock reading the stand-in's dates count back from; nil means now.
Read once per spec, so a served article and the copy a spec expects carry
the same Date header even when a second ticks over between them.")

(defun news-fetch-tests--date (days-ago)
  "Date header value DAYS-AGO days before `news-fetch-tests--now'."
  (format-time-string "%a, %d %b %Y %H:%M:%S +0000"
                      (time-subtract news-fetch-tests--now (* days-ago 86400)) t))

(defun news-fetch-tests--text (post)
  "The article of POST, lines ending in CRLF as NNTP sends them."
  (pcase-let ((`(,number ,id ,days ,references ,body) post))
    (concat "From: Ann <ann@example.com>\r\n"
            "Newsgroups: gmane.test\r\n"
            "Subject: post " (number-to-string number) "\r\n"
            "Date: " (news-fetch-tests--date days) "\r\n"
            "Message-ID: " id "\r\n"
            (if references (concat "References: " references "\r\n") "")
            "\r\n"
            (or body "body\r\n"))))

(defun news-fetch-tests--range ()
  "(LOW . HIGH) of gmane.test on the stand-in."
  (let ((numbers (mapcar #'car news-fetch-tests--posts)))
    (cons (apply #'min numbers) (apply #'max numbers))))

(defun news-fetch-tests--over (range)
  "The stand-in's answer to OVER RANGE."
  (pcase-let* ((`(,from ,to) (mapcar #'string-to-number (split-string range "-")))
               (posts (seq-filter (lambda (post) (<= from (car post) to))
                                  news-fetch-tests--posts)))
    (if (null posts)
        "423 No articles in that range\r\n"
      (concat "224 Overview information follows\r\n"
              (mapconcat (pcase-lambda (`(,number ,id ,days ,references))
                           (format "%d\tpost %d\tAnn <ann@example.com>\t%s\t%s\t%s\t100\t1\r\n"
                                   number number (news-fetch-tests--date days) id
                                   (or references "")))
                         posts "")
              ".\r\n"))))

(defun news-fetch-tests--article (spec)
  "The stand-in's answer to ARTICLE SPEC, a number or a Message-ID."
  (if-let* ((post (if (string-prefix-p "<" spec)
                      (seq-find (lambda (post) (equal (nth 1 post) spec))
                                (append news-fetch-tests--posts news-fetch-tests--by-id))
                    (assq (string-to-number spec) news-fetch-tests--posts))))
      (concat (format "220 %d %s\r\n" (car post) (nth 1 post))
              (replace-regexp-in-string "^\\." ".." (news-fetch-tests--text post))
              ".\r\n")
    (if (string-prefix-p "<" spec)
        "430 No such article\r\n"
      "423 No such article number\r\n")))

(defun news-fetch-tests--malformed-p (spec)
  "Non-nil when SPEC is a Message-ID INN rejects: two @, or over 250 long."
  (and (string-prefix-p "<" spec)
       (or (string-match-p "@.*@" spec) (< 250 (length spec)))))

(defun news-fetch-tests--answer (line)
  "The stand-in's answer to command LINE."
  (push line news-fetch-tests--log)
  (pcase-let ((`(,command . ,args) (split-string line " ")))
    (cond
     ((equal command news-fetch-tests--broken) "503 program fault\r\n")
     ((equal command "CAPABILITIES")
      "101 Capability list:\r\nVERSION 2\r\nREADER\r\nOVER\r\n.\r\n")
     ((equal command "MODE") "201 stand-in, no posting\r\n")
     ((equal command "GROUP")
      (if (equal (car args) "gmane.test")
          (pcase-let ((`(,low . ,high) (news-fetch-tests--range)))
            (format "211 %d %d %d gmane.test\r\n" (length news-fetch-tests--posts) low high))
        "411 No such group\r\n"))
     ((equal command "OVER") (news-fetch-tests--over (car args)))
     ((and (equal command "ARTICLE") (news-fetch-tests--malformed-p (car args)))
      "501 Syntax error in message-ID\r\n")
     ((equal command "ARTICLE") (news-fetch-tests--article (car args)))
     ((equal command "LIST")
      (concat "215 Newsgroups follow\r\n"
              "gmane.test 0000000009 0000000001 y\r\n"
              "gmane.other 0000000005 0000000003 m\r\n"
              ".\r\n"))
     ((equal command "QUIT") "205 Bye\r\n")
     (t "500 What?\r\n"))))

(defun news-fetch-tests--filter (process string)
  "Answer every whole command line STRING completes on PROCESS."
  (let ((pending (concat (process-get process 'pending) string)))
    (while (string-match "\r\n" pending)
      (let ((line (substring pending 0 (match-beginning 0))))
        (setq pending (substring pending (match-end 0)))
        (process-send-string process (news-fetch-tests--answer line))))
    (process-put process 'pending pending)))

(defun news-fetch-tests--serve ()
  "Start the stand-in on a free local port and return its process."
  (make-network-process :name "nntp stand-in" :server t :host "127.0.0.1" :service t
                        :family 'ipv4 :coding 'binary :noquery t
                        :filter #'news-fetch-tests--filter
                        :log (lambda (_server client _message)
                               (process-send-string client "200 stand-in ready\r\n"))))

(defmacro news-fetch-tests--with-server (&rest body)
  "Run BODY with the stand-in serving, a store holding gmane.test, and a group list.
BODY sees `store', `active' and `port'."
  (declare (indent 0))
  `(let* ((server (news-fetch-tests--serve))
          (port (process-contact server :service))
          (store (file-name-as-directory (make-temp-file "news-store" t)))
          (active (expand-file-name "active" (make-temp-file "news-cache" t)))
          (news-fetch-tests--log nil)
          (news-fetch-tests--broken nil)
          (news-fetch-tests--now (current-time)))
     (ignore port active)
     (make-directory (expand-file-name "gmane.test" store))
     (unwind-protect (progn ,@body)
       (delete-process server)
       (delete-directory store t)
       (delete-directory (file-name-directory active) t))))

(defun news-fetch-tests--run (store active port)
  "Fetch STORE's groups from the stand-in at PORT, saving the group list in ACTIVE."
  (news-fetch-run store active "127.0.0.1" port))

(defun news-fetch-tests--main (sandbox store active port)
  "Run the script on STORE and ACTIVE against the stand-in at PORT, under SANDBOX.
Return (EXIT-STATUS . OUTPUT)."
  (let* ((output (generate-new-buffer " *news-fetch-main*"))
         (process
          (make-process
           :name "news-fetch-main" :buffer output :noquery t
           :command (list (expand-file-name invocation-name invocation-directory)
                          "-Q" "--batch" "--init-directory" sandbox
                          "-l" news-fetch-tests--script
                          "--eval" (format "(news-fetch-main %S %S %S %d)"
                                           store active "127.0.0.1" port)))))
    (unwind-protect
        (progn
          ;; a wait on a process, not a sequence: the stand-in answers
          ;; from this Emacs while it waits
          (with-timeout (60)
            (while (process-live-p process)
              (accept-process-output nil 0.05)))
          (cons (process-exit-status process)
                (with-current-buffer output (buffer-string))))
      (kill-buffer output))))

(defun news-fetch-tests--files (store)
  "gmane.test's message files under STORE, by subject, as (SUBJECT . FLAGS)."
  (let ((cur (expand-file-name "gmane.test/cur" store)))
    (sort (mapcar (lambda (file)
                    (cons (with-temp-buffer
                            (insert-file-contents (expand-file-name file cur))
                            (mail-fetch-field "Subject"))
                          (cadr (split-string file ":"))))
                  (directory-files cur nil "\\`[^.]"))
          (lambda (a b) (string< (car a) (car b))))))

(defun news-fetch-tests--overviews (store)
  "Number of overview files gmane.test holds under STORE."
  (length (directory-files (expand-file-name "gmane.test/.nnmaildir/nov" store)
                           nil "\\`[^.]")))

(defun news-fetch-tests--by-number (store)
  "Subjects of gmane.test's posts under STORE, in article number order."
  (let ((nov (expand-file-name "gmane.test/.nnmaildir/nov" store)))
    (mapcar #'cdr
            (sort (mapcar (lambda (prefix)
                            ;; nnmaildir's overview: [1 NUMBER MESSAGE-ID [FIELDS ...]]
                            (let ((entry (with-temp-buffer
                                           (insert-file-contents (expand-file-name prefix nov))
                                           (read (current-buffer)))))
                              (cons (aref entry 1)
                                    (car (split-string (aref (aref entry 3) 0) "\t")))))
                          (directory-files nov nil "\\`[^.]"))
                  #'car-less-than-car))))

(defun news-fetch-tests--sent (command)
  "Arguments of each COMMAND the stand-in received, oldest first."
  (seq-keep (lambda (line)
              (when (string-prefix-p (concat command " ") line)
                (substring line (1+ (length command)))))
            (reverse news-fetch-tests--log)))

(defconst news-fetch-tests--year
  '((1 "<p1@test>" 400 nil nil)
    (2 "<p2@test>" 300 nil nil)
    (3 "<p3@test>" 10 nil nil)
    (4 "<p4@test>" 2 "<p3@test>" nil))
  "gmane.test over a year and a half: one post too old, one of this week.")

;;; Specs

(describe "the stand-in's clock"
  ;; a served article and the copy a spec expects are built moments apart
  (it "dates articles from one clock reading"
    (let ((news-fetch-tests--now (encode-time '(0 0 0 1 1 2020 nil nil t))))
      (expect (news-fetch-tests--date 0) :to-equal "Wed, 01 Jan 2020 00:00:00 +0000")
      (expect (news-fetch-tests--date 1) :to-equal "Tue, 31 Dec 2019 00:00:00 +0000")))

  (it "takes that reading when the stand-in starts"
    (news-fetch-tests--with-server
      (expect news-fetch-tests--now :not :to-be nil))))

(describe "news-fetch-run"
  (it "fetches a year back, leaves the last week unread and builds every overview"
    (let ((news-fetch-tests--posts news-fetch-tests--year)
          (news-fetch-tests--by-id nil)
          ;; two per chunk, so the walk back takes three requests
          (news-fetch-chunk 2))
      (news-fetch-tests--with-server
        (let ((rows (news-fetch-tests--run store active port)))
          (expect (mapcar (lambda (row) (seq-take row 3)) rows)
                  :to-equal '(("gmane.test" 3 0))))
        (expect (news-fetch-tests--files store)
                :to-equal '(("post 2" . "2,S") ("post 3" . "2,S") ("post 4" . "2,")))
        (expect (news-fetch-tests--overviews store) :to-equal 3)
        (expect (news-fetch-read-mark store "gmane.test") :to-equal 4)
        ;; the post older than a year was never downloaded
        (expect (news-fetch-tests--sent "ARTICLE") :to-equal '("2" "3" "4")))))

  (it "marks each batch read as it lands, so a run cut short leaves none unread"
    (let ((news-fetch-tests--posts news-fetch-tests--year)
          (news-fetch-tests--by-id nil)
          (news-fetch-batch 1)
          marked)
      (news-fetch-tests--with-server
        (advice-add 'nnmaildir-request-set-mark :before
                    (lambda (_group actions &rest _) (push (caar actions) marked))
                    '((name . news-fetch-tests)))
        (unwind-protect
            (news-fetch-tests--run store active port)
          (advice-remove 'nnmaildir-request-set-mark 'news-fetch-tests))
        ;; posts 2 and 3 are the old ones, each a batch of its own
        (expect (length marked) :to-equal 2))))

  (it "never makes every disk sync after a delivery"
    ;; each later write would wait for it: 114 ms a post instead of 8
    (let ((news-fetch-tests--posts news-fetch-tests--year)
          (news-fetch-tests--by-id nil))
      (spy-on 'unix-sync)
      (news-fetch-tests--with-server
        (news-fetch-tests--run store active port)
        (expect (length (news-fetch-tests--files store)) :to-equal 3))
      (expect 'unix-sync :not :to-have-been-called)))

  (it "fetches only what came after the saved mark, unread"
    (let ((news-fetch-tests--posts news-fetch-tests--year)
          (news-fetch-tests--by-id nil))
      (news-fetch-tests--with-server
        (news-fetch-tests--run store active port)
        (setq news-fetch-tests--log nil)
        (let ((news-fetch-tests--posts
               (append news-fetch-tests--year '((5 "<p5@test>" 20 nil nil)))))
          (expect (seq-take (car (news-fetch-tests--run store active port)) 3)
                  :to-equal '("gmane.test" 1 0))
          (expect (news-fetch-tests--sent "OVER") :to-equal '("5-5"))
          (expect (news-fetch-tests--sent "ARTICLE") :to-equal '("5")))
        ;; a late post is new all the same
        (expect (cdr (assoc "post 5" (news-fetch-tests--files store))) :to-equal "2,")
        (expect (news-fetch-read-mark store "gmane.test") :to-equal 5))))

  (it "brings older posts that new ones refer to, read, and only once"
    (let ((news-fetch-tests--posts news-fetch-tests--year)
          (news-fetch-tests--by-id '((77 "<root@test>" 500 nil nil))))
      (news-fetch-tests--with-server
        (news-fetch-tests--run store active port)
        (let ((news-fetch-tests--posts
               (append news-fetch-tests--year
                       '((5 "<p5@test>" 1 "<root@test> <p3@test> <gone@test>" nil)))))
          (expect (seq-take (car (news-fetch-tests--run store active port)) 3)
                  :to-equal '("gmane.test" 1 1))
          ;; p3 is in the folder; the server lacks gone
          (expect (seq-filter (lambda (spec) (string-prefix-p "<" spec))
                              (news-fetch-tests--sent "ARTICLE"))
                  :to-equal '("<root@test>" "<gone@test>"))
          (expect (cdr (assoc "post 77" (news-fetch-tests--files store))) :to-equal "2,S")
          (setq news-fetch-tests--log nil)
          (expect (seq-take (car (news-fetch-tests--run store active port)) 3)
                  :to-equal '("gmane.test" 0 0))
          (expect (news-fetch-tests--sent "ARTICLE") :to-be nil)))))

  (it "asks for no malformed Message-ID, whose answer would stall the requests around it"
    ;; nntp.el's pipelined requests never count the 501 it gets
    (let* ((long (concat "<" (make-string 250 ?x) "@test>"))
           (news-fetch-tests--posts
            `((1 "<p1@test>" 1 ,(concat "<root@test> <87x.fsf@ann@example.com> " long) nil)))
           (news-fetch-tests--by-id '((77 "<root@test>" 500 nil nil))))
      (news-fetch-tests--with-server
        (expect (seq-take (car (with-timeout (10 (error "The fetch stalled"))
                                 (news-fetch-tests--run store active port)))
                          3)
                :to-equal '("gmane.test" 1 1))
        (expect (seq-filter (lambda (spec) (string-prefix-p "<" spec))
                            (news-fetch-tests--sent "ARTICLE"))
                :to-equal '("<root@test>")))))

  (it "brings the parents of posts a run cut short delivered"
    ;; its posts landed, their parents did not, and it saved no mark
    (let ((news-fetch-tests--posts '((1 "<p1@test>" 2 "<root@test>" nil)))
          (news-fetch-tests--by-id nil))
      (news-fetch-tests--with-server
        (news-fetch-tests--run store active port)
        (delete-file (news-fetch-mark-path store "gmane.test"))
        (let ((news-fetch-tests--by-id '((77 "<root@test>" 500 nil nil))))
          (expect (seq-take (car (news-fetch-tests--run store active port)) 3)
                  :to-equal '("gmane.test" 0 1)))
        (expect (cdr (assoc "post 77" (news-fetch-tests--files store))) :to-equal "2,S"))))

  (it "numbers the posts that others refer to first, so the newest number highest"
    ;; an entry shows a group's highest numbers as its newest posts
    (let ((news-fetch-tests--posts
           (append news-fetch-tests--year '((5 "<p5@test>" 1 "<root@test>" nil))))
          (news-fetch-tests--by-id '((77 "<root@test>" 500 nil nil))))
      (news-fetch-tests--with-server
        (news-fetch-tests--run store active port)
        (expect (news-fetch-tests--by-number store)
                :to-equal '("post 77" "post 2" "post 3" "post 4" "post 5")))))

  (it "fetches no post the folder holds, even without a mark"
    ;; a lost mark, or a server that renumbered the group
    (let ((news-fetch-tests--posts news-fetch-tests--year)
          (news-fetch-tests--by-id nil))
      (news-fetch-tests--with-server
        (news-fetch-tests--run store active port)
        (news-fetch-save-mark store "gmane.test" 1000)
        (setq news-fetch-tests--log nil)
        (expect (seq-take (car (news-fetch-tests--run store active port)) 3)
                :to-equal '("gmane.test" 0 0))
        (expect (news-fetch-tests--sent "ARTICLE") :to-be nil)
        (expect (length (news-fetch-tests--files store)) :to-equal 3)
        (expect (news-fetch-read-mark store "gmane.test") :to-equal 4))))

  (it "lets a renewed certificate through and still verifies it"
    ;; a batch Emacs cannot accept the key of a renewed certificate
    (let ((news-fetch-tests--posts news-fetch-tests--year)
          (news-fetch-tests--by-id nil)
          checks)
      (news-fetch-tests--with-server
        (advice-add 'nntp-open-server :before
                    (lambda (&rest _)
                      (setq checks (mapcar #'car network-security-protocol-checks)))
                    '((name . news-fetch-tests)))
        (unwind-protect
            (news-fetch-tests--run store active port)
          (advice-remove 'nntp-open-server 'news-fetch-tests)))
      (expect checks :not :to-contain 'same-cert)
      (expect checks :to-contain 'verify-cert)
      (expect (assq 'same-cert network-security-protocol-checks) :to-be-truthy)))

  (it "keeps the mark where it was when the server fails"
    (let ((news-fetch-tests--posts news-fetch-tests--year)
          (news-fetch-tests--by-id nil))
      (news-fetch-tests--with-server
        (setq news-fetch-tests--broken "OVER")
        (let ((row (car (news-fetch-tests--run store active port))))
          (expect (seq-take row 2) :to-equal '("gmane.test" error))
          (expect (nth 2 row) :to-match "503"))
        (expect (news-fetch-read-mark store "gmane.test") :to-be nil)
        (expect (news-fetch-tests--files store) :to-be nil))))

  (it "keeps dot-stuffed lines and non-ASCII bytes as the poster wrote them"
    (let* ((body (concat ".starts with a dot\r\n..two dots\r\ncaf\303\251\r\n"))
           (news-fetch-tests--posts `((1 "<p1@test>" 1 nil ,body)))
           (news-fetch-tests--by-id nil))
      (news-fetch-tests--with-server
        (news-fetch-tests--run store active port)
        (let ((cur (expand-file-name "gmane.test/cur" store)))
          (expect (with-temp-buffer
                    (set-buffer-multibyte nil)
                    (insert-file-contents-literally (car (directory-files cur t "\\`[^.]")))
                    (buffer-string))
                  :to-equal (encode-coding-string
                             (string-replace "\r\n" "\n"
                                             (news-fetch-tests--text (car news-fetch-tests--posts)))
                             'raw-text))))))

  (it "saves the server's group list, then asks for it again only once it is a day old"
    (let ((news-fetch-tests--posts news-fetch-tests--year)
          (news-fetch-tests--by-id nil))
      (news-fetch-tests--with-server
        (news-fetch-tests--run store active port)
        (expect (with-temp-buffer
                  (insert-file-contents active)
                  (buffer-string))
                :to-equal (concat "gmane.test 0000000009 0000000001 y\n"
                                  "gmane.other 0000000005 0000000003 m\n"))
        (setq news-fetch-tests--log nil)
        (news-fetch-tests--run store active port)
        (expect (member "LIST" news-fetch-tests--log) :to-be nil)
        (set-file-times active (time-subtract nil (1+ news-fetch-active-age)))
        (news-fetch-tests--run store active port)
        (expect (member "LIST" news-fetch-tests--log) :to-be-truthy))))

  (it "fetches every folder of the store and reports a group the server lacks"
    (let ((news-fetch-tests--posts news-fetch-tests--year)
          (news-fetch-tests--by-id nil))
      (news-fetch-tests--with-server
        (make-directory (expand-file-name "gmane.gone" store))
        (let ((rows (news-fetch-tests--run store active port)))
          (expect (mapcar #'car rows) :to-equal '("gmane.gone" "gmane.test"))
          (expect (seq-take (car rows) 2) :to-equal '("gmane.gone" error))
          (expect (nth 1 (cadr rows)) :to-equal 3))))))

(describe "news-fetch-main"
  (it "runs as a program, reports each group and exits 0"
    (let ((news-fetch-tests--posts news-fetch-tests--year)
          (news-fetch-tests--by-id nil))
      (news-fetch-tests--with-server
        (let ((sandbox (make-temp-file "news-fetch-init" t)))
          (unwind-protect
              (pcase-let ((`(,status . ,output)
                           (news-fetch-tests--main sandbox store active port)))
                (expect status :to-equal 0)
                (expect output :to-match "^gmane.test: 3 new, 0 older for replies")
                (expect (length (news-fetch-tests--files store)) :to-equal 3))
            (delete-directory sandbox t))))))

  (it "says why the security manager refused the connection"
    ;; in batch it refuses without a word, and nntp reports nothing
    (assume (gnutls-available-p) "without GnuTLS no connection meets nsm")
    (news-fetch-tests--with-server
      (let ((sandbox (make-temp-file "news-fetch-init" t)))
        ;; a fingerprint on record makes the plain stand-in look like a
        ;; server whose STARTTLS was stripped
        (with-temp-file (expand-file-name (file-name-nondirectory nsm-settings-file) sandbox)
          (prin1 `((:id ,(nsm-id "127.0.0.1" port) :fingerprints ("sha1:00") :conditions nil))
                 (current-buffer)))
        (unwind-protect
            (pcase-let ((`(,status . ,output)
                         (news-fetch-tests--main sandbox store active port)))
              (expect status :to-equal 1)
              (expect output :to-match
                      "^news-fetch: The connection to 127.0.0.1:[0-9]+ used to be an encrypted"))
          (delete-directory sandbox t)))))

  (it "exits 1 when the server cannot be reached"
    (let* ((store (file-name-as-directory (make-temp-file "news-store" t)))
           (sandbox (make-temp-file "news-fetch-init" t))
           ;; a port that was free a moment ago
           (port (let ((probe (make-network-process :name "port" :server t :host "127.0.0.1"
                                                    :service t :family 'ipv4)))
                   (prog1 (process-contact probe :service)
                     (delete-process probe))))
           (output (generate-new-buffer " *news-fetch-main*")))
      (make-directory (expand-file-name "gmane.test" store))
      (unwind-protect
          (let ((status (call-process (expand-file-name invocation-name invocation-directory)
                                      nil output nil
                                      "-Q" "--batch" "--init-directory" sandbox
                                      "-l" news-fetch-tests--script
                                      "--eval" (format "(news-fetch-main %S %S %S %d)"
                                                       store (expand-file-name "active" sandbox)
                                                       "127.0.0.1" port))))
            (expect status :to-equal 1)
            (expect (with-current-buffer output (buffer-string))
                    :to-match "news-fetch: No connection to 127.0.0.1"))
        (kill-buffer output)
        (delete-directory store t)
        (delete-directory sandbox t)))))

;;; More cases and properties

(s/def :news-fetch/overview-fields
  (s/cat :number natnump :time (s/nilable numberp) :id stringp :references (s/nilable stringp)))
;; s/cat generates vectors; the code reads lists
(s/def :news-fetch/overview-row
  (s/with-gen :news-fetch/overview-fields
              (lambda () (gen/fmap (lambda (row) (append row nil))
                                   (s/gen :news-fetch/overview-fields)))))
(s/def :news-fetch/overview (s/coll-of :news-fetch/overview-row :kind listp))
(s/def :news-fetch/result
  (s/or :fetched (s/cat :group stringp :new natnump :older natnump :seconds numberp)
        :failed (s/cat :group stringp :error '(error) :message stringp)))
(s/def :news-fetch/results (s/coll-of :news-fetch/result))

(s/fdef news-fetch-references
  :args (s/cat :rows :news-fetch/overview)
  :ret (s/coll-of stringp)
  :fn (lambda (%)
        (let ((rows (plist-get (plist-get % :args) :rows)))
          (seq-every-p (lambda (id)
                         ;; :args holds the rows conformed, as plists
                         (seq-some (lambda (row)
                                     (string-search id (or (if (keywordp (car row))
                                                               (plist-get row :references)
                                                             (nth 3 row))
                                                           "")))
                                   rows))
                       (plist-get % :ret)))))

(defun news-fetch-tests--slurp (file)
  "FILE's text."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(defmacro news-fetch-tests--with-store (&rest body)
  "Run BODY with `store', a temp store holding an empty gmane.test folder."
  (declare (indent 0))
  `(let ((store (file-name-as-directory (file-truename (make-temp-file "news-store" t)))))
     (make-directory (expand-file-name "gmane.test" store))
     (unwind-protect (progn ,@body)
       (delete-directory store t))))

(defmacro news-fetch-tests--with-nntp (text report &rest body)
  "Run BODY with nntp answering TEXT, or failing with REPORT when TEXT is nil.
BODY sees `waits', the wait regexps the requests passed, newest first."
  (declare (indent 2))
  `(let ((buffer (generate-new-buffer " *nntp-stub*"))
         (waits nil))
     (unwind-protect
         (cl-letf (((symbol-function 'nntp-send-command-and-decode)
                    (lambda (wait &rest _)
                      (push wait waits)
                      (when ,text
                        (with-current-buffer buffer (erase-buffer) (insert ,text))
                        t)))
                   ((symbol-function 'nnheader-get-report) (lambda (_) ,report)))
           (let ((nntp-server-buffer buffer))
             (ignore waits)
             ,@body))
       (kill-buffer buffer))))

(describe "news-fetch marks, more"
  (it "keeps the mark in the group's .nnmaildir folder"
    (expect (news-fetch-mark-path "/store/" "gmane.test")
            :to-equal "/store/gmane.test/.nnmaildir/news-fetched"))

  (it "reads back every positive mark it saved"
    (news-fetch-tests--with-store
      (tc/checking "mark round trip" (:num-tests 50) [n (gen/choose 1 100000000)]
        (news-fetch-save-mark store "gmane.test" n)
        (expect (news-fetch-read-mark store "gmane.test") :to-equal n))))

  (it "reads a mark of 0 as none and a mark of 1 as 1"
    (news-fetch-tests--with-store
      (news-fetch-save-mark store "gmane.test" 0)
      (expect (news-fetch-read-mark store "gmane.test") :to-be nil)
      (news-fetch-save-mark store "gmane.test" 1)
      (expect (news-fetch-read-mark store "gmane.test") :to-equal 1)))

  (it "creates the group's .nnmaildir on the first save"
    (news-fetch-tests--with-store
      (news-fetch-save-mark store "gmane.test" 5)
      (expect (news-fetch-read-mark store "gmane.test") :to-equal 5)))

  (it "overwrites a .part file a crashed save left behind"
    (news-fetch-tests--with-store
      (let ((part (concat (news-fetch-mark-path store "gmane.test") ".part")))
        (make-directory (file-name-directory part) t)
        (write-region "999" nil part nil 'silent)
        (news-fetch-save-mark store "gmane.test" 5)
        (expect (news-fetch-read-mark store "gmane.test") :to-equal 5)))))

(defun news-fetch-tests--over-line (row)
  "An OVER line for ROW, (NUMBER TIME LOCAL REFERENCES); a nil TIME gets a bad date."
  (pcase-let ((`(,number ,time ,local ,references) row))
    (format "%d\tsubject\tAnn <ann@example.com>\t%s\t<%s@test>\t%s\t100\t1"
            number
            (if time (format-time-string "%a, %d %b %Y %H:%M:%S +0000" time t) "not a date")
            local references)))

(defconst news-fetch-tests--over-rows
  (gen/list (gen/fmap (lambda (row) (append row nil))
                      (gen/tuple (gen/choose 1 1000000)
                                 (gen/one-of [(gen/return nil) (gen/choose 0 2000000000)])
                                 (gen/not-empty gen/string-alphanumeric)
                                 gen/string-alphanumeric)))
  "Generator of (NUMBER TIME LOCAL REFERENCES) overview rows.")

(describe "news-fetch-overview"
  (it "parses back every row the server sends, and skips lines that are no row"
    (tc/checking "overview round trip" (:num-tests 60 :max-size 15) [rows news-fetch-tests--over-rows]
      (news-fetch-tests--with-nntp
          (concat "224 Overview information follows\n"
                  "x7\tnot\ta\tnumbered\trow\there\n"
                  (mapconcat (lambda (row) (concat (news-fetch-tests--over-line row) "\n")) rows "")
                  "7\ttoo\tfew\tfields\n")
          nil
        (let ((parsed (news-fetch-overview 1 1000000)))
          (expect parsed :to-conform-to :news-fetch/overview)
          (expect parsed
                  :to-equal (mapcar (pcase-lambda (`(,number ,time ,local ,references))
                                      (list number (and time (float time))
                                            (format "<%s@test>" local) references))
                                    rows))))))

  (it "parses a row of exactly six fields"
    (news-fetch-tests--with-nntp "3\ts\tf\tnot a date\t<a@test>\t<b@test>\n" nil
      (expect (news-fetch-overview 3 3) :to-equal '((3 nil "<a@test>" "<b@test>")))))

  (it "waits for the dot line that ends the answer"
    (news-fetch-tests--with-nntp "" nil
      (news-fetch-overview 1 2)
      (expect (string-match-p (car waits) "1\tx\r\n.\r\n") :to-be-truthy)
      (expect (string-match-p (car waits) "1\tx\n.\n") :to-be-truthy)
      (expect (string-match-p (car waits) "1\tx\r\n") :to-be nil)))

  (it "answers nothing for a range with no article"
    (news-fetch-tests--with-nntp nil "423 No articles in that range"
      (expect (news-fetch-overview 1 2) :to-be nil)))

  (it "signals when the connection is lost, so the mark skips no post"
    (news-fetch-tests--with-nntp nil ""
      (expect (news-fetch-overview 1 2) :to-throw 'error))))

(defun news-fetch-tests--chunked (from to chunk)
  "Overview requests `news-fetch-rows' makes for FROM..TO by CHUNK, and its rows."
  (let (requests)
    (cl-letf (((symbol-function 'news-fetch-overview)
               (lambda (a b) (push (list a b) requests) (mapcar #'list (number-sequence a b)))))
      (let* ((news-fetch-chunk chunk)
             (rows (news-fetch-rows from to)))
        (list (reverse requests) rows)))))

(describe "news-fetch-rows"
  (it "covers the range in requests of a chunk each, oldest first"
    (tc/checking "chunked range" (:num-tests 100)
                 [from (gen/choose 1 50) len (gen/choose 0 30) chunk (gen/choose 1 7)]
      (pcase-let* ((to (+ from len -1))
                   (`(,requests ,rows) (news-fetch-tests--chunked from to chunk)))
        (expect (mapcar #'car rows) :to-equal (number-sequence from to))
        (expect (length requests) :to-equal (ceiling len (float chunk)))
        (cl-loop for (a b) in requests
                 for prev-end = (1- from) then end
                 for end = b
                 do (expect a :to-equal (1+ prev-end))
                 do (expect (- b a -1) :to-be-less-than (1+ chunk)))
        (when requests
          (expect (cadr (car (last requests))) :to-equal to))))))

(defun news-fetch-tests--walk (times chunk)
  "Walk back over articles 1.. dated TIMES (offsets from cutoff 0) by CHUNK.
Return (REQUESTS ROWS), the overview requests newest first in walk order."
  (let (requests)
    (cl-letf (((symbol-function 'news-fetch-overview)
               (lambda (a b)
                 (push (list a b) requests)
                 (mapcar (lambda (n) (list n (nth (1- n) times) "<x@test>" nil))
                         (number-sequence a b)))))
      (let* ((news-fetch-chunk chunk)
             (rows (news-fetch-recent-rows 1 (length times) 0)))
        (list (reverse requests) rows)))))

(defun news-fetch-tests--older-count (times a b)
  "How many of articles A..B, dated TIMES, are older than cutoff 0."
  (seq-count (lambda (n) (let ((time (nth (1- n) times))) (and time (< time 0))))
             (number-sequence a b)))

(describe "news-fetch-recent-rows"
  (it "walks back by chunks until one is mostly old, and keeps what is not old"
    (tc/checking "walk back" (:num-tests 100 :max-size 30)
                 [times (gen/not-empty
                         (gen/list (gen/one-of [(gen/return nil) (gen/choose -50 50)])))
                  chunk (gen/choose 1 6)]
      (pcase-let ((`(,requests ,rows) (news-fetch-tests--walk times chunk)))
        (cl-loop for (a b) in requests
                 for prev-start = (1+ (length times)) then start
                 for start = a
                 do (expect b :to-equal (1- prev-start))
                 do (expect (- b a -1) :to-equal (if (= a 1) (min chunk b) chunk)))
        (cl-loop for ((a b) . more) on requests
                 for older = (news-fetch-tests--older-count times a b)
                 for len = (- b a -1)
                 do (if more
                        (expect (* 2 older) :not :to-be-greater-than len)
                      (expect (or (= a 1) (< len (* 2 older))) :to-be-truthy)))
        (let ((visited (apply #'append (mapcar (pcase-lambda (`(,a ,b)) (number-sequence a b))
                                               requests))))
          (expect (mapcar #'car rows)
                  :to-equal (seq-filter (lambda (n)
                                          (let ((time (nth (1- n) times)))
                                            (not (and time (< time 0)))))
                                        (sort visited #'<)))))))

  (it "walks on past a chunk that is only half old"
    (pcase-let ((`(,requests ,rows) (news-fetch-tests--walk '(-10 10 -10 10) 2)))
      (expect requests :to-equal '((3 4) (1 2)))
      (expect (mapcar #'car rows) :to-equal '(2 4))))

  (it "counts a post dated at the cutoff as recent"
    (pcase-let ((`(,_requests ,rows) (news-fetch-tests--walk '(10 10 0 -10) 2)))
      (expect (mapcar #'car rows) :to-equal '(1 2 3)))))

(defconst news-fetch-tests--reference
  (let ((local (gen/fmap (lambda (atoms) (string-join atoms "."))
                         (gen/vector (gen/not-empty gen/string-alphanumeric) 1 3))))
    (gen/frequency
     [[8 (gen/fmap (lambda (parts) (cons (format "<%s@%s>" (aref parts 0) (aref parts 1)) t))
                   (gen/tuple local local))]
      [2 (gen/fmap (lambda (parts) (cons (apply #'format "<%s@%s@%s>" (append parts nil)) nil))
                   (gen/tuple local local local))]
      [1 (gen/fmap (lambda (n) (cons (format "<%s@test>" (make-string n ?x)) (<= (+ n 7) 250)))
                   (gen/choose 236 250))]]))
  "Generator of (MESSAGE-ID . WELL-FORMED-AND-SHORT-P).")

(describe "news-fetch-references"
  (it "names each well-formed Message-ID of 250 or fewer characters once, in order"
    (tc/checking "references" (:num-tests 100 :max-size 10)
                 [refs (gen/list (gen/list news-fetch-tests--reference))
                  separator (gen/elements '(" " "\t" ", " " ,"))]
      (let ((rows (seq-map-indexed
                   (lambda (ids i)
                     (list i nil (format "<row%d@test>" i)
                           (and ids (mapconcat #'car ids separator))))
                   refs)))
        (expect (news-fetch-references rows)
                :to-equal (seq-uniq (seq-keep (lambda (id) (and (cdr id) (car id)))
                                              (apply #'append refs)))))))

  (it "keeps a Message-ID of 250 characters and drops one of 251"
    (let ((at-limit (format "<%s@test>" (make-string 243 ?a)))
          (over (format "<%s@test>" (make-string 244 ?b))))
      (expect (length at-limit) :to-equal 250)
      (expect (news-fetch-references `((1 nil "<r@test>" ,(concat over " " at-limit))))
              :to-equal (list at-limit))))

  (it "meets its contract on any rows"
    (stest/checking 'news-fetch-references '(:spec-test-check/opts (:num-tests 100)))))

(describe "news-fetch-active"
  (it "reads the range of the selected group"
    (news-fetch-tests--with-nntp nil nil
      (cl-letf (((symbol-function 'nntp-request-group) (lambda (&rest _) t)))
        (with-current-buffer nntp-server-buffer (insert "211 3 1 9 gmane.test\n"))
        (expect (news-fetch-active "gmane.test" "news") :to-equal '(1 . 9)))))

  (it "says it cannot read an answer that is no range"
    (news-fetch-tests--with-nntp nil nil
      (cl-letf (((symbol-function 'nntp-request-group) (lambda (&rest _) t)))
        (with-current-buffer nntp-server-buffer (insert "999 what\n"))
        (expect (news-fetch-active "gmane.test" "news")
                :to-throw 'error '("Unreadable answer to GROUP gmane.test: 999 what\n"))))))

(describe "news-fetch-group"
  (it "dates the walk back and the unread posts from the start of the fetch"
    (let ((real-float-time (symbol-function 'float-time))
          (unread-after (- 1e9 (* 7 86400)))
          cutoff deliveries saved)
      (cl-letf (((symbol-function 'float-time)
                 (lambda (&optional time) (if time (funcall real-float-time time) 1e9)))
                ((symbol-function 'news-fetch-scan)
                 (lambda (&rest _)
                   (let ((known (make-hash-table :test #'equal)))
                     (puthash "<known@test>" t known)
                     known)))
                ((symbol-function 'news-fetch-active) (lambda (&rest _) '(1 . 10)))
                ((symbol-function 'news-fetch-read-mark) #'ignore)
                ((symbol-function 'news-fetch-recent-rows)
                 (lambda (_low _high at)
                   (setq cutoff at)
                   `((5 ,unread-after "<a@test>" nil)
                     (6 ,(1- unread-after) "<b@test>" nil)
                     (7 nil "<c@test>" nil)
                     (8 1e9 "<known@test>" nil))))
                ((symbol-function 'news-fetch-deliver)
                 (lambda (articles _group _address &optional read)
                   (push (list articles read) deliveries)
                   (length articles)))
                ((symbol-function 'news-fetch-save-mark)
                 (lambda (_store _group number) (setq saved number))))
        (expect (news-fetch-group "/store/" "gmane.test" "news")
                :to-equal '("gmane.test" 3 0 0.0)))
      (expect cutoff :to-equal (- 1e9 (* 365 86400)))
      (expect (reverse deliveries) :to-equal '((nil t) ((6) t) ((5 7) nil)))
      (expect saved :to-equal 10))))

(describe "news-fetch-save-active"
  (it "saves the list into a folder not there yet, over an old list and a stale .part"
    (news-fetch-tests--with-store
      (news-fetch-tests--with-nntp nil nil
        (cl-letf (((symbol-function 'nntp-request-list) (lambda (&rest _) t)))
          (with-current-buffer nntp-server-buffer (insert "gmane.test 9 1 y\n"))
          (let ((file (expand-file-name "cache/active" store)))
            (news-fetch-save-active file "news")
            (expect (news-fetch-tests--slurp file) :to-equal "gmane.test 9 1 y\n")
            (write-region "junk" nil (concat file ".part") nil 'silent)
            (with-current-buffer nntp-server-buffer (insert "gmane.other 5 3 m\n"))
            (news-fetch-save-active file "news")
            (expect (news-fetch-tests--slurp file)
                    :to-equal "gmane.test 9 1 y\ngmane.other 5 3 m\n"))))))

  (it "signals when the server sends no list"
    (news-fetch-tests--with-nntp nil "503 program fault"
      (cl-letf (((symbol-function 'nntp-request-list) #'ignore))
        (expect (news-fetch-save-active "/nowhere/active" "news")
                :to-throw 'error '("No group list from news: 503 program fault"))))))

(describe "news-fetch-run, more"
  (it "reports a failed group list in a row of its own, and says goodbye to the server"
    (let ((news-fetch-tests--posts news-fetch-tests--year)
          (news-fetch-tests--by-id nil))
      (news-fetch-tests--with-server
        (setq news-fetch-tests--broken "LIST")
        (let ((rows (news-fetch-tests--run store active port)))
          (expect rows :to-conform-to :news-fetch/results)
          (expect (mapcar (lambda (row) (seq-take row 2)) rows)
                  :to-equal '(("gmane.test" 3) ("group list" error)))
          (expect (nth 2 (cadr rows)) :to-match "503"))
        (expect (accept-process-output-until
                 (lambda () (member "QUIT" news-fetch-tests--log)))
                :to-be-truthy)))))

(defun news-fetch-tests--call-main (run)
  "Call `news-fetch-main' with RUN as `news-fetch-run' and Emacs's exits stubbed.
Return (:code :messages :timers :advices :args)."
  (let (messages timers advices args)
    (cl-letf (((symbol-function 'news-fetch-run)
               (lambda (&rest call) (setq args call) (funcall run)))
              ((symbol-function 'run-at-time) (lambda (&rest call) (push call timers) nil))
              ((symbol-function 'advice-add) (lambda (&rest call) (push call advices)))
              ((symbol-function 'message)
               (lambda (fmt &rest rest) (push (apply #'format fmt rest) messages)))
              ((symbol-function 'kill-emacs)
               (lambda (&optional code &rest _) (throw 'news-fetch-tests--exit code))))
      (let ((code (catch 'news-fetch-tests--exit
                    (news-fetch-main "/store/" "/active" "news.example" 119)
                    'returned)))
        (list :code code :messages (reverse messages) :timers timers
              :advices advices :args args)))))

(describe "news-fetch-main, in this Emacs"
  (it "reports each group and exits 0"
    (let ((result (news-fetch-tests--call-main (lambda () '(("gmane.test" 3 1 2.3))))))
      (expect (plist-get result :code) :to-equal 0)
      (expect (plist-get result :messages)
              :to-equal '("gmane.test: 3 new, 1 older for replies, 2.3 s"))
      (expect (plist-get result :args) :to-equal '("/store/" "/active" "news.example" 119))))

  (it "reports a failed group and exits 1"
    (let ((result (news-fetch-tests--call-main
                   (lambda () '(("gmane.gone" error "No group") ("gmane.test" 0 0 0.1))))))
      (expect (plist-get result :code) :to-equal 1)
      (expect (plist-get result :messages)
              :to-equal '("gmane.gone: No group" "gmane.test: 0 new, 0 older for replies, 0.1 s"))))

  (it "exits 1 with the reason when the run signals"
    (let ((result (news-fetch-tests--call-main (lambda () (error "No connection")))))
      (expect (plist-get result :code) :to-equal 1)
      (expect (plist-get result :messages) :to-equal '("news-fetch: No connection"))))

  (it "arms a one-shot watchdog that exits 2, and reports nsm's refusals"
    (let* ((result (news-fetch-tests--call-main (lambda () nil)))
           (timer (car (plist-get result :timers)))
           messages)
      (expect (plist-get result :advices)
              :to-equal '((nsm-query :before news-fetch-report-refusal-a)))
      (expect (seq-take timer 2) :to-equal (list news-fetch-watchdog nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest rest) (push (apply #'format fmt rest) messages)))
                ((symbol-function 'kill-emacs)
                 (lambda (&optional code &rest _) (throw 'news-fetch-tests--exit code))))
        (expect (catch 'news-fetch-tests--exit (funcall (nth 2 timer))) :to-equal 2))
      (expect messages :to-equal (list (format "news-fetch: no end after %d s" news-fetch-watchdog))))))

(describe "news-fetch-report-refusal-a"
  (it "prints the question nsm would have asked"
    (let (messages)
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest rest) (push (apply #'format fmt rest) messages))))
        (news-fetch-report-refusal-a "host" 119 nil nil nil "The certificate changed"))
      (expect messages :to-equal '("news-fetch: The certificate changed")))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:

;;; news-fetch-tests.el ends here
