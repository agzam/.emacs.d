;;; tests/scripts/mail-load-tests.el --- batch group reading specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'spec-test)
(require 'test-check)

(load-module-file "scripts/mail-load.el")

(s/def :mail-table/version (lambda (%) (eql % mail-table-version)))
(s/def :mail-table/num-dir natnump)
(s/def :mail-table/new (lambda (%) (ignore-errors (time-convert % 'list))))
(s/def :mail-table/cur (lambda (%) (ignore-errors (time-convert % 'list))))
(s/def :mail-table/count natnump)
(s/def :mail-table/cache natnump)
(s/def :mail-table/read listp)
(s/def :mail-table/marks (s/coll-of consp))
(s/def :mail-table/mmth (s/coll-of consp))
(s/def :mail-table/header
       (s/keys :req-un [:mail-table/version :mail-table/num-dir :mail-table/new :mail-table/cur
                        :mail-table/count :mail-table/cache :mail-table/read :mail-table/marks
                        :mail-table/mmth]))
(s/def :mail-table/row (s/cat :num natnump :prefix stringp :suffix stringp :msgid stringp))

(defconst mail-load-tests--text-gen
  (gen/fmap (lambda (parts) (apply #'concat parts))
            (gen/list (gen/elements '("a" "Z" "1" "." "<" "@" ">" " " "\"" "\\" "\n" ")" "é" "日"))))
  "Strings with the characters a table must survive: quotes, newlines, non-ASCII.")

(defun mail-load-tests--table-group (rows)
  "nnmaildir group \"inbox\" built from ROWS, each (NUMBER PREFIX SUFFIX MESSAGE-ID)."
  (mail-load-table-group "inbox" (cons (list :count (length rows) :cache (+ 16 (length rows))
                                             :new 0 :cur 0)
                                       rows)))

(defun mail-load-tests--nlist-rows (group)
  "GROUP's number list as table rows, highest number first."
  (mapcar (lambda (entry)
            (let ((article (cdr entry)))
              (list (car entry) (nnmaildir--art-prefix article)
                    (nnmaildir--art-suffix article) (nnmaildir--art-msgid article))))
          (nnmaildir--grp-nlist group)))

(defconst mail-load-tests--group "nnmaildir+gmail:inbox")

(defun mail-load-tests--store (count)
  "Temp maildir store whose inbox holds COUNT messages; returns its path.
The odd ones are read in cur/, the even ones new in new/."
  (let ((store (file-name-as-directory (make-temp-file "mail-load" t))))
    (dolist (sub '("cur" "new" "tmp"))
      (make-directory (expand-file-name (concat "inbox/" sub) store) t))
    (dotimes (i count)
      (mail-load-tests--write store i))
    store))

(defun mail-load-tests--write (store i &optional flags)
  "Write message I into STORE's inbox, in cur/ with FLAGS, or in new/ by I."
  (with-temp-file (expand-file-name
                   (cond (flags (format "inbox/cur/170000000%d.%d.fixture:2,%s" i i flags))
                         ((cl-oddp i) (format "inbox/cur/170000000%d.%d.fixture:2,S" i i))
                         (t (format "inbox/new/170000000%d.%d.fixture" i i)))
                   store)
    (insert "From: Ann <ann@example.com>\n"
            "Subject: message " (number-to-string i) "\n"
            "Date: Mon, 21 Sep 2026 10:00:00 +0000\n"
            "Message-ID: <" (number-to-string i) "@fixture.example>\n\n"
            "body\n")))

(defun mail-load-tests--cur (store i)
  "Current file of message I in STORE's inbox."
  (car (directory-files (expand-file-name "inbox/cur" store) t
                        (format "\\`170000000%d\\.%d\\." i i))))

(defmacro mail-load-tests--with-store (bindings &rest body)
  "Run BODY with BINDINGS, then drop the store, the tables and nnmaildir's servers.
BINDINGS binds STORE and TABLES among others."
  (declare (indent 1))
  `(let* ((gnus-newsrc-hashtb (gnus-make-hashtable))
          (gnus-verbose 0)
          (nnmaildir--servers nil)
          (nnmaildir--cur-server nil)
          ,@bindings)
     (unwind-protect (progn ,@body)
       (delete-directory store t)
       (delete-directory tables t))))

(defun mail-load-tests--read (tables)
  "The inbox table under TABLES as (HEADER . ROWS)."
  (with-temp-buffer
    (insert-file-contents-literally (mail-table-file tables mail-load-tests--group))
    (goto-char (point-min))
    (let ((header (read (current-buffer))) rows)
      (while (progn (skip-chars-forward "\n") (not (eobp)))
        (push (read (current-buffer)) rows))
      (cons header (nreverse rows)))))

(defun mail-load-tests--forget ()
  "Drop every server the batch opened, as a fresh batch Emacs starts."
  (setq nnmaildir--servers nil
        nnmaildir--cur-server nil))

(describe "mail-table-group-parts"
  (it "splits a group into its server and name"
    (expect (mail-table-group-parts "nnmaildir+news:gmane.emacs.devel")
            :to-equal '("news" . "gmane.emacs.devel")))
  (it "refuses a group of another back end"
    (expect (mail-table-group-parts "nntp+news.gmane.io:gmane.emacs.devel") :to-throw)))

(describe "mail-load-group"
  (it "saves each message's number, file name, flags and Message-ID, lowest number first"
    (mail-load-tests--with-store ((store (mail-load-tests--store 3))
                                  (tables (make-temp-file "mail-tables" t)))
      (let* ((file (mail-load-group tables mail-load-tests--group store nil))
             (table (mail-load-tests--read tables))
             (rows (cdr table)))
        (expect file :to-equal (mail-table-file tables mail-load-tests--group))
        (expect (length (seq-uniq (mapcar #'car rows))) :to-equal 3)
        (expect (mapcar #'car rows) :to-equal (sort (mapcar #'car rows) #'<))
        ;; the scan moved new/ into cur/, and each name is the file's now
        (expect (sort (mapcar (lambda (row) (concat (nth 1 row) (nth 2 row))) rows) #'string<)
                :to-equal (directory-files (expand-file-name "inbox/cur" store) nil "\\`[^.]"))
        (expect (sort (mapcar (lambda (row) (nth 3 row)) rows) #'string<)
                :to-equal '("<0@fixture.example>" "<1@fixture.example>" "<2@fixture.example>"))
        (expect (plist-get (car table) :count) :to-equal 3))))

  (it "reads the read ranges and the stars from the flags"
    (mail-load-tests--with-store ((store (mail-load-tests--store 0))
                                  (tables (make-temp-file "mail-tables" t)))
      (mail-load-tests--write store 1 "S")
      (mail-load-tests--write store 2 "F")
      (mail-load-tests--write store 3 "FS")
      (mail-load-group tables mail-load-tests--group store nil)
      (pcase-let* ((`(,header . ,rows) (mail-load-tests--read tables))
                   (number (lambda (i)
                             (car (seq-find (lambda (row)
                                              (string-prefix-p (format "170000000%d." i)
                                                               (nth 1 row)))
                                            rows)))))
        ;; numbers no message holds count as read too, as nnmaildir has it
        (expect (seq-intersection (range-uncompress (plist-get header :read))
                                  (mapcar #'car rows))
                :to-have-same-items-as (list (funcall number 1) (funcall number 3)))
        (expect (range-uncompress (alist-get 'tick (plist-get header :marks)))
                :to-have-same-items-as (list (funcall number 2) (funcall number 3)))
        ;; each mark's time, so the session can tell which ones changed
        (expect (assq 'read (plist-get header :mmth)) :not :to-be nil))))

  (it "answers nil when nothing changed since its table, unless forced"
    (mail-load-tests--with-store ((store (mail-load-tests--store 2))
                                  (tables (make-temp-file "mail-tables" t)))
      (mail-load-group tables mail-load-tests--group store nil)
      (mail-load-tests--forget)
      (expect (mail-load-group tables mail-load-tests--group store nil) :to-be nil)
      (mail-load-tests--forget)
      (expect (mail-load-group tables mail-load-tests--group store t)
              :to-equal (mail-table-file tables mail-load-tests--group))))

  (it "starts from its table: a new message joins, a gone one leaves, a renamed one keeps its number"
    (mail-load-tests--with-store ((store (mail-load-tests--store 3))
                                  (tables (make-temp-file "mail-tables" t)))
      (mail-load-group tables mail-load-tests--group store nil)
      (let ((before (cdr (mail-load-tests--read tables)))
            (starred (mail-load-tests--cur store 1)))
        (mail-load-tests--forget)
        (delete-file (mail-load-tests--cur store 0))
        (rename-file starred (concat (substring starred 0 -1) "FS"))
        (mail-load-tests--write store 4)
        ;; a table read afresh would not see these as changes at all
        (spy-on 'nnmaildir--update-nov :and-call-through)
        (expect (mail-load-group tables mail-load-tests--group store nil) :not :to-be nil)
        (let ((after (cdr (mail-load-tests--read tables))))
          ;; only the new message's overview is read
          (expect 'nnmaildir--update-nov :to-have-been-called-times 1)
          (expect (mapcar (lambda (row) (nth 3 row)) after)
                  :to-equal '("<1@fixture.example>" "<2@fixture.example>" "<4@fixture.example>"))
          (expect (car (nth 0 after)) :to-equal
                  (car (seq-find (lambda (row) (equal (nth 3 row) "<1@fixture.example>")) before)))
          (expect (nth 2 (nth 0 after)) :to-equal ":2,FS")))))

  (it "trusts no table from before a rebuild renumbered the group"
    (mail-load-tests--with-store ((store (mail-load-tests--store 2))
                                  (tables (make-temp-file "mail-tables" t)))
      (mail-load-group tables mail-load-tests--group store nil)
      (let ((numdir (expand-file-name "inbox/.nnmaildir/num/" store)))
        (expect (mail-load-read-table (mail-table-file tables mail-load-tests--group) numdir)
                :not :to-be nil)
        (rename-file numdir (expand-file-name "inbox/.nnmaildir/num-old" store))
        (make-directory numdir)
        (expect (mail-load-read-table (mail-table-file tables mail-load-tests--group) numdir)
                :to-be nil)))))

(describe "mail-load-main"
  (it "reports each group as it lands, and a failed one without stopping"
    (let* ((store (mail-load-tests--store 1))
           (tables (make-temp-file "mail-tables" t))
           (sandbox (make-temp-file "mail-load-sandbox" t))
           (script (expand-file-name "scripts/mail-load.el" test-config-root))
           (specs `(("nnmaildir+gmail:missing" ,store nil)
                    (,mail-load-tests--group ,store nil)))
           (status nil))
      (unwind-protect
          (with-temp-buffer
            (setq status
                  (call-process (expand-file-name invocation-name invocation-directory)
                                nil t nil "-Q" "--batch" "--init-directory" sandbox
                                "-l" script
                                "--eval" (format "(mail-load-main %S '%S)" tables specs)))
            (expect status :to-equal 1)
            (expect (buffer-string) :to-match
                    "^(mail-load failed \"nnmaildir\\+gmail:missing\" \"[^\"]+\")$")
            (expect (buffer-string) :to-match
                    (concat "^" (regexp-quote
                                 (format "(mail-load loaded %S %S)" mail-load-tests--group
                                         (mail-table-file tables mail-load-tests--group)))
                            "$")))
        (delete-directory store t)
        (delete-directory tables t)
        (delete-directory sandbox t)))))

(describe "mail-table-group-parts property"
  (it "takes the server up to the first colon and the rest as the name"
    (tc/checking "group parts" (:num-tests 100 :max-size 20)
        [server (gen/not-empty gen/string-alphanumeric)
         name (gen/not-empty gen/string-ascii)]
      (expect (mail-table-group-parts (format "nnmaildir+%s:%s" server name))
              :to-equal (cons server name)))))

(describe "mail-load-table-group"
  (it "indexes each row by file prefix and Message-ID, highest number first"
    (let* ((rows '((3 "1700000003.3.fixture" ":2,S" "<3@x>")
                   (5 "1700000005.5.fixture" ":2," "<5@x>")
                   (9 "1700000009.9.fixture" "" "<9@x>")))
           (group (mail-load-tests--table-group rows)))
      (expect (mail-load-tests--nlist-rows group) :to-equal (reverse rows))
      (dolist (row rows)
        (let ((article (gethash (nth 1 row) (nnmaildir--grp-flist group))))
          (expect (nnmaildir--art-num article) :to-equal (car row))
          (expect (gethash (nth 3 row) (nnmaildir--grp-mlist group)) :to-be article)))
      (expect (nnmaildir--grp-count group) :to-equal 3)
      (expect (nnmaildir--grp-min group) :to-equal 3)))

  (it "gives an empty table no articles and the minimum 1"
    (let ((group (mail-load-tests--table-group nil)))
      (expect (nnmaildir--grp-nlist group) :to-be nil)
      (expect (nnmaildir--grp-count group) :to-equal 0)
      (expect (nnmaildir--grp-min group) :to-equal 1))))

(describe "mail-load-write-table"
  (it "writes a table mail-load-read-table reads back as it was"
    (tc/checking "table round trip" (:num-tests 50 :max-size 8)
        [texts (gen/list (gen/tuple mail-load-tests--text-gen mail-load-tests--text-gen))]
      (let* ((dir (file-name-as-directory (file-truename (make-temp-file "mail-tables" t))))
             (numdir (expand-file-name "num/" dir))
             (file (expand-file-name "gmail/inbox" dir)))
        (unwind-protect
            (let* ((rows (seq-map-indexed
                          (lambda (text i)
                            (list (1+ (* 2 i)) (format "17000000%02d.%d.%s" i i (aref text 0))
                                  (concat ":2," (aref text 1)) (aref text 1)))
                          texts))
                   (header (list :version mail-table-version :num-dir nil
                                 :count (length rows) :read '((1 . 3)) :mmth nil)))
              (make-directory numdir)
              (setq header (plist-put header :num-dir (mail-load-inode numdir)))
              (mail-load-write-table file header (mail-load-tests--table-group rows))
              (expect (mail-load-read-table file numdir) :to-equal (cons header rows))
              (expect (file-exists-p (concat file ".part")) :to-be nil))
          (delete-directory dir t)))))

  (it "writes over a .part file a crashed write left behind"
    (let ((dir (file-name-as-directory (file-truename (make-temp-file "mail-tables" t)))))
      (unwind-protect
          (let ((file (expand-file-name "gmail/inbox" dir))
                (header (list :version mail-table-version :num-dir (mail-load-inode dir)))
                (rows '((1 "1700000001.1.fixture" ":2,S" "<1@x>"))))
            (make-directory (file-name-directory file))
            (write-region "(:version 1) (half" nil (concat file ".part") nil 'silent)
            (mail-load-write-table file header (mail-load-tests--table-group rows))
            (expect (mail-load-read-table file dir) :to-equal (cons header rows)))
        (delete-directory dir t)))))

(describe "mail-load-prune"
  (let (dir)
    (before-each
      (setq dir (file-name-as-directory (file-truename (make-temp-file "mail-prune" t))))
      (make-directory (expand-file-name "cur" dir)))
    (after-each (delete-directory dir t))

    (it "drops the articles whose file is gone and gives the rest their flags"
      (let ((group (mail-load-tests--table-group
                    '((1 "a" ":2,S" "<a>") (2 "b" ":2," "<b>") (3 "c" ":2,S" "<c>")))))
        (write-region "" nil (expand-file-name "cur/a:2,S" dir) nil 'silent)
        (write-region "" nil (expand-file-name "cur/b:2,FS" dir) nil 'silent)
        (expect (mail-load-prune group dir) :to-be t)
        (expect (mail-load-tests--nlist-rows group)
                :to-equal '((2 "b" ":2,FS" "<b>") (1 "a" ":2,S" "<a>")))
        (expect (gethash "c" (nnmaildir--grp-flist group)) :to-be nil)
        (expect (gethash "<c>" (nnmaildir--grp-mlist group)) :to-be nil)
        (expect (gethash "<b>" (nnmaildir--grp-mlist group)) :not :to-be nil)
        (expect (nnmaildir--grp-count group) :to-equal 2)))

    (it "counts a changed flag alone as a change"
      (let ((group (mail-load-tests--table-group '((1 "a" ":2," "<a>")))))
        (write-region "" nil (expand-file-name "cur/a:2,S" dir) nil 'silent)
        (expect (mail-load-prune group dir) :to-be t)
        (expect (mail-load-tests--nlist-rows group) :to-equal '((1 "a" ":2,S" "<a>")))))

    (it "is nil and leaves the group alone when nothing changed"
      (let ((group (mail-load-tests--table-group '((1 "a" ":2,S" "<a>") (2 "b" "" "<b>")))))
        (write-region "" nil (expand-file-name "cur/a:2,S" dir) nil 'silent)
        ;; a file in cur/ that carries no flags at all
        (write-region "" nil (expand-file-name "cur/b" dir) nil 'silent)
        (expect (mail-load-prune group dir) :to-be nil)
        (expect (mail-load-tests--nlist-rows group)
                :to-equal '((2 "b" "" "<b>") (1 "a" ":2,S" "<a>")))))

    (it "keeps a Message-ID that names another article than the gone one"
      (let ((group (mail-load-tests--table-group '((1 "old" ":2,S" "<x>") (2 "new" ":2,S" "<x>")))))
        (write-region "" nil (expand-file-name "cur/new:2,S" dir) nil 'silent)
        (expect (mail-load-prune group dir) :to-be t)
        (expect (nnmaildir--art-prefix (gethash "<x>" (nnmaildir--grp-mlist group)))
                :to-equal "new")))))

(describe "mail-load-report"
  (it "prints its arguments as one readable form behind mail-load"
    (spy-on 'message)
    (mail-load-report 'loaded "nnmaildir+gmail:inbox" "/t/gmail/inbox")
    (expect 'message :to-have-been-called-with
            "%S" '(mail-load loaded "nnmaildir+gmail:inbox" "/t/gmail/inbox"))))

(describe "mail-load-group with several groups and servers"
  (it "reads a second group of the same server, and goes back to the first server"
    (mail-load-tests--with-store ((store (mail-load-tests--store 3))
                                  (other (mail-load-tests--store 1))
                                  (tables (make-temp-file "mail-tables" t)))
      (unwind-protect
          (progn
            (make-directory (expand-file-name "trash/cur" store) t)
            (make-directory (expand-file-name "trash/new" store) t)
            (make-directory (expand-file-name "trash/tmp" store) t)
            (mail-load-group tables mail-load-tests--group store nil)
            (expect (mail-load-group tables "nnmaildir+gmail:trash" store nil)
                    :to-equal (mail-table-file tables "nnmaildir+gmail:trash"))
            (mail-load-group tables "nnmaildir+news:inbox" other nil)
            ;; news is current now: the new message lands only once gmail is again
            (mail-load-tests--write store 4)
            (mail-load-group tables mail-load-tests--group store nil)
            (expect (length (cdr (mail-load-tests--read tables))) :to-equal 4)
            (expect (plist-get (car (mail-load-tests--read tables)) :count) :to-equal 4))
        (delete-directory other t)))))

(describe "mail-load-marks"
  (it "reads the marks again on a second call in the same session"
    (mail-load-tests--with-store ((store (mail-load-tests--store 0))
                                  (tables (make-temp-file "mail-tables" t)))
      (mail-load-tests--write store 1 "F")
      (mail-load-group tables mail-load-tests--group store nil)
      (mail-load-marks "inbox" "gmail")
      (expect (alist-get 'tick (plist-get (mail-load-marks "inbox" "gmail") :marks))
              :not :to-be nil))))

(describe "mail-load table header"
  (it "conforms to the table spec the session relies on"
    (mail-load-tests--with-store ((store (mail-load-tests--store 3))
                                  (tables (make-temp-file "mail-tables" t)))
      (mail-load-tests--write store 4 "FS")
      (mail-load-group tables mail-load-tests--group store nil)
      (pcase-let ((`(,header . ,rows) (mail-load-tests--read tables)))
        (expect header :to-conform-to :mail-table/header)
        (dolist (row rows)
          (expect row :to-conform-to :mail-table/row))))))

(describe "mail-load-main in this Emacs"
  (it "reports each group and exits 1 when one failed, 0 when none did"
    (mail-load-tests--with-store ((store (mail-load-tests--store 1))
                                  (tables (make-temp-file "mail-tables" t)))
      (let (exits)
        (spy-on 'mail-load-report)
        (cl-letf (((symbol-function 'kill-emacs) (lambda (&optional code) (push code exits)))
                  ;; as in a fresh batch Emacs, where no Gnus filled it
                  (gnus-newsrc-hashtb nil))
          (mail-load-main tables `(("nnmaildir+gmail:missing" ,store nil)
                                   (,mail-load-tests--group ,store nil)))
          (mail-load-tests--forget)
          (mail-load-main tables `((,mail-load-tests--group ,store nil))))
        (expect exits :to-equal '(0 1))
        (expect (spy-calls-all-args 'mail-load-report)
                :to-equal `((failed "nnmaildir+gmail:missing"
                                    ,(nth 2 (car (spy-calls-all-args 'mail-load-report))))
                            (loaded ,mail-load-tests--group
                                    ,(mail-table-file tables mail-load-tests--group))
                            (unchanged ,mail-load-tests--group)))
        (expect (nth 2 (car (spy-calls-all-args 'mail-load-report))) :to-be-truthy)))))

;;; mail-load-tests.el ends here

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
