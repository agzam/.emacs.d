;;; tests/scripts/mail-index-tests.el --- nnmaildir overview build specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'spec-test)
(require 'test-check)

(load-module-file "scripts/mail-index.el")

(defun mail-index-tests--inside-p (path root)
  "Non-nil when PATH lies under ROOT and is not ROOT's parent or ROOT itself."
  (let ((path (directory-file-name (expand-file-name path)))
        (root (directory-file-name (expand-file-name root))))
    (string-prefix-p (file-name-as-directory root) path)))

(defmacro mail-index-tests--confined (root &rest body)
  "Run BODY with file deletions outside ROOT signaling instead."
  (declare (indent 1))
  `(let ((root ,root))
     (cl-letf* ((real-delete-directory (symbol-function 'delete-directory))
                (real-delete-file (symbol-function 'delete-file))
                ((symbol-function 'delete-directory)
                 (lambda (dir &rest args)
                   ;; a mutant can aim a deletion at the temp dir's parent
                   (unless (mail-index-tests--inside-p dir root)
                     (error "Refusing to delete %s outside %s" dir root))
                   (apply real-delete-directory dir args)))
                ((symbol-function 'delete-file)
                 (lambda (file &rest args)
                   (unless (mail-index-tests--inside-p file root)
                     (error "Refusing to delete %s outside %s" file root))
                   (apply real-delete-file file args))))
       ,@body)))

(s/def :mail-index/row
       (s/cat :group stringp :messages natnump :before natnump :after natnump
              :seconds (lambda (%) (and (numberp %) (<= 0 %) (< % 60)))))

(defun mail-index-tests--store (&rest groups)
  "Temp maildir store with GROUPS, each (NAME . MESSAGE-COUNT); returns its path."
  (let ((store (file-name-as-directory (make-temp-file "mail-index" t))))
    (pcase-dolist (`(,name . ,count) groups)
      (dolist (sub '("cur" "new" "tmp"))
        (make-directory (expand-file-name (concat name "/" sub) store) t))
      (dotimes (i count)
        (mail-index-tests--write store name i)))
    store))

(defun mail-index-tests--write (store group i)
  "Write message I of GROUP under STORE, the odd ones read, the even ones new."
  (with-temp-file (expand-file-name
                   (if (cl-oddp i)
                       (format "cur/170000000%d.%d.fixture:2,S" i i)
                     (format "new/170000000%d.%d.fixture" i i))
                   (expand-file-name group store))
    (insert "From: Ann <ann@example.com>\n"
            "Subject: message " (number-to-string i) "\n"
            "Date: Mon, 21 Sep 2026 10:00:00 +0000\n"
            "Message-ID: <" (number-to-string i) "@fixture.example>\n\n"
            "body\n")))

(defun mail-index-tests--numbers (store group)
  "Alist of (FILE-PREFIX . ARTICLE-NUMBER) from GROUP's overview files under STORE."
  (let ((nov (expand-file-name (concat group "/.nnmaildir/nov") store)))
    (mapcar (lambda (file)
              (with-temp-buffer
                (insert-file-contents (expand-file-name file nov))
                (cons file (aref (read (current-buffer)) 1))))
            (directory-files nov nil "\\`[^.]"))))

(defun mail-index-tests--by-number (store group)
  "File prefixes of GROUP's messages under STORE, in article-number order."
  (mapcar #'car (sort (mail-index-tests--numbers store group)
                      (lambda (a b) (< (cdr a) (cdr b))))))

(defun mail-index-tests--arrive (store group i time)
  "Date message I of GROUP under STORE at TIME, as mbsync's CopyArrivalDate does."
  (let ((prefix (format "170000000%d.%d.fixture" i i)))
    (dolist (sub '("cur" "new"))
      (dolist (file (directory-files (expand-file-name (concat group "/" sub) store) t
                                     (concat "\\`" (regexp-quote prefix))))
        (set-file-times file time)))))

(defun mail-index-tests--lowest (store group &optional except)
  "The (FILE-PREFIX . ARTICLE-NUMBER) with the lowest number in GROUP under STORE.
EXCEPT names a prefix to leave out: a scan does not remove the overview
of a message that is gone."
  (car (sort (seq-remove (lambda (entry) (equal (car entry) except))
                         (mail-index-tests--numbers store group))
             (lambda (a b) (< (cdr a) (cdr b))))))

(describe "mail-index-groups"
  (it "lists the maildir directories and nothing else"
    (let ((store (mail-index-tests--store '("inbox" . 0) '("trash" . 0))))
      (unwind-protect
          (progn
            (write-region "" nil (expand-file-name "README" store) nil 'silent)
            (make-directory (expand-file-name ".notmuch" store))
            (expect (mail-index-groups store) :to-equal '("inbox" "trash")))
        (delete-directory store t)))))

(describe "mail-index-build"
  (it "builds the overview every message lacks, and reports what it did"
    (let ((store (mail-index-tests--store '("inbox" . 3) '("trash" . 1))))
      (unwind-protect
          (let ((rows (progn (spy-on 'message :and-call-through)
                             (mail-index-build store '("inbox" "trash") nil))))
            (expect (mapcar (lambda (row) (seq-take row 4)) rows)
                    :to-equal '(("inbox" 3 0 3) ("trash" 1 0 1)))
            (dolist (row rows)
              (expect row :to-conform-to :mail-index/row))
            (expect 'message :to-have-been-called-with
                    "Scanning %s: %d messages, %d overviews..." "inbox" 3 0)
            (expect (mail-index-overviews store "inbox") :to-equal 3))
        (delete-directory store t))))

  (it "adds only the missing overviews on a second pass"
    (let ((store (mail-index-tests--store '("inbox" . 2))))
      (unwind-protect
          (progn
            (mail-index-build store '("inbox") nil)
            (mail-index-tests--write store "inbox" 2)
            (expect (seq-take (car (mail-index-build store '("inbox") nil)) 4)
                    :to-equal '("inbox" 3 2 3)))
        (delete-directory store t))))

  (it "leaves the store alone apart from the group's own cache directory"
    (let ((store (mail-index-tests--store '("inbox" . 1))))
      (unwind-protect
          (progn
            (mail-index-build store '("inbox") nil)
            ;; the next build opens its own store, not this one
            (expect nnmaildir--cur-server :to-be nil)
            (expect (assoc mail-index-server nnmaildir--servers) :to-be nil)
            (expect (directory-files store nil "\\`[^.]") :to-equal '("inbox"))
            (expect (directory-files (expand-file-name "inbox" store) nil "\\`[^.]")
                    :to-equal '("cur" "new" "tmp")))
        (delete-directory store t)))))

(describe "mail-index-build with rebuild"
  (it "numbers the group afresh where a fill-in keeps the old numbers"
    ;; once the lowest-numbered message is gone, a fill-in keeps the
    ;; others' numbers while a rebuild starts over
    (let ((store (mail-index-tests--store '("inbox" . 3))))
      (unwind-protect
          (let ((cur (expand-file-name "inbox/cur" store)))
            (mail-index-build store '("inbox") nil)
            (pcase-let ((`(,prefix . ,first) (mail-index-tests--lowest store "inbox")))
              ;; a scan moves new/ into cur/, so every file is there now
              (delete-file (car (directory-files cur t (concat "\\`" (regexp-quote prefix)))))
              (mail-index-build store '("inbox") nil)
              (expect (cdr (mail-index-tests--lowest store "inbox" prefix))
                      :to-be-greater-than first)
              (mail-index-tests--confined store (mail-index-build store '("inbox") t))
              (expect (cdr (mail-index-tests--lowest store "inbox" prefix))
                      :to-equal first)))
        (delete-directory store t))))

  (it "keeps the marks directory"
    (let ((store (mail-index-tests--store '("inbox" . 1))))
      (unwind-protect
          (let ((tick (expand-file-name "inbox/.nnmaildir/marks/tick/" store)))
            (mail-index-build store '("inbox") nil)
            (make-directory tick t)
            (write-region "" nil (expand-file-name "1700000000.0.fixture" tick) nil 'silent)
            (expect (seq-take (car (mail-index-tests--confined store (mail-index-build store '("inbox") t))) 4)
                    :to-equal '("inbox" 1 0 1))
            (expect (file-exists-p (expand-file-name "1700000000.0.fixture" tick)) :to-be t))
        (delete-directory store t)))))

(describe "mail-index-build numbering"
  ;; mbsync names a file after its download and dates it by Gmail's
  ;; arrival, so a backfill downloads the oldest mail last
  (it "numbers messages by arrival date, not by download order"
    (let ((store (mail-index-tests--store '("archive" . 3))))
      (unwind-protect
          (progn
            (dotimes (i 3)
              (mail-index-tests--arrive store "archive" i (- 1700000000 (* i 86400))))
            (mail-index-tests--confined store (mail-index-build store '("archive") t))
            (expect (mail-index-tests--by-number store "archive")
                    :to-equal '("1700000002.2.fixture" "1700000001.1.fixture"
                                "1700000000.0.fixture")))
        (delete-directory store t))))

  (it "keeps the download order between messages that arrived together"
    (let ((store (mail-index-tests--store '("archive" . 3))))
      (unwind-protect
          (progn
            (dotimes (i 3)
              (mail-index-tests--arrive store "archive" i 1700000000))
            (mail-index-tests--confined store (mail-index-build store '("archive") t))
            (expect (mail-index-tests--by-number store "archive")
                    :to-equal '("1700000000.0.fixture" "1700000001.1.fixture"
                                "1700000002.2.fixture")))
        (delete-directory store t)))))

(describe "mail-index-arrival-order"
  (it "orders by mtime, oldest first, and by nnmaildir's own order on a tie"
    (tc/checking "arrival order" (:num-tests 40 :max-size 8)
        [mtimes (gen/list (gen/elements '(1000 2000 3000)))]
      (let ((dir (file-truename (make-temp-file "mail-index-order" t))))
        (unwind-protect
            (let* ((files (seq-map-indexed
                           (lambda (mtime i)
                             (let ((file (cons (format "17000000%02d.%d.fixture" (- 50 i) i)
                                               ":2,S")))
                               (write-region "" nil (expand-file-name (concat (car file) (cdr file)) dir)
                                             nil 'silent)
                               (set-file-times (expand-file-name (concat (car file) (cdr file)) dir)
                                               mtime)
                               (cons (nnmaildir--parse-filename file) mtime)))
                           mtimes))
                   (sorted (sort (copy-sequence files)
                                 (let ((before (mail-index-arrival-order dir)))
                                   (lambda (a b) (funcall before (car a) (car b)))))))
              (expect (length sorted) :to-equal (length mtimes))
              (cl-loop for (a b) on sorted while b
                       do (expect (<= (cdr a) (cdr b)) :to-be t)
                       when (= (cdr a) (cdr b))
                       do (expect (nnmaildir--sort-files (car a) (car b)) :to-be t)))
          (delete-directory dir t)))))

  (it "dates a file that is gone at the epoch, before every other file"
    (let ((dir (file-truename (make-temp-file "mail-index-order" t))))
      (unwind-protect
          (progn
            (write-region "" nil (expand-file-name "1700000000.0.fixture:2,S" dir) nil 'silent)
            (let ((before (mail-index-arrival-order dir)))
              (expect (funcall before '("1700000009.9.gone" . ":2,S")
                               '("1700000000.0.fixture" . ":2,S"))
                      :to-be t)))
        (delete-directory dir t)))))

(describe "mail-index-discard"
  (it "drops nov/ and num/ and keeps marks/"
    (let ((store (mail-index-tests--store '("inbox" . 0))))
      (unwind-protect
          (let ((cache (expand-file-name "inbox/.nnmaildir/" store)))
            (dolist (sub '("nov" "num" "marks"))
              (make-directory (expand-file-name sub cache) t)
              (write-region "" nil (expand-file-name (concat sub "/x") cache) nil 'silent))
            (mail-index-tests--confined store (mail-index-discard store "inbox"))
            (expect (directory-files cache nil "\\`[^.]") :to-equal '("marks")))
        (delete-directory store t)))))

(describe "mail-index-main"
  (it "builds every group of the store when none is named, then prints a row each"
    (let (built exit)
      (spy-on 'message)
      (cl-letf (((symbol-function 'mail-index-groups) (lambda (_store) '("inbox" "trash")))
                ((symbol-function 'mail-index-build)
                 (lambda (store groups rebuild)
                   (setq built (list store groups rebuild))
                   '(("inbox" 3 1 3 0.25) ("trash" 0 0 0 0.0))))
                ((symbol-function 'kill-emacs) (lambda (&optional code) (setq exit code))))
        (mail-index-main "/store/" t))
      (expect built :to-equal '("/store/" ("inbox" "trash") t))
      (expect 'message :to-have-been-called-with
              "%s: %d messages, overviews %d -> %d, %.1f s" "inbox" 3 1 3 0.25)
      (expect 'message :to-have-been-called-times 2)
      (expect exit :to-equal 0)))

  (it "builds only the named groups"
    (let (built)
      (spy-on 'message)
      (cl-letf (((symbol-function 'mail-index-groups) (lambda (_store) (error "Not asked")))
                ((symbol-function 'mail-index-build)
                 (lambda (_store groups _rebuild) (setq built groups) nil))
                ((symbol-function 'kill-emacs) #'ignore))
        (mail-index-main "/store/" nil "inbox"))
      (expect built :to-equal '("inbox")))))

;;; mail-index-tests.el ends here

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
