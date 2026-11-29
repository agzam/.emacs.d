;;; tests/completion/predictions-tests.el --- ranking of in-buffer completion candidates -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)
(require 'completion-preview)

(load-module-file "modules/completion/autoload/predictions.el")

(defmacro predictions-tests--with-words (words &rest body)
  "Run BODY with the dictionary read from a fresh file holding WORDS."
  (declare (indent 1))
  `(let* ((file (make-temp-file "frequent-words" nil ".txt"
                                (concat (string-join ,words "\n") "\n")))
          (frequent-words-file file)
          (frequent-words--cache nil))
     (unwind-protect (progn ,@body)
       (delete-file file))))

(defun predictions-tests--buffer (above below)
  "Fill the current buffer with ABOVE, then BELOW, and leave point between."
  (insert above)
  (save-excursion (insert below)))

(describe "frequent-words"
  (it "lists the words that start with the prefix, in file order"
    ;; "other" holds the prefix past its start; "the" is the prefix itself
    (predictions-tests--with-words '("the" "there" "other" "them" "theory")
      (expect (frequent-words "the") :to-equal '("there" "them" "theory"))))

  (it "keeps the prefix as typed"
    (predictions-tests--with-words '("president" "January")
      (expect (frequent-words "Pre") :to-equal '("President"))
      (expect (frequent-words "jan") :to-equal '("january"))))

  (it "upcases the rest after an all-caps prefix"
    (predictions-tests--with-words '("president")
      (expect (frequent-words "PRE") :to-equal '("PRESIDENT"))))

  (it "offers one word for two that differ only in case"
    (predictions-tests--with-words '("Press" "press")
      (expect (frequent-words "pre") :to-equal '("press"))))

  (it "offers nothing under three characters"
    (predictions-tests--with-words '("president")
      (expect (frequent-words "pr") :to-be nil)))

  (it "reads the fallback list while its own file is missing"
    (predictions-tests--with-words '("fallback")
      (let ((frequent-words-fallback frequent-words-file)
            (frequent-words-file (expand-file-name "missing.txt" test-sandbox-dir)))
        (expect (frequent-words "fal") :to-equal '("fallback")))))

  (it "reads the new file once the file name changes"
    (predictions-tests--with-words '("alpine")
      (expect (frequent-words "alp") :to-equal '("alpine"))
      (let ((frequent-words-file (make-temp-file "frequent-words" nil ".txt" "alphabet\n")))
        (unwind-protect
            (expect (frequent-words "alp") :to-equal '("alphabet"))
          (delete-file frequent-words-file))))))

(describe "fetch-frequent-words"
  :var (file)
  (before-each
    (setq file (make-temp-file "frequent-words" nil ".txt"))
    (spy-on 'url-insert-file-contents :and-call-fake
            (lambda (&rest _)
              (insert "the\t9\nporn\t8\nzzqx\t7\njanuary\t6\nai\t5\nprogram\t4\n"))))
  (after-each (delete-file file))

  (it "keeps what aspell accepts, capitalized when only that form passes"
    (spy-on 'executable-find :and-return-value "/bin/aspell")
    (spy-on 'frequent-words--misspelled :and-call-fake
            (lambda (words)
              (let ((set (make-hash-table :test #'equal)))
                (dolist (word (seq-intersection words '("zzqx" "january" "Zzqx")) set)
                  (puthash word t set)))))
    (let ((frequent-words-file file)
          (frequent-words--cache 'stale))
      (fetch-frequent-words)
      (expect frequent-words--cache :to-be nil))
    (expect (with-temp-buffer (insert-file-contents file) (buffer-string))
            :to-equal "the\nJanuary\nprogram\n"))

  (it "keeps every listed word without aspell, minus slurs and short words"
    (spy-on 'executable-find :and-return-value nil)
    (let ((frequent-words-file file))
      (fetch-frequent-words))
    (expect (with-temp-buffer (insert-file-contents file) (buffer-string))
            :to-equal "the\nzzqx\njanuary\nprogram\n")))

(describe "sort-by-proximity"
  (it "puts words above point first, nearest first, then words below"
    (with-temp-buffer
      (text-mode)
      (predictions-tests--buffer "alpha1 alpha22 alpha333\nalp" "\nalpha4444 alpha55555\n")
      (expect (sort-by-proximity
               '("alpha55555" "alpha1" "alphazzz" "alpha4444" "alpha22" "alpha333"))
              :to-equal
              '("alpha333" "alpha22" "alpha1" "alpha4444" "alpha55555" "alphazzz"))))

  (it "keeps the order of words that do not occur near point"
    (with-temp-buffer
      (text-mode)
      (predictions-tests--buffer "alpha1\nalp" "")
      (expect (sort-by-proximity '("alphaz" "alphay" "alpha1"))
              :to-equal '("alpha1" "alphaz" "alphay"))))

  (it "does not count the symbol point is in"
    (with-temp-buffer
      (text-mode)
      (predictions-tests--buffer "alpha" "bet\nalphanumeric\n")
      (expect (sort-by-proximity '("alphabet" "alphanumeric"))
              :to-equal '("alphanumeric" "alphabet"))))

  (it "reads whole symbols of the mode"
    (with-temp-buffer
      (emacs-lisp-mode)
      (predictions-tests--buffer "(with-current-buffer-window)\n(with-cur" "")
      (expect (sort-by-proximity '("with-current-buffer" "with-current-buffer-window"))
              :to-equal '("with-current-buffer-window" "with-current-buffer"))))

  (it "ignores words farther than `near-point-chars'"
    (with-temp-buffer
      (text-mode)
      (predictions-tests--buffer (concat "alpha1" (make-string 50 ?\s) "alp") "")
      (let ((near-point-chars 20))
        (expect (sort-by-proximity '("alphaz" "alpha1"))
                :to-equal '("alphaz" "alpha1")))))

  (it "leaves a single candidate alone"
    (with-temp-buffer
      (predictions-tests--buffer "alpha1\nalp" "")
      (expect (sort-by-proximity '("alphaz")) :to-equal '("alphaz")))))

(describe "sort-by-accepted"
  (it "puts accepted candidates first, newest first"
    (let ((accepted-completions '("beta" "alpha")))
      (expect (sort-by-accepted '("gamma" "alpha" "beta"))
              :to-equal '("beta" "alpha" "gamma"))))

  (it "lifts a repeated candidate past newer ones, never past the newest"
    (let ((accepted-completions '("new" "x1" "x2" "rep" "rep" "rep")))
      (expect (sort-by-accepted '("x2" "x1" "rep" "new"))
              :to-equal '("new" "rep" "x1" "x2"))))

  (it "keeps the order of candidates never accepted"
    (let ((accepted-completions '("zeta")))
      (expect (sort-by-accepted '("c" "a" "b")) :to-equal '("c" "a" "b"))))

  (it "ranks again once the history changes"
    (let ((accepted-completions '("a")))
      (expect (sort-by-accepted '("b" "a")) :to-equal '("a" "b"))
      (add-to-history 'accepted-completions "b")
      (expect (sort-by-accepted '("a" "b")) :to-equal '("b" "a")))))

(describe "record-accepted-completion-a"
  (it "adds the candidate the preview shows, without its faces"
    (with-temp-buffer
      (insert "alp")
      (let ((accepted-completions nil)
            (overlay (make-overlay 4 4)))
        (overlay-put overlay 'completion-preview-common
                     (propertize "alp" 'face 'completion-preview-common))
        (overlay-put overlay 'completion-preview-suffixes '("ha" "ine"))
        (overlay-put overlay 'completion-preview-index 1)
        (setq-local completion-preview--overlay overlay
                    completion-preview-active-mode t)
        (record-accepted-completion-a)
        (expect accepted-completions :to-equal '("alpine"))
        (expect (text-properties-at 0 (car accepted-completions)) :to-be nil))))

  (it "records nothing without a preview"
    (with-temp-buffer
      (let ((accepted-completions nil))
        (record-accepted-completion-a)
        (expect accepted-completions :to-be nil))))

  (it "records nothing for a suggestion of hintsight-llm-mode"
    (with-temp-buffer
      (insert "The ")
      (let ((accepted-completions nil)
            (overlay (make-overlay 5 5)))
        (overlay-put overlay 'completion-preview-common "quick fox")
        (overlay-put overlay 'completion-preview-suffixes '(""))
        (overlay-put overlay 'completion-preview-index 0)
        (overlay-put overlay 'completion-preview-props '(:category hintsight-llm))
        (setq-local completion-preview--overlay overlay
                    completion-preview-active-mode t)
        (record-accepted-completion-a)
        (expect accepted-completions :to-be nil)))))

(describe "rank-completions"
  (it "ranks accepted candidates, then words near point, then the shortest"
    (with-temp-buffer
      (text-mode)
      (predictions-tests--buffer "alphabet soup\nalp" "")
      (let ((accepted-completions '("alphanumeric"))
            (accepted-completions--ranks nil))
        (expect (rank-completions (list "alphas" "alphanumeric" "alphabet" "alpha"))
                :to-equal '("alphanumeric" "alphabet" "alpha" "alphas"))))))

(defun predictions-tests--complete (text words &optional then)
  "Call `dabbrev-dict-capf' at the end of TEXT, dabbrev finding WORDS.
Return its result, or what THEN returns when called with it in the buffer.
cape is not in the test ELPA, so its dabbrev capf is a stub."
  (with-temp-buffer
    (text-mode)
    (predictions-tests--buffer text "")
    (cl-letf (((symbol-function 'cape-dabbrev)
               (lambda ()
                 (list (save-excursion (skip-syntax-backward "w_") (point))
                       (point) words :exclusive 'no))))
      (funcall (or then #'identity) (dabbrev-dict-capf)))))

(defun predictions-tests--candidates (result)
  "The candidates of capf RESULT, in its table's order."
  (all-completions "" (nth 2 result)))

(describe "dabbrev-dict-capf"
  (it "offers buffer words nearest first, then dictionary words not among them"
    (predictions-tests--with-words '("alpine" "alpha1" "alpaca")
      (expect (predictions-tests--candidates
               (predictions-tests--complete "alpha22 alpha1\nalp" '("alpha22" "alpha1")))
              :to-equal '("alpha1" "alpha22" "alpine" "alpaca"))))

  (it "names the source of each candidate for the picker"
    (predictions-tests--with-words '("alpine")
      (let* ((props (nthcdr 3 (predictions-tests--complete "alpha1\nalp" '("alpha1"))))
             (label (plist-get props :annotation-function)))
        (expect (mapcar label '("alpha1" "alpine")) :to-equal '(" Dabbrev" " Dict"))
        (expect (plist-get props :category) :to-be 'dabbrev-dict))))

  (it "adds no dictionary word to a symbol that is not a plain word"
    (predictions-tests--with-words '("foo-bar-baz")
      (expect (predictions-tests--candidates
               (predictions-tests--complete "foo-bar\nfoo-ba" '("foo-bar")))
              :to-equal '("foo-bar"))))

  (it "declares the accepted-history sort in its table's metadata"
    (predictions-tests--with-words '("alpine")
      (let ((metadata (cdr (completion-metadata
                            "" (nth 2 (predictions-tests--complete "alp" nil)) nil))))
        (expect (alist-get 'cycle-sort-function metadata) :to-be 'sort-by-accepted)
        (expect (alist-get 'category metadata) :to-be 'dabbrev-dict))))

  (it "keeps the frequency order where the preview reads no capf properties"
    ;; Emacs 30.1's preview binds no `completion-extra-properties' for a capf
    (predictions-tests--with-words '("alpine" "alphabet" "alpaca")
      (let ((completion-preview-sort-function #'minibuffer--sort-by-length-alpha))
        (expect (predictions-tests--complete
                 "alp" nil
                 (lambda (result)
                   (pcase-let* ((`(,beg ,end ,table . ,_) result)
                                (`(,_ ,common ,suffixes)
                                 (completion-preview--try-table table beg end nil)))
                     (mapcar (lambda (suffix) (concat common suffix)) suffixes))))
                :to-equal '("alpine" "alphabet" "alpaca"))))))

;;; predictions-tests.el ends here
