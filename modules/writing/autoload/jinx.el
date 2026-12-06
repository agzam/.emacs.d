;;; modules/writing/autoload/jinx.el -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'subr-x)

;;; Ranking: how a fast typist mistypes, and how common a word is

(defconst typo--keys
  (seq-mapcat (lambda (row)
                (seq-map-indexed (lambda (char col)
                                   (cons char (cons (+ col (nth row '(0.0 0.25 0.75)))
                                                    (float row))))
                                 (nth row '("qwertyuiop" "asdfghjkl" "zxcvbnm"))))
              '(0 1 2))
  "Alist from each letter to the (X . Y) of its key on a QWERTY keyboard.")

(defun typo--neighbors-p (a b)
  "Non-nil when the keys of the characters A and B touch."
  (when-let* (((/= a b))
              (p (alist-get (downcase a) typo--keys))
              (q (alist-get (downcase b) typo--keys)))
    (<= (+ (expt (- (car p) (car q)) 2) (expt (- (cdr p) (cdr q)) 2)) 1.5625)))

(defun typo--substitution-cost (a b)
  "Return the cost of typing the character B for the character A."
  (cond ((= a b) 0.0)
        ((typo--neighbors-p a b) 1.0)
        ((and (memq a '(?a ?e ?i ?o ?u ?y)) (memq b '(?a ?e ?i ?o ?u ?y))) 1.3)
        (t 1.8)))

(defun typo--extra-cost (typo j)
  "Return the cost of the character at J of TYPO that the word lacks."
  (let ((char (aref typo j))
        (prev (and (< 0 j) (aref typo (1- j))))
        (next (and (< (1+ j) (length typo)) (aref typo (1+ j)))))
    (cond ((or (eql char prev) (eql char next)) 0.6)
          ((or (and prev (typo--neighbors-p char prev))
               (and next (typo--neighbors-p char next)))
           0.9)
          (t 1.6))))

(defun typo--missing-cost (word i)
  "Return the cost of leaving out the character at I of WORD."
  (if (and (< 0 i) (= (aref word i) (aref word (1- i)))) 0.5 1.0))

(defun typo-cost (word typo)
  "Return how unlikely a fast typist is to type WORD as TYPO.
A weighted optimal string alignment distance: swapped letters, neighbor
keys and doubled letters cost less than other edits."
  (let* ((a (downcase word))
         (b (downcase typo))
         (width (1+ (length b)))
         ;; Filled in place: a table rebuilt per cell is far slower.
         (table (make-vector (* (1+ (length a)) width) 0.0)))
    (cl-flet ((at (i j) (aref table (+ (* i width) j))))
      (dotimes (i (1+ (length a)))
        (dotimes (j width)
          (unless (= 0 i j)
            (aset table (+ (* i width) j)
                  (min (if (< 0 i) (+ (at (1- i) j) (typo--missing-cost a (1- i))) 1.0e9)
                       (if (< 0 j) (+ (at i (1- j)) (typo--extra-cost b (1- j))) 1.0e9)
                       (if (and (< 0 i) (< 0 j))
                           (+ (at (1- i) (1- j))
                              (typo--substitution-cost (aref a (1- i)) (aref b (1- j))))
                         1.0e9)
                       (if (and (< 1 i) (< 1 j)
                                (= (aref a (1- i)) (aref b (- j 2)))
                                (= (aref a (- i 2)) (aref b (1- j)))
                                (/= (aref a (1- i)) (aref a (- i 2))))
                           (+ (at (- i 2) (- j 2)) 0.8)
                         1.0e9))))))
      (at (length a) (length b)))))

(defvar word-counts-file (file-name-concat doom-data-dir "word-counts.txt")
  "Words with their counts in web text, a tab between, the most frequent first.
`fetch-word-counts' writes it.")

(defconst word-counts-source "https://norvig.com/ngrams/count_1w.txt"
  "URL of the counts that `fetch-word-counts' reads.")

(defvar word-counts--cache nil
  "(FILE TABLE . FLOOR) of the counts read last; see `word-counts--read'.")

(defun word-counts--read ()
  "Return (TABLE . FLOOR) of `word-counts-file', or nil without the file.
TABLE maps a word to its count; FLOOR is the log count a missing word
gets.  The file is read again only when its name changes."
  (let ((file word-counts-file))
    (unless (equal file (car word-counts--cache))
      (setq word-counts--cache
            (cons file
                  (when (file-readable-p file)
                    (with-temp-buffer
                      (insert-file-contents file)
                      (goto-char (point-min))
                      (let ((table (make-hash-table :test #'equal :size 100000)))
                        ;; Matches in place: splitting into lines first is 5x slower.
                        (while (re-search-forward "^\\([^\t\n]+\\)\t\\([0-9]+\\)$" nil t)
                          (puthash (match-string-no-properties 1)
                                   (string-to-number (match-string-no-properties 2))
                                   table))
                        (goto-char (point-max))
                        (when (re-search-backward "\t\\([0-9]+\\)$" nil t)
                          (cons table
                                (- (log (max 1 (string-to-number (match-string 1)))) 2)))))))))
    (cdr word-counts--cache)))

;;;###autoload
(defun word-log-count (word)
  "Return the log of how often WORD occurs in web text, or 0 without counts.
A word of several parts counts as its rarest part, less 2."
  (pcase (word-counts--read)
    (`(,table . ,floor)
     (let ((logs (mapcar (lambda (part)
                           (if-let* ((count (gethash part table))) (log count) floor))
                         (split-string (downcase word) "[ '’-]" t))))
       (cond ((null logs) floor)
             ((cdr logs) (- (apply #'min logs) 2))
             (t (car logs)))))
    (_ 0.0)))

;;;###autoload
(defun fetch-word-counts ()
  "Write `word-counts-file' with the 100,000 most frequent web words."
  (interactive)
  (require 'url-handlers)
  (let ((lines (with-temp-buffer
                 (url-insert-file-contents word-counts-source)
                 (take 100000 (split-string (buffer-string) "\n" t)))))
    (make-directory (file-name-directory word-counts-file) t)
    (with-temp-file word-counts-file
      (insert (string-join lines "\n") "\n"))
    (setq word-counts--cache nil)
    (message "Wrote %d words to %s" (length lines) word-counts-file)))

;;; Correcting the last misspelling

(defvar jinx-autocorrect-window 5
  "Seconds after a correction during which `jinx-autocorrect-last' cycles it.")

(defvar jinx-autocorrect-log-file (file-name-concat doom-state-dir "jinx-autocorrect.log")
  "File that gets a line per finished correction, and teaches the ranking.
Nil keeps no log and learns only for the session.")

(defvar jinx-autocorrect-abbrev-after 3
  "Picks of one word for a typo, and of no other, that make them an abbrev.
Nil makes none.")

(defconst jinx-autocorrect--abbrev-heading ";; learned from jinx-autocorrect-last"
  "Comment above the abbrevs that corrections add to `abbrev-file-name'.")

(defvar jinx-autocorrect--session nil
  "Plist of the last correction while `jinx-autocorrect-last' can cycle it.
:buffer, :start and :end markers around the word put in, :typo, :words
ranked, :index of the word shown, :presses, :jinx in jinx's order, and
:tick, the buffer's text tick after the last press.")

(defvar jinx-autocorrect--timer nil
  "Timer that ends the session once `jinx-autocorrect-window' passes.")

(defvar jinx-autocorrect--picks-cache nil
  "(FILE . TABLE): TABLE maps a typo to its picks, (WORD . COUNT), latest first.")

(defun jinx-autocorrect--last-overlay (beg end)
  "Overlay of the last misspelling between BEG and END."
  ;; `jinx--force-overlays' rotates its result around point, which sits
  ;; outside the zone while this runs, so sort by position instead.
  (car (last (sort (jinx--force-overlays beg end t)
                   (lambda (a b) (< (overlay-start a) (overlay-start b)))))))

(defun jinx-autocorrect--suggestions (typo)
  "Return jinx's suggestions for TYPO in its order, without its save actions."
  (thread-last (jinx--correct-suggestions typo)
               (seq-remove (lambda (word)
                             (assq (aref word 0) (bound-and-true-p jinx--save-keys))))
               (mapcar #'substring-no-properties)))

(defun jinx-autocorrect--match-case (typo word)
  "Return WORD capitalized when TYPO is capitalized and WORD all lowercase."
  (let ((case-fold-search nil))
    (if (and (string-match-p "\\`[[:upper:]][[:lower:]]*\\'" typo)
             (string-match-p "\\`[^[:upper:]]+\\'" word))
        (concat (upcase (substring word 0 1)) (substring word 1))
      word)))

(defun jinx-autocorrect--case-penalty (typo word)
  "Return how much the case of WORD counts against it as a fix for TYPO."
  (cond ((and (< 1 (length word))
              (string= word (upcase word))
              (not (string= typo (upcase typo))))
         8.0)
        ((and (string= typo (downcase typo)) (not (string= word (downcase word))))
         2.0)
        (t 0.0)))

(defun jinx-autocorrect--read-log (file)
  "Return the entries of the log FILE, skipping lines that do not read."
  (with-temp-buffer
    (insert-file-contents file)
    (seq-keep (lambda (line) (condition-case nil (read line) (error nil)))
              (split-string (buffer-string) "\n" t))))

(defun jinx-autocorrect--count (table typo word)
  "Count one more pick of WORD for TYPO in TABLE, and return its count."
  (let* ((picks (gethash typo table))
         (count (1+ (or (cdr (assoc word picks)) 0))))
    (puthash typo
             (cons (cons word count)
                   (seq-remove (lambda (pick) (equal (car pick) word)) picks))
             table)
    count))

(defun jinx-autocorrect--picks ()
  "Return the table of past picks, read from the log when it is another file."
  (let ((file jinx-autocorrect-log-file))
    (if (and jinx-autocorrect--picks-cache
             (equal file (car jinx-autocorrect--picks-cache)))
        (cdr jinx-autocorrect--picks-cache)
      (let ((table (make-hash-table :test #'equal)))
        (when (and file (file-readable-p file))
          (dolist (entry (jinx-autocorrect--read-log file))
            (when (plist-get entry :picked)
              (jinx-autocorrect--count table (plist-get entry :typo)
                                       (plist-get entry :final)))))
        (setq jinx-autocorrect--picks-cache (cons file table))
        table))))

(defun jinx-autocorrect--past-pick (typo)
  "Return the word picked most often for TYPO, the latest on a tie, or nil.
A capitalized TYPO falls back on the picks of its lowercase form."
  (if-let* ((picks (gethash typo (jinx-autocorrect--picks))))
      (car (seq-reduce (lambda (best pick) (if (< (cdr best) (cdr pick)) pick best))
                       (cdr picks) (car picks)))
    (when-let* (((not (string= typo (downcase typo))))
                (word (jinx-autocorrect--past-pick (downcase typo))))
      (jinx-autocorrect--match-case typo word))))

(defun jinx-autocorrect--rank (typo words)
  "Return WORDS, the suggestions for TYPO, the likeliest fix first.
A cheap typo and a common word score high, a capital TYPO lacks low;
the word picked most often for TYPO before comes first."
  (let ((past (jinx-autocorrect--past-pick typo))
        (ranked (thread-last words
                             (mapcar (lambda (word) (jinx-autocorrect--match-case typo word)))
                             (seq-uniq)
                             (mapcar (lambda (word)
                                       (cons word (- (* 0.5 (word-log-count word))
                                                     (* 4 (typo-cost word typo))
                                                     (jinx-autocorrect--case-penalty typo word)))))
                             (seq-sort-by #'cdr #'>)
                             (mapcar #'car))))
    (if past (cons past (remove past ranked)) ranked)))

(defun jinx-autocorrect--append-abbrev (typo word)
  "Add TYPO and WORD to the global table in `abbrev-file-name', comments kept."
  (when (file-writable-p abbrev-file-name)
    (with-temp-buffer
      (insert-file-contents abbrev-file-name)
      (delay-mode-hooks (lisp-data-mode))
      (goto-char (point-min))
      (when (search-forward "(define-abbrev-table 'global-abbrev-table" nil t)
        (goto-char (match-beginning 0))
        (forward-sexp)
        ;; Back over the closing parens of the form and of its list.
        (backward-char)
        (skip-chars-backward " \t\n")
        (backward-char)
        (skip-chars-backward " \t\n")
        (unless (save-excursion (search-backward jinx-autocorrect--abbrev-heading nil t))
          (insert "\n\n    " jinx-autocorrect--abbrev-heading))
        (insert (format "\n    (%S %S nil :count 0)" typo word))
        (let ((coding-system-for-write 'utf-8-unix))
          (write-region nil nil abbrev-file-name nil 'silent))))))

(defun jinx-autocorrect--add-abbrev (typo word)
  "Make TYPO an abbrev for WORD, in `global-abbrev-table' and in its file.
Only a lowercase pair qualifies, and only a TYPO that is no abbrev yet."
  (let ((case-fold-search nil))
    (when (and (string-match-p "\\`[[:lower:]]+\\'" typo)
               (string-match-p "\\`[[:lower:]][[:lower:]' -]*\\'" word)
               (not (abbrev-expansion typo global-abbrev-table)))
      (let ((changed abbrevs-changed))
        (define-abbrev global-abbrev-table typo word nil :count 0)
        ;; Saving rewrites the file from the tables, which drops its comments.
        (setq abbrevs-changed changed))
      (jinx-autocorrect--append-abbrev typo word)
      (message "Abbrev added: %s -> %s" typo word))))

(defun jinx-autocorrect--learn (typo word)
  "Count WORD as picked for TYPO; make it an abbrev once picked enough."
  (let* ((table (jinx-autocorrect--picks))
         (count (jinx-autocorrect--count table typo word)))
    (when (and jinx-autocorrect-abbrev-after
               (<= jinx-autocorrect-abbrev-after count)
               (null (cdr (gethash typo table))))
      (jinx-autocorrect--add-abbrev typo word))))

(defun jinx-autocorrect--log (entry)
  "Append ENTRY, a plist, as a line of `jinx-autocorrect-log-file'."
  (when-let* ((file jinx-autocorrect-log-file))
    (with-demoted-errors "jinx-autocorrect: %S"
      (make-directory (file-name-directory file) t)
      (let ((coding-system-for-write 'utf-8-unix))
        (write-region (concat (prin1-to-string entry) "\n") nil file 'append 'silent)))))

(defun jinx-autocorrect--finish ()
  "End the session: learn from the word it left, log it, free its markers."
  (when jinx-autocorrect--timer
    (cancel-timer jinx-autocorrect--timer))
  (when-let* ((session jinx-autocorrect--session))
    (let* ((buffer (plist-get session :buffer))
           (start (plist-get session :start))
           (end (plist-get session :end))
           (words (plist-get session :words))
           (final (and (buffer-live-p buffer)
                       (with-current-buffer buffer
                         (buffer-substring-no-properties start end))))
           (picked (and (member final words) t)))
      (setq jinx-autocorrect--session nil
            jinx-autocorrect--timer nil)
      (set-marker start nil)
      (set-marker end nil)
      (when final
        ;; Learning first: it reads the log, which must not hold this line yet.
        (when picked
          (jinx-autocorrect--learn (plist-get session :typo) final))
        (jinx-autocorrect--log
         (list :time (format-time-string "%FT%T%z")
               :typo (plist-get session :typo) :final final :picked picked
               :presses (plist-get session :presses)
               :words (take 10 words) :jinx (take 10 (plist-get session :jinx))))))))

(defun jinx-autocorrect--live-session ()
  "Return the session while this buffer's text is as its last press left it."
  (when-let* ((session jinx-autocorrect--session)
              ((eq (plist-get session :buffer) (current-buffer)))
              ((eql (plist-get session :tick) (buffer-chars-modified-tick))))
    session))

(defun jinx-autocorrect--shown (index)
  "Note that the session shows its INDEXth word, and say which ten come next."
  (let* ((session jinx-autocorrect--session)
         (words (plist-get session :words))
         (next (append (seq-drop words (1+ index)) (take index words))))
    (message "%s%s%s"
             (string-join (take 10 next) ", ")
             (if (< 10 (length next)) ", …" "")
             (if (word-counts--read) "" "  [M-x fetch-word-counts ranks by word frequency]"))
    (setq jinx-autocorrect--session
          (thread-first session
                        (plist-put :index index)
                        (plist-put :tick (buffer-chars-modified-tick))))
    (when jinx-autocorrect--timer
      (cancel-timer jinx-autocorrect--timer))
    (setq jinx-autocorrect--timer
          (run-with-timer jinx-autocorrect-window nil #'jinx-autocorrect--finish))
    (undo-auto-amalgamate)))

(defun jinx-autocorrect--replace (session text)
  "Put TEXT in place of the word of SESSION, point staying after it."
  (let ((start (plist-get session :start)))
    (save-excursion
      (let ((pos (marker-position start)))
        (delete-region start (plist-get session :end))
        (goto-char pos)
        (insert-before-markers text)
        (set-marker start pos)))))

(defun jinx-autocorrect--cycle (session)
  "Put the next of the words of SESSION in place of the one shown."
  (let* ((words (plist-get session :words))
         (index (mod (1+ (plist-get session :index)) (length words))))
    (jinx-autocorrect--replace session (nth index words))
    (setq jinx-autocorrect--session
          (plist-put session :presses (1+ (plist-get session :presses))))
    (jinx-autocorrect--shown index)))

(defun jinx-autocorrect--prompt (session)
  "Put the typo of SESSION back and open jinx's dialog on it."
  (let ((start (marker-position (plist-get session :start)))
        (typo (plist-get session :typo)))
    (jinx-autocorrect--replace session typo)
    (jinx--correct-guard
     (jinx-correct-word start (+ start (length typo))))
    (jinx-autocorrect--finish)))

(defun jinx-autocorrect--correct (overlay)
  "Put the likeliest fix in place of the misspelling under OVERLAY."
  (let* ((start (overlay-start overlay))
         (typo (buffer-substring-no-properties start (overlay-end overlay)))
         (jinx-order (jinx-autocorrect--suggestions typo))
         (words (jinx-autocorrect--rank typo jinx-order)))
    (if (null words)
        (message "No suggestions for %s" typo)
      (jinx--correct-guard
       (jinx--correct-replace overlay (car words)))
      (setq jinx-autocorrect--session
            ;; Text typed right before or after the word stays out of it.
            (list :buffer (current-buffer)
                  :start (copy-marker start t)
                  :end (copy-marker (+ start (length (car words))))
                  :typo typo :words words :index 0 :presses 1 :jinx jinx-order))
      (jinx-autocorrect--shown 0)
      (pulse-momentary-highlight-region start (+ start (length (car words)))))))

;;;###autoload
(defun jinx-autocorrect-last (&optional prompt)
  "Correct the last misspelling with the likeliest word; repeat to cycle.
Typing on ends the cycle.  With PROMPT, open jinx's dialog on the typo
instead.  Each finished correction goes to `jinx-autocorrect-log-file'."
  (interactive "P")
  (if-let* ((session (jinx-autocorrect--live-session)))
      (if prompt
          (jinx-autocorrect--prompt session)
        (jinx-autocorrect--cycle session))
    (jinx-autocorrect--finish)
    (save-excursion
      (let* ((end (point))
             (overlay (jinx-autocorrect--last-overlay
                       (progn (backward-sentence 2) (point)) end)))
        (cond ((null overlay) (message "No misspelling to correct"))
              (prompt (jinx--correct-guard (jinx--correct-overlay overlay)))
              (t (jinx-autocorrect--correct overlay)))))))

;;;###autoload
(defun insert-comma ()
  "Cleverly insert comma."
  (interactive)
  (cond
   ;; I don't want char-equal to fail when (char-before) returns nil
   ;; so we use 'default char' #x1F436 which represents 🐶
   ((char-equal ?\s (or (char-before) #x1F436))
    (progn
      ;; find the previous word boundary while ignoring spaces
      (skip-syntax-backward " ")
      (insert ",")
      (forward-char)))
   ((char-equal ?\s (or (char-after) #x1F436))
    (progn
      (insert ",")
      (forward-char)))
   (t (insert ", "))))

;;;###autoload
(defun insert-dash ()
  "Cleverly insert a dash, quad dash turns it into an em-dash."
  (interactive)
  (if (and (not (< (point) 4))
           (string= (buffer-substring (- (point) 3) (point)) "---"))
      (progn
        (delete-char -3)
        (insert "— "))
    (insert "-")))

;;;###autoload
(defun jinx-mode-off-h (&rest _)
  "Turn `jinx-mode' off; hook-friendly for hooks of any arity."
  (jinx-mode -1))
