;;; modules/writing/autoload/jinx.el -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'subr-x)

;;; Ranking: how a fast typist mistypes, and how common a word is

(defconst typo--keys
  (seq-mapcat (lambda (row)
                (seq-mapcat (lambda (layout)
                              (seq-map-indexed (lambda (char col)
                                                 (cons char (cons (+ col (nth row '(0.0 0.25 0.75)))
                                                                  (float row))))
                                               (nth row layout)))
                            '(("qwertyuiop" "asdfghjkl" "zxcvbnm")
                              ("йцукенгшщзхъ" "фывапролджэ" "ячсмитьбю"))))
              '(0 1 2))
  "Alist from each letter to the (X . Y) of its key on a QWERTY keyboard.
Cyrillic letters sit on the keys that `russian-computer' gives them.")

(defconst typo--vowels (string-to-list "aeiouyаеёиоуыэюя")
  "Latin and Cyrillic vowels.")

(defun typo--base (char)
  "Return the Latin CHAR without its accent, ё as е, any other CHAR as is."
  (cond ((eq char ?ё) ?е)
        ((eq (aref char-script-table char) 'latin)
         ;; A compatibility decomposition starts with a tag, not a letter.
         (let ((base (car (get-char-code-property char 'decomposition))))
           (if (characterp base) base char)))
        (t char)))

(defun typo--neighbors-p (a b)
  "Non-nil when the keys of the characters A and B touch."
  (when-let* (((/= a b))
              (p (alist-get (typo--base (downcase a)) typo--keys))
              (q (alist-get (typo--base (downcase b)) typo--keys)))
    (<= (+ (expt (- (car p) (car q)) 2) (expt (- (cdr p) (cdr q)) 2)) 1.5625)))

(defun typo--substitution-cost (a b)
  "Return the cost of typing the character B for the character A.
Leaving out an accent, or the dots of ё, costs least."
  (if (= a b)
      0.0
    (let ((base-a (typo--base a))
          (base-b (typo--base b)))
      (cond ((= base-a base-b) 0.3)
            ((typo--neighbors-p a b) 1.0)
            ((and (memq base-a typo--vowels) (memq base-b typo--vowels)) 1.3)
            (t 1.8)))))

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
  "English words with their counts, a tab between, the most frequent first.
The counts of the other languages of `word-counts-sources' sit next to it,
the language in the name.  `fetch-word-counts' writes them all.")

(defvar word-counts-sources
  '(("en" . "https://norvig.com/ngrams/count_1w.txt")
    ("es" . "https://raw.githubusercontent.com/hermitdave/FrequencyWords/master/content/2018/es/es_50k.txt")
    ("ru" . "https://raw.githubusercontent.com/hermitdave/FrequencyWords/master/content/2018/ru/ru_50k.txt"))
  "Languages, coded as jinx's dictionaries are, and the URLs of their counts.
English counts come from web text, the others from film subtitles.")

(defvar word-counts--cache nil
  "Alist from a counts file to what `word-counts--read' read from it.")

(defun word-counts--file (language)
  "Return the counts file of LANGUAGE, a code of `word-counts-sources'."
  (if (equal language "en")
      word-counts-file
    (concat (file-name-sans-extension word-counts-file) "-" language ".txt")))

(defun word-counts--read (language)
  "Return (TABLE LOG-TOTAL . FLOOR) for the counts of LANGUAGE, or nil.
TABLE maps a word to its count, LOG-TOTAL is the log of all counts, and
FLOOR the log share of the rarest word less 2, which a missing word gets.
Each file is read once, a missing one too."
  (let ((file (word-counts--file language)))
    (if-let* ((cached (assoc file word-counts--cache)))
        (cdr cached)
      (let ((data (when (file-readable-p file)
                    (with-temp-buffer
                      (insert-file-contents file)
                      (goto-char (point-min))
                      (let ((table (make-hash-table :test #'equal :size 100000))
                            (total 0)
                            (least nil))
                        ;; Matches in place: splitting into lines first is 5x slower.
                        (while (re-search-forward "^\\([^\t\n]+\\)\t\\([0-9]+\\)$" nil t)
                          (let ((count (string-to-number (match-string-no-properties 2))))
                            (puthash (match-string-no-properties 1) count table)
                            (setq total (+ total count)
                                  least count)))
                        (when least
                          (let ((log-total (log total)))
                            (cons table
                                  (cons log-total
                                        (thread-first least (max 1) (log) (- log-total 2)))))))))))
        (push (cons file data) word-counts--cache)
        data))))

;;;###autoload
(defun word-log-frequency (word language)
  "Return the log of the share of WORD in the words of LANGUAGE.
Without counts for LANGUAGE the English ones serve, and without those 0.
A word of several parts counts as its rarest part, less 2."
  (pcase (or (word-counts--read language) (word-counts--read "en"))
    (`(,table ,log-total . ,floor)
     (let ((logs (mapcar (lambda (part)
                           (if-let* ((count (gethash part table)))
                               (- (log (max count 1)) log-total)
                             floor))
                         (split-string (downcase word) "[ '’-]" t))))
       (cond ((null logs) floor)
             ((cdr logs) (- (apply #'min logs) 2))
             (t (car logs)))))
    (_ 0.0)))

;;;###autoload
(defun word-counts-read-all ()
  "Read the counts of every language of `word-counts-sources'."
  (mapc #'word-counts--read (mapcar #'car word-counts-sources)))

;;;###autoload
(defun fetch-word-counts ()
  "Write the counts of each language of `word-counts-sources'.
Each file keeps the 100,000 most frequent words of its source."
  (interactive)
  (require 'url-handlers)
  (let ((written
         (mapcar (lambda (source)
                   (let ((file (word-counts--file (car source)))
                         (lines (with-temp-buffer
                                  (url-insert-file-contents (cdr source))
                                  (thread-last (split-string (buffer-string) "\n" t)
                                               (take 100000)
                                               (mapcar (lambda (line)
                                                         (pcase-let ((`(,word ,count)
                                                                      (split-string line "[ \t]+" t)))
                                                           (concat word "\t" count))))))))
                     (make-directory (file-name-directory file) t)
                     (with-temp-file file
                       (insert (string-join lines "\n") "\n"))
                     (format "%s %d" (car source) (length lines))))
                 word-counts-sources)))
    (setq word-counts--cache nil)
    (message "Wrote word counts (%s) next to %s" (string-join written ", ") word-counts-file)))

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

(defvar jinx-autocorrect-language-bonus 1.0
  "Score a word gets for being of the language the input method types.
A higher bonus ranks Spanish typed without an input method worse.")

(defun jinx-autocorrect--script (word)
  "Return the script of the first letter of WORD, or nil without a letter."
  (when-let* ((pos (string-match-p "[[:alpha:]]" word)))
    (aref char-script-table (aref word pos))))

(defun jinx-autocorrect--suggestions (typo)
  "Return (WORD . LANGUAGE) for jinx's suggestions for TYPO, in its order.
LANGUAGE is the code of the dictionary that suggests WORD, nil for a word
of the session.  Words in another script than TYPO are left out."
  (let ((script (jinx-autocorrect--script typo)))
    (thread-last
      (append (seq-mapcat (lambda (dict)
                            (let ((language (thread-first (jinx--mod-describe dict)
                                                          (car)
                                                          (split-string "_")
                                                          (car))))
                              (mapcar (lambda (word) (cons word language))
                                      (jinx--mod-suggest dict typo))))
                          jinx--dicts)
              (mapcar #'list (jinx--session-suggestions typo)))
      (seq-filter (lambda (pair) (eq (jinx-autocorrect--script (car pair)) script)))
      (mapcar (lambda (pair) (cons (substring-no-properties (car pair)) (cdr pair)))))))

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

(defun jinx-autocorrect--score (typo word languages language)
  "Return how likely WORD, of LANGUAGES, fixes TYPO typed in LANGUAGE.
A cheap typo and a word common in its languages score high, a word of
LANGUAGE higher, a capital that TYPO lacks low."
  (- (+ (thread-last languages
                     (mapcar (lambda (lang) (word-log-frequency word (or lang language "en"))))
                     (apply #'max)
                     (* 0.5))
        (if (and language (member language languages)) jinx-autocorrect-language-bonus 0.0))
     (* 4 (typo-cost word typo))
     (jinx-autocorrect--case-penalty typo word)))

(defun jinx-autocorrect--rank (typo candidates &optional language)
  "Return the words of CANDIDATES, fixes for TYPO, the likeliest first.
CANDIDATES are (WORD . LANGUAGE) pairs; LANGUAGE is the one typed.  The
word picked most often for TYPO before comes first, the rest by
`jinx-autocorrect--score'."
  (let* ((past (jinx-autocorrect--past-pick typo))
         (cased (mapcar (lambda (pair)
                          (cons (jinx-autocorrect--match-case typo (car pair)) (cdr pair)))
                        candidates))
         (ranked (thread-last (seq-uniq (mapcar #'car cased))
                              (mapcar (lambda (word)
                                        (let ((languages (thread-last cased
                                                                      (seq-filter (lambda (pair)
                                                                                    (equal (car pair) word)))
                                                                      (mapcar #'cdr)
                                                                      (seq-uniq))))
                                          (cons word (jinx-autocorrect--score
                                                      typo word languages language)))))
                              (seq-sort-by #'cdr #'>)
                              (mapcar #'car))))
    (if past (cons past (remove past ranked)) ranked)))

;;;###autoload
(defun jinx-rank-suggestions-a (suggest word)
  "Order the suggestions that SUGGEST lists for WORD as `,,' cycles them.
Words in another script than WORD go; jinx's save actions stay last."
  (let ((actions (seq-filter (lambda (cand) (assq (aref cand 0) (bound-and-true-p jinx--save-keys)))
                             (funcall suggest word)))
        (ranked (jinx-autocorrect--rank word (jinx-autocorrect--suggestions word)
                                        (input-method-language)))
        (list (cons nil nil))
        (seen (make-hash-table :test #'equal)))
    ;; Copies: jinx numbers each word in place, and a past pick is shared.
    (dolist (cand ranked)
      (jinx--add-suggestion list seen (copy-sequence cand) "Suggestions"))
    (dolist (cand actions)
      (jinx--add-suggestion list seen cand (get-text-property 0 'jinx--group cand)
                            (get-text-property 0 'jinx--suffix cand)))
    (nreverse (car list))))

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
             (if (seq-every-p #'word-counts--read (mapcar #'car word-counts-sources))
                 ""
               "  [M-x fetch-word-counts ranks by word frequency]"))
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
         (candidates (jinx-autocorrect--suggestions typo))
         (words (jinx-autocorrect--rank typo candidates (input-method-language))))
    (if (null words)
        (message "No suggestions for %s" typo)
      (jinx--correct-guard
       (jinx--correct-replace overlay (car words)))
      (setq jinx-autocorrect--session
            ;; Text typed right before or after the word stays out of it.
            (list :buffer (current-buffer)
                  :start (copy-marker start t)
                  :end (copy-marker (+ start (length (car words))))
                  :typo typo :words words :index 0 :presses 1
                  :jinx (seq-uniq (mapcar #'car candidates))))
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
(defun comma-and-key ()
  "Act on the key typed after a comma, which the input method left as typed.
The comma and the period of its layout correct as `,,' and `,.' do; any
other key types the comma, then runs as if typed alone."
  (interactive)
  (let ((key last-command-event))
    (pcase (input-method-translate key)
      (?, (jinx-autocorrect-last))
      (?. (jinx-autocorrect-last :prompt))
      ;; Inserting the comma makes it `last-command-event'.
      (_ (self-insert-command 1 ?,)
         (push key unread-command-events)))))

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
