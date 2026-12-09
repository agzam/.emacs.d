;;; tests/writing/jinx-tests.el --- writing/autoload/jinx.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)
(require 'spec-test)

(load-module-file "modules/writing/autoload/input-method.el")
(load-module-file "modules/writing/autoload/jinx.el")

(s/def :autocorrect/buffer bufferp)
(s/def :autocorrect/start markerp)
(s/def :autocorrect/end markerp)
(s/def :autocorrect/typo stringp)
(s/def :autocorrect/final stringp)
(s/def :autocorrect/words (s/coll-of stringp :kind listp :min-count 1))
(s/def :autocorrect/jinx (s/coll-of stringp :kind listp))
(s/def :autocorrect/index natnump)
(s/def :autocorrect/presses natnump)
(s/def :autocorrect/tick integerp)
(s/def :autocorrect/time stringp)
(s/def :autocorrect/picked booleanp)
(s/def :autocorrect/session
       (s/keys :req-un [:autocorrect/buffer :autocorrect/start :autocorrect/end
                        :autocorrect/typo :autocorrect/words :autocorrect/index
                        :autocorrect/presses :autocorrect/jinx :autocorrect/tick]))
(s/def :autocorrect/log-entry
       (s/keys :req-un [:autocorrect/time :autocorrect/typo :autocorrect/final
                        :autocorrect/picked :autocorrect/presses :autocorrect/words
                        :autocorrect/jinx]))

(s/fdef typo-cost
  :args (s/cat :word stringp :typo stringp)
  :ret floatp
  :fn (lambda (%)
        (let ((args (plist-get % :args)))
          (eq (= 0 (plist-get % :ret))
              (string= (downcase (plist-get args :word))
                       (downcase (plist-get args :typo)))))))

(defconst jinx-tests--word-gen
  (gen/fmap (lambda (chars) (apply #'string chars))
            (gen/list (gen/elements '(?a ?b ?e ?q ?w ?s ?á ?ё ?е ?и ?й ?A ?E))))
  "Short words of Latin and Cyrillic letters, some accented or capital.")

(describe "insert-comma"
  (it "backs over preceding spaces and re-attaches the comma"
    (with-temp-buffer
      (insert "foo bar")
      (goto-char 5)                     ; right before "bar"
      (insert-comma)
      (expect (buffer-string) :to-equal "foo, bar")))

  (it "inserts a bare comma before an existing space"
    (with-temp-buffer
      (insert "foo bar")
      (goto-char 4)                     ; right after "foo"
      (insert-comma)
      (expect (buffer-string) :to-equal "foo, bar")))

  (it "inserts comma-space mid-word"
    (with-temp-buffer
      (insert "foobar")
      (goto-char 4)
      (insert-comma)
      (expect (buffer-string) :to-equal "foo, bar"))))

(describe "comma-and-key"
  :var (calls)
  (before-each (setq calls nil))

  (it "corrects on the comma and the period of the layout"
    (cl-letf (((symbol-function 'jinx-autocorrect-last)
               (lambda (&optional prompt) (push (list :prompt prompt) calls))))
      (with-temp-buffer
        (activate-input-method "russian-computer")
        (let ((last-command-event ??)) (comma-and-key))
        (let ((last-command-event ?/)) (comma-and-key))
        (expect (nreverse calls) :to-equal '((:prompt nil) (:prompt :prompt)))
        (expect (buffer-string) :to-equal ""))))

  (it "types the comma and hands any other key back to be read alone"
    (cl-letf (((symbol-function 'jinx-autocorrect-last)
               (lambda (&rest _) (push :called calls))))
      (with-temp-buffer
        (let ((unread-command-events nil)
              (last-command-event ??))
          (comma-and-key)
          (expect (buffer-string) :to-equal ",")
          (expect unread-command-events :to-equal '(??))
          (expect calls :to-be nil))))))

(describe "insert-dash"
  (it "inserts a plain dash"
    (with-temp-buffer
      (insert "foo")
      (insert-dash)
      (expect (buffer-string) :to-equal "foo-")))

  (it "turns a quad dash into an em-dash"
    (with-temp-buffer
      (insert "foo ---")
      (insert-dash)
      (expect (buffer-string) :to-equal "foo — ")))

  (it "stays a plain dash near buffer start"
    (with-temp-buffer
      (insert "--")
      (insert-dash)
      (expect (buffer-string) :to-equal "---"))))

(defvar jinx--save-keys)
(defvar jinx--dicts)

(defvar jinx-tests-force-args nil
  "Arguments the stubbed `jinx--force-overlays' was last called with.")

(defvar jinx-tests-dialog nil
  "Start, end and text of the region the stubbed `jinx-correct-word' opened on.")

(defun jinx-tests--misspellings (suggestions start end)
  "Overlays over the words between START and END that SUGGESTIONS lists.
Rotated so the list starts after point, as `jinx--get-overlays' does."
  (let ((case-fold-search nil)
        (regexp (regexp-opt (mapcar #'car suggestions) 'words)))
    (save-excursion
      (goto-char start)
      (let ((overlays (cl-loop while (re-search-forward regexp end t)
                               collect (make-overlay (match-beginning 0) (match-end 0)))))
        (append (seq-filter (lambda (ov) (<= (point) (overlay-start ov))) overlays)
                (seq-remove (lambda (ov) (<= (point) (overlay-start ov))) overlays))))))

(defun jinx-tests--dict-words (suggestions dict typo)
  "Return the words SUGGESTIONS lists for TYPO from the dictionary DICT.
A plain word comes from en_US, a (WORD . DICT) pair from DICT."
  (seq-keep (lambda (word)
              (pcase word
                ((pred stringp) (and (equal dict "en_US") word))
                (`(,w . ,d) (and (equal d dict) w))))
            (cdr (assoc typo suggestions))))

(defun jinx-tests--dicts (suggestions)
  "Return the dictionaries SUGGESTIONS takes words from, en_US first."
  (seq-uniq (cons "en_US" (seq-keep (lambda (word) (cdr-safe word))
                                    (seq-mapcat #'cdr suggestions)))))

(defmacro jinx-tests--with-jinx (suggestions &rest body)
  "Run BODY with jinx stubbed: SUGGESTIONS maps each misspelling to its words.
See `jinx-tests--dict-words' for the dictionary of each word."
  (declare (indent 1))
  `(let* ((suggestions ,suggestions)
          (jinx--dicts (jinx-tests--dicts suggestions)))
     (setq jinx-tests-force-args nil
           jinx-tests-dialog nil)
     (cl-letf (((symbol-function 'jinx--correct-guard)
                (cons 'macro (lambda (&rest forms) (macroexp-progn forms))))
               ;; jinx's own arglist, so an arity drift fails here too
               ((symbol-function 'jinx--force-overlays)
                (lambda (start end &optional visible)
                  (setq jinx-tests-force-args (list start end visible))
                  (jinx-tests--misspellings suggestions start end)))
               ((symbol-function 'jinx--mod-describe) (lambda (dict) (cons dict "test")))
               ((symbol-function 'jinx--mod-suggest)
                (lambda (dict word) (jinx-tests--dict-words suggestions dict word)))
               ((symbol-function 'jinx--session-suggestions) #'ignore)
               ;; jinx's own steps: the overlay would grow over WORD otherwise
               ((symbol-function 'jinx--correct-replace)
                (lambda (ov word)
                  (let ((start (overlay-start ov))
                        (end (overlay-end ov)))
                    (delete-overlay ov)
                    (goto-char end)
                    (insert-before-markers word)
                    (delete-region start end))))
               ((symbol-function 'jinx-correct-word)
                (lambda (&optional start end _initial)
                  (setq jinx-tests-dialog
                        (list start end (buffer-substring-no-properties start end)))))
               ((symbol-function 'pulse-momentary-highlight-region) #'ignore)
               ((symbol-function 'message) #'ignore))
       (unwind-protect (progn ,@body)
         ;; Dropped, not finished: the log of BODY is no longer bound here.
         (when jinx-autocorrect--timer
           (cancel-timer jinx-autocorrect--timer))
         (setq jinx-autocorrect--session nil
               jinx-autocorrect--timer nil)))))

(defmacro jinx-tests--with-counts (lines &rest body)
  "Run BODY with LINES, \"WORD<TAB>COUNT\" strings, as the only word counts."
  (declare (indent 1))
  `(jinx-tests--with-language-counts (list (cons "en" ,lines))
     ,@body))

(defmacro jinx-tests--with-language-counts (counts &rest body)
  "Run BODY with COUNTS, an alist from a language to its count lines."
  (declare (indent 1))
  `(let* ((dir (make-temp-file "word-counts" t))
          (word-counts-file (expand-file-name "word-counts.txt" dir))
          (word-counts-sources (mapcar (lambda (c) (cons (car c) "url")) ,counts))
          (word-counts--cache nil))
     (unwind-protect
         (progn
           (dolist (c ,counts)
             (with-temp-file (word-counts--file (car c))
               (insert (string-join (cdr c) "\n") "\n")))
           ,@body)
       (delete-directory dir t))))

(defun jinx-tests--en (&rest words)
  "Return WORDS as candidates of English."
  (mapcar (lambda (word) (cons word "en")) words))

(defmacro jinx-tests--with-log (var &rest body)
  "Run BODY with a fresh log file named by VAR, nothing learned yet."
  (declare (indent 1))
  `(let* ((,var (make-temp-file "jinx-autocorrect" nil ".log"))
          (jinx-autocorrect-log-file ,var)
          (jinx-autocorrect--picks-cache nil))
     (unwind-protect (progn ,@body)
       (delete-file ,var))))

(defun jinx-tests--log-entries (file)
  "Return the entries of the log FILE, oldest first."
  (with-temp-buffer
    (insert-file-contents file)
    (mapcar #'read (split-string (buffer-string) "\n" t))))

(describe "typo-cost"
  (it "charges swapped letters and neighbor keys less than a key far off"
    (expect (typo-cost "the" "teh") :to-equal 0.8)
    (expect (typo-cost "the" "thw") :to-equal 1.0)
    (expect (typo-cost "the" "thp") :to-equal 1.8))
  (it "charges a doubled letter less than a stray neighbor key, and that less than any key"
    (expect (typo-cost "good" "goood") :to-equal 0.6)
    (expect (typo-cost "good" "gbood") :to-equal 0.9)
    (expect (typo-cost "good" "gzood") :to-equal 1.6))
  (it "charges a letter of a double left out less than another letter left out"
    (expect (typo-cost "letter" "leter") :to-equal 0.5)
    (expect (typo-cost "letter" "lettr") :to-equal 1.0))
  (it "ignores case"
    (expect (typo-cost "The" "teh") :to-equal 0.8))
  (it "charges a left-out accent, or the dots of ё, least"
    (expect (typo-cost "canción" "cancion") :to-equal 0.3)
    (expect (typo-cost "niño" "nino") :to-equal 0.3)
    (expect (typo-cost "ещё" "еще") :to-equal 0.3))
  (it "knows the neighbor keys and the vowels of russian-computer"
    (expect (typo-cost "привет" "привкт") :to-equal 1.0)
    (expect (typo-cost "привет" "привит") :to-equal 1.3)
    (expect (typo-cost "привет" "прившт") :to-equal 1.8))
  (it "keeps й apart from и, two keys far apart"
    (expect (typo-cost "мой" "мои") :to-equal 1.8))
  (it "charges a doubled letter at the end of the typo as a doubled letter"
    (expect (typo-cost "go" "goo") :to-equal 0.6))
  (it "charges the second letter of a double at the start left out as a double"
    (expect (typo-cost "eel" "el") :to-equal 0.5))
  (it "charges the first letter left out, put in, or mistyped"
    (expect (typo-cost "the" "he") :to-equal 1.0)
    (expect (typo-cost "he" "the") :to-equal 1.6)
    (expect (typo-cost "a" "b") :to-equal 1.8))
  (it "is 0 exactly for the same word in any case"
    (stest/checking 'typo-cost '(:spec-test-check/opts (:num-tests 100 :max-size 8))))
  (it "lies between 0.3 and 1.8 times the Levenshtein distance"
    (tc/checking "bounded by string-distance" (:num-tests 100 :max-size 8)
        [word jinx-tests--word-gen typo jinx-tests--word-gen]
      (let ((cost (typo-cost word typo))
            (distance (string-distance (downcase word) (downcase typo))))
        (expect (<= (* 0.3 distance) (+ cost 1e-9)) :to-be t)
        (expect (<= cost (+ (* 1.8 distance) 1e-9)) :to-be t))))
  (it "charges a swap of two different letters at most 0.8"
    (tc/checking "swap" (:num-tests 100 :max-size 8)
        [word (gen/fmap (lambda (w) (concat "ab" w)) jinx-tests--word-gen)
         at gen/nat]
      (let* ((i (mod at (1- (length word))))
             (typo (concat (substring word 0 i) (substring word (1+ i) (+ i 2))
                           (substring word i (1+ i)) (substring word (+ i 2)))))
        (when (/= (downcase (aref word i)) (downcase (aref word (1+ i))))
          (expect (<= (typo-cost word typo) 0.8) :to-be t))))))

(describe "typo--neighbors-p"
  (it "takes keys on the next row three quarters of a key off as neighbors, not more"
    (expect (typo--neighbors-p ?w ?a) :to-be-truthy)
    (expect (typo--neighbors-p ?w ?d) :not :to-be-truthy))
  (it "is symmetric and never holds for a key and itself"
    (tc/checking "symmetric" (:num-tests 100)
        [a (gen/elements (mapcar #'car typo--keys))
         b (gen/elements (cons ?1 (mapcar #'car typo--keys)))]
      (expect (and (typo--neighbors-p a b) t) :to-be (and (typo--neighbors-p b a) t))
      (expect (typo--neighbors-p a a) :not :to-be-truthy))))

(describe "jinx-autocorrect--match-case"
  (it "leaves a word with a capital inside as it is"
    (expect (jinx-autocorrect--match-case "Iphone" "iPhone") :to-equal "iPhone"))
  (it "changes nothing but the case, and only for a capitalized typo"
    (tc/checking "case only" (:num-tests 100 :max-size 8)
        [typo jinx-tests--word-gen word jinx-tests--word-gen]
      (let ((got (jinx-autocorrect--match-case typo word)))
        (expect (downcase got) :to-equal (downcase word))
        (when (string= typo (downcase typo))
          (expect got :to-equal word))))))

(describe "jinx-autocorrect--case-penalty"
  (it "charges all caps 8, and a single capital letter only as a capital"
    (expect (jinx-autocorrect--case-penalty "thw" "THE") :to-equal 8.0)
    (expect (jinx-autocorrect--case-penalty "i" "I") :to-equal 2.0)))

(describe "jinx-autocorrect--script"
  (it "takes the first letter, and nil without one"
    (expect (jinx-autocorrect--script "-привет") :to-be 'cyrillic)
    (expect (jinx-autocorrect--script "123") :to-be nil)))

(describe "word-log-frequency"
  (it "gives the log share of a word, and a word not listed the lowest less 2"
    (jinx-tests--with-counts '("the\t1000" "and\t100" "rare\t10")
      (expect (word-log-frequency "the" "en") :to-equal (- (log 1000) (log 1110)))
      (expect (word-log-frequency "The" "en") :to-equal (- (log 1000) (log 1110)))
      (expect (word-log-frequency "zzz" "en") :to-equal (- (log 10) (log 1110) 2))))
  (it "takes a listed count of 0 as 1"
    (jinx-tests--with-counts '("the\t1000" "one\t1" "none\t0")
      (expect (word-log-frequency "none" "en") :to-equal (word-log-frequency "one" "en"))))
  (it "counts a word of several parts as its rarest part, less 2"
    (jinx-tests--with-counts '("the\t1000" "and\t100")
      (expect (word-log-frequency "and the" "en") :to-equal (- (log 100) (log 1100) 2))))
  (it "reads each language's counts from its own file"
    (jinx-tests--with-language-counts '(("en" "the\t1000" "que\t10") ("es" "que\t30" "de\t10"))
      (expect (word-log-frequency "que" "es") :to-equal (- (log 30) (log 40)))
      (expect (word-log-frequency "que" "en") :to-equal (- (log 10) (log 1010)))))
  (it "takes the English counts for a language without its own"
    (jinx-tests--with-counts '("the\t1000" "que\t10")
      (expect (word-log-frequency "que" "es") :to-equal (- (log 10) (log 1010)))))
  (it "gives 0 without any counts"
    (let ((word-counts-file (expand-file-name "no-counts.txt" temporary-file-directory))
          (word-counts--cache nil))
      (expect (word-log-frequency "the" "en") :to-equal 0.0)))
  (it "gives 0 for a counts file with no count in it"
    (jinx-tests--with-counts '("no counts here")
      (expect (word-log-frequency "the" "en") :to-equal 0.0)))
  (it "takes a rarest count of 0 as 1 for a word not listed"
    (jinx-tests--with-counts '("the\t10" "zero\t0")
      (expect (word-log-frequency "zzz" "en") :to-equal (- (log 1) (log 10) 2))))
  (it "reads each file once"
    (jinx-tests--with-counts '("the\t10" "and\t10")
      (let ((before (word-log-frequency "the" "en")))
        (delete-file word-counts-file)
        (expect (word-log-frequency "the" "en") :to-equal before))))
  (it "ignores an apostrophe that starts the word, and gives a word of no parts the floor"
    (jinx-tests--with-counts '("the\t1000" "and\t100" "rare\t10")
      (expect (word-log-frequency "'the" "en") :to-equal (word-log-frequency "the" "en"))
      (expect (word-log-frequency "-" "en") :to-equal (- (log 10) (log 1110) 2))))
  (it "ranks a more frequent word higher, and a word not listed below all listed"
    (tc/checking "frequency order" (:num-tests 50 :max-size 10)
        ;; A counts file lists the most frequent word first.
        [counts (gen/fmap (lambda (cs) (sort cs (lambda (a b) (< b a))))
                          (gen/not-empty (gen/list (gen/choose 1 1000))))]
      (let ((lines (seq-map-indexed (lambda (count i) (format "w%c\t%d" (+ ?a i) count))
                                    counts)))
        (jinx-tests--with-counts lines
          (let ((logs (seq-map-indexed (lambda (_ i) (word-log-frequency (format "w%c" (+ ?a i)) "en"))
                                       counts))
                (missing (word-log-frequency "absent" "en")))
            (expect (seq-every-p (lambda (l) (<= l 0)) logs) :to-be t)
            (expect (seq-every-p (lambda (l) (< missing l)) logs) :to-be t)
            (seq-mapn (lambda (c1 l1)
                        (seq-mapn (lambda (c2 l2)
                                    (when (< c1 c2) (expect (< l1 l2) :to-be t)))
                                  counts logs))
                      counts logs)))))))

(describe "word-counts-read-all"
  (it "reads the counts of every language"
    (jinx-tests--with-language-counts '(("en" "the\t10") ("es" "que\t10"))
      (word-counts-read-all)
      (expect (mapcar #'car word-counts--cache)
              :to-have-same-items-as (list (word-counts--file "en") (word-counts--file "es"))))))

(describe "fetch-word-counts"
  (it "writes each language's counts, tab separated, and drops the counts read before"
    (let* ((dir (make-temp-file "word-counts" t))
           (word-counts-file (expand-file-name "sub/word-counts.txt" dir))
           (word-counts-sources '(("en" . "https://en") ("es" . "https://es")))
           (word-counts--cache '(("old" . nil))))
      (unwind-protect
          (cl-letf (((symbol-function 'url-insert-file-contents)
                     (lambda (url)
                       (insert (if (equal url "https://en") "the\t9\nand\t8\n" "de 5\nque 4\n"))))
                    ((symbol-function 'message) #'ignore))
            (fetch-word-counts)
            (expect (with-temp-buffer
                      (insert-file-contents word-counts-file)
                      (buffer-string))
                    :to-equal "the\t9\nand\t8\n")
            (expect (with-temp-buffer
                      (insert-file-contents (expand-file-name "sub/word-counts-es.txt" dir))
                      (buffer-string))
                    :to-equal "de\t5\nque\t4\n")
            (expect word-counts--cache :to-be nil))
        (delete-directory dir t))))

  (it "says how many words each language got, and keeps at most 100,000"
    (let* ((dir (file-truename (make-temp-file "word-counts" t)))
           (word-counts-file (expand-file-name "word-counts.txt" dir))
           (word-counts-sources '(("en" . "https://en") ("es" . "https://es")))
           (word-counts--cache nil)
           (said nil))
      (unwind-protect
          (cl-letf (((symbol-function 'url-insert-file-contents)
                     (lambda (url)
                       (if (equal url "https://es")
                           (insert "de 5\n")
                         (dotimes (i 100001) (insert "w" (number-to-string i) " 1\n")))))
                    ((symbol-function 'message)
                     (lambda (format &rest args) (setq said (apply #'format format args)))))
            (fetch-word-counts)
            (expect said :to-equal (format "Wrote word counts (en 100000, es 1) next to %s"
                                           word-counts-file))
            (expect (with-temp-buffer
                      (insert-file-contents word-counts-file)
                      (count-lines (point-min) (point-max)))
                    :to-equal 100000))
        (delete-directory dir t))))

  (it "writes counts that read back as the words and counts of the source"
    (tc/checking "round trip" (:num-tests 30 :max-size 10)
        [pairs (gen/list (gen/tuple (gen/not-empty gen/string-alphanumeric) gen/nat
                                    (gen/elements '(" " "\t" "  " " \t"))
                                    (gen/elements '("" " " "\t"))))]
      (let* ((pairs (seq-uniq (mapcar (lambda (v) (append v nil)) pairs)
                              (lambda (a b) (equal (car a) (car b)))))
             (dir (file-truename (make-temp-file "word-counts" t)))
             (word-counts-file (expand-file-name "word-counts.txt" dir))
             (word-counts-sources '(("en" . "https://en")))
             (word-counts--cache nil))
        (unwind-protect
            (cl-letf (((symbol-function 'url-insert-file-contents)
                       (lambda (_url)
                         (pcase-dolist (`(,word ,count ,sep ,lead) pairs)
                           (insert lead word sep (number-to-string count) "\n"))))
                      ((symbol-function 'message) #'ignore))
              (fetch-word-counts)
              (if-let* ((table (car (word-counts--read "en"))))
                  (progn
                    (expect (hash-table-count table) :to-equal (length pairs))
                    (pcase-dolist (`(,word ,count . ,_) pairs)
                      (expect (gethash word table) :to-equal count)))
                (expect pairs :to-be nil)))
          (delete-directory dir t))))))

(describe "jinx-autocorrect--suggestions"
  (it "lists each dictionary's words with its language, in jinx's order"
    (jinx-tests--with-jinx '(("porqeu" "pique" ("porque" . "es") ("porqué" . "es") "torque"))
      (expect (jinx-autocorrect--suggestions "porqeu")
              :to-equal '(("pique" . "en") ("torque" . "en") ("porque" . "es") ("porqué" . "es")))))
  (it "leaves out words in another script than the typo"
    (jinx-tests--with-jinx '(("превет" "W" "Y" ("привет" . "ru") ("a" . "es")))
      (expect (jinx-autocorrect--suggestions "превет") :to-equal '(("привет" . "ru")))))
  (it "keeps words of jinx's session, with no language"
    (jinx-tests--with-jinx '(("wrod" "word"))
      (cl-letf (((symbol-function 'jinx--session-suggestions) (lambda (_) '("wrd"))))
        (expect (jinx-autocorrect--suggestions "wrod")
                :to-equal '(("word" . "en") ("wrd")))))))

(describe "jinx-autocorrect--rank"
  (it "puts first the common word that a fast typist mistyped"
    (jinx-tests--with-counts '("and\t1000" "an\t900" "dan\t10")
      (jinx-tests--with-log _log
        (expect (car (jinx-autocorrect--rank "adn" (jinx-tests--en "Adan" "Aden" "Dan" "and")))
                :to-equal "and"))))
  (it "capitalizes the words for a capitalized typo"
    (jinx-tests--with-counts '("the\t1000" "tech\t100")
      (jinx-tests--with-log _log
        (expect (take 2 (jinx-autocorrect--rank "Teh" (jinx-tests--en "the" "tech" "TEH")))
                :to-equal '("The" "Tech")))))
  (it "ranks a name, and lower still all caps, below the same word in lowercase"
    (jinx-tests--with-log _log
      (expect (jinx-autocorrect--rank "thw" (jinx-tests--en "THE" "The" "the"))
              :to-equal '("the" "The" "THE"))))
  (it "puts the word of the language typed first among equals"
    (jinx-tests--with-log _log
      (let ((candidates '(("abc" . "en") ("abd" . "es"))))
        (expect (jinx-autocorrect--rank "ab" candidates "en") :to-equal '("abc" "abd"))
        (expect (jinx-autocorrect--rank "ab" candidates "es") :to-equal '("abd" "abc")))))
  (it "weighs a word by its share in its own language, not by its count"
    ;; abc has the larger count, abd the larger share of its language
    (jinx-tests--with-language-counts '(("en" "the\t1000000000" "abc\t1000")
                                        ("es" "de\t200" "abd\t100"))
      (jinx-tests--with-log _log
        (expect (jinx-autocorrect--rank "ab" '(("abc" . "en") ("abd" . "es")))
                :to-equal '("abd" "abc")))))
  (it "puts the fix of a dropped accent first"
    (jinx-tests--with-log _log
      (expect (car (jinx-autocorrect--rank "cancion" '(("canon" . "en") ("cannon" . "en")
                                                       ("canción" . "es"))
                                           "en"))
              :to-equal "canción")))
  (it "puts first the word picked most often for the typo, the latest on a tie"
    (jinx-tests--with-counts '("file\t1000" "field\t100")
      (jinx-tests--with-log log
        (with-temp-file log
          (dolist (final '("field" "field" "file"))
            (prin1 (list :typo "fiel" :final final :picked t) (current-buffer))
            (insert "\n"))
          (prin1 (list :typo "fiel" :final "feel" :picked nil) (current-buffer))
          (insert "\n"))
        (expect (car (jinx-autocorrect--rank "fiel" (jinx-tests--en "file" "field" "feel")))
                :to-equal "field")
        (expect (car (jinx-autocorrect--rank "Fiel" (jinx-tests--en "file" "field" "feel")))
                :to-equal "Field"))))
  (it "lets a cheaper typo beat a word only 20 times as common"
    (jinx-tests--with-counts '("thy\t2000" "the\t100")
      (jinx-tests--with-log _log
        (expect (jinx-autocorrect--rank "thw" (jinx-tests--en "thy" "the"))
                :to-equal '("the" "thy")))))
  (it "without counts or picks, ranks each word once, the cheapest typo first"
    (tc/checking "rank by cost" (:num-tests 100 :max-size 6)
        [typo (gen/fmap #'downcase jinx-tests--word-gen)
         words (gen/list (gen/fmap #'downcase jinx-tests--word-gen))]
      (let ((word-counts-file (expand-file-name "no-counts.txt" temporary-file-directory))
            (word-counts--cache nil)
            (jinx-autocorrect-log-file nil)
            (jinx-autocorrect--picks-cache nil))
        (let ((ranked (jinx-autocorrect--rank typo (apply #'jinx-tests--en words))))
          (expect ranked :to-have-same-items-as (seq-uniq words))
          (expect (length ranked) :to-equal (length (seq-uniq words)))
          (seq-mapn (lambda (a b)
                      (expect (<= (typo-cost a typo) (typo-cost b typo)) :to-be t))
                    ranked (cdr ranked)))))))

(describe "jinx-autocorrect--suggestions property"
  (it "keeps, in jinx's order, the words of the typo's script"
    (let ((word-gen (gen/let [script (gen/elements '(latin cyrillic digits))
                              digit gen/boolean
                              letters (gen/not-empty (gen/list (gen/elements '(0 1 2))))]
                      (cons script
                            (concat (if digit "7" "")
                                    (mapconcat (lambda (i)
                                                 (string (aref (pcase script
                                                                 ('latin "abc")
                                                                 ('cyrillic "абв")
                                                                 ('digits "123"))
                                                               i)))
                                               letters ""))))))
      (tc/checking "same script" (:num-tests 100 :max-size 8)
          [typo (gen/such-that (lambda (w) (not (eq (car w) 'digits))) word-gen)
           words (gen/list word-gen)]
        (jinx-tests--with-jinx (list (cons (cdr typo) (mapcar #'cdr words)))
          (expect (jinx-autocorrect--suggestions (cdr typo))
                  :to-equal (thread-last words
                                         (seq-filter (lambda (w) (eq (car w) (car typo))))
                                         (mapcar (lambda (w) (cons (cdr w) "en"))))))))))

(defun jinx-tests--add-suggestion (list ht word group &optional suffix)
  "Stand-in for `jinx--add-suggestion': number WORD, keep it in LIST and HT.
GROUP and SUFFIX go on WORD as properties."
  (unless (gethash word ht)
    (add-text-properties 0 (length word)
                         (list 'jinx--group group 'jinx--suffix suffix
                               'jinx--prefix (format "%d " (1+ (hash-table-count ht))))
                         word)
    (push word (car list))
    (puthash word t ht)))

(describe "jinx-rank-suggestions-a"
  (it "lists the ranked words first, then jinx's save actions, numbered anew"
    (jinx-tests--with-jinx '(("превет" "W" "Y" ("пресет" . "ru") ("привет" . "ru")))
      (jinx-tests--with-language-counts '(("en" "the\t100") ("ru" "привет\t1000" "пресет\t1"))
        (jinx-tests--with-log _log
          (let* ((jinx--save-keys '((?@ . ignore)))
                 (suggest (lambda (_word)
                            (list "W" "Y" "пресет" "привет"
                                  (propertize "@превет" 'jinx--group "Accept and save"
                                              'jinx--suffix " [File]"))))
                 (got (cl-letf (((symbol-function 'jinx--add-suggestion)
                                 #'jinx-tests--add-suggestion))
                        (jinx-rank-suggestions-a suggest "превет"))))
            (expect (mapcar #'substring-no-properties got)
                    :to-equal '("привет" "пресет" "@превет"))
            (expect (mapcar (lambda (cand) (get-text-property 0 'jinx--prefix cand)) got)
                    :to-equal '("1 " "2 " "3 "))
            (expect (get-text-property 0 'jinx--group (nth 0 got)) :to-equal "Suggestions")
            (expect (get-text-property 0 'jinx--group (nth 2 got)) :to-equal "Accept and save")
            (expect (get-text-property 0 'jinx--suffix (nth 2 got)) :to-equal " [File]")))))))

(describe "jinx-autocorrect-last"
  (before-each
    (setq jinx-autocorrect--session nil
          jinx-autocorrect--picks-cache nil))

  (it "asks jinx--force-overlays for visible overlays positionally"
    (with-temp-buffer
      (insert "Fix the wrod.")
      (jinx-tests--with-jinx '(("wrod" "word" "ward"))
        (jinx-tests--with-log _log
          (jinx-autocorrect-last)
          (expect jinx-tests-force-args :to-equal (list (point-min) (point-max) t))
          (expect (buffer-string) :to-equal "Fix the word.")
          (expect (marker-position (plist-get jinx-autocorrect--session :start))
                  :to-equal 9)))))

  (it "corrects the misspelling nearest to point, whatever order jinx returns"
    ;; `jinx--get-overlays' rotates its result around point, so the list
    ;; jinx hands over need not end on the word the user just typed.
    (with-temp-buffer
      (insert "Kubernets is fine. I made a mistke")
      (jinx-tests--with-jinx '(("mistke" "mistake") ("Kubernets" "Kubernetes"))
        (jinx-tests--with-log _log
          (jinx-autocorrect-last)
          (expect (buffer-string) :to-equal "Kubernets is fine. I made a mistake")))))

  (it "cycles the ranked words on each press, wrapping, point after the word"
    (with-temp-buffer
      (insert "I typed adn")
      (jinx-tests--with-jinx '(("adn" "Adan" "and" "an"))
        (jinx-tests--with-counts '("and\t1000" "an\t900")
          (jinx-tests--with-log _log
            (expect (cl-loop repeat 4
                             do (jinx-autocorrect-last)
                             collect (buffer-string))
                    :to-equal '("I typed and" "I typed an" "I typed Adan" "I typed and"))
            (expect (point) :to-equal (point-max)))))))

  (it "says which ten words come next in the cycle"
    (with-temp-buffer
      (insert "I typed adn")
      (jinx-tests--with-jinx '(("adn" "and" "an" "ad" "add" "ads" "aid" "aide"
                                "aids" "ado" "adz" "Ada" "Adan"))
        (jinx-tests--with-counts '("and\t1000")
          (jinx-tests--with-log _log
            (let ((said nil))
              (cl-letf (((symbol-function 'message)
                         (lambda (format &rest args) (push (apply #'format format args) said))))
                (jinx-autocorrect-last)
                (let ((words (plist-get jinx-autocorrect--session :words)))
                  (expect (car said)
                          :to-equal (concat (string-join (take 10 (cdr words)) ", ") ", …"))
                  ;; on the last word the cycle goes on from the first
                  (dotimes (_ 11) (jinx-autocorrect-last))
                  (expect (car said)
                          :to-equal (concat (string-join (take 10 words) ", ") ", …")))))))))
    (with-temp-buffer
      (insert "I typed adn")
      (jinx-tests--with-jinx '(("adn" "and" "an" "Adan"))
        (jinx-tests--with-log _log
          (let ((said nil))
            (cl-letf (((symbol-function 'message)
                       (lambda (format &rest args) (push (apply #'format format args) said))))
              ;; no counts here: and, Adan, an by typo cost, and a hint
              (jinx-autocorrect-last)
              (jinx-autocorrect-last)
              (expect (car said)
                      :to-equal "an, and  [M-x fetch-word-counts ranks by word frequency]")))))))

  (it "cycles a word of several parts as a whole"
    (with-temp-buffer
      (insert "ofthe")
      (jinx-tests--with-jinx '(("ofthe" "other" "of the"))
        (jinx-tests--with-log _log
          (expect (cl-loop repeat 3
                           do (jinx-autocorrect-last)
                           collect (buffer-string))
                  :to-equal '("of the" "other" "of the"))))))

  (it "starts a new correction once text was typed after the last press"
    (with-temp-buffer
      (insert "I typed adn")
      (jinx-tests--with-jinx '(("adn" "and" "an") ("teh" "the" "tech"))
        (jinx-tests--with-log log
          (jinx-autocorrect-last)
          (insert " teh")
          (jinx-autocorrect-last)
          (expect (buffer-string) :to-equal "I typed and the")
          ;; the first correction ends, and is logged, before the second starts
          (expect (mapcar (lambda (entry) (plist-get entry :final))
                          (jinx-tests--log-entries log))
                  :to-equal '("and"))))))

  (it "puts the typo back and opens jinx's dialog on it when asked during a cycle"
    (with-temp-buffer
      (insert "I typed adn")
      (jinx-tests--with-jinx '(("adn" "and" "an"))
        (jinx-tests--with-log _log
          (jinx-autocorrect-last)
          (jinx-autocorrect-last t)
          (expect jinx-tests-dialog :to-equal '(9 12 "adn"))
          (expect (buffer-string) :to-equal "I typed adn")
          (expect jinx-autocorrect--session :to-be nil)))))

  (it "says so when there is no misspelling, and changes nothing"
    (with-temp-buffer
      (insert "All fine here")
      (jinx-tests--with-jinx '(("adn" "and"))
        (jinx-tests--with-log log
          (jinx-autocorrect-last)
          (expect (buffer-string) :to-equal "All fine here")
          (expect jinx-autocorrect--session :to-be nil)))))

  (it "logs each finished correction and learns the word picked"
    (with-temp-buffer
      (insert "I typed fiel")
      (jinx-tests--with-jinx '(("fiel" "file" "field" "feel"))
        (jinx-tests--with-counts '("file\t1000" "field\t100" "feel\t100")
          (jinx-tests--with-log log
            (jinx-autocorrect-last)
            (jinx-autocorrect-last)
            (jinx-autocorrect--finish)
            (let ((entry (car (jinx-tests--log-entries log))))
              (expect entry :to-conform-to :autocorrect/log-entry)
              (expect (list (plist-get entry :typo) (plist-get entry :final)
                            (plist-get entry :picked) (plist-get entry :presses))
                      :to-equal '("fiel" "field" t 2))
              (expect (car (plist-get entry :words)) :to-equal "file")
              (expect (plist-get entry :jinx) :to-equal '("file" "field" "feel")))
            (insert " fiel")
            (jinx-autocorrect-last)
            (expect (buffer-string) :to-equal "I typed field field"))))))

  (it "learns the word picked when typing goes on right after or before it"
    (with-temp-buffer
      (insert "I typed adn")
      (jinx-tests--with-jinx '(("adn" "and" "an"))
        (jinx-tests--with-log log
          (jinx-autocorrect-last)
          (insert " more")
          (save-excursion (goto-char 9) (insert "x"))
          (jinx-autocorrect--finish)
          (expect (buffer-string) :to-equal "I typed xand more")
          (let ((entry (car (jinx-tests--log-entries log))))
            (expect (list (plist-get entry :final) (plist-get entry :picked))
                    :to-equal '("and" t)))))))

  (it "ends the cycle by itself once the window passes"
    (with-temp-buffer
      (insert "I typed adn")
      (jinx-tests--with-jinx '(("adn" "and"))
        (jinx-tests--with-log log
          (jinx-autocorrect-last)
          (expect (timer--function jinx-autocorrect--timer) :to-be #'jinx-autocorrect--finish)
          (timer-event-handler jinx-autocorrect--timer)
          (expect jinx-autocorrect--session :to-be nil)
          (expect (length (jinx-tests--log-entries log)) :to-equal 1)))))

  (it "stops its timer and frees its markers when it ends"
    (with-temp-buffer
      (insert "I typed adn")
      (jinx-tests--with-jinx '(("adn" "and"))
        (jinx-tests--with-log _log
          (jinx-autocorrect-last)
          (let ((timer jinx-autocorrect--timer)
                (start (plist-get jinx-autocorrect--session :start))
                (end (plist-get jinx-autocorrect--session :end)))
            (expect jinx-autocorrect--session :to-conform-to :autocorrect/session)
            (jinx-autocorrect--finish)
            (expect (memq timer timer-list) :to-be nil)
            (expect (list (marker-buffer start) (marker-buffer end)) :to-equal '(nil nil)))))))

  (it "puts no ellipsis after exactly ten next words"
    (with-temp-buffer
      (insert "I typed adn")
      (jinx-tests--with-jinx '(("adn" "and" "an" "ad" "add" "ads" "aid" "aide"
                                "aids" "ado" "adz" "Ada"))
        (jinx-tests--with-counts '("and\t1000")
          (jinx-tests--with-log log
            (let ((said nil))
              (cl-letf (((symbol-function 'message)
                         (lambda (format &rest args) (setq said (apply #'format format args)))))
                (jinx-autocorrect-last)
                (expect said :to-equal (string-join (cdr (plist-get jinx-autocorrect--session
                                                                    :words))
                                                    ", "))
                (jinx-autocorrect--finish)
                ;; the log keeps the first ten of the eleven words
                (expect (length (plist-get (car (jinx-tests--log-entries log)) :words))
                        :to-equal 10))))))))

  (it "cycles the word in place after point moved away"
    (with-temp-buffer
      (insert "I typed adn")
      (jinx-tests--with-jinx '(("adn" "and" "an"))
        (jinx-tests--with-log _log
          (jinx-autocorrect-last)
          (goto-char (point-min))
          (jinx-autocorrect-last)
          (expect (buffer-string) :to-equal "I typed an")))))

  (it "flashes the word it put in"
    (with-temp-buffer
      (insert "I typed adn")
      (jinx-tests--with-jinx '(("adn" "and"))
        (jinx-tests--with-log _log
          (let ((flashed nil))
            (cl-letf (((symbol-function 'pulse-momentary-highlight-region)
                       (lambda (start end &rest _) (setq flashed (list start end)))))
              (jinx-autocorrect-last)
              (expect flashed :to-equal '(9 12))))))))

  (it "shows the next ranked word on each press, the text around it untouched"
    (tc/checking "cycle bounds" (:num-tests 50 :max-size 6)
        [prefix (gen/fmap (lambda (parts) (concat (apply #'concat parts) " "))
                          (gen/list (gen/elements '("x" "y" " "))))
         suffix (gen/elements '("" " zz" ". Zz"))
         words (gen/not-empty (gen/set (gen/elements '("and" "an" "Adan" "ad" "aid"
                                                        "adds" "a dn" "dan"))))
         presses (gen/choose 1 6)]
      (with-temp-buffer
        (insert prefix "adn")
        (save-excursion (insert suffix))
        (jinx-tests--with-jinx (list (cons "adn" words))
          (jinx-tests--with-log _log
            (let ((word-counts-file (expand-file-name "no-counts.txt" temporary-file-directory))
                  (word-counts--cache nil))
              (dotimes (_ presses) (jinx-autocorrect-last))
              (let* ((ranked (plist-get jinx-autocorrect--session :words))
                     (word (nth (mod (1- presses) (length ranked)) ranked)))
                (expect (buffer-string) :to-equal (concat prefix word suffix))
                (expect (point) :to-equal (+ 1 (length prefix) (length word)))
                (expect jinx-autocorrect--session
                        :to-conform-to :autocorrect/session)))))))))

(defconst jinx-tests--abbrev-file
  (concat ";;-*-coding: utf-8;-*-\n"
          ";; Auto-correction abbrevs (\"cant\" stays)\n"
          "(define-abbrev-table 'global-abbrev-table\n"
          "  '(\n"
          "    ;; common misspellings\n"
          "    (\"teh\" \"the\" nil :count 0)\n"
          "   ))\n")
  "An abbrev file like modules/writing/abbrev_defs, comments and all.")

(defmacro jinx-tests--with-abbrevs (var &rest body)
  "Run BODY with an empty global abbrev table and a fixture abbrev file in VAR."
  (declare (indent 1))
  `(let* ((,var (make-temp-file "abbrev_defs" nil nil jinx-tests--abbrev-file))
          (abbrev-file-name ,var)
          (global-abbrev-table (make-abbrev-table))
          (abbrevs-changed nil))
     (unwind-protect (progn ,@body)
       (delete-file ,var))))

(defun jinx-tests--pick (typo times)
  "Type TYPO and correct it with the first word, TIMES times over."
  (dotimes (_ times)
    (insert " " typo)
    (jinx-autocorrect-last)
    (jinx-autocorrect--finish)))

(describe "jinx-autocorrect-last abbrevs"
  (before-each
    (setq jinx-autocorrect--session nil
          jinx-autocorrect--picks-cache nil))

  (it "makes a typo picked three times for one word an abbrev, in the table and the file"
    (with-temp-buffer
      (jinx-tests--with-jinx '(("adn" "and" "Adan"))
        (jinx-tests--with-log _log
          (jinx-tests--with-abbrevs file
            (jinx-tests--pick "adn" 2)
            (expect (abbrev-expansion "adn" global-abbrev-table) :to-be nil)
            (jinx-tests--pick "adn" 1)
            (expect (abbrev-expansion "adn" global-abbrev-table) :to-equal "and")
            (expect abbrevs-changed :to-be nil)
            (expect (with-temp-buffer (insert-file-contents file) (buffer-string))
                    :to-equal
                    (string-replace
                     "    (\"teh\" \"the\" nil :count 0)\n"
                     (concat "    (\"teh\" \"the\" nil :count 0)\n\n"
                             "    " jinx-autocorrect--abbrev-heading "\n"
                             "    (\"adn\" \"and\" nil :count 0)\n")
                     jinx-tests--abbrev-file))
            (jinx-tests--pick "adn" 1)
            (expect (with-temp-buffer
                      (insert-file-contents file)
                      (count-matches "\"adn\"" (point-min) (point-max)))
                    :to-equal 1))))))

  (it "makes no abbrev of a typo picked for two words, or of a capitalized pair"
    (with-temp-buffer
      (jinx-tests--with-jinx '(("fiel" "file" "field") ("Teh" "The" "Tech") ("TEH" "the" "THE"))
        (jinx-tests--with-log _log
          (jinx-tests--with-abbrevs file
            (jinx-tests--pick "fiel" 1)
            (insert " fiel")
            (jinx-autocorrect-last)
            (jinx-autocorrect-last)
            (jinx-autocorrect--finish)
            ;; field, picked last, now comes first: two more make three
            (jinx-tests--pick "fiel" 2)
            (jinx-tests--pick "Teh" 3)
            (jinx-tests--pick "TEH" 3)
            (expect (gethash "TEH" (jinx-autocorrect--picks)) :to-equal '(("the" . 3)))
            (expect (gethash "fiel" (jinx-autocorrect--picks))
                    :to-equal '(("field" . 3) ("file" . 1)))
            (expect (abbrev-expansion "fiel" global-abbrev-table) :to-be nil)
            (expect (abbrev-expansion "teh" global-abbrev-table) :to-be nil)
            (expect (with-temp-buffer (insert-file-contents file) (buffer-string))
                    :to-equal jinx-tests--abbrev-file)))))))

(describe "jinx-autocorrect--picks"
  (it "reads the log once, and again for another log file"
    (jinx-tests--with-log log
      (jinx-autocorrect--log (list :typo "adn" :final "and" :picked t))
      (let ((table (jinx-autocorrect--picks)))
        (expect (gethash "adn" table) :to-equal '(("and" . 1)))
        (expect (jinx-autocorrect--picks) :to-be table))
      (let ((jinx-autocorrect-log-file (concat log ".other")))
        (expect (hash-table-count (jinx-autocorrect--picks)) :to-equal 0))))
  (it "learns only for the session without a log file"
    (let ((jinx-autocorrect-log-file nil)
          (jinx-autocorrect--picks-cache nil))
      (expect (hash-table-count (jinx-autocorrect--picks)) :to-equal 0))))

(describe "jinx-autocorrect--read-log"
  (it "skips the lines that do not read"
    (jinx-tests--with-log log
      (write-region "(:a 1)\n)\n(:b 2)\n" nil log)
      (expect (jinx-autocorrect--read-log log) :to-equal '((:a 1) (:b 2))))))

(describe "jinx-autocorrect--log"
  (it "puts each entry on its own line"
    (jinx-tests--with-log log
      (jinx-autocorrect--log '(:typo "a"))
      (jinx-autocorrect--log '(:typo "b"))
      (expect (jinx-tests--log-entries log) :to-equal '((:typo "a") (:typo "b")))))
  (it "says why it could not write the log"
    (let* ((file (make-temp-file "jinx-autocorrect"))
           (jinx-autocorrect-log-file (expand-file-name "sub/x.log" file))
           (debug-on-error nil)
           (said nil))
      (unwind-protect
          (cl-letf (((symbol-function 'message)
                     (lambda (format &rest args) (setq said (apply #'format format args)))))
            (jinx-autocorrect--log '(:typo "a"))
            (expect (string-prefix-p "jinx-autocorrect: " said) :to-be t))
        (delete-file file)))))

(defconst jinx-tests--abbrev-file-loose
  (concat "(define-abbrev-table 'text-mode-abbrev-table\n"
          "  '(\n"
          "    (\"tm\" \"text mode\" nil :count 0)\n"
          "   ))\n\n"
          "(define-abbrev-table 'global-abbrev-table\n"
          "  '(\n"
          "    ;; typos :)\n"
          "    (\"teh\" \"the\" nil :count 0)\n"
          "   )\n"
          "  )\n")
  "An abbrev file with another table first, a paren in a comment, parens apart.")

(describe "jinx-autocorrect--append-abbrev"
  (it "adds to the global table only, below one heading, whatever the layout"
    (jinx-tests--with-abbrevs file
      (with-temp-file file (insert jinx-tests--abbrev-file-loose))
      (jinx-autocorrect--append-abbrev "adn" "and")
      (jinx-autocorrect--append-abbrev "hte" "the")
      (expect (with-temp-buffer (insert-file-contents file) (buffer-string))
              :to-equal
              (string-replace
               "    (\"teh\" \"the\" nil :count 0)\n"
               (concat "    (\"teh\" \"the\" nil :count 0)\n\n"
                       "    " jinx-autocorrect--abbrev-heading "\n"
                       "    (\"adn\" \"and\" nil :count 0)\n"
                       "    (\"hte\" \"the\" nil :count 0)\n")
               jinx-tests--abbrev-file-loose))))
  (it "leaves a file without a global table alone"
    (jinx-tests--with-abbrevs file
      (with-temp-file file (insert ";; nothing\n"))
      (jinx-autocorrect--append-abbrev "adn" "and")
      (expect (with-temp-buffer (insert-file-contents file) (buffer-string))
              :to-equal ";; nothing\n"))))

(describe "jinx-autocorrect--add-abbrev"
  (it "makes a lowercase pair an abbrev that expands, and says so"
    (jinx-tests--with-abbrevs _file
      (let ((said nil))
        (cl-letf (((symbol-function 'message)
                   (lambda (format &rest args) (setq said (apply #'format format args)))))
          (jinx-autocorrect--add-abbrev "adn" "and"))
        (expect said :to-equal "Abbrev added: adn -> and")
        (expect (abbrev-get (abbrev--symbol "adn" global-abbrev-table) :count) :to-equal 0)
        (with-temp-buffer
          (let ((local-abbrev-table nil))
            (insert "adn")
            (expand-abbrev)
            (expect (buffer-string) :to-equal "and"))))))
  (it "makes no abbrev for a word with a capital"
    (jinx-tests--with-abbrevs _file
      (cl-letf (((symbol-function 'message) #'ignore))
        (jinx-autocorrect--add-abbrev "ive" "I've"))
      (expect (abbrev-expansion "ive" global-abbrev-table) :to-be nil))))

(describe "insert-comma point"
  (it "leaves point after the space that follows the comma"
    (with-temp-buffer
      (insert "foo bar")
      (goto-char 5)
      (insert-comma)
      (expect (point) :to-equal 6))
    (with-temp-buffer
      (insert "foo bar")
      (goto-char 4)
      (insert-comma)
      (expect (point) :to-equal 6)))
  (it "adds one comma right after the text before point, a space and point after it"
    (tc/checking "comma" (:num-tests 100 :max-size 12)
        [text (gen/fmap (lambda (parts) (apply #'concat parts))
                        (gen/list (gen/elements '("a" "b" " " "  "))))
         at gen/nat]
      (with-temp-buffer
        (insert text)
        (let ((pos (1+ (mod at (1+ (length text))))))
          (goto-char pos)
          (insert-comma)
          (let* ((comma (- (point) 2))
                 (got (buffer-string))
                 (without (concat (substring got 0 (1- comma)) (substring got comma))))
            (expect (buffer-substring comma (point)) :to-equal ", ")
            (expect (memq (char-before comma) '(?\s)) :to-be nil)
            (expect (member without (list text (concat (substring text 0 (1- pos)) " "
                                                       (substring text (1- pos)))))
                    :to-be-truthy)))))))

(describe "insert-dash em-dash"
  (it "turns a quad dash at buffer start into an em-dash"
    (with-temp-buffer
      (insert "---")
      (insert-dash)
      (expect (buffer-string) :to-equal "— ")))
  (it "never leaves four dashes in a row, and each em-dash stands for four"
    (tc/checking "dashes" (:num-tests 100 :max-size 20)
        [keys (gen/list (gen/elements '("a" " " "-" "-" "-")))]
      (with-temp-buffer
        (dolist (key keys)
          (if (equal key "-") (insert-dash) (insert key)))
        (expect (string-search "----" (buffer-string)) :to-be nil)
        (expect (string-replace "— " "----" (buffer-string))
                :to-equal (apply #'concat keys))))))

(describe "jinx-mode-off-h"
  :var (calls)

  (before-each (setq calls nil))

  (it "swallows any hook arity (wiktionary passes none, github-topics one)"
    (cl-letf (((symbol-function 'jinx-mode)
               (lambda (&optional arg) (push arg calls))))
      (jinx-mode-off-h)
      (jinx-mode-off-h (current-buffer))
      (expect calls :to-equal '(-1 -1)))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End: