;;; tests/writing/jinx-tests.el --- writing/autoload/jinx.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)

(load-module-file "modules/writing/autoload/jinx.el")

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

(defmacro jinx-tests--with-jinx (suggestions &rest body)
  "Run BODY with jinx stubbed: SUGGESTIONS maps each misspelling to its words."
  (declare (indent 1))
  `(let ((suggestions ,suggestions))
     (setq jinx-tests-force-args nil
           jinx-tests-dialog nil)
     (cl-letf (((symbol-function 'jinx--correct-guard)
                (cons 'macro (lambda (&rest forms) (macroexp-progn forms))))
               ;; jinx's own arglist, so an arity drift fails here too
               ((symbol-function 'jinx--force-overlays)
                (lambda (start end &optional visible)
                  (setq jinx-tests-force-args (list start end visible))
                  (jinx-tests--misspellings suggestions start end)))
               ((symbol-function 'jinx--correct-suggestions)
                (lambda (word) (cdr (assoc word suggestions))))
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
  "Run BODY with LINES, \"WORD<TAB>COUNT\" strings, as the word counts."
  (declare (indent 1))
  `(let* ((file (make-temp-file "word-counts" nil ".txt"
                                (concat (string-join ,lines "\n") "\n")))
          (word-counts-file file)
          (word-counts--cache nil))
     (unwind-protect (progn ,@body)
       (delete-file file))))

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
    (expect (typo-cost "The" "teh") :to-equal 0.8)))

(describe "word-log-count"
  (it "gives the log of a word's count, and a word not listed the lowest less 2"
    (jinx-tests--with-counts '("the\t1000" "and\t100" "rare\t10")
      (expect (word-log-count "the") :to-equal (log 1000))
      (expect (word-log-count "The") :to-equal (log 1000))
      (expect (word-log-count "zzz") :to-equal (- (log 10) 2))))
  (it "counts a word of several parts as its rarest part, less 2"
    (jinx-tests--with-counts '("the\t1000" "and\t100")
      (expect (word-log-count "and the") :to-equal (- (log 100) 2))))
  (it "gives 0 without a counts file"
    (let ((word-counts-file (expand-file-name "no-counts.txt" temporary-file-directory))
          (word-counts--cache nil))
      (expect (word-log-count "the") :to-equal 0.0))))

(describe "fetch-word-counts"
  (it "writes the counts it reads and drops the counts read before"
    (let* ((dir (make-temp-file "word-counts" t))
           (word-counts-file (expand-file-name "sub/word-counts.txt" dir))
           (word-counts--cache '("old" nil)))
      (unwind-protect
          (cl-letf (((symbol-function 'url-insert-file-contents)
                     (lambda (url) (insert (format "the\t9\nand\t8\n%s\t1\n" url))))
                    ((symbol-function 'message) #'ignore))
            (fetch-word-counts)
            (expect (with-temp-buffer
                      (insert-file-contents word-counts-file)
                      (buffer-string))
                    :to-equal (format "the\t9\nand\t8\n%s\t1\n" word-counts-source))
            (expect word-counts--cache :to-be nil))
        (delete-directory dir t)))))

(describe "jinx-autocorrect--suggestions"
  (it "leaves out jinx's save actions, whatever their key"
    (let ((jinx--save-keys '((?@ . ignore) (?* . ignore) (?/ . ignore) (?+ . ignore))))
      (cl-letf (((symbol-function 'jinx--correct-suggestions)
                 (lambda (_) (list "word" "@word" "*word" "/word" "+word" "ward"))))
        (expect (jinx-autocorrect--suggestions "wrod") :to-equal '("word" "ward"))))))

(describe "jinx-autocorrect--rank"
  (it "puts first the common word that a fast typist mistyped"
    (jinx-tests--with-counts '("and\t1000" "an\t900" "dan\t10")
      (jinx-tests--with-log _log
        (expect (car (jinx-autocorrect--rank "adn" '("Adan" "Aden" "Dan" "and")))
                :to-equal "and"))))
  (it "capitalizes the words for a capitalized typo"
    (jinx-tests--with-counts '("the\t1000" "tech\t100")
      (jinx-tests--with-log _log
        (expect (take 2 (jinx-autocorrect--rank "Teh" '("the" "tech" "TEH")))
                :to-equal '("The" "Tech")))))
  (it "ranks a name, and lower still all caps, below the same word in lowercase"
    (jinx-tests--with-log _log
      (expect (jinx-autocorrect--rank "thw" '("THE" "The" "the"))
              :to-equal '("the" "The" "THE"))))
  (it "puts first the word picked most often for the typo, the latest on a tie"
    (jinx-tests--with-counts '("file\t1000" "field\t100")
      (jinx-tests--with-log log
        (with-temp-file log
          (dolist (final '("field" "field" "file"))
            (prin1 (list :typo "fiel" :final final :picked t) (current-buffer))
            (insert "\n"))
          (prin1 (list :typo "fiel" :final "feel" :picked nil) (current-buffer))
          (insert "\n"))
        (expect (car (jinx-autocorrect--rank "fiel" '("file" "field" "feel")))
                :to-equal "field")
        (expect (car (jinx-autocorrect--rank "Fiel" '("file" "field" "feel")))
                :to-equal "Field")))))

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
        (jinx-tests--with-log _log
          (jinx-autocorrect-last)
          (insert " teh")
          (jinx-autocorrect-last)
          (expect (buffer-string) :to-equal "I typed and the")))))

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
          (expect (length (jinx-tests--log-entries log)) :to-equal 1))))))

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

(describe "jinx-mode-off-h"
  :var (calls)

  (before-each (setq calls nil))

  (it "swallows any hook arity (wiktionary passes none, github-topics one)"
    (cl-letf (((symbol-function 'jinx-mode)
               (lambda (&optional arg) (push arg calls))))
      (jinx-mode-off-h)
      (jinx-mode-off-h (current-buffer))
      (expect calls :to-equal '(-1 -1)))))