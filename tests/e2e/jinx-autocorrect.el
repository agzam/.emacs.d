;;; tests/e2e/jinx-autocorrect.el --- ,, against real dictionaries and keys -*- lexical-binding: t; -*-
;; Loaded by scripts/e2e-check.el inside a fully booted Emacs, not by
;; buttercup (the name stays clear of *-tests.el so discovery skips it).
;;
;; Only a booted config has jinx's dictionaries, jinx-mode-map's ,, under
;; evil's insert state and abbrev-mode in text buffers; the counts, the
;; log and the abbrev table are fixtures, so nothing real is touched.

(require 'cl-lib)

(defvar jinx-autocorrect-log-file)
(defvar jinx-autocorrect--picks-cache)
(defvar jinx-autocorrect--session)
(defvar jinx-autocorrect--timer)
(defvar word-counts-file)
(defvar word-counts--cache)
(defvar jinx--dicts)

(defconst jinx-autocorrect-e2e-counts
  '("the\t23135851162" "and\t12997637966" "with\t8000000000" "this\t7000000000"
    "an\t1000000000" "wit\t30000000" "whit\t5000000")
  "Word counts for the fixture, taken from the web counts.")

(defconst jinx-autocorrect-e2e-counts-ru
  '("привет\t177992" "сегодня\t136912" "редко\t1")
  "Russian word counts for the fixture, a rare word among them.")

(defconst jinx-autocorrect-e2e-abbrevs
  (concat ";;-*-coding: utf-8;-*-\n"
          "(define-abbrev-table 'global-abbrev-table\n"
          "  '(\n"
          "    (\"dont\" \"don't\" nil :count 0)\n"
          "   ))\n")
  "An abbrev file like modules/writing/abbrev_defs.")

(defun jinx-autocorrect-e2e--type (buf keys)
  "Empty BUF, type KEYS in it from normal state; return its text."
  (with-current-buffer buf
    (erase-buffer)
    (evil-force-normal-state)
    (discard-input)
    (execute-kbd-macro (kbd keys))
    (evil-force-normal-state)
    (buffer-substring-no-properties (point-min) (point-max))))

(defun jinx-autocorrect-e2e--type-in (buf method keys)
  "Empty BUF, type KEYS in it from normal state with METHOD; return its text."
  (with-current-buffer buf
    (setq evil-input-method method))
  (unwind-protect
      (jinx-autocorrect-e2e--type buf keys)
    (with-current-buffer buf
      (deactivate-input-method)
      (setq evil-input-method nil))))

(defun jinx-autocorrect-e2e--end ()
  "End the correction session the way its timer does."
  (when-let* ((timer jinx-autocorrect--timer))
    (timer-event-handler timer)))

(defun jinx-autocorrect-e2e--log (file)
  "Return the entries of the log FILE."
  (if (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (mapcar #'read (split-string (buffer-string) "\n" t)))
    nil))

(defun jinx-autocorrect-e2e ()
  "Real ,, presses correct, cycle, learn, log and add an abbrev."
  (if (or (not (require 'jinx nil t)) (advice-member-p #'ignore 'jinx-mode))
      (list (list :label "jinx autocorrect SKIPPED: jinx is inert here (no enchant)"
                  :ok t :got "skip" :want "skip"))
    (let* ((counts (expand-file-name "jinx-word-counts.txt" e2e-work-dir))
           (log (expand-file-name "jinx-autocorrect.log" e2e-work-dir))
           (abbrevs (expand-file-name "jinx-abbrev_defs" e2e-work-dir))
           (buf (find-file-noselect (expand-file-name "autocorrect.txt" e2e-work-dir)))
           (word-counts-file counts)
           (word-counts--cache nil)
           (jinx-autocorrect-log-file log)
           (jinx-autocorrect--picks-cache nil)
           (abbrev-file-name abbrevs)
           (global-abbrev-table (make-abbrev-table))
           (abbrevs-changed nil)
           (results '()))
      (cl-labels
          ((record (label ok got)
             (push (list :label (format "jinx autocorrect: %s" label) :ok ok
                         :got (format "%S" got))
                   results))
           (fresh-log ()
             (when (file-exists-p log) (delete-file log))
             (setq jinx-autocorrect--picks-cache nil)))
        (unwind-protect
            (condition-case err
                (progn
                  (with-temp-file counts
                    (insert (string-join jinx-autocorrect-e2e-counts "\n") "\n"))
                  (with-temp-file (word-counts--file "ru")
                    (insert (string-join jinx-autocorrect-e2e-counts-ru "\n") "\n"))
                  (with-temp-file abbrevs (insert jinx-autocorrect-e2e-abbrevs))
                  (switch-to-buffer buf)
                  (delete-other-windows)
                  (unless jinx-mode (jinx-mode 1))
                  (let* ((got (jinx-autocorrect-e2e--type buf "i I SPC t y p e d SPC a d n , ,"))
                         (words (plist-get jinx-autocorrect--session :words)))
                    (record ",, puts the likeliest word in place of the typo"
                            (equal got "I typed and") got)
                    (record "the cycle holds no save action of jinx's (@ * / +)"
                            (and words (not (seq-some (lambda (w) (string-match-p "\\`[@*/+]" w))
                                                      words)))
                            (take 12 words))
                    (jinx-autocorrect-e2e--end)
                    (let ((again (jinx-autocorrect-e2e--type
                                  buf "i I SPC t y p e d SPC a d n , , , , SPC m o r e")))
                      (record ",, again cycles to the next word"
                              (equal again (concat "I typed " (nth 1 words) " more"))
                              (list again (take 3 words)))
                      (jinx-autocorrect-e2e--end)
                      (let ((entries (jinx-autocorrect-e2e--log log)))
                        (record "each finished correction is logged, the text typed on kept out"
                                (equal (mapcar (lambda (e) (list (plist-get e :typo)
                                                                 (plist-get e :final)
                                                                 (plist-get e :picked)
                                                                 (plist-get e :presses)))
                                               entries)
                                       (list '("adn" "and" t 1)
                                             (list "adn" (nth 1 words) t 2)))
                                entries))))
                  ;; Picks change the order; each flow from here starts unlearned.
                  (fresh-log)
                  (let ((got (jinx-autocorrect-e2e--type buf "i a d n , , SPC t h s i , ,")))
                    (record ",, after typing on corrects the new typo, not the last fix"
                            (equal got "and this") got))
                  (jinx-autocorrect-e2e--end)
                  ;; macOS AppleSpell passes teh as ru_RU and es_MX; aspell and hunspell do not
                  (let ((got (jinx-autocorrect-e2e--type buf "i I SPC s a w SPC t e h , ,"))
                        (providers (mapcar #'jinx--mod-describe jinx--dicts)))
                    (record "no AppleSpell dictionary, so teh is flagged and ,, fixes it"
                            (and (equal got "I saw the")
                                 (not (rassoc "AppleSpell" providers)))
                            (list got providers)))
                  (jinx-autocorrect-e2e--end)
                  (fresh-log)
                  (let ((got (list (jinx-autocorrect-e2e--type buf "i a , b")
                                   (jinx-autocorrect-e2e--type buf "i x , ?"))))
                    (record "a comma and any other key type both"
                            (equal got '("a,b" "x,?")) got))
                  ;; russian-computer: ghtdtn types превет, ? a comma, / a period
                  (let ((got (jinx-autocorrect-e2e--type-in
                              buf "russian-computer" "i g h t d t n ? ?")))
                    (record "the Russian comma twice corrects the Russian typo"
                            (equal got "привет") got))
                  (jinx-autocorrect-e2e--end)
                  (fresh-log)
                  (let ((got (list (jinx-autocorrect-e2e--type-in
                                    buf "russian-computer" "i l f ? SPC")
                                   (jinx-autocorrect-e2e--type-in
                                    buf "russian-computer" "i l f ? y"))))
                    (record "the Russian comma before a space or a letter types as a comma"
                            (equal got '("да, " "да,н")) got))
                  (let ((got (jinx-autocorrect-e2e--type-in
                              buf "spanish-postfix" "i c a n c i o n , ,")))
                    (record ",, under spanish-postfix puts back a dropped accent"
                            (equal got "canción") got))
                  (jinx-autocorrect-e2e--end)
                  (fresh-log)
                  (let ((cands (with-current-buffer buf
                                 (mapcar #'substring-no-properties
                                         (jinx--correct-suggestions "превет")))))
                    (record "jinx's dialog lists the likeliest word first, no word in another script"
                            (and (equal (car cands) "привет")
                                 (seq-every-p (lambda (c)
                                                (or (string-match-p "\\`[@*/+]" c)
                                                    (string-match-p "\\`[[:nonascii:]]+\\'" c)))
                                              cands))
                            (take 8 cands)))
                  (jinx-autocorrect-e2e--type buf "i w i h t , , , ,")
                  (let ((second (plist-get jinx-autocorrect--session :words)))
                    (jinx-autocorrect-e2e--end)
                    (let ((got (jinx-autocorrect-e2e--type buf "i w i h t , ,")))
                      (record "a word picked for a typo comes first the next time"
                              (equal got (nth 1 second)) (list got (take 3 second)))))
                  (jinx-autocorrect-e2e--end)
                  (fresh-log)
                  (dotimes (_ 3)
                    (jinx-autocorrect-e2e--type buf "i a d n , ,")
                    (jinx-autocorrect-e2e--end))
                  (let ((expansion (abbrev-expansion "adn" global-abbrev-table))
                        (file (with-temp-buffer
                                (insert-file-contents abbrevs)
                                (buffer-string)))
                        (typed (jinx-autocorrect-e2e--type buf "i a d n SPC")))
                    (record "three picks of and for adn make an abbrev that SPC expands"
                            (and (equal expansion "and")
                                 (string-search "(\"adn\" \"and\" nil :count 0)" file)
                                 (string-search "(\"dont\" \"don't\" nil :count 0)" file)
                                 (null abbrevs-changed)
                                 (equal typed "and "))
                            (list :expansion expansion :typed typed
                                  :changed abbrevs-changed :file file))))
              (error (record "flow signalled" nil err)))
          (jinx-autocorrect--finish)
          (when (buffer-live-p buf)
            (with-current-buffer buf
              (evil-force-normal-state)
              (set-buffer-modified-p nil))
            (kill-buffer buf))
          (discard-input)))
      (nreverse results))))

(add-to-list 'e2e-scenarios #'jinx-autocorrect-e2e)
