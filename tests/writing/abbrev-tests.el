;;; tests/writing/abbrev-tests.el --- writing/autoload/abbrev.el specs -*- lexical-binding: t; -*-

;; A contraction typed at speed lands its apostrophe after the word, so abbrev
;; meets "dont'" instead of "don't".  What that costs depends on one thing
;; only: the syntax class of the apostrophe in the buffer's syntax table.
;; Punctuation (`markdown-mode', `eca-chat-mode', `git-commit-mode') ends the
;; word, so the apostrophe fires the expansion and lands behind it; word
;; syntax (`text-mode', `org-mode') makes it part of the abbrev name, so
;; nothing matches.  Both regimes are built here from `text-mode', because
;; markdown-mode is an elpaca package and the batch tier has none; the real
;; modes are driven by real keys in tests/e2e/abbrev-contractions.el.

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)

(load-module-file "modules/writing/autoload/abbrev.el")

(defun abbrev-tests-type (regime keys &optional then)
  "Type KEYS one `self-insert-command' at a time under syntax REGIME.
REGIME is `punctuation' or `word', naming the syntax class the buffer gives
the apostrophe.  The table is a copy: the modes it stands for share theirs.
THEN, a function, runs after the keys; the text comes back after it."
  (with-temp-buffer
    (text-mode)
    (set-syntax-table (copy-syntax-table text-mode-syntax-table))
    (modify-syntax-entry ?' (if (eq regime 'punctuation) "." "w p"))
    (abbrev-mode 1)
    (dolist (char (string-to-list keys))
      (let ((last-command-event char))
        (call-interactively #'self-insert-command)))
    (when then (funcall then))
    (buffer-substring-no-properties (point-min) (point-max))))

(defun abbrev-tests-type-then-expand (regime before after)
  "Type BEFORE under REGIME, expand as C-x \\=' does, then type AFTER."
  (abbrev-tests-type
   regime before
   (lambda ()
     (let ((last-command-event ?')
           (this-command 'expand-abbrev))
       (expand-abbrev))
     (dolist (char (string-to-list after))
       (let ((last-command-event char))
         (call-interactively #'self-insert-command))))))

(defconst abbrev-tests-contraction-gen
  (gen/bind (gen/fmap (lambda (chars) (concat chars))
                      (gen/vector (gen/choose ?a ?z) 2 6))
            (lambda (word)
              (gen/tuple (gen/return word) (gen/choose 1 (1- (length word))))))
  "A lowercase word and a cut inside it, where a contraction puts its apostrophe.")

;; every word longer than the generated ones, so a lead never expands itself
(defconst abbrev-tests-lead-gen
  (gen/elements '("" "meanwhile " "everyone shouted, " "x\n"))
  "Text typed before the abbrev.")

(describe "late apostrophe in abbrev expansion"
  :var* ((real-table global-abbrev-table)
         (real-expand abbrev-expand-function))

  (before-each
    (setq global-abbrev-table (make-abbrev-table))
    (define-abbrev global-abbrev-table "dont" "don't")
    (define-abbrev global-abbrev-table "ive" "I've")
    (define-abbrev global-abbrev-table "alot" "a lot")
    ;; the wiring `modules/writing/config.el' installs
    (setq abbrev-expand-function #'expand-abbrev-tolerating-late-apostrophe)
    (add-hook 'post-self-insert-hook #'drop-redundant-apostrophe-h :append))

  (after-each
    (setq global-abbrev-table real-table
          abbrev-expand-function real-expand)
    (remove-hook 'post-self-insert-hook #'drop-redundant-apostrophe-h))

  (dolist (regime '(punctuation word))
    (describe (format "with an apostrophe of %s syntax" regime)

      (it "corrects the typo when the apostrophe lands after the word"
        (expect (abbrev-tests-type regime "dont' ") :to-equal "don't ")
        (expect (abbrev-tests-type regime "ive' ") :to-equal "I've "))

      (it "still corrects the plain typo"
        (expect (abbrev-tests-type regime "dont ") :to-equal "don't "))

      (it "leaves a correctly typed contraction alone"
        (expect (abbrev-tests-type regime "don't ") :to-equal "don't "))

      (it "keeps an apostrophe the expansion does not supply"
        (expect (abbrev-tests-type regime "alot' ") :to-equal "a lot' "))

      (it "keeps a possessive apostrophe on a word it knows nothing about"
        (expect (abbrev-tests-type regime "dogs' ") :to-equal "dogs' "))))

  (it "expands on the apostrophe itself where that ends the word"
    (expect (abbrev-tests-type 'punctuation "dont'") :to-equal "don't"))

  (it "keeps a letter typed right after the dropped apostrophe"
    (expect (abbrev-tests-type 'punctuation "dont's") :to-equal "don'ts"))

  (it "waits for a word terminator where the apostrophe is a word character"
    ;; the name is still open, so nothing has fired yet
    (expect (abbrev-tests-type 'word "dont'") :to-equal "dont'"))

  (it "keeps the next letter after C-x ' expands a contraction"
    ;; C-x ' runs `expand-abbrev' with ?' as `last-command-event'
    (expect (abbrev-tests-type-then-expand 'punctuation "dont" "s")
            :to-equal "don'ts"))

  (dolist (regime '(punctuation word))
    (it (format "keeps an apostrophe typed right after C-x ' expands, %s syntax" regime)
      (expect (abbrev-tests-type-then-expand regime "dont" "'")
              :to-equal "don't'")))

  (dolist (regime '(punctuation word))
    (it (format "returns the abbrev it expanded, %s syntax" regime)
      (with-temp-buffer
        (text-mode)
        (set-syntax-table (copy-syntax-table text-mode-syntax-table))
        (modify-syntax-entry ?' (if (eq regime 'punctuation) "." "w p"))
        (let ((sym (abbrev--symbol "dont" global-abbrev-table)))
          (insert "dont")
          (expect (expand-abbrev-tolerating-late-apostrophe) :to-be sym)
          ;; where the apostrophe is punctuation, the plain expansion runs
          (when (eq regime 'word)
            (erase-buffer)
            (insert "dont'")
            (expect (expand-abbrev-tolerating-late-apostrophe) :to-be sym)
            (expect (buffer-string) :to-equal "don't"))))))

  (it "forgets a position left over when nothing expands"
    (with-temp-buffer
      (insert "xyz")
      (let ((abbrev-redundant-apostrophe-position 3))
        (expect (expand-abbrev-tolerating-late-apostrophe) :to-be nil)
        (expect abbrev-redundant-apostrophe-position :to-be nil))))

  (it "forgets the position after any insert, deleting nothing elsewhere"
    (with-temp-buffer
      (insert "ab'")
      (let ((abbrev-redundant-apostrophe-position 1))
        (drop-redundant-apostrophe-h)
        (expect (buffer-string) :to-equal "ab'")
        (expect abbrev-redundant-apostrophe-position :to-be nil))))

  (describe "on generated words"
    (it "corrects a contraction typed with its apostrophe late or missing"
      (tc/checking "late apostrophe" (:num-tests 50 :max-size 20)
          [regime (gen/elements '(punctuation word))
           [word cut] abbrev-tests-contraction-gen
           lead abbrev-tests-lead-gen]
        (let* ((contraction (concat (substring word 0 cut) "'" (substring word cut)))
               (global-abbrev-table (make-abbrev-table)))
          (define-abbrev global-abbrev-table word contraction)
          (expect (abbrev-tests-type regime (concat lead word "' "))
                  :to-equal (concat lead contraction " "))
          (expect (abbrev-tests-type regime (concat lead word " "))
                  :to-equal (concat lead contraction " "))
          (expect (abbrev-tests-type regime (concat lead contraction " "))
                  :to-equal (concat lead contraction " ")))))

    (it "keeps whatever is typed after C-x ' expands a contraction"
      (tc/checking "explicit expand" (:num-tests 50 :max-size 20)
          [regime (gen/elements '(punctuation word))
           [word cut] abbrev-tests-contraction-gen
           after (gen/elements '("" "s" "'" "' " "t"))]
        (let ((contraction (concat (substring word 0 cut) "'" (substring word cut)))
              (global-abbrev-table (make-abbrev-table)))
          (define-abbrev global-abbrev-table word contraction)
          (expect (abbrev-tests-type-then-expand regime word after)
                  :to-equal (concat contraction after)))))

    (it "keeps a late apostrophe the expansion does not carry"
      (tc/checking "foreign apostrophe" (:num-tests 50 :max-size 20)
          [regime (gen/elements '(punctuation word))
           [word cut] abbrev-tests-contraction-gen]
        (let ((expansion (concat (substring word 0 cut) " " (substring word cut)))
              (global-abbrev-table (make-abbrev-table)))
          (define-abbrev global-abbrev-table word expansion)
          (expect (abbrev-tests-type regime (concat word "' "))
                  :to-equal (concat expansion "' ")))))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
