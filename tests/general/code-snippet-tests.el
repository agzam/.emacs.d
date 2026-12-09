;;; tests/general/code-snippet-tests.el --- general/autoload/code-snippet.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'org)
(require 'test-check)

(load-module-file "modules/general/autoload/code-snippet.el")

;; markdown-mode isn't installed in the batch tier, so the inline markdown
;; branch and every dispatch that needs `derived-mode-p' on it live in
;; tests/e2e/send-to-terminal.el.  The fence pairing reads buffer text only,
;; which is the whole point of not routing it through font-lock.

(defun snippet-in-org (text pos)
  "Snippet at POS in an org buffer holding TEXT."
  (with-temp-buffer
    (delay-mode-hooks (org-mode))
    (insert text)
    (goto-char pos)
    (code-snippet-at-point)))

(describe "code-snippet-at-point in org"
  (it "reads inline code without its tildes"
    (expect (snippet-in-org "run ~ls -la~ now" 8)
            :to-equal '("ls -la" 5 . 13)))

  (it "reads verbatim text without its equal signs"
    (expect (snippet-in-org "say =echo hi= now" 8)
            :to-equal '("echo hi" 5 . 14)))

  (it "stops at the closing delimiter rather than at the next word"
    ;; org's :end runs over the post-blank whitespace after the element
    (let ((snippet (snippet-in-org "run ~ls~   now" 6)))
      (expect (cddr snippet) :to-equal 9)))

  (it "finds nothing in plain prose"
    (expect (snippet-in-org "run ls -la now" 6) :to-be nil))

  (it "does not mistake a lone tilde for code"
    (expect (snippet-in-org "cd ~ and back" 4) :to-be nil)))

(defun fenced-snippet (text pos)
  "Fenced block at POS in a buffer holding TEXT."
  (with-temp-buffer
    (insert text)
    (goto-char pos)
    (markdown-fenced-code-snippet)))

(defconst fenced-fixture "intro\n\n```sh\necho hi\nls -l\n```\n\noutro\n"
  "Prose either side of one fenced block, for the pairing specs.")

(describe "markdown-fenced-code-snippet"
  (it "returns the body between the fences, trailing newline trimmed"
    (expect (car (fenced-snippet fenced-fixture 20))
            :to-equal "echo hi\nls -l"))

  (it "spans the fences themselves"
    (expect (cdr (fenced-snippet fenced-fixture 20)) :to-equal '(8 . 31)))

  (it "counts a fence line itself as inside the block"
    (expect (car (fenced-snippet fenced-fixture 8))
            :to-equal "echo hi\nls -l"))

  (it "finds nothing before the block"
    (expect (fenced-snippet fenced-fixture 2) :to-be nil))

  (it "finds nothing after the block"
    (expect (fenced-snippet fenced-fixture 33) :to-be nil))

  (it "pairs tilde fences too"
    (expect (car (fenced-snippet "~~~\necho hi\n~~~\n" 5))
            :to-equal "echo hi"))

  (it "picks the block point is in when several follow each other"
    (let ((text "```\nfirst\n```\n\n```\nsecond\n```\n"))
      (expect (car (fenced-snippet text 6)) :to-equal "first")
      (expect (car (fenced-snippet text 21)) :to-equal "second")
      ;; between the two blocks belongs to neither
      (expect (fenced-snippet text 15) :to-be nil)))

  (it "leaves an unclosed fence alone"
    (expect (fenced-snippet "```\necho hi\n" 6) :to-be nil)))

(describe "embark-target-code-snippet"
  (it "reports the type, the code and the bounds the delimiters cover"
    (with-temp-buffer
      (delay-mode-hooks (org-mode))
      (insert "run ~ls -la~ now")
      (goto-char 8)
      (expect (embark-target-code-snippet)
              :to-equal '(code-snippet "ls -la" 5 . 13))))

  (it "reports nothing where there is no snippet"
    (with-temp-buffer
      (delay-mode-hooks (org-mode))
      (insert "run ls -la now")
      (goto-char 6)
      (expect (embark-target-code-snippet) :to-be nil))))

(describe "markdown-fenced-code-snippet bounds"
  (it "counts the end of the closing fence line as inside"
    (expect (cdr (fenced-snippet fenced-fixture 31)) :to-equal '(8 . 31)))

  (it "counts the middle of the closing fence line as inside"
    (expect (car (fenced-snippet fenced-fixture 29)) :to-equal "echo hi\nls -l")))

(defconst code-snippet-tests--line-gen
  (gen/fmap (lambda (parts) (apply #'concat (append parts nil)))
            (gen/vector (gen/elements '("a" "b" " " "#" "x1")) 0 5))
  "A prose or body line: no backtick and no tilde, so never a fence.")

(defconst code-snippet-tests--doc-gen
  (gen/list
   (gen/tuple (gen/list code-snippet-tests--line-gen)
              (gen/list code-snippet-tests--line-gen)
              (gen/elements '("```" "~~~" "  ```" "```sh")))))

(defun code-snippet-tests--build (parts)
  "Text of PARTS, (PROSE BODY FENCE) triples, and the expected blocks.
Each block is (BODY-TEXT OPEN-BOL . CLOSE-EOL); positions are 1-based."
  (with-temp-buffer
    (let ((blocks
           (mapcar
            (pcase-lambda (`[,prose ,body ,fence])
              (dolist (line prose) (insert line "\n"))
              (let ((open (point)))
                (insert fence "\n")
                (dolist (line body) (insert "x" line "\n"))
                (insert fence)
                (prog1 (cons (mapconcat (lambda (l) (concat "x" l)) body "\n")
                             (cons open (point)))
                  (insert "\n"))))
            parts)))
      (cons (buffer-string) blocks))))

(describe "markdown-fenced-code-snippet property"
  (it "finds the block around every position and nothing between blocks"
    (tc/checking "fence pairing" (:num-tests 60 :max-size 6)
        [parts code-snippet-tests--doc-gen]
      (pcase-let ((`(,text . ,blocks) (code-snippet-tests--build parts)))
        (dolist (pos (number-sequence 1 (1+ (length text))))
          (expect (fenced-snippet text pos)
                  :to-equal (seq-find (lambda (b) (<= (cadr b) pos (cddr b)))
                                      blocks)))))))

(describe "org-inline-code-snippet property"
  (it "spans exactly the delimited code from any position inside it"
    (tc/checking "org bounds" (:num-tests 40 :max-size 6)
        [code (gen/not-empty gen/string-alphanumeric)
         delim (gen/elements '("~" "="))
         blanks (gen/choose 1 3)]
      (let ((text (concat "run " delim code delim (make-string blanks ?\s) "now")))
        (dolist (pos (number-sequence 5 (+ 5 (length code) 1)))
          (pcase-let ((`(,value ,beg . ,end) (snippet-in-org text pos)))
            (expect value :to-equal code)
            (expect (substring text (1- beg) (1- end))
                    :to-equal (concat delim code delim))))))))

(defun code-snippet-tests--fake-inline-code (open code close)
  "A `markdown-inline-code-at-point' stand-in for the first OPEN CODE CLOSE.
It sets the match data the way markdown-mode does: groups 1 and 3 hold
the backtick runs, group 2 the code."
  (lambda ()
    (save-excursion
      (goto-char (point-min))
      (when-let* ((b (search-forward (concat open code close) nil t)))
        (let* ((s (- b (length (concat open code close))))
               (cb (+ s (length open)))
               (ce (+ cb (length code))))
          (set-match-data (list s b s cb cb ce ce b))
          t)))))

(describe "markdown-inline-code-snippet"
  (it "reads the code without its backticks over the backtick bounds"
    (cl-letf (((symbol-function 'markdown-inline-code-at-point)
               (code-snippet-tests--fake-inline-code "``" "ls -la" "``")))
      (with-temp-buffer
        (insert "run ``ls -la`` now")
        (goto-char 9)
        (expect (markdown-inline-code-snippet) :to-equal '("ls -la" 5 . 15)))))

  (it "finds nothing away from inline code"
    (cl-letf (((symbol-function 'markdown-inline-code-at-point) #'ignore))
      (with-temp-buffer
        (insert "run ls now")
        (expect (markdown-inline-code-snippet) :to-be nil)))))

(describe "code-snippet-at-point in markdown"
  ;; derived-mode-p reads `major-mode', so the name stands in for the mode
  (it "prefers inline code"
    (cl-letf (((symbol-function 'markdown-inline-code-snippet)
               (lambda () '("inline" 1 . 2)))
              ((symbol-function 'markdown-fenced-code-snippet)
               (lambda () '("fenced" 1 . 9))))
      (with-temp-buffer
        (setq major-mode 'markdown-mode)
        (expect (code-snippet-at-point) :to-equal '("inline" 1 . 2)))))

  (it "falls back to the fenced block"
    (cl-letf (((symbol-function 'markdown-inline-code-snippet) #'ignore)
              ((symbol-function 'markdown-fenced-code-snippet)
               (lambda () '("fenced" 1 . 9))))
      (with-temp-buffer
        (setq major-mode 'markdown-mode)
        (expect (code-snippet-at-point) :to-equal '("fenced" 1 . 9))))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
