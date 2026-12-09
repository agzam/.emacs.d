;;; tests/general/expreg-tests.el --- general/autoload/expreg.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)

;; expreg.el defines a transient prefix at top level and pulls the shared
;; bypass engine (transient-layout-keys) from lisp/transient-bypass.el;
;; the engine itself is spec'd in tests/lisp/transient-bypass-tests.el.
(require 'transient)
(require 'test-check)
(require 'ol)
(require 'transient-bypass)
(load-module-file "modules/general/autoload/expreg.el")

;; expreg--line is visual-line based: batch frames are ~10 columns wide, so
;; lines wrap and end-of-visual-line diverges from real-window behavior -
;; display-dependent, smoke-covered.

(describe "expreg--markdown-subtree"
  (it "produces nothing outside markdown-mode"
    (with-temp-buffer
      (insert "# not really markdown\ntext\n")
      (expect (expreg--markdown-subtree) :to-be nil))))

(describe "expreg-transient"
  (it "is defined as a transient prefix"
    (expect (fboundp 'expreg-transient) :to-be-truthy)
    (expect (get 'expreg-transient 'transient--prefix) :to-be-truthy))
  ;; rot net for the layout: any reintroduced or dropped suffix command
  ;; (vulpea, markdown, clojure, ...) has to be reflected here first
  (it "ships exactly the expreg + org + markdown + clojure commands"
    (expect (seq-uniq
             (seq-remove
              (lambda (s) (string-prefix-p "transient:" (symbol-name s)))
              (seq-filter #'symbolp
                          (transient-layout-commands
                           (get 'expreg-transient 'transient--layout)))))
            :to-have-same-items-as
            '(expreg-expand expreg-contract org-insert-link vulpea-insert
              expreg-transient--insert-browser-url
              ;; Markdown section restored with the writing module (2026-07).
              markdown-insert-bold markdown-insert-italic markdown-insert-code
              markdown-insert-strike-through markdown-insert-link
              markdown-wrap-code-generic markdown-wrap-collapsible
              markdown-toggle-blockquote
              ;; Clojure section restored with the clojure module (2026-07);
              ;; :if-gated to its mode but always present in the layout.
              clojure-wrap-rich-comment)))
  ;; key rot net: over org's set the Markdown section adds only "; <"
  ;; (its other keys duplicate org's and collapse under set comparison)
  (it "exposes exactly its static keys"
    (expect (transient-layout-keys 'expreg-transient)
            :to-have-same-items-as
            '("v" "V" "u" "C-r" "; *" "; b" "; /" "; i" "; _" "; =" "; `"
              "; +" "C-c l" "C-c L" "C-c i" "; l" "; L" "; q" "; c" "; <"))))

(describe "expreg--line"
  ;; batch Emacs has no display, so visual-line motion stays put: the logical
  ;; motions stand in, and the spec checks how the region is put together
  (it "spans the line around point"
    (tc/checking "line bounds" (:num-tests 60 :max-size 8)
        [lines (gen/not-empty (gen/list (gen/fmap (lambda (v) (apply #'string (append v nil)))
                                                  (gen/vector (gen/elements '(?a ?b ?\s)) 0 6))))
         seed gen/nat]
      (with-temp-buffer
        (insert (string-join lines "\n"))
        (goto-char (1+ (mod seed (1+ (buffer-size)))))
        (cl-letf (((symbol-function 'end-of-visual-line) #'end-of-line)
                  ((symbol-function 'beginning-of-visual-line) #'beginning-of-line))
          (expect (expreg--line)
                  :to-equal `((line ,(line-beginning-position) . ,(line-end-position)))))))))

;; markdown-mode is no test dependency: these stand-ins navigate ATX
;; headings the way markdown-mode's outline commands do.
(defvar markdown-regex-header)

(defun expreg-tests--level ()
  "Heading level of the line at point, nil off a heading or inside a fence."
  (save-excursion
    (beginning-of-line)
    (when-let* (((looking-at "\\(#+\\) "))
                (level (length (match-string 1)))
                ((not (expreg-tests--in-fence-p))))
      level)))

(defun expreg-tests--in-fence-p ()
  "Whether point sits inside a ``` block."
  (save-excursion
    (let ((pos (line-beginning-position)) (fences 0))
      (goto-char (point-min))
      (while (re-search-forward "^```" pos t) (setq fences (1+ fences)))
      (cl-oddp fences))))

(defun expreg-tests--previous-heading (n)
  "Move to the Nth heading before point; signal when there is none."
  (dotimes (_ n)
    (beginning-of-line)
    (while (progn (when (bobp) (error "No previous heading"))
                  (forward-line -1)
                  (not (expreg-tests--level))))))

(defun expreg-tests--end-of-subtree ()
  "Move to the end of the subtree of the heading at point."
  (let ((level (expreg-tests--level)))
    (forward-line 1)
    (while (and (not (eobp))
                (let ((l (expreg-tests--level))) (or (null l) (< level l))))
      (forward-line 1))
    (unless (eobp) (backward-char))))

(defun expreg-tests--up-heading (n)
  "Move to the Nth ancestor heading; signal at the top level."
  (dotimes (_ n)
    (let ((level (expreg-tests--level)) target)
      (save-excursion
        (while (and (not target) (not (bobp)))
          (forward-line -1)
          (when-let* ((l (expreg-tests--level)))
            (when (< l level) (setq target (point))))))
      (if target (goto-char target) (error "Already at top level")))))

(defmacro expreg-tests--with-markdown (text pos &rest body)
  "Run BODY at POS in a markdown-mode stand-in buffer holding TEXT."
  (declare (indent 2))
  `(with-temp-buffer
     (insert ,text)
     (goto-char ,pos)
     (setq major-mode 'markdown-mode)
     (let ((markdown-regex-header "^#+ "))
       (cl-letf (((symbol-function 'markdown-code-block-at-point-p)
                  #'expreg-tests--in-fence-p)
                 ((symbol-function 'markdown-previous-visible-heading)
                  #'expreg-tests--previous-heading)
                 ((symbol-function 'markdown-end-of-subtree)
                  #'expreg-tests--end-of-subtree)
                 ((symbol-function 'markdown-up-heading)
                  #'expreg-tests--up-heading))
         ,@body))))

(defconst expreg-tests--outline
  "# A\na\n## B\nb\n### C\nc\n```\n# not\n```\n## D\nd\n"
  "Nested headings, a fenced pseudo-heading, and a sibling section.")

(describe "expreg--markdown-subtree in markdown"
  (it "yields every enclosing section, outermost first"
    (expreg-tests--with-markdown expreg-tests--outline 17
      (expect (expreg--markdown-subtree)
              :to-equal '((markdown-subtree 1 . 43)
                          (markdown-subtree 7 . 35)
                          (markdown-subtree 14 . 35)))
      (expect (point) :to-equal 17)))

  (it "starts from the heading line point is on"
    (expreg-tests--with-markdown expreg-tests--outline 9
      (expect (expreg--markdown-subtree)
              :to-equal '((markdown-subtree 1 . 43)
                          (markdown-subtree 7 . 35)))))

  (it "skips a heading-like line inside a code fence"
    (expreg-tests--with-markdown expreg-tests--outline 35
      (expect (car (last (expreg--markdown-subtree)))
              :to-equal '(markdown-subtree 14 . 35))))

  (it "yields nothing before the first heading"
    (expreg-tests--with-markdown "intro\n# A\na\n" 2
      (expect (expreg--markdown-subtree) :to-be nil)))

  (it "nests each region inside the next and covers point"
    (tc/checking "nested sections" (:num-tests 40 :max-size 8)
        [levels (gen/not-empty (gen/list (gen/choose 1 3)))
         seed gen/nat]
      (let ((text (mapconcat (lambda (l) (concat (make-string l ?#) " h\nbody\n"))
                             levels "")))
        (expreg-tests--with-markdown text (1+ (mod seed (length text)))
          (let ((pos (point))
                (regions (mapcar #'cdr (expreg--markdown-subtree))))
            (expect regions :not :to-be nil)
            (dolist (r regions)
              (expect (<= (car r) pos (cdr r)) :to-be t)
              (expect (save-excursion (goto-char (car r)) (looking-at "#+ ")) :to-be t))
            (cl-loop for (outer inner) on regions while inner
                     do (expect (and (< (car outer) (car inner))
                                     (<= (cdr inner) (cdr outer)))
                                :to-be t))))))))

(describe "expreg-transient--insert-browser-url"
  (defmacro expreg-tests--with-url (url mode &rest body)
    "Run BODY over \"see docs here\" with \"docs\" marked, the browser on URL."
    (declare (indent 2))
    `(with-temp-buffer
       (insert "see docs here")
       (setq major-mode ,mode)
       (set-mark 5)
       (goto-char 9)
       (cl-letf (((symbol-function 'browser-copy-tab-link) (lambda () ,url)))
         ,@body)))

  (it "turns the region into an org link"
    (expreg-tests--with-url "https://ex.com/a" 'org-mode
      (expreg-transient--insert-browser-url)
      (expect (buffer-string) :to-equal "see [[https://ex.com/a][docs]] here")))

  (it "turns the region into a markdown link"
    (expreg-tests--with-url "http://ex.com/a" 'markdown-mode
      (cl-letf (((symbol-function 'markdown-insert-inline-link)
                 (lambda (text url) (insert "[" text "](" url ")"))))
        (expreg-transient--insert-browser-url))
      (expect (buffer-string) :to-equal "see [docs](http://ex.com/a) here")))

  (it "replaces the region with the url outside org and markdown"
    (expreg-tests--with-url "https://ex.com/a" 'text-mode
      (expreg-transient--insert-browser-url)
      (expect (buffer-string) :to-equal "see https://ex.com/a here")))

  (it "leaves the text alone when the browser has no web URL"
    (expreg-tests--with-url "about:blank" 'org-mode
      (expreg-transient--insert-browser-url)
      (expect (buffer-string) :to-equal "see docs here"))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
