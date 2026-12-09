;;; tests/writing/markdown-tests.el --- writing/autoload/markdown.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)
(require 'spec-test)

;; No evil/markdown-mode in the batch tier: evil-mode must be a bound
;; special (the wrap fns read it).
(defvar evil-mode nil)
(provide 'grip-mode)

(load-module-file "modules/writing/autoload/markdown.el")

(defconst markdown-tests--text-gen
  (gen/fmap (lambda (parts) (apply #'concat parts))
            (gen/list (gen/elements '("a" "b c" " " "\n" "`" "```" "> " "#"))))
  "Markdown-ish text with fences and quote marks inside lines.")

(defun markdown-tests--wrap (prefix content suffix)
  "Wrap CONTENT between PREFIX and SUFFIX; return (TEXT POINT REGION-ACTIVE)."
  (with-temp-buffer
    (insert prefix content suffix)
    (let ((transient-mark-mode t))
      (push-mark (1+ (length prefix)) t t)
      (goto-char (+ 1 (length prefix) (length content)))
      (markdown-wrap-code-generic)
      (list (buffer-string) (point) (region-active-p)))))

(describe "markdown-wrap-code-generic"
  (it "wraps the region in a fence and leaves point after the opening one"
    (with-temp-buffer
      (insert "some code")
      (let ((transient-mark-mode t))
        (push-mark (point-min) t t)
        (goto-char (point-max))
        (markdown-wrap-code-generic))
      (expect (buffer-string) :to-equal "```\nsome code\n```\n")
      (expect (point) :to-equal 4)))

  (it "leaves point after the opening fence when the region holds a fence"
    (expect (markdown-tests--wrap "" "```" "") :to-equal '("```\n```\n```\n" 4 nil)))

  (it "leaves point after its own fence when an earlier fence precedes it"
    (expect (markdown-tests--wrap "```\nx\n```\n" "y" "")
            :to-equal '("```\nx\n```\n```\ny\n```\n" 14 nil)))

  (it "enters insert state under evil"
    (let ((evil-mode t) entered)
      (cl-letf (((symbol-function 'evil-insert-state)
                 (lambda (&rest _) (setq entered t))))
        (markdown-tests--wrap "" "x" ""))
      (expect entered :to-be t)))

  (it "fences any region, the rest of the buffer untouched"
    (tc/checking "fence" (:num-tests 100 :max-size 20)
        [prefix markdown-tests--text-gen
         content markdown-tests--text-gen
         suffix markdown-tests--text-gen]
      (expect (markdown-tests--wrap prefix content suffix)
              :to-equal (list (concat prefix "```\n" content "\n```\n" suffix)
                              (+ 1 (length prefix) 3)
                              nil)))))

(describe "markdown-wrap-code-clojure"
  (it "names the language on the opening fence and moves past the closing one"
    (with-temp-buffer
      (insert "x")
      (let ((transient-mark-mode t))
        (push-mark (point-min) t t)
        (goto-char (point-max))
        (markdown-wrap-code-clojure))
      (expect (buffer-string) :to-equal "```clojure\nx\n```\n")
      (expect (point) :to-equal 17))))

(describe "markdown-wrap-collapsible"
  (it "wraps the region, indented, in details and leaves point in the summary"
    (let ((evil-mode t) entered)
      (cl-letf (((symbol-function 'evil-insert-state)
                 (lambda (&rest _) (setq entered t))))
        (with-temp-buffer
          (insert "intro\na\nb")
          (let ((transient-mark-mode t))
            (push-mark 7 t t)
            (goto-char (point-max))
            (markdown-wrap-collapsible))
          (expect (buffer-string)
                  :to-equal "intro\n<details>\n  <summary></summary>\n\n    a\n    b\n\n</details>")
          (expect (buffer-substring (point) (+ (point) 10)) :to-equal "</summary>")))
      (expect entered :to-be t)))

  (it "does nothing without a region"
    (with-temp-buffer
      (insert "foo")
      (markdown-wrap-collapsible)
      (expect (buffer-string) :to-equal "foo"))))

(defun toggle-blockquote-on (text)
  "Return TEXT after toggling the quote over a region covering it whole."
  (with-temp-buffer
    (insert text)
    (let ((transient-mark-mode t))
      (push-mark (point-min) t t)
      (goto-char (point-max))
      (markdown-toggle-blockquote))
    (buffer-substring-no-properties (point-min) (point-max))))

(describe "markdown-toggle-blockquote"
  (it "prefixes every line when none is quoted"
    (expect (toggle-blockquote-on "foo\nbar\nzap")
            :to-equal "> foo\n> bar\n> zap"))

  (it "strips the marker when every line already carries one"
    (expect (toggle-blockquote-on "> foo\n> bar\n> zap")
            :to-equal "foo\nbar\nzap"))

  (it "quotes when only some lines are marked"
    (expect (toggle-blockquote-on "> foo\nbar")
            :to-equal "> > foo\n> bar"))

  (it "keeps a blank line inside the quote, and blank on the way back"
    (expect (toggle-blockquote-on "foo\n\nbar")
            :to-equal "> foo\n>\n> bar")
    (expect (toggle-blockquote-on "> foo\n>\n> bar")
            :to-equal "foo\n\nbar"))

  (it "covers whole lines from a partial selection"
    (with-temp-buffer
      (insert "foo\nbar\n")
      (goto-char (point-min))
      (forward-char 2)
      (let ((transient-mark-mode t))
        (push-mark (point) t t)
        (goto-char (- (point-max) 2))
        (markdown-toggle-blockquote))
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-equal "> foo\n> bar\n")))

  (it "handles a selection ending at the next line's bol"
    ;; where evil's visual-line leaves region-end
    (expect (toggle-blockquote-on "foo\nbar\nzap\n")
            :to-equal "> foo\n> bar\n> zap\n"))

  (it "does nothing without a region"
    (with-temp-buffer
      (insert "foo")
      (markdown-toggle-blockquote)
      (expect (buffer-string) :to-equal "foo")))

  (it "reads the region the same way with point at its start"
    (expect (markdown-tests--toggle "foo\nbar" 8 1)
            :to-equal '("> foo\n> bar" 1 nil)))

  (it "quotes the line of an empty region at its start"
    (expect (markdown-tests--toggle "foo\nbar" 5 5)
            :to-equal '("foo\n> bar" 5 nil)))

  (it "covers the whole last line when the region ends just inside it"
    (expect (car (markdown-tests--toggle "> foo\n> bar" 1 8)) :to-equal "foo\nbar")
    (expect (car (markdown-tests--toggle "> a\n>" 1 6)) :to-equal "a\n"))

  (it "quotes the lines a region touches and undoes it on the second press"
    (tc/checking "toggle" (:num-tests 100 :max-size 10)
        [before (gen/fmap (lambda (v) (append v nil)) (gen/vector markdown-tests--line-gen 0 2))
         lines markdown-tests--quotable-lines-gen
         after markdown-tests--line-gen
         offset gen/nat]
      (let* ((head (mapconcat (lambda (l) (concat l "\n")) before ""))
             (body (string-join lines "\n"))
             (text (concat head body "\n" after))
             (bol (1+ (length head)))
             (beg (+ bol (min offset (length (car lines)))))
             (end (+ bol (length body) 1))
             (once (markdown-tests--toggle text beg end))
             (quoted (car once))
             (quoted-lines (split-string quoted "\n")))
        (expect (string-prefix-p head quoted) :to-be t)
        (expect (string-suffix-p (concat "\n" after) quoted) :to-be t)
        (expect (seq-every-p (lambda (l) (string-prefix-p ">" l))
                             (seq-subseq quoted-lines (length before)
                                         (+ (length before) (length lines))))
                :to-be t)
        (expect (cdr once) :to-equal (list bol nil))
        (expect (car (markdown-tests--toggle
                      quoted bol (1+ (- (length quoted) (length after)))))
                :to-equal text)))))

(defconst markdown-tests--line-gen
  (gen/elements '("foo" "bar baz" "  x" "\tt" "> q" ">" "" "# h"))
  "One line of markdown, blank lines empty.")

(defconst markdown-tests--quotable-lines-gen
  (gen/let [lines (gen/fmap (lambda (v) (append v nil)) (gen/vector markdown-tests--line-gen 0 3))
            at (gen/choose 0 3)]
    (append (seq-take lines at) '("foo") (seq-drop lines at)))
  "Region lines, at least one of them unquoted text.")

(defun markdown-tests--toggle (text mark point)
  "Toggle the quote in TEXT with MARK and POINT; return (TEXT POINT ACTIVE)."
  (with-temp-buffer
    (insert text)
    (let ((transient-mark-mode t))
      (push-mark mark t t)
      (goto-char point)
      (markdown-toggle-blockquote)
      (list (buffer-substring-no-properties (point-min) (point-max))
            (point)
            (region-active-p)))))

(defun blockquote-bounds-text (text search)
  "Text of the blockquote bounds found with point after SEARCH in TEXT."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (search-forward search)
    (when-let* ((bounds (markdown-blockquote-bounds)))
      (buffer-substring-no-properties (car bounds) (cdr bounds)))))

(describe "markdown-blockquote-bounds"
  (it "spans every quote line around point, final newline included"
    (expect (blockquote-bounds-text "intro\n\n> fooo\n> bar\n> zap\n\noutro\n" "bar")
            :to-equal "> fooo\n> bar\n> zap\n"))

  (it "takes indented, nested and blank quote lines as one quote"
    (expect (blockquote-bounds-text "- item\n  > a\n  >\n  > > b\nend\n" "b")
            :to-equal "  > a\n  >\n  > > b\n"))

  (it "stops at the buffer edges"
    (expect (blockquote-bounds-text "> a\n> b" "b") :to-equal "> a\n> b"))

  (it "finds nothing outside a quote"
    (expect (blockquote-bounds-text "intro\n> a\n" "intro") :to-be nil)))

(describe "markdown-blockquote-unquote"
  (it "strips one level of marks and one space from each line"
    (with-temp-buffer
      (insert "> fooo\n>\n> > nested\n  > indented\n>tight\n>   code\n")
      (markdown-blockquote-unquote)
      (expect (buffer-string)
              :to-equal "fooo\n\n> nested\nindented\ntight\n  code\n"))))

(describe "markdown-blockquote-requote"
  (it "marks each line and leaves blank ones without trailing space"
    (expect (markdown-blockquote-requote "fooo\n\n  \n> nested\n" "")
            :to-equal "> fooo\n>\n>\n> > nested\n"))

  (it "puts the indent back in front of each mark"
    (expect (markdown-blockquote-requote "a\nb" "  ") :to-equal "  > a\n  > b"))

  (it "leaves empty text empty"
    (expect (markdown-blockquote-requote "" "") :to-equal ""))

  (it "gives back any text once markdown-blockquote-unquote runs on it"
    (tc/checking "requote round trip" (:num-tests 100 :max-size 10)
        [lines (gen/list markdown-tests--line-gen)
         newline gen/boolean
         indent (gen/elements '("" "  " "\t"))]
      (let ((text (concat (string-join lines "\n") (and lines newline "\n"))))
        (with-temp-buffer
          (insert (markdown-blockquote-requote text indent))
          (markdown-blockquote-unquote)
          (expect (buffer-string) :to-equal text)))))

  (it "undoes markdown-blockquote-unquote"
    (let ((quote "> fooo\n>\n> > nested\n>   code\n"))
      (with-temp-buffer
        (insert quote)
        (markdown-blockquote-unquote)
        (expect (markdown-blockquote-requote (buffer-string) "")
                :to-equal quote)))))

(describe "markdown-blockquote-point"
  (it "lands on the same character once the marks are gone"
    (let (pos)
      (with-temp-buffer
        (insert "intro\n> fooo\n> bar baz\n")
        (goto-char (point-min))
        (search-forward "> bar b")
        (setq pos (markdown-blockquote-point (line-beginning-position 0))))
      (with-temp-buffer
        (insert "fooo\nbar baz\n")
        (markdown-blockquote-goto (point-min) pos)
        (expect (buffer-substring (point) (line-end-position)) :to-equal "az"))))

  (it "goes back to the point it was taken at"
    (tc/checking "point round trip" (:num-tests 100 :max-size 10)
        [lines (gen/not-empty (gen/list markdown-tests--line-gen))
         at gen/nat
         from gen/nat]
      (with-temp-buffer
        (insert (string-join lines "\n"))
        (let* ((start (progn (goto-char (1+ (min from (buffer-size))))
                             (line-beginning-position)))
               (here (max start (1+ (min at (buffer-size)))))
               (pos (progn (goto-char here) (markdown-blockquote-point start))))
          (goto-char (point-max))
          (markdown-blockquote-goto start pos)
          (expect (point) :to-equal here)))))

  (it "stops at the line start when point sat inside the mark"
    (with-temp-buffer
      (insert "bar\n")
      (markdown-blockquote-goto (point-min) '(0 . 5))
      (expect (point) :to-equal (point-min)))))

(defun markdown-tests--edit-blockquote (text search &rest opts)
  "Open the quote around SEARCH in TEXT with edit-indirect stubbed.
OPTS: `:gfm' makes the source a gfm-mode buffer, `:open' hands back an
edit buffer already open for the quote.  Return what the edit buffer holds."
  (let ((source (generate-new-buffer " *blockquote-source*"))
        args mode required edit)
    (unwind-protect
        (cl-letf* ((real-require (symbol-function 'require))
                   ((symbol-function 'require)
                    (lambda (feature &rest rest)
                      (if (eq feature 'edit-indirect)
                          (push feature required)
                        (apply real-require feature rest))))
                   ((symbol-function 'derived-mode-p)
                    (lambda (&rest modes)
                      (and (plist-get opts :gfm) (memq 'gfm-mode (flatten-list modes)))))
                   ((symbol-function 'gfm-mode) (lambda () (setq mode 'gfm-mode)))
                   ((symbol-function 'markdown-mode) (lambda () (setq mode 'markdown-mode)))
                   ((symbol-function 'edit-indirect-region)
                    (lambda (beg end display)
                      (setq args (list beg end display)
                            edit (generate-new-buffer " *blockquote-edit*"))
                      (let ((text (buffer-substring-no-properties beg end))
                            (ov (make-overlay beg end)))
                        (when (plist-get opts :open)
                          (overlay-put ov 'blockquote-indent "open"))
                        (funcall edit-indirect-guess-mode-function source beg end)
                        (with-current-buffer edit
                          (insert text)
                          (setq-local edit-indirect--overlay ov)
                          (setq buffer-undo-list '(1))))
                      edit)))
          (with-current-buffer source
            (insert text)
            (goto-char (point-min))
            (search-forward search)
            (markdown-edit-blockquote))
          (with-current-buffer edit
            (list :args args
                  :required required
                  :mode mode
                  :text (buffer-string)
                  :at (buffer-substring (point) (line-end-position))
                  :indent (overlay-get edit-indirect--overlay 'blockquote-indent)
                  :undo buffer-undo-list
                  :modified (buffer-modified-p)
                  :start (and markdown-blockquote-start
                              (marker-position markdown-blockquote-start)))))
      (when (buffer-live-p edit) (kill-buffer edit))
      (kill-buffer source))))

(describe "markdown-edit-blockquote"
  (it "refuses outside a quote"
    (with-fake-feature 'edit-indirect
      (with-temp-buffer
        (insert "intro\n")
        (expect (markdown-edit-blockquote) :to-throw 'user-error))))

  (it "edits the quote without its marks, point on the same character"
    (expect (markdown-tests--edit-blockquote
             "- item\n  > fooo\n  > bar baz\nend\n" "bar b")
            :to-equal '(:args (8 29 t) :required (edit-indirect)
                        :mode markdown-mode :text "fooo\nbar baz\n" :at "az"
                        :indent "  " :undo nil :modified nil :start 8)))

  (it "edits a gfm quote in gfm-mode"
    (expect (plist-get (markdown-tests--edit-blockquote "> a\n" "a" :gfm t) :mode)
            :to-be 'gfm-mode))

  (it "hands back an edit buffer already open for the quote as it is"
    (let ((got (markdown-tests--edit-blockquote "> fooo\n> bar\n" "ba" :open t)))
      (expect (plist-get got :text) :to-equal "> fooo\n> bar\n")
      (expect (plist-get got :indent) :to-equal "open")
      (expect (plist-get got :undo) :to-equal '(1))
      (expect (plist-get got :start) :to-be nil))))

(defun edit-special-on (text in-fence)
  "Which editor `markdown-edit-special' picks on TEXT, IN-FENCE or not."
  (let (picked)
    (cl-letf (((symbol-function 'markdown-get-enclosing-fenced-block-construct)
               (lambda () in-fence))
              ((symbol-function 'markdown-edit-code-block)
               (lambda () (interactive) (setq picked 'code)))
              ((symbol-function 'markdown-edit-blockquote)
               (lambda () (interactive) (setq picked 'quote))))
      (with-temp-buffer
        (insert text)
        (goto-char (point-min))
        (markdown-edit-special)))
    picked))

(describe "markdown-edit-special"
  (it "edits the code block when point is inside a fence"
    (expect (edit-special-on "(foo)\n" t) :to-be 'code))

  (it "keeps a quote-like line inside a fence as code"
    (expect (edit-special-on "> prompt\n" t) :to-be 'code))

  (it "edits the blockquote outside code blocks"
    (expect (edit-special-on "> foo\n" nil) :to-be 'quote))

  (it "refuses elsewhere"
    (expect (edit-special-on "intro\n" nil) :to-throw 'user-error)))

(describe "markdown-blockquote-commit-h"
  :var (edit)
  (before-each
    (setq edit (generate-new-buffer " *blockquote-edit*"))
    ;; the blank line makes requoting touch the match data
    (with-current-buffer edit (insert "fooo\n\nbar baz\n")))
  (after-each (kill-buffer edit))

  (it "requotes from the edit buffer whatever ran on the region before"
    (with-temp-buffer
      ;; what edit-indirect copied, re-indented by markdown-mode's fixup
      (insert "- item\n  fooo\n\n  bar baz\nend\n")
      (let ((ov (make-overlay 8 26)))
        (overlay-put ov 'edit-indirect-buffer edit)
        (overlay-put ov 'blockquote-indent "  ")
        (markdown-blockquote-commit-h 8 26)
        (expect (buffer-string)
                :to-equal "- item\n  > fooo\n  >\n  > bar baz\nend\n")
        ;; the overlay must keep spanning the quote for the next commit
        (expect (buffer-substring (overlay-start ov) (overlay-end ov))
                :to-equal "  > fooo\n  >\n  > bar baz\n"))))

  (it "puts backslashes of the edit buffer back literally"
    (with-current-buffer edit
      (erase-buffer)
      (insert "a\\1 \\& b\n"))
    (with-temp-buffer
      (insert "intro\na\\1 \\& b\n")
      (let ((ov (make-overlay 7 16)))
        (overlay-put ov 'edit-indirect-buffer edit)
        (overlay-put ov 'blockquote-indent "")
        (markdown-blockquote-commit-h 7 16)
        (expect (buffer-string) :to-equal "intro\n> a\\1 \\& b\n"))))

  (it "leaves commits of other edit buffers alone"
    (with-temp-buffer
      (insert "intro\nfooo\n\nbar baz\n")
      (overlay-put (make-overlay 7 21) 'edit-indirect-buffer edit)
      (markdown-blockquote-commit-h 7 21)
      (expect (buffer-string) :to-equal "intro\nfooo\n\nbar baz\n"))))

(describe "markdown-blockquote-commit-a"
  (it "puts the source point on the spot the edit buffer left off"
    (let ((source (generate-new-buffer " *blockquote-source*"))
          (edit (generate-new-buffer " *blockquote-edit*"))
          (calls 0)
          start)
      (unwind-protect
          (progn
            (with-current-buffer source
              (insert "intro\n  > fooo\n  > bar baz\n  > c\n"))
            (with-current-buffer edit
              (insert "fooo\nbar baz\nc\n")
              (goto-char (point-min))
              (search-forward "bar b")
              (setq start (with-current-buffer source (copy-marker 7))
                    markdown-blockquote-start start)
              ;; a real commit leaves the source point at the quote start
              (markdown-blockquote-commit-a
               (lambda ()
                 (setq calls (1+ calls))
                 (with-current-buffer source (goto-char 7)))))
            (with-current-buffer source
              (expect (buffer-substring (point) (line-end-position))
                      :to-equal "az"))
            (expect calls :to-equal 1)
            (expect (marker-buffer start) :to-be nil))
        (kill-buffer edit)
        (kill-buffer source))))

  (it "only commits other edit buffers"
    (with-temp-buffer
      (let ((calls 0))
        (markdown-blockquote-commit-a (lambda () (setq calls (1+ calls))))
        (expect calls :to-equal 1)))))

(describe "grip-preview-in-browser"
  (it "sends the preview to the external browser, then restores the default"
    (let ((seen 'not-called))
      (cl-letf (((symbol-function 'grip-browse-preview)
                 (lambda () (setq seen grip-preview-in-webkit))))
        (let ((grip-preview-in-webkit t))
          (grip-preview-in-browser)
          ;; A lexical binding here would leave grip on the xwidget path.
          (expect seen :to-be nil)
          (expect grip-preview-in-webkit :to-be t))))))

(s/def :markdown/label stringp)
(s/def :markdown/file stringp)
(s/def :markdown/heading stringp)
(s/def :markdown/stored-link
       (s/cat :label :markdown/label :file :markdown/file :heading :markdown/heading))
(s/def :markdown/stored-links (s/coll-of :markdown/stored-link :kind listp))

(defmacro markdown-tests--with-headings (file text &rest body)
  "Run BODY in a buffer visiting FILE with TEXT, markdown heading fns stubbed."
  (declare (indent 2))
  `(cl-letf (((symbol-function 'markdown-heading-at-point)
              (lambda (&rest _) (save-excursion (forward-line 0) (looking-at-p "#"))))
             ((symbol-function 'markdown-back-to-heading)
              (lambda (&rest _) (re-search-backward "^#"))))
     (with-temp-buffer
       (insert ,text)
       (setq buffer-file-name ,file)
       (unwind-protect (progn ,@body)
         (setq buffer-file-name nil)))))

(describe "markdown-store-link"
  (it "stores the heading at or above point as a file#anchor link"
    (let ((markdown-stored-links nil)
          (file (expand-file-name "notes.md" temporary-file-directory))
          messages)
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
        (markdown-tests--with-headings file "# Top\n## Foo Bar\nbody\n"
          (goto-char (point-max))
          (markdown-store-link)
          (search-backward "Top")
          (markdown-store-link)))
      (expect markdown-stored-links
              :to-equal `(("notes.md#top" ,file "Top")
                          ("notes.md#foo-bar" ,file "Foo Bar")))
      (expect markdown-stored-links :to-conform-to :markdown/stored-links)
      (expect messages :to-equal '("Stored link to: notes.md#top"
                                   "Stored link to: notes.md#foo-bar")))))

(describe "markdown-insert-stored-link"
  :var (dir)
  (before-each
    (setq dir (file-name-as-directory (file-truename (make-temp-file "md-links" t)))))
  (after-each (delete-directory dir t))

  (cl-flet ((insert-with (stored file)
              (let ((markdown-stored-links stored)
                    (default-directory dir)
                    read inserted)
                (cl-letf (((symbol-function 'completing-read)
                           (lambda (&rest args) (setq read args) (caar stored)))
                          ((symbol-function 'markdown-insert-inline-link)
                           (lambda (&rest args) (setq inserted args))))
                  (with-temp-buffer
                    (setq buffer-file-name file)
                    (unwind-protect (markdown-insert-stored-link)
                      (setq buffer-file-name nil))))
                (list read inserted))))

    (it "links a heading of the same file by its anchor alone"
      (let ((file (expand-file-name "a.md" dir)))
        (expect (insert-with `(("a.md#foo-bar" ,file "Foo Bar")) file)
                :to-equal `(("Heading: " (("a.md#foo-bar" ,file "Foo Bar")) nil :require-match)
                            ("Foo Bar" "#foo-bar")))))

    (it "links a heading of another file by its relative path"
      (let ((other (expand-file-name "sub/b.md" dir)))
        (expect (cadr (insert-with `(("b.md#top" ,other "Top")) (expand-file-name "a.md" dir)))
                :to-equal '("Top" "sub/b.md#top"))))

    (it "does nothing without stored links"
      (expect (insert-with nil (expand-file-name "a.md" dir)) :to-equal '(nil nil)))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
