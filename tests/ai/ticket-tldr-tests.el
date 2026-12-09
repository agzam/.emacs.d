;;; tests/ai/ticket-tldr-tests.el --- ai/autoload/ticket-tldr.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)
(require 'test-check)
(require 'spec-test)

;; markdown-mode and gptel are absent from the batch tier.  The stand-in
;; parent turns read-only on like the real one, so the streaming specs prove
;; the inserts get past it; every spec that reaches a request stubs gptel.
(unless (fboundp 'gfm-view-mode)
  (define-derived-mode gfm-view-mode text-mode "GFM-View"
    (read-only-mode 1)))

;; bodiless: bound at all, gptel-backend changes what the gptel specs see
(defvar gptel-backend)
(defvar gptel-model)
(defvar gptel--known-backends)
(defvar gptel-use-tools)
(defvar gptel-use-context)

;; The same stub as the other gptel suites, whichever loads first.  Its
;; accessors inline into the module as it loads, so no spy reaches them.
(unless (fboundp 'gptel--make-backend)
  (cl-defstruct (gptel-backend (:constructor gptel--make-backend))
    name host header protocol stream endpoint key models url request-params curl-args))

(load-module-file "modules/ai/autoload/ticket-tldr.el")

(defconst ticket-tldr-tests--spec
  "---
ticket: ABC-123
title: Nightly export stops halfway
status: implementing
created: 2026-10-01
updated: 2026-10-03
---

# ABC-123: Nightly export stops halfway

## Synopsis

The export stops after two hours.

## Root cause

The server gives up on big requests.

## Dead ends

- Raising the timeout did nothing.

## Log

- 2026-10-01: created.
- 2026-10-02: found the cause.
  - one nested detail
- 2026-10-05: shipped the change.

## Full context

### Raw data

lots of noise
"
  "A main spec laid out like the corpus template.")

(defun ticket-tldr-tests--write (root file text)
  "Write TEXT to FILE under ROOT, creating its directories."
  (let ((path (expand-file-name file root)))
    (make-directory (file-name-directory path) t)
    (with-temp-file path (insert text))
    path))

(defun ticket-tldr-tests--corpus ()
  "A fixture corpus and prompt in a fresh temp dir, as a directory name."
  (let ((root (file-name-as-directory (make-temp-file "ticket-tldr-corpus" t))))
    (ticket-tldr-tests--write root "org/repo/ABC-123.md" ticket-tldr-tests--spec)
    (ticket-tldr-tests--write root "org/repo/ABC-123-review.md" "---\ntitle: Review\n---\n")
    (ticket-tldr-tests--write root "org/data/ABC-123-notes.md" "notes\n")
    (ticket-tldr-tests--write root "org/.emacs.d/ABC-123-proof.md" "proof\n")
    (ticket-tldr-tests--write root "org/repo/ABC-1234.md" "another ticket\n")
    (ticket-tldr-tests--write root ".sync/Archive/org/repo/ABC-123.md" "archived\n")
    (ticket-tldr-tests--write root ".git/ABC-123.md" "git internals\n")
    (ticket-tldr-tests--write root "prompt.md" "Summarize.\n")
    root))

(defun ticket-tldr-tests--edit (file from to)
  "Replace FROM with TO in FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (search-forward from)
    (replace-match to t t)
    (write-region nil nil file nil 'silent)))

(defun ticket-tldr-tests--answer (call &rest responses)
  "Feed RESPONSES, as gptel would stream them, to the callback of CALL."
  (let ((args (nth 1 call)))
    (dolist (response responses)
      (funcall (plist-get args :callback) response
               (list :buffer (nth 2 call) :context (plist-get args :context)
                     :stream t :status "HTTP/2 500")))))

(defmacro ticket-tldr-tests--with-corpus (&rest body)
  "Run BODY with gptel faked and the summary settings on the corpus at `root'."
  (declare (indent 0))
  `(with-fake-feature 'gptel
     (let ((llm-specs-dir root)
           (ticket-tldr-prompt-file (expand-file-name "prompt.md" root))
           (ticket-tldr-backend "Backend A")
           (ticket-tldr-model 'model-a))
       ,@body)))

(defmacro ticket-tldr-tests--recording-gptel-loads (log &rest body)
  "Run BODY on the corpus at `root', pushing `require' onto LOG for each load of gptel."
  (declare (indent 1))
  `(cl-letf* ((real-require (symbol-function 'require))
              ((symbol-function 'require)
               (lambda (feature &optional filename noerror)
                 (if (eq feature 'gptel)
                     (push 'require ,log)
                   (funcall real-require feature filename noerror)))))
     (let ((llm-specs-dir root)
           (ticket-tldr-prompt-file (expand-file-name "prompt.md" root))
           (ticket-tldr-backend "Backend A")
           (ticket-tldr-model 'model-a))
       ,@body)))

(s/def :ticket-tldr/date (lambda (%) (and (stringp %) (string-match-p "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\'" %))))
(s/def :ticket-tldr/hash stringp)
(s/def :ticket-tldr/model symbolp)
(s/def :ticket-tldr/text stringp)
(s/def :ticket-tldr/cache
       (s/keys :req-un [:ticket-tldr/hash :ticket-tldr/model :ticket-tldr/date
                        :ticket-tldr/text]))
(s/def :ticket-tldr/status (s/nilable (lambda (%) (and (stringp %) (string-match-p "\\`[a-z-]+\\'" %)))))
(s/def :ticket-tldr/touched (s/nilable :ticket-tldr/date))
(s/def :ticket-tldr/input stringp)
(s/def :ticket-tldr/facts
       (s/keys :req-un [:ticket-tldr/status :ticket-tldr/touched :ticket-tldr/input]))

(s/fdef ticket-tldr--log-entries
  :args (s/cat :section stringp)
  :ret (s/coll-of stringp)
  :fn (lambda (%)
        (seq-every-p (lambda (entry) (string-match-p "\\`[-*] " entry))
                     (plist-get % :ret))))

(describe "ticket-spec-files"
  :var (root)
  (before-each (setq root (ticket-tldr-tests--corpus)))
  (after-each (delete-directory root t))

  (it "lists the main spec first, then every companion under the root"
    (make-symbolic-link (expand-file-name "org/repo/ABC-123-review.md" root)
                        (expand-file-name "org/repo/ABC-123-link.md" root))
    (ticket-tldr-tests--write root "org/repo/ABC-123.tldr.md" "cache\n")
    ;; skipped: a longer id, the summary cache, a symlink, .git, the sync archive
    (let ((llm-specs-dir root))
      (expect (mapcar (lambda (f) (file-relative-name f root))
                      (ticket-spec-files "ABC-123"))
              :to-equal '("org/repo/ABC-123.md"
                          "org/.emacs.d/ABC-123-proof.md"
                          "org/data/ABC-123-notes.md"
                          "org/repo/ABC-123-review.md"))))

  (it "is empty for a ticket without a spec"
    (let ((llm-specs-dir root))
      (expect (ticket-spec-files "XYZ-1") :to-be nil)))

  (it "lists no directory, even one named like a spec"
    (make-directory (expand-file-name "org/ABC-123-dir.md" root) t)
    (let ((llm-specs-dir root))
      (expect (seq-filter #'file-directory-p (ticket-spec-files "ABC-123"))
              :to-be nil))))

(describe "ticket-spec--ticket-at-point"
  (it "returns the ticket id at point without its text properties"
    (with-temp-buffer
      (insert (propertize "ABC-123" 'face 'bold))
      (goto-char 2)
      (let ((id (ticket-spec--ticket-at-point)))
        (expect id :to-equal "ABC-123")
        (expect (text-properties-at 0 id) :to-be nil))))

  (it "takes no lowercase word for a ticket id"
    (with-temp-buffer
      (insert "utf-8")
      (goto-char 2)
      (expect (ticket-spec--ticket-at-point) :to-be nil)))

  (it "finds a ticket id between words, and nothing in a word that is not one"
    (tc/checking "ticket at point" (:num-tests 100 :max-size 10)
        [project (gen/fmap (lambda (cs) (apply #'string ?Q cs))
                           (gen/not-empty
                            (gen/list (gen/elements (string-to-list "AZ09_")))))
         number (gen/choose 0 99999)
         lower gen/boolean]
      (let ((word (format "%s-%d" (if lower (downcase project) project) number)))
        (with-temp-buffer
          (insert "see " word " now")
          (goto-char 6)
          (expect (ticket-spec--ticket-at-point)
                  :to-equal (unless lower word)))))))

(describe "ticket-spec--choose"
  (it "asks for one of the files by name, and takes only a listed one"
    (spy-on 'completing-read :and-return-value "org/repo/ABC-123.md")
    (let ((llm-specs-dir "/corpus/"))
      (expect (ticket-spec--choose "ABC-123" '("/corpus/org/repo/ABC-123.md"))
              :to-equal "/corpus/org/repo/ABC-123.md"))
    (let ((args (spy-calls-args-for 'completing-read 0)))
      (expect (nth 0 args) :to-equal "ABC-123 spec: ")
      (expect (all-completions "" (nth 1 args)) :to-equal '("org/repo/ABC-123.md"))
      (expect (nth 2 args) :to-be nil)
      (expect (nth 3 args) :to-be t))))

(describe "ticket-spec--read-ticket"
  ;; always a prompt: embark answers the first one its action opens
  (it "offers the ticket under point as the default"
    (with-temp-buffer
      (insert "see ABC-123 soon")
      (goto-char 8)
      (spy-on 'read-string :and-call-fake (lambda (_prompt _initial _history default) default))
      (expect (ticket-spec--read-ticket) :to-equal "ABC-123")
      (expect 'read-string :to-have-been-called-with
              (format-prompt "Ticket" "ABC-123") nil nil "ABC-123")))

  (it "offers no default when point is on no ticket"
    (with-temp-buffer
      (insert "see nothing")
      (goto-char 2)
      (spy-on 'read-string :and-return-value "XYZ-9")
      (expect (ticket-spec--read-ticket) :to-equal "XYZ-9")
      (expect 'read-string :to-have-been-called-with "Ticket: " nil nil nil))))

(describe "ticket-spec-open"
  :var (root)
  (before-each
    (setq root (ticket-tldr-tests--corpus))
    (spy-on 'find-file))
  (after-each (delete-directory root t))

  (it "visits the only spec of a ticket without asking"
    (spy-on 'completing-read)
    (let ((llm-specs-dir root))
      (ticket-spec-open "ABC-1234"))
    (expect 'completing-read :not :to-have-been-called)
    (expect 'find-file :to-have-been-called-with
            (expand-file-name "org/repo/ABC-1234.md" root)))

  (it "offers several specs main first, in their own order, and visits the pick"
    (let (names metadata)
      (spy-on 'completing-read :and-call-fake
              (lambda (_prompt table &rest _)
                (setq names (all-completions "" table)
                      metadata (funcall table "" nil 'metadata))
                "org/data/ABC-123-notes.md"))
      (let ((llm-specs-dir root))
        (ticket-spec-open "ABC-123"))
      (expect (car names) :to-equal "org/repo/ABC-123.md")
      (expect (length names) :to-be 4)
      (expect metadata :to-equal '(metadata (display-sort-function . identity)))
      (expect 'find-file :to-have-been-called-with
              (expand-file-name "org/data/ABC-123-notes.md" root))))

  (it "says so when the ticket has no spec"
    (let ((llm-specs-dir root))
      (expect (ticket-spec-open "XYZ-1") :to-throw 'user-error))))

(describe "ticket-tldr--read-spec"
  :var (root spec)
  (before-each
    (setq root (ticket-tldr-tests--corpus)
          spec (expand-file-name "org/repo/ABC-123.md" root)))
  (after-each (delete-directory root t))

  (it "reads the status and the newest frontmatter or log date"
    (let ((facts (ticket-tldr--read-spec spec)))
      (expect (plist-get facts :status) :to-equal "implementing")
      (expect (plist-get facts :touched) :to-equal "2026-10-05")))

  (it "sends the frontmatter and sections, never dead ends or full context"
    (let ((input (plist-get (ticket-tldr--read-spec spec) :input)))
      (expect input :to-match "\\`---\nticket: ABC-123\n")
      (expect input :to-match "## Synopsis\n\nThe export stops")
      (expect input :to-match "## Root cause")
      (expect input :not :to-match "Raising the timeout")
      (expect input :not :to-match "lots of noise")))

  (it "sends only the newest log entries, each whole"
    (let* ((ticket-tldr-log-entries 2)
           (input (plist-get (ticket-tldr--read-spec spec) :input)))
      (expect input :to-match
              "- 2026-10-02: found the cause.\n  - one nested detail\n- 2026-10-05: shipped")
      (expect input :not :to-match "2026-10-01: created")))

  (it "reads a changelog as the log"
    (ticket-tldr-tests--edit spec "## Log" "## Changelog")
    (let* ((ticket-tldr-log-entries 1)
           (input (plist-get (ticket-tldr--read-spec spec) :input)))
      (expect input :to-match "2026-10-05: shipped")
      (expect input :not :to-match "2026-10-02")))

  (it "cuts the sections at the limit and keeps the log entries"
    (let* ((ticket-tldr-input-limit 20)
           (input (plist-get (ticket-tldr--read-spec spec) :input)))
      (expect input :to-match "\\[\\.\\.\\.\\]")
      (expect input :not :to-match "Root cause")
      (expect input :to-match "2026-10-05: shipped")))

  (it "reads a spec without frontmatter"
    (ticket-tldr-tests--write root "org/repo/XYZ-1.md" "# XYZ-1\n\n## Synopsis\n\nshort\n")
    (let ((facts (ticket-tldr--read-spec (expand-file-name "org/repo/XYZ-1.md" root))))
      (expect (plist-get facts :status) :to-be nil)
      (expect (plist-get facts :input) :to-match "\\`# XYZ-1\n\n## Synopsis")))

  (it "sends the frontmatter once"
    (let ((input (plist-get (ticket-tldr--read-spec spec) :input)))
      (expect (length (split-string input "ticket: ABC-123")) :to-be 2)))

  (it "leaves out every section after the full context"
    (with-temp-file spec
      (insert ticket-tldr-tests--spec "\n## Appendix\n\nmore noise\n"))
    (expect (plist-get (ticket-tldr--read-spec spec) :input)
            :not :to-match "more noise"))

  (it "returns facts that conform to the facts spec"
    (expect (ticket-tldr--read-spec spec) :to-conform-to :ticket-tldr/facts)))

(describe "ticket-tldr--body-start"
  (it "finds the end of the frontmatter wherever point is"
    (with-temp-buffer
      (insert "---\nstatus: x\n---\nbody\n")
      (expect (ticket-tldr--body-start) :to-be 19)
      (expect (point) :to-be (point-max))))

  (it "starts the body at the buffer start when the text opens with no frontmatter"
    (with-temp-buffer
      (insert "# T\n---\nx\n---\ny\n")
      (expect (ticket-tldr--body-start) :to-be 1)))

  (it "starts the body at the buffer start when the frontmatter never closes"
    (with-temp-buffer
      (insert "---\nstatus: x\n")
      (expect (ticket-tldr--body-start) :to-be 1)))

  (it "returns the position right after the closing line of any frontmatter"
    (tc/checking "body start" (:num-tests 100 :max-size 10)
        [front (gen/list (gen/elements '("status: open" "title: a b" "" "x")))
         body (gen/list (gen/elements '("---" "## A" "text" "")))
         framed gen/boolean]
      (let ((head (concat "---\n" (mapconcat (lambda (l) (concat l "\n")) front)
                          "---\n"))
            (rest (mapconcat (lambda (l) (concat l "\n")) body)))
        ;; unframed text that opens with a --- line is frontmatter after all
        (unless (and (not framed) (string-prefix-p "---\n" rest))
          (with-temp-buffer
            (insert (if framed head "") rest)
            (expect (buffer-substring (ticket-tldr--body-start) (point-max))
                    :to-equal rest)))))))

(describe "ticket-tldr--chunks"
  (it "keeps no empty chunk ahead of a heading on the first line"
    (with-temp-buffer
      (insert "## A\nx\n")
      (expect (ticket-tldr--chunks) :to-equal '(("A" . "## A\nx\n")))))

  (it "splits text into non-empty chunks that join back into it, one per heading"
    (tc/checking "chunks" (:num-tests 100 :max-size 15)
        [lines (gen/list (gen/elements '("## A" "##  B c  " "## " "text" "" "##x"
                                         " ## no" "### sub")))]
      (let ((text (mapconcat (lambda (l) (concat l "\n")) lines)))
        (with-temp-buffer
          (insert text)
          (let ((chunks (ticket-tldr--chunks)))
            (expect (mapconcat #'cdr chunks) :to-equal text)
            (expect (seq-every-p (lambda (c) (< 0 (length (cdr c)))) chunks)
                    :to-be-truthy)
            (expect (length (seq-filter #'car chunks))
                    :to-be (seq-count (lambda (l) (string-prefix-p "## " l)) lines))
            (dolist (chunk chunks)
              (expect (car chunk)
                      :to-equal (when (string-prefix-p "## " (cdr chunk))
                                  (thread-first (cdr chunk)
                                                (substring 3)
                                                (split-string "\n")
                                                car
                                                string-trim))))))))))

(describe "ticket-tldr--log-entries"
  (it "gives back the entries a log was written from"
    (tc/checking "log round trip" (:num-tests 100 :max-size 10)
        [entries (gen/list
                  (gen/let [bullet (gen/elements '("- " "* "))
                            head (gen/not-empty gen/string-alphanumeric)
                            nested (gen/list (gen/elements '("  - detail" "  more" "")))]
                    (string-trim-right
                     (mapconcat #'identity (cons (concat bullet head) nested) "\n"))))]
      (expect (ticket-tldr--log-entries
               (concat "## Log\n\n" (mapconcat (lambda (e) (concat e "\n")) entries)))
              :to-equal entries)))

  (it "meets its function spec"
    (stest/checking 'ticket-tldr--log-entries
                    '(:spec-test-check/opts (:num-tests 100 :max-size 20)))))

(defun ticket-tldr-tests--input (text)
  "The summary input of TEXT, a spec without frontmatter."
  (with-temp-buffer
    (insert text)
    (ticket-tldr--input (point-min))))

(describe "ticket-tldr--input"
  (it "keeps sections exactly as long as the limit whole"
    (let ((ticket-tldr-input-limit 9))
      (expect (ticket-tldr-tests--input "## A\nabc\n") :to-equal "## A\nabc\n")))

  (it "cuts sections one past the limit at the limit"
    (let ((ticket-tldr-input-limit 8))
      (expect (ticket-tldr-tests--input "## A\nabc\n") :to-equal "## A\nabc\n[...]\n")))

  (it "moves the log entries under their own heading at the end"
    (expect (ticket-tldr-tests--input "## Log\n- 2026-01-01: x\n## A\nabc\n")
            :to-equal "## A\nabc\n\n## Log, newest entries\n\n- 2026-01-01: x\n"))

  (it "keeps each section whole, in order, but dead ends and all from the full context on"
    (tc/checking "kept sections" (:num-tests 100 :max-size 10)
        [names (gen/list (gen/elements '("Synopsis" "Root cause" "Dead ends" "dead ends"
                                         "Full context" "Notes")))]
      (let* ((text (string-join
                    (seq-map-indexed (lambda (name i) (format "## %s\n<body-%d>\n" name i))
                                     names)))
             (input (ticket-tldr-tests--input text))
             (cut (or (seq-position names "Full context") (length names))))
        (seq-do-indexed
         (lambda (name i)
           (expect (and (string-search (format "## %s\n<body-%d>\n" name i) input) t)
                   :to-be (and (< i cut) (not (equal (downcase name) "dead ends")))))
         names)))))

(describe "ticket-tldr cache"
  :var (root spec)
  (before-each
    (setq root (ticket-tldr-tests--corpus)
          spec (expand-file-name "org/repo/ABC-123.md" root)))
  (after-each (delete-directory root t))

  (it "lives beside the spec and reads back what was written"
    (let ((written (ticket-tldr--write-cache spec "h1" 'model-a "## Title\n\nBody ✓")))
      (expect (file-exists-p (expand-file-name "org/repo/ABC-123.tldr.md" root)) :to-be t)
      (expect (ticket-tldr--read-cache spec) :to-equal written)
      (expect (plist-get written :date) :to-equal (format-time-string "%F"))))

  (it "is nil when missing or malformed"
    (expect (ticket-tldr--read-cache spec) :to-be nil)
    (ticket-tldr-tests--write root "org/repo/ABC-123.tldr.md" "no header\n")
    (expect (ticket-tldr--read-cache spec) :to-be nil))

  (it "reads back any hash, model and trimmed text it wrote, as a cache plist"
    (tc/checking "cache round trip" (:num-tests 50 :max-size 20)
        [hash (gen/not-empty gen/string-alphanumeric)
         model (gen/fmap (lambda (s) (intern (concat "m" s))) gen/string-ascii)
         text (gen/fmap #'string-trim gen/string)]
      (let ((written (ticket-tldr--write-cache spec hash model text)))
        (expect written :to-conform-to :ticket-tldr/cache)
        (expect (ticket-tldr--read-cache spec) :to-equal written)))))

(describe "ticket-tldr--show"
  (it "replaces the buffer text with the summary, from its start, and records it"
    (with-temp-buffer
      (insert "old summary")
      (let ((cache (list :hash "h" :model 'm :date "2026-01-01" :text "new")))
        (ticket-tldr--show cache)
        (expect (buffer-string) :to-equal "new")
        (expect (point) :to-be 1)
        (expect ticket-tldr--shown :to-be cache)))))

(describe "ticket-tldr--abort"
  (it "drops the request and stops it in gptel"
    (spy-on 'gptel-abort)
    (with-temp-buffer
      (setq ticket-tldr--request (list :phase 'waiting))
      (ticket-tldr--abort)
      (expect ticket-tldr--request :to-be nil)
      (expect 'gptel-abort :to-have-been-called-with (current-buffer))))

  (it "leaves gptel alone when no request runs"
    (spy-on 'gptel-abort)
    (with-temp-buffer
      (ticket-tldr--abort)
      (expect 'gptel-abort :not :to-have-been-called))))

(describe "ticket-tldr--header-line"
  (it "starts with the keys in a buffer that names no ticket yet"
    (with-temp-buffer
      (expect (string-trim (substring-no-properties (ticket-tldr--header-line)))
              :to-match "\\`m model"))))

(describe "ticket-tldr"
  :var (root spec calls aborted)
  (before-each
    (setq root (ticket-tldr-tests--corpus)
          spec (expand-file-name "org/repo/ABC-123.md" root)
          calls nil
          aborted nil)
    (spy-on 'gptel-request :and-call-fake
            (lambda (prompt &rest args)
              (setq calls (append calls (list (list prompt args (current-buffer)))))))
    (spy-on 'gptel-abort :and-call-fake (lambda (buffer) (push buffer aborted)))
    (spy-on 'gptel-get-backend :and-return-value 'backend-a)
    (spy-on 'pop-to-buffer))
  (after-each
    (when-let* ((buffer (get-buffer "*tldr: ABC-123*")))
      ;; the gptel spies may be gone by now; nothing must reach the real abort
      (with-current-buffer buffer (setq ticket-tldr--request nil))
      (kill-buffer buffer))
    (delete-directory root t))

  (it "asks the summary model about the spec when nothing is cached"
    (ticket-tldr-tests--with-corpus (ticket-tldr "ABC-123"))
    (expect (length calls) :to-be 1)
    (pcase-let ((`(,prompt ,args ,buffer) (car calls)))
      (expect prompt :to-match "## Synopsis")
      (expect (plist-get args :system) :to-equal "Summarize.\n")
      (expect (plist-get args :stream) :to-be t)
      (expect buffer :to-be (get-buffer "*tldr: ABC-123*"))
      (with-current-buffer buffer
        (expect major-mode :to-be 'ticket-tldr-mode)
        (expect gptel-backend :to-be 'backend-a)
        (expect gptel-model :to-be 'model-a)
        (expect gptel-use-tools :to-be nil)
        (expect gptel-use-context :to-be nil)))
    (expect 'gptel-get-backend :to-have-been-called-with "Backend A")
    (expect 'pop-to-buffer :to-have-been-called-with (get-buffer "*tldr: ABC-123*")))

  (it "streams the answer into the read-only buffer and caches it when done"
    (ticket-tldr-tests--with-corpus (ticket-tldr "ABC-123"))
    (ticket-tldr-tests--answer (car calls) '(reasoning . "hmm") "## Title\n\n" "Body." t)
    (with-current-buffer "*tldr: ABC-123*"
      (expect buffer-read-only :to-be t)
      (expect (buffer-string) :to-equal "## Title\n\nBody.")
      (expect (substring-no-properties (ticket-tldr--header-line))
              :to-match (format "summary %s, model-a" (format-time-string "%F"))))
    (expect (plist-get (ticket-tldr--read-cache spec) :text)
            :to-equal "## Title\n\nBody."))

  (it "shows the cache without asking while the spec is unchanged"
    (ticket-tldr-tests--with-corpus (ticket-tldr "ABC-123"))
    (ticket-tldr-tests--answer (car calls) "Cached text." t)
    (kill-buffer "*tldr: ABC-123*")
    (ticket-tldr-tests--with-corpus (ticket-tldr "ABC-123"))
    (expect (length calls) :to-be 1)
    (with-current-buffer "*tldr: ABC-123*"
      (expect (buffer-string) :to-equal "Cached text.")))

  (it "keeps the cache when only the full context changed"
    (ticket-tldr-tests--with-corpus (ticket-tldr "ABC-123"))
    (ticket-tldr-tests--answer (car calls) "Cached text." t)
    (ticket-tldr-tests--edit spec "lots of noise" "other noise")
    (ticket-tldr-tests--with-corpus (ticket-tldr "ABC-123"))
    (expect (length calls) :to-be 1))

  (it "asks again when the prompt changed"
    (ticket-tldr-tests--with-corpus (ticket-tldr "ABC-123"))
    (ticket-tldr-tests--answer (car calls) "Cached text." t)
    (ticket-tldr-tests--write root "prompt.md" "Summarize briefly.\n")
    (ticket-tldr-tests--with-corpus (ticket-tldr "ABC-123"))
    (expect (length calls) :to-be 2))

  (it "shows the old summary until the new one streams in after a spec change"
    (ticket-tldr-tests--with-corpus (ticket-tldr "ABC-123"))
    (ticket-tldr-tests--answer (car calls) "Old text." t)
    (ticket-tldr-tests--edit spec "stops after two hours" "stops after one hour")
    (ticket-tldr-tests--with-corpus (ticket-tldr "ABC-123"))
    (expect (length calls) :to-be 2)
    (with-current-buffer "*tldr: ABC-123*"
      (expect (buffer-string) :to-equal "Old text.")
      (expect (substring-no-properties (ticket-tldr--header-line))
              :to-match "spec changed  model-a waiting")
      (ticket-tldr-tests--answer (cadr calls) "New")
      (expect (buffer-string) :to-equal "New")
      (expect (substring-no-properties (ticket-tldr--header-line))
              :not :to-match "spec changed")))

  (it "does not ask twice while a request is in flight"
    (ticket-tldr-tests--with-corpus
      (ticket-tldr "ABC-123")
      (ticket-tldr "ABC-123"))
    (expect (length calls) :to-be 1))

  (it "regenerates on demand, dropping the late chunks of the request it stops"
    (ticket-tldr-tests--with-corpus (ticket-tldr "ABC-123"))
    (ticket-tldr-tests--answer (car calls) "First." t)
    (with-current-buffer "*tldr: ABC-123*"
      (ticket-tldr-tests--with-corpus (ticket-tldr-regenerate))
      (expect (length calls) :to-be 2)
      (ticket-tldr-tests--with-corpus (ticket-tldr-regenerate))
      (expect aborted :to-equal (list (current-buffer)))
      (ticket-tldr-tests--answer (nth 1 calls) "Late chunk")
      (expect (buffer-string) :to-equal "First.")
      (ticket-tldr-tests--answer (nth 2 calls) "Second." t)
      (expect (buffer-string) :to-equal "Second.")))

  (it "keeps the old summary and says why when a request fails"
    (ticket-tldr-tests--with-corpus (ticket-tldr "ABC-123"))
    (ticket-tldr-tests--answer (car calls) "Old text." t)
    (with-current-buffer "*tldr: ABC-123*"
      (ticket-tldr-tests--with-corpus (ticket-tldr-regenerate))
      (ticket-tldr-tests--answer (nth 1 calls) nil)
      (expect (buffer-string) :to-equal "Old text.")
      (expect (substring-no-properties (ticket-tldr--header-line))
              :to-match "failed: HTTP/2 500"))
    (expect (plist-get (ticket-tldr--read-cache spec) :text) :to-equal "Old text."))

  (it "caches nothing from an empty answer"
    (ticket-tldr-tests--with-corpus (ticket-tldr "ABC-123"))
    (ticket-tldr-tests--answer (car calls) t)
    (expect (ticket-tldr--read-cache spec) :to-be nil)
    (with-current-buffer "*tldr: ABC-123*"
      (expect (substring-no-properties (ticket-tldr--header-line))
              :to-match "empty answer")))

  (it "caches an answer that came in one piece"
    (ticket-tldr-tests--with-corpus (ticket-tldr "ABC-123"))
    (pcase-let ((`(,_ ,args ,buffer) (car calls)))
      (funcall (plist-get args :callback) "Whole."
               (list :buffer buffer :context (plist-get args :context))))
    (expect (plist-get (ticket-tldr--read-cache spec) :text) :to-equal "Whole."))

  (it "shows the model thinking until text arrives"
    (ticket-tldr-tests--with-corpus (ticket-tldr "ABC-123"))
    (ticket-tldr-tests--answer (car calls) '(reasoning . "hmm"))
    (with-current-buffer "*tldr: ABC-123*"
      (expect (substring-no-properties (ticket-tldr--header-line))
              :to-match "model-a thinking")))

  (it "stops its request when the buffer is killed"
    (ticket-tldr-tests--with-corpus (ticket-tldr "ABC-123"))
    (let ((buffer (get-buffer "*tldr: ABC-123*")))
      (kill-buffer buffer)
      (expect aborted :to-equal (list buffer))))

  (it "says so when the ticket has no spec"
    (ticket-tldr-tests--with-corpus
      (expect (ticket-tldr "XYZ-1") :to-throw 'user-error))
    (expect calls :to-be nil))

  (it "names the ticket, its status, spec date, summary and keys in the header"
    (ticket-tldr-tests--with-corpus (ticket-tldr "ABC-123"))
    (ticket-tldr-tests--answer (car calls) "Text." t)
    (with-current-buffer "*tldr: ABC-123*"
      (expect (substring-no-properties (ticket-tldr--header-line))
              :to-equal (format (concat " ABC-123  implementing  spec 2026-10-05  "
                                        "summary %s, model-a  m model  gr regenerate  "
                                        "o spec  q quit")
                                (format-time-string "%F")))))

  (it "picks another model and writes the summary again with it"
    (ticket-tldr-tests--with-corpus (ticket-tldr "ABC-123"))
    (ticket-tldr-tests--answer (car calls) "Text." t)
    (let ((a (gptel--make-backend :name "Backend A" :models '(model-a model-b)))
          (b (gptel--make-backend :name "Backend B" :models '(model-c)))
          names)
      (spy-on 'completing-read :and-call-fake
              (lambda (prompt choices predicate require-match &rest _)
                (expect (list prompt predicate require-match) :to-equal '("Model: " nil t))
                (setq names (mapcar #'car choices))
                "Backend B:model-c"))
      (with-current-buffer "*tldr: ABC-123*"
        (let ((gptel--known-backends (list (cons "Backend A" a) (cons "Backend B" b))))
          (ticket-tldr-tests--with-corpus (ticket-tldr-pick-model)))
        (expect names :to-equal '("Backend A:model-a" "Backend A:model-b" "Backend B:model-c"))
        (expect gptel-backend :to-be b)
        (expect gptel-model :to-be 'model-c)
        (expect (length calls) :to-be 2)
        (ticket-tldr-tests--answer (nth 1 calls) "By c." t)))
    (expect (plist-get (ticket-tldr--read-cache spec) :model) :to-be 'model-c))

  (it "visits the spec of the ticket it summarizes"
    (spy-on 'ticket-spec-open)
    (ticket-tldr-tests--with-corpus (ticket-tldr "ABC-123"))
    (with-current-buffer "*tldr: ABC-123*"
      (ticket-tldr-open-spec))
    (expect 'ticket-spec-open :to-have-been-called-with "ABC-123"))

  (it "says the model writes while text streams in"
    (ticket-tldr-tests--with-corpus (ticket-tldr "ABC-123"))
    (ticket-tldr-tests--answer (car calls) "Part")
    (with-current-buffer "*tldr: ABC-123*"
      (expect (substring-no-properties (ticket-tldr--header-line))
              :to-match "model-a writing")))

  (it "keeps the old summary and says so when the request is stopped"
    (ticket-tldr-tests--with-corpus (ticket-tldr "ABC-123"))
    (ticket-tldr-tests--answer (car calls) "Old text." t)
    (spy-on 'force-mode-line-update)
    (with-current-buffer "*tldr: ABC-123*"
      (ticket-tldr-tests--with-corpus (ticket-tldr-regenerate))
      (ticket-tldr-tests--answer (nth 1 calls) 'abort)
      (expect ticket-tldr--request :to-be nil)
      (expect (buffer-string) :to-equal "Old text.")
      (expect (substring-no-properties (ticket-tldr--header-line))
              :to-match "  stopped  "))
    (expect 'force-mode-line-update :to-have-been-called))

  (it "names the model gptel fell back to"
    (spy-on 'gptel-request :and-call-fake
            (lambda (&rest _) (setq-local gptel-model 'model-z)))
    (ticket-tldr-tests--with-corpus (ticket-tldr "ABC-123"))
    (with-current-buffer "*tldr: ABC-123*"
      (expect (substring-no-properties (ticket-tldr--header-line))
              :to-match "model-z waiting")))

  (it "regenerates midway through the first answer, before anything is cached"
    (ticket-tldr-tests--with-corpus (ticket-tldr "ABC-123"))
    (ticket-tldr-tests--answer (car calls) "Partial")
    (with-current-buffer "*tldr: ABC-123*"
      (ticket-tldr-tests--with-corpus (ticket-tldr-regenerate))
      (expect (length calls) :to-be 2)
      (expect (buffer-string) :to-equal "Partial")))

  (it "loads gptel before it calls into gptel"
    (let (log)
      (spy-on 'gptel-get-backend :and-call-fake (lambda (_) (push 'backend log) 'backend-a))
      (spy-on 'gptel-request :and-call-fake (lambda (&rest _) (push 'request log)))
      (ticket-tldr-tests--recording-gptel-loads log
        (ticket-tldr "ABC-123"))
      (expect (reverse log) :to-equal '(require backend require request))
      (setq log nil)
      (spy-on 'completing-read :and-call-fake
              (lambda (&rest _) (push 'read log) "Backend A:model-a"))
      (with-current-buffer "*tldr: ABC-123*"
        (let ((gptel--known-backends
               (list (cons "Backend A" (gptel--make-backend :models '(model-a))))))
          (ticket-tldr-tests--recording-gptel-loads log
            (ticket-tldr-pick-model))))
      (expect (reverse log) :to-equal '(require read require request)))))

(provide 'ticket-tldr-tests)

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:

;;; tests/ai/ticket-tldr-tests.el ends here
