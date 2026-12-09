;;; tests/org/custom-tests.el --- org/autoload/custom.el specs -*- lexical-binding: t; -*-
;; get-gh-item-title / org-link-make-description-fn pin the dash/s rewrites
;; (->>/-non-nil/s-blank? ground-truthed against the doom.d originals).
;; Smoke-only: org-store-link-id-optional (org-store-link session plumbing).

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)
(require 'org)
(require 'org-element)

;; get-gh-item-title calls ghub-get at runtime; stub for load+call in batch.
(defvar ghub-get-stub-resp nil)
(defvar ghub-get-stub-calls nil)
(defvar ghub-get-stub-rest nil)
(defun ghub-get (resource &rest rest)
  (push resource ghub-get-stub-calls)
  (setq ghub-get-stub-rest rest)
  ghub-get-stub-resp)

(load-module-file "modules/org/autoload/custom.el")

(describe "get-gh-item-title"
  (before-each (setq ghub-get-stub-calls nil))
  (it "resolves PR links through /repos/../pulls/N"
    (setq ghub-get-stub-resp '((title . "Fix the thing")))
    (expect (get-gh-item-title "https://github.com/foo/bar/pull/42")
            :to-equal "foo/bar#42 — Fix the thing")
    (expect ghub-get-stub-calls :to-equal '("/repos/foo/bar/pulls/42"))
    (expect ghub-get-stub-rest :to-equal '(nil :auth forge)))
  (it "returns nil when the API answers nothing"
    (setq ghub-get-stub-resp nil)
    (expect (get-gh-item-title "https://github.com/foo/bar/pull/42") :to-be nil)
    (expect (get-gh-item-title "https://github.com/foo/bar") :to-be nil))
  (it "loads ghub when ghub-get is not defined yet"
    (let ((real (symbol-function 'ghub-get))
          required)
      (cl-letf* ((real-require (symbol-function 'require))
                 ((symbol-function 'ghub-get) nil)
                 ((symbol-function 'require)
                  (lambda (feature &rest args)
                    (if (not (eq feature 'ghub))
                        (apply real-require feature args)
                      (push feature required)
                      (fset 'ghub-get real)))))
        (setq ghub-get-stub-resp '((title . "T")))
        (expect (get-gh-item-title "https://github.com/foo/bar/issues/1")
                :to-equal "foo/bar#1 — T")
        (expect (get-gh-item-title "https://github.com/foo/bar/issues/1")
                :to-equal "foo/bar#1 — T"))
      (expect required :to-equal '(ghub))))
  (it "resolves issue links through /repos/../issues/N"
    (setq ghub-get-stub-resp '((title . "It breaks")))
    (expect (get-gh-item-title "https://github.com/foo/bar/issues/7")
            :to-equal "foo/bar#7 — It breaks")
    (expect ghub-get-stub-calls :to-equal '("/repos/foo/bar/issues/7")))
  (it "resolves bare repo links to the repo description"
    (setq ghub-get-stub-resp '((description . "A bar for foos")))
    (expect (get-gh-item-title "https://github.com/foo/bar")
            :to-equal "foo/bar — A bar for foos")
    (expect ghub-get-stub-calls :to-equal '("/repos/foo/bar"))
    (expect ghub-get-stub-rest :to-equal '(nil :auth forge)))
  (it "compacts file-in-branch links without hitting the API"
    (expect (get-gh-item-title "https://github.com/foo/bar/blob/main/dir/file.el")
            :to-equal "foo/bar/blob/main/dir/file.el")
    (expect ghub-get-stub-calls :to-be nil))
  (it "trims commit shas to 7 chars"
    (expect (get-gh-item-title
             "https://github.com/foo/bar/commit/0123456789abcdef")
            :to-equal "foo/bar/commit/0123456")
    (expect (get-gh-item-title
             "https://github.com/foo/bar/tree/0123456789abcdef/dir")
            :to-equal "foo/bar/tree/0123456/dir"))
  (it "passes non-github uris through"
    (expect (get-gh-item-title "https://example.com/x") :to-equal
            "https://example.com/x")))

(describe "org-link-make-description-fn"
  (it "prefers a non-empty description"
    (expect (org-link-make-description-fn "https://github.com/a/b" "desc")
            :to-equal "desc"))
  (it "treats empty description as absent (s-blank? parity)"
    (setq ghub-get-stub-resp '((description . "D")))
    (expect (org-link-make-description-fn "https://github.com/a/b" "")
            :to-equal "a/b — D"))
  (it "leaves non-github links alone"
    (expect (org-link-make-description-fn "https://example.com" nil)
            :to-be nil)
    (expect (org-link-make-description-fn "https://example.com" "")
            :to-equal "")))

(describe "org-store-link-id-optional"
  (it "stores the link with org-id-link-to-org-use-id flipped"
    (let (calls)
      (cl-letf (((symbol-function 'org-store-link)
                 (lambda (&rest args) (push (cons org-id-link-to-org-use-id args) calls))))
        (let ((org-id-link-to-org-use-id nil))
          (org-store-link-id-optional '(4)))
        (let ((org-id-link-to-org-use-id 'create-if-interactive))
          (org-store-link-id-optional)))
      (expect (nreverse calls)
              :to-equal '((t (4) :interactive) (nil nil :interactive))))))

(describe "org-goto-datetree-date"
  (defun custom-tests--datetree (content)
    "Run `org-goto-datetree-date' for 2026-03-05 over CONTENT; return buffer text."
    (with-temp-buffer
      (delay-mode-hooks (org-mode))
      (insert content)
      (goto-char (point-min))
      (when (search-forward "NARROW" nil t)
        (narrow-to-region (line-beginning-position) (point-max)))
      (cl-letf (((symbol-function 'org-read-date) (lambda (&rest _) "2026-03-05")))
        (org-goto-datetree-date))
      (list (buffer-substring-no-properties (line-beginning-position) (line-end-position))
            (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max)))
            (buffer-narrowed-p))))

  (it "creates the date heading and lands on it"
    (let (required)
      (cl-letf* ((real-require (symbol-function 'require))
                 ((symbol-function 'require)
                  (lambda (feature &rest args)
                    (push feature required)
                    (apply real-require feature args))))
        (expect (seq-take (custom-tests--datetree "") 2)
                :to-equal '("*** 2026-03-05 Thursday"
                            "\n* 2026\n** 2026-03 March\n*** 2026-03-05 Thursday\n")))
      (expect required :to-contain 'org-datetree)))

  (it "builds inside the narrowed part of the buffer and keeps the narrowing"
    (let ((res (custom-tests--datetree
                "* 2026\n** 2026-03 March\n*** 2026-03-05 Thursday\n* NARROW\n")))
      (expect (with-temp-buffer
                (insert (nth 1 res))
                (count-matches "^\\*+ 2026-03-05" (point-min) (point-max)))
              :to-equal 2)
      (expect (nth 2 res) :to-be-truthy)))

  (it "reveals a folded date heading and its subtree"
    (let ((res (with-temp-buffer
                 (delay-mode-hooks (org-mode))
                 (insert "* 2026\n** 2026-03 March\n*** 2026-03-05 Thursday\n**** note\nbody\n")
                 (org-overview)
                 (goto-char (point-min))
                 (cl-letf (((symbol-function 'org-read-date) (lambda (&rest _) "2026-03-05")))
                   (org-goto-datetree-date))
                 (list (org-invisible-p (line-beginning-position))
                       (save-excursion (forward-line 1) (org-invisible-p))))))
      (expect res :to-equal '(nil nil)))))

(describe "org-remove-link-at-point"
  (it "deletes the bracket link at point"
    (with-temp-buffer
      (delay-mode-hooks (org-mode))
      (insert "pre [[https://x][desc]] post")
      (search-backward "desc")
      (org-remove-link-at-point)
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-equal "pre  post")))
  (it "deletes a link whose description wraps onto the next line"
    (with-temp-buffer
      (delay-mode-hooks (org-mode))
      (insert "pre [[https://x][long\ndesc]] post")
      (search-backward "desc")
      (org-remove-link-at-point)
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-equal "pre  post")))
  (it "complains when not on a link"
    (with-temp-buffer
      (delay-mode-hooks (org-mode))
      (insert "no link here")
      (expect (org-remove-link-at-point) :to-throw 'user-error))))

(defconst custom-tests--outline-gen
  (gen/fmap (lambda (steps)
              (seq-reduce (lambda (acc step)
                            (append acc (list (max 1 (min 6 (+ (car (last acc)) step))))))
                          steps '(1)))
            (gen/list (gen/choose -3 1)))
  "Heading levels of a valid outline: it starts at 1 and nests one level at a time.")

(defun custom-tests--outline (levels)
  "Org text with one heading per level in LEVELS, titled by position."
  (mapconcat #'identity
             (seq-map-indexed (lambda (level i) (format "%s h%d\n" (make-string level ?*) (1+ i)))
                              levels)
             ""))

(defun custom-tests--bottommost (levels maxlevel)
  "Heading line `org-goto-bottommost-heading' reaches with MAXLEVEL in folded LEVELS."
  (with-temp-buffer
    (delay-mode-hooks (org-mode))
    (insert (custom-tests--outline levels))
    (org-overview)
    (goto-char (point-min))
    (org-goto-bottommost-heading maxlevel)
    (buffer-substring-no-properties (line-beginning-position) (line-end-position))))

(defun custom-tests--last-heading-upto (levels maxlevel)
  "Line of the last heading of level MAXLEVEL or less in LEVELS, per org-element."
  (with-temp-buffer
    (delay-mode-hooks (org-mode))
    (insert (custom-tests--outline levels))
    (goto-char (car (last (org-element-map (org-element-parse-buffer 'headline) 'headline
                            (lambda (h) (and (<= (org-element-property :level h) maxlevel)
                                             (org-element-property :begin h)))))))
    (buffer-substring-no-properties (line-beginning-position) (line-end-position))))

(describe "org-goto-bottommost-heading"
  (it "walks to the deepest visible heading without leaking `currlevel'"
    (expect (boundp 'currlevel) :to-be nil)  ; the doom.d global leak, fixed
    (with-temp-buffer
      (delay-mode-hooks (org-mode))
      (insert "* one\n** two\n*** three\n")
      (goto-char (point-min))
      (org-goto-bottommost-heading)
      (expect (org-at-heading-p) :to-be-truthy))
    (expect (boundp 'currlevel) :to-be nil))

  (it "stops at the last heading of level MAXLEVEL or less"
    ;; org-element is the reference for which heading that is
    (tc/checking "bottommost" (:num-tests 60 :max-size 12)
        [levels custom-tests--outline-gen
         maxlevel (gen/choose 1 6)]
      (expect (custom-tests--bottommost levels maxlevel)
              :to-equal (custom-tests--last-heading-upto levels maxlevel))))

  (it "goes four levels deep without a numeric prefix"
    (let ((chain '(1 2 3 4 5 6)))
      (expect (custom-tests--bottommost chain nil) :to-equal "**** h4")
      (expect (custom-tests--bottommost chain '(4)) :to-equal "**** h4")
      (expect (custom-tests--bottommost chain 1) :to-equal "* h1"))))

(describe "person-w-name-based-id"
  (it "builds a reversed-name id and alias block"
    (require 'org-capture)
    (cl-letf (((symbol-function 'read-from-minibuffer)
               (lambda (&rest _) "john doe"))
              ((symbol-function 'org-capture-get) #'ignore)
              ((symbol-function 'gui-get-selection) #'ignore))
      (expect (person-w-name-based-id)
              :to-equal
              "John D\n:PROPERTIES:\n:ID: doe-john\n:roam_aliases: \"John Doe\"\n:END:")))

  (it "offers the capture's initial text, else the clipboard, as the default"
    (require 'org-capture)
    (let (prompts)
      (cl-letf (((symbol-function 'read-from-minibuffer)
                 (lambda (prompt initial &rest _) (push (list prompt initial) prompts) initial))
                ((symbol-function 'gui-get-selection) (lambda (&rest _) "jane roe")))
        (cl-letf (((symbol-function 'org-capture-get) #'ignore))
          (person-w-name-based-id))
        (cl-letf (((symbol-function 'org-capture-get) (lambda (&rest _) "ann lee")))
          (person-w-name-based-id)))
      (expect (nreverse prompts)
              :to-equal '(("Name: " "jane roe") ("Name: " "ann lee")))))

  (it "builds an org entry whose ID and alias org reads back"
    (require 'org-capture)
    (tc/checking "person entry" (:num-tests 50 :max-size 8)
        [words (gen/vector (gen/not-empty gen/string-alphanumeric) 1 4)
         sep (gen/elements '(" " "  " "\t"))]
      (let* ((words (append words nil))
             (entry (cl-letf (((symbol-function 'read-from-minibuffer)
                               (lambda (&rest _) (mapconcat #'identity words sep)))
                              ((symbol-function 'org-capture-get) #'ignore)
                              ((symbol-function 'gui-get-selection) #'ignore))
                      (person-w-name-based-id))))
        (with-temp-buffer
          (delay-mode-hooks (org-mode))
          (insert "* " entry "\n")
          (goto-char (point-min))
          (expect (split-string (org-entry-get nil "ID") "-")
                  :to-equal (reverse (mapcar #'downcase words)))
          (expect (split-string-and-unquote (org-entry-get nil "roam_aliases"))
                  :to-equal (list (mapconcat #'capitalize words " ")))
          (expect (org-get-heading t t t t)
                  :to-equal (if (cdr words)
                                (format "%s %s" (capitalize (car words))
                                        (upcase (substring (cadr words) 0 1)))
                              (capitalize (car words))))))))

  (it "refuses an empty name"
    (require 'org-capture)
    (cl-letf (((symbol-function 'read-from-minibuffer) (lambda (&rest _) "  "))
              ((symbol-function 'org-capture-get) #'ignore)
              ((symbol-function 'gui-get-selection) #'ignore))
      (expect (person-w-name-based-id) :to-throw 'user-error))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
