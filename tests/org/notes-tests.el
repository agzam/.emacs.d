;;; tests/org/notes-tests.el --- org/autoload/notes.el specs -*- lexical-binding: t; -*-
;; Built-in org drives the drawer lint, attach lint and count overlays; the
;; vulpea db, emacsql and the selection prompts are stubbed, with notes as
;; (:id ID :title TITLE) plists.

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'org)
(require 'org-attach)
(require 'test-check)
(require 'spec-test)

(load-module-file "modules/org/autoload/notes.el")

;; owned by the org module config, which the batch tier never loads
(defvar org-default-folder)

(defmacro with-org-content (content &rest body)
  (declare (indent 1))
  `(with-temp-buffer
     (delay-mode-hooks (org-mode))
     (insert ,content)
     (goto-char (point-min))
     ,@body))

(defmacro with-captured-messages (var &rest body)
  "Run BODY with every `message' text pushed onto VAR, newest first."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'message)
              (lambda (fmt &rest args)
                (when fmt (push (apply #'format-message fmt args) ,var)))))
     ,@body))

(defun notes-tests--count-overlays ()
  "Return the backlink count overlays of the current buffer."
  (seq-filter (lambda (ov) (overlay-get ov 'backlink-count))
              (overlays-in (point-min) (point-max))))

(defun notes-tests--text ()
  "Return the current buffer text without properties."
  (buffer-substring-no-properties (point-min) (point-max)))

(defun notes-tests--write (dir rel content)
  "Write CONTENT to REL under DIR, creating parent directories."
  (let ((file (expand-file-name rel dir)))
    (make-directory (file-name-directory file) t)
    (with-temp-file file (insert content))
    file))

;;; Specs for the data crossing into and out of the module

(s/def :vulpea.link/type stringp)
(s/def :vulpea.link/source stringp)
(s/def :vulpea.link/dest stringp)
(s/def :vulpea/link
  (s/keys :req-un [:vulpea.link/type :vulpea.link/source :vulpea.link/dest]))

(s/def :attach-lint/issue
  (s/cat :file stringp
         :line natnump
         :kind '("no :ID:" "missing dir" "missing file" "broken link")
         :info (s/nilable stringp)))

(s/def :drawer-lint/orphan
  (s/and consp (lambda (p) (and (natnump (car p)) (stringp (cdr p))))))

(s/fdef backlink-count--superscript :args (s/cat :n natnump) :ret stringp)

(defconst notes-tests--links
  '((:type "id" :source "s1" :dest "d1")
    (:type "https" :source "s1" :dest "x")
    (:type "id" :source "s1" :dest "d1")
    (:type "id" :source "s2" :dest "d2")
    (:type "id" :source "gone" :dest "gone"))
  "Link rows as vulpea returns them: duplicates, a web link, an unknown note.")

(describe "notes fixtures"
  (it "match the shape of vulpea link rows"
    (dolist (link notes-tests--links)
      (expect link :to-conform-to :vulpea/link))))

;;; Backlink counts

(describe "backlink-count--superscript"
  (it "converts digits"
    (expect (backlink-count--superscript 12) :to-equal "¹²")
    (expect (backlink-count--superscript 305) :to-equal "³⁰⁵"))

  (it "decomposes back to the number for any natural number"
    (tc/checking "superscript round trip" (:num-tests 100 :max-size 20)
        [n (gen/fmap (lambda (k) (* k k k)) gen/nat)]
      (expect (thread-last
                (backlink-count--superscript n)
                (mapcar (lambda (c)
                          (pcase (get-char-code-property c 'decomposition)
                            (`(super ,digit) digit))))
                concat
                string-to-number)
              :to-equal n)))

  (it "returns a string for every natural number"
    (stest/checking 'backlink-count--superscript
                    '(:spec-test-check/opts (:num-tests 100)))))

(describe "backlink-count--query"
  (it "loads vulpea before it opens the database"
    (let (loaded)
      (cl-letf (((symbol-function 'require)
                 (lambda (feature &rest _) (push feature loaded)))
                ((symbol-function 'vulpea-db) #'ignore)
                ((symbol-function 'emacsql)
                 (lambda (&rest _) (list (list (if (memq 'vulpea loaded) 4 0))))))
        (expect (backlink-count--query "x") :to-equal 4)))))

(describe "backlink-count--make-overlay"
  (it "grows over text typed at its position and keeps priority 1"
    (with-temp-buffer
      (insert "ab")
      (backlink-count--make-overlay 2 7)
      (goto-char 2)
      (insert "X")
      (let ((ov (car (notes-tests--count-overlays))))
        (expect (list (overlay-start ov) (overlay-end ov)) :to-equal '(2 3))
        (expect (overlay-get ov 'priority) :to-equal 1)
        (expect (overlay-get ov 'backlink-count) :to-equal 7)
        (expect (get-text-property 0 'face (overlay-get ov 'after-string))
                :to-be 'backlink-count)))))

(describe "backlink-count--make-overlays"
  (it "redraws from the top when point is at the end"
    (cl-letf (((symbol-function 'backlink-count--query) (lambda (_) 2)))
      (with-org-content "* a\n:PROPERTIES:\n:ID: x\n:END:\n"
        (goto-char (point-max))
        (backlink-count--make-overlays)
        (expect (length (notes-tests--count-overlays)) :to-equal 1))))

  (it "replaces the old counts on a redraw"
    (cl-letf (((symbol-function 'backlink-count--query) (lambda (_) 2)))
      (with-org-content "* a\n:PROPERTIES:\n:ID: x\n:END:\n"
        (backlink-count--make-overlays)
        (backlink-count--make-overlays)
        (expect (length (notes-tests--count-overlays)) :to-equal 1))))

  (it "asks for the ID of the file note and of each heading note"
    (let (asked)
      (cl-letf (((symbol-function 'backlink-count--query)
                 (lambda (id) (push id asked) 1)))
        (with-org-content
            ":PROPERTIES:\n:ID: f\n:END:\n#+title: T\n* h\n:PROPERTIES:\n:ID: h1\n:END:\n"
          (backlink-count--make-overlays)
          (expect (reverse asked) :to-equal '("f" "h1"))
          (expect (length (notes-tests--count-overlays)) :to-equal 2)))))

  (it "marks a heading note with one backlink and skips one with none"
    (cl-letf (((symbol-function 'backlink-count--query)
               (lambda (id) (if (equal id "one") 1 0))))
      (with-org-content
          "* a\n:PROPERTIES:\n:ID: one\n:END:\n* b\n:PROPERTIES:\n:ID: none\n:END:\n"
        (backlink-count--make-overlays)
        (expect (mapcar (lambda (ov) (overlay-get ov 'backlink-count))
                        (notes-tests--count-overlays))
                :to-equal '(1)))))

  (it "skips a file note with no backlinks"
    (cl-letf (((symbol-function 'backlink-count--query) (lambda (_) 0)))
      (with-org-content ":PROPERTIES:\n:ID: f\n:END:\n#+title: T\n"
        (backlink-count--make-overlays)
        (expect (notes-tests--count-overlays) :to-be nil))))

  (it "skips a file note without a title"
    (cl-letf (((symbol-function 'backlink-count--query) (lambda (_) 5)))
      (with-org-content ":PROPERTIES:\n:ID: f\n:END:\nbody\n"
        (backlink-count--make-overlays)
        (expect (notes-tests--count-overlays) :to-be nil))))

  (it "marks a heading note that sits above the file title"
    (cl-letf (((symbol-function 'backlink-count--query) (lambda (_) 1)))
      (with-org-content
          ":PROPERTIES:\n:ID: f\n:END:\n* h\n:PROPERTIES:\n:ID: x\n:END:\n#+title: T\n"
        (backlink-count--make-overlays)
        (expect (length (notes-tests--count-overlays)) :to-equal 2)))))

(describe "backlink-count-mode"
  (it "marks the title of each heading note that has backlinks"
    (cl-letf (((symbol-function 'backlink-count--query)
               (lambda (id) (if (equal id "x") 3 0))))
      (with-org-content
          "* a\n:PROPERTIES:\n:ID: x\n:END:\n* b\n:PROPERTIES:\n:ID: y\n:END:\n"
        (backlink-count-mode 1)
        (let ((ovs (notes-tests--count-overlays)))
          (expect (length ovs) :to-equal 1)
          (expect (overlay-start (car ovs)) :to-equal 3)
          (expect (overlay-get (car ovs) 'after-string) :to-equal "³")))))

  (it "marks the title of a file note"
    (cl-letf (((symbol-function 'backlink-count--query) (lambda (_) 12)))
      (with-org-content ":PROPERTIES:\n:ID: f\n:END:\n#+title: Note\n"
        (backlink-count-mode 1)
        (let ((ovs (notes-tests--count-overlays)))
          (expect (length ovs) :to-equal 1)
          (expect (overlay-start (car ovs))
                  :to-equal (- (point-max) (length "Note\n")))
          (expect (overlay-get (car ovs) 'after-string) :to-equal "¹²")))))

  (it "stops redrawing on save and clears the counts when turned off"
    (cl-letf (((symbol-function 'backlink-count--query) (lambda (_) 1)))
      (with-org-content "* a\n:PROPERTIES:\n:ID: x\n:END:\n"
        (backlink-count-mode 1)
        (expect (memq #'backlink-count--make-overlays after-save-hook)
                :to-be-truthy)
        (backlink-count-mode -1)
        (expect (memq #'backlink-count--make-overlays after-save-hook)
                :to-be nil)
        (expect (notes-tests--count-overlays) :to-be nil)))))

;;; Sparse tree and note selection

(describe "vulpea-backlinks-sparse-tree"
  (it "highlights the links to the target and folds the rest"
    (let (next-error-last-buffer recentered)
      (cl-letf (((symbol-function 'recenter)
                 (lambda (&rest _) (setq recentered t))))
        (with-org-content
            "* a\n** a1\n[[id:t.1][T]]\n* b\nbody\n[[id:tx1][other]]\n* c\n[[id:t.1][again]]\n"
          (vulpea-backlinks-sparse-tree "t.1")
          (expect (length org-occur-highlights) :to-equal 2)
          (expect (sort (mapcar #'overlay-start org-occur-highlights) #'<)
                  :to-equal (list (progn (goto-char (point-min))
                                         (search-forward "[[id:t.1][T]]")
                                         (match-beginning 0))
                                  (progn (search-forward "[[id:t.1][again]]")
                                         (match-beginning 0))))
          (goto-char (point-min))
          (expect (invisible-p (search-forward "[[id:t.1][T]]")) :to-be nil)
          (expect (invisible-p (search-forward "body")) :to-be-truthy)
          (expect next-error-function :to-be #'org-occur-next-match)
          (expect next-error-last-buffer :to-be (current-buffer))
          (expect recentered :to-be t))))))

(defmacro with-vulpea-stubs (calls &rest body)
  "Run BODY with the vulpea API stubbed, each call pushed onto CALLS.
`vulpea-select-from' and `vulpea-select' return their first candidate."
  (declare (indent 1))
  `(cl-letf* (((symbol-function 'vulpea-db) #'ignore)
              ((symbol-function 'vulpea-note-id)
               (lambda (n) (plist-get n :id)))
              ((symbol-function 'vulpea-note-title)
               (lambda (n) (if n (plist-get n :title) (error "No note"))))
              ((symbol-function 'vulpea-db-get-by-id)
               (lambda (id)
                 (push (list 'get id) ,calls)
                 (unless (equal id "gone") (list :id id :title (upcase id)))))
              ((symbol-function 'vulpea-db-query-links-from)
               (lambda (id) (push (list 'links-from id) ,calls) notes-tests--links))
              ((symbol-function 'vulpea-db-query-links-to)
               (lambda (id) (push (list 'links-to id) ,calls) notes-tests--links))
              ((symbol-function 'vulpea-select-from)
               (lambda (prompt notes &rest kw)
                 (push (list 'select-from prompt notes kw
                             (and (boundp 'consult-preview-key)
                                  (symbol-value 'consult-preview-key)))
                       ,calls)
                 (car notes)))
              ((symbol-function 'vulpea-visit)
               (lambda (note other) (push (list 'visit note other) ,calls)))
              ((symbol-function 'vulpea-backlinks-sparse-tree)
               (lambda (id) (push (list 'sparse id) ,calls))))
     ,@body))

(defun notes-tests--calls (calls kind)
  "Return the CALLS of KIND, oldest first, without the kind tag."
  (thread-last (reverse calls)
               (seq-filter (lambda (c) (eq (car c) kind)))
               (mapcar #'cdr)))

(describe "vulpea-forward-links"
  (it "offers the notes the id link at point leads to and visits the choice"
    (let (calls)
      (with-vulpea-stubs calls
        (with-org-content "* p\n:PROPERTIES:\n:ID: own\n:END:\nsee [[id:target][T]]\n"
          (search-forward "[[id:")
          (vulpea-forward-links 'other)
          (expect (notes-tests--calls calls 'links-from) :to-equal '(("target")))
          (expect (notes-tests--calls calls 'select-from)
                  :to-equal '(("Forward link: "
                               ((:id "d1" :title "D1") (:id "d2" :title "D2"))
                               (:require-match t)
                               any)))
          (expect (notes-tests--calls calls 'visit)
                  :to-equal '(((:id "d1" :title "D1") other)))))))

  (it "uses the inherited entry ID away from links and on other link types"
    (dolist (pos '("text" "[[https"))
      (let (calls)
        (with-vulpea-stubs calls
          (with-org-content
              "* p\n:PROPERTIES:\n:ID: parent\n:END:\n** c\ntext [[https://x.org][x]]\n"
            (search-forward pos)
            (vulpea-forward-links)
            (expect (notes-tests--calls calls 'links-from)
                    :to-equal '(("parent")))
            (expect (cadr (car (notes-tests--calls calls 'visit))) :to-be nil))))))

  (it "refuses without a note at point or without forward links"
    (let (calls)
      (with-vulpea-stubs calls
        (with-org-content "* p\ntext\n"
          (expect (vulpea-forward-links) :to-throw 'user-error '("No note at point")))
        (cl-letf (((symbol-function 'vulpea-db-query-links-from)
                   (lambda (_) '((:type "id" :source "s" :dest "gone")))))
          (with-org-content "* p\n:PROPERTIES:\n:ID: own\n:END:\n"
            (expect (vulpea-forward-links)
                    :to-throw 'user-error '("No forward links found")))))))

  (it "visits nothing when the choice has no ID"
    (let (calls)
      (with-vulpea-stubs calls
        (cl-letf (((symbol-function 'vulpea-select-from) (lambda (&rest _) '(:id nil))))
          (with-org-content "* p\n:PROPERTIES:\n:ID: own\n:END:\n"
            (vulpea-forward-links)
            (expect (notes-tests--calls calls 'visit) :to-be nil)))))))

(describe "vulpea-backlinks"
  (it "picks a target with backlinks, then visits a source and shows the links"
    (let (calls select-kw vulpea-backlinks--target-id)
      (with-vulpea-stubs calls
        (cl-letf (((symbol-function 'emacsql)
                   (lambda (&rest _) '(("t1") ("t2"))))
                  ((symbol-function 'vulpea-select)
                   (lambda (prompt &rest kw)
                     (setq select-kw (cons prompt kw))
                     '(:id "t1" :title "Target"))))
          (with-org-content "* p\n:PROPERTIES:\n:ID: own\n:END:\nsee [[id:here][H]]\n"
            (search-forward "[[id:")
            (vulpea-backlinks 'other)
            (expect (car select-kw) :to-equal "Backlinks for: ")
            (expect (plist-get (cdr select-kw) :require-match) :to-be t)
            (expect (plist-get (cdr select-kw) :initial-prompt) :to-equal "HERE")
            (let ((filter (plist-get (cdr select-kw) :filter-fn)))
              (expect (funcall filter '(:id "t2")) :to-be-truthy)
              (expect (funcall filter '(:id "nope")) :to-be nil))
            (expect vulpea-backlinks--target-id :to-equal "t1")
            (expect (notes-tests--calls calls 'links-to) :to-equal '(("t1")))
            (expect (notes-tests--calls calls 'select-from)
                    :to-equal '(("Backlink to 'Target': "
                                 ((:id "s1" :title "S1") (:id "s2" :title "S2"))
                                 (:require-match t)
                                 any)))
            (expect (seq-filter (lambda (c) (memq (car c) '(visit sparse)))
                                (reverse calls))
                    :to-equal '((visit (:id "s1" :title "S1") other)
                                (sparse "t1"))))))))

  (it "prefills the inherited entry note, or nothing without one"
    (dolist (case '(("* p\n:PROPERTIES:\n:ID: own\n:END:\ntext\n" . "OWN")
                    ("* p\ntext\n" . nil)))
      (let (calls select-kw vulpea-backlinks--target-id)
        (with-vulpea-stubs calls
          (cl-letf (((symbol-function 'emacsql) (lambda (&rest _) nil))
                    ((symbol-function 'vulpea-select)
                     (lambda (_prompt &rest kw)
                       (setq select-kw kw)
                       '(:id "t1" :title "Target"))))
            (with-org-content (car case)
              (search-forward "text")
              (vulpea-backlinks)
              (expect (plist-get select-kw :initial-prompt) :to-equal (cdr case))
              (expect (car (last (car (notes-tests--calls calls 'visit))))
                      :to-be nil)))))))

  (it "refuses without a target ID or without backlinks"
    (let (calls vulpea-backlinks--target-id)
      (with-vulpea-stubs calls
        (cl-letf (((symbol-function 'emacsql) (lambda (&rest _) nil))
                  ((symbol-function 'vulpea-select) (lambda (&rest _) '(:id nil))))
          (with-temp-buffer
            (expect (vulpea-backlinks) :to-throw 'user-error '("No valid note selected"))))
        (cl-letf (((symbol-function 'emacsql) (lambda (&rest _) nil))
                  ((symbol-function 'vulpea-select) (lambda (&rest _) '(:id "t1")))
                  ((symbol-function 'vulpea-db-query-links-to)
                   (lambda (_) '((:type "id" :source "gone" :dest "t1")))))
          (with-temp-buffer
            (expect (vulpea-backlinks) :to-throw 'user-error '("No backlinks found")))))))

  (it "visits nothing when the chosen source has no ID"
    (let (calls vulpea-backlinks--target-id)
      (with-vulpea-stubs calls
        (cl-letf (((symbol-function 'emacsql) (lambda (&rest _) nil))
                  ((symbol-function 'vulpea-select) (lambda (&rest _) '(:id "t1")))
                  ((symbol-function 'vulpea-select-from) (lambda (&rest _) '(:id nil))))
          (with-temp-buffer
            (vulpea-backlinks)
            (expect (seq-filter (lambda (c) (memq (car c) '(visit sparse))) calls)
                    :to-be nil)))))))

;;; Drawer lint

(describe "org-drawer-lint-before-save-h"
  (it "fixes drawers in files under org-default-folder and says so"
    (let ((org-default-folder "/notes/") messages)
      (with-org-content "* b\n:PROPERTIES: :ID: x :END:\n"
        (let ((buffer-file-name "/notes/a.org"))
          (with-captured-messages messages
            (org-drawer-lint-before-save-h)))
        (expect (org-drawer-lint-check) :to-be nil)
        (expect messages :to-equal '("Drawer lint: auto-fixed 1 issue(s)")))))

  (it "stays quiet on clean files"
    (let ((org-default-folder "/notes/") messages)
      (with-org-content "* b\n:PROPERTIES:\n:ID: x\n:END:\n"
        (let ((buffer-file-name "/notes/a.org"))
          (with-captured-messages messages
            (org-drawer-lint-before-save-h)))
        (expect messages :to-be nil))))

  (it "leaves org files outside org-default-folder alone"
    (let ((org-default-folder "/notes/"))
      (with-org-content "* b\n:PROPERTIES: :ID: x :END:\n"
        (let ((buffer-file-name "/elsewhere/a.org"))
          (org-drawer-lint-before-save-h))
        (expect (org-drawer-lint-check) :to-equal '((2 . "x"))))))

  (it "leaves buffers that are not org-mode alone"
    (let ((org-default-folder "/notes/"))
      (with-temp-buffer
        (insert "* b\n:PROPERTIES: :ID: x :END:\n")
        (let ((buffer-file-name "/notes/a.org"))
          (org-drawer-lint-before-save-h))
        (expect (notes-tests--text) :to-equal "* b\n:PROPERTIES: :ID: x :END:\n")))))

(defconst notes-tests--id-pieces
  '((normal "* h\n:PROPERTIES:\n:ID: %s\n:END:\n" 2)
    (indented "* h\n  :PROPERTIES:\n  :ID: %s\n  :END:\n" 2)
    (collapsed "* h\n:PROPERTIES: :ID: %s :CREATED: x :END:\n" 1)
    (in-src "#+begin_src org\n:ID: %s\n#+end_src\n" nil)
    (in-example "#+BEGIN_EXAMPLE\n:PROPERTIES: :ID: %s :END:\n#+END_EXAMPLE\n" nil))
  "Org snippets: kind, text around an ID, the ID's line offset or nil in a block.")

(defun notes-tests--id-document (kinds)
  "Return (TEXT . EXPECTED) for snippets of KINDS, IDs unique per snippet.
EXPECTED lists (LINE . ID) for each ID outside a block."
  (seq-reduce
   (lambda (acc kind)
     (pcase-let* ((`(,text . ,expected) acc)
                  (`(,_ ,template ,offset) (assq kind notes-tests--id-pieces))
                  (id (format "id%d" (cl-count ?\n text)))
                  (line (1+ (cl-count ?\n text))))
       (cons (concat text (format template id))
             (if offset (cons (cons (+ line offset) id) expected) expected))))
   kinds
   (cons "" nil)))

(describe "org-drawer-lint--regex-ids"
  (it "finds normal and collapsed IDs with line numbers"
    (with-org-content
        "* a\n:PROPERTIES:\n:ID: id-one\n:END:\n* b\n:PROPERTIES: :ID: id-two :END:\n"
      (expect (org-drawer-lint--regex-ids)
              :to-equal '((3 . "id-one") (6 . "id-two")))))

  (it "skips IDs inside blocks"
    (with-org-content
        "#+begin_src org\n:ID: fake\n#+end_src\n"
      (expect (org-drawer-lint--regex-ids) :to-be nil)))

  (it "skips IDs inside upper-case blocks"
    (with-org-content "#+BEGIN_SRC org\n:ID: fake\n#+END_SRC\n"
      (expect (org-drawer-lint--regex-ids) :to-be nil)))

  (it "finds IDs after a closed block"
    (with-org-content "#+begin_src org\n#+end_src\n* a\n:PROPERTIES:\n:ID: x\n:END:\n"
      (expect (org-drawer-lint--regex-ids) :to-equal '((5 . "x")))))

  (it "searches the whole buffer from any point"
    (with-org-content
        "* b\n:PROPERTIES: :ID: two :END:\n* a\n:PROPERTIES:\n:ID: one\n:END:\n"
      (goto-char (point-max))
      (expect (org-drawer-lint--regex-ids) :to-equal '((5 . "one") (2 . "two")))))

  (it "lists an ID once when a collapsed drawer repeats it"
    (with-org-content
        "* a\n:PROPERTIES:\n:ID: x\n:END:\n* b\n:PROPERTIES: :ID: x :END:\n"
      (expect (org-drawer-lint--regex-ids) :to-equal '((3 . "x")))))

  (it "finds each ID outside blocks at its line"
    (tc/checking "regex ids" (:num-tests 60 :max-size 8)
        [kinds (gen/list (gen/elements (mapcar #'car notes-tests--id-pieces)))]
      (pcase-let ((`(,text . ,expected) (notes-tests--id-document kinds)))
        (with-org-content text
          (expect (sort (org-drawer-lint--regex-ids) (lambda (a b) (< (car a) (car b))))
                  :to-equal (reverse expected)))))))

(describe "org-drawer-lint-check"
  (it "flags collapsed drawers the parser misses"
    (with-org-content "* b\n:PROPERTIES: :ID: id-two :END:\n"
      (expect (org-drawer-lint-check) :to-equal '((2 . "id-two")))))

  (it "passes well-formed drawers"
    (with-org-content "* a\n:PROPERTIES:\n:ID: id-one\n:END:\n"
      (expect (org-drawer-lint-check) :to-be nil)))

  (it "reports broken lines when called interactively"
    (let (messages)
      (with-org-content
          "* b\n:PROPERTIES: :ID: one :END:\n* c\n:PROPERTIES: :ID: two :END:\n"
        (with-captured-messages messages
          (let ((orphans (call-interactively #'org-drawer-lint-check)))
            (dolist (orphan orphans)
              (expect orphan :to-conform-to :drawer-lint/orphan))))
        (expect messages
                :to-equal '("Drawer lint: 2 broken ID(s) at line(s) 2, 4")))))

  (it "reports the ID count when called interactively on a clean buffer"
    (let (messages)
      (with-org-content "* a\n:PROPERTIES:\n:ID: x\n:END:\n"
        (with-captured-messages messages
          (call-interactively #'org-drawer-lint-check))
        (expect messages :to-equal '("Drawer lint: all 1 ID(s) OK")))))

  (it "stays quiet when called from code"
    (let (messages)
      (with-org-content "* b\n:PROPERTIES: :ID: one :END:\n"
        (with-captured-messages messages
          (org-drawer-lint-check))
        (expect messages :to-be nil)))))

(defconst notes-tests--drawer-values '("v" "a b" "[2026-01-01 Thu]"))

(defun notes-tests--drawer (props style indent blank-inside)
  "Render PROPS as a drawer of STYLE (canonical, normal or collapsed).
INDENT prefixes each line; BLANK-INSIDE adds a blank line after the first."
  (let ((lines (mapcar (lambda (p) (format ":%s: %s" (car p) (cdr p))) props)))
    (pcase style
      ('canonical
       (concat ":PROPERTIES:\n" (mapconcat (lambda (l) (concat l "\n")) lines)
               ":END:\n"))
      ('collapsed
       (concat indent ":PROPERTIES: " (string-join lines " ") " :END:\n"))
      ('normal
       (concat indent ":PROPERTIES:\n"
               (mapconcat (lambda (l) (concat indent l "\n")) (list (car lines)))
               (if blank-inside "\n" "")
               (mapconcat (lambda (l) (concat indent l "\n")) (cdr lines))
               indent ":END:\n")))))

(defconst notes-tests--drawer-shape-gen
  (gen/tuple (gen/elements '(normal collapsed))
             (gen/choose 0 2)
             (gen/elements '("" "" " " "  " "\t"))
             gen/boolean
             (gen/vector (gen/elements notes-tests--drawer-values) 0 2))
  "A drawer's style, blank lines before it, indent, inner blank, extra values.")

(defun notes-tests--drawer-document (file entries)
  "Return (MALFORMED . CANONICAL) texts for the FILE drawer and ENTRIES."
  (let ((render
         (lambda (n shape lead)
           (pcase-let* ((`(,style ,blanks ,indent ,blank-inside ,values)
                         (append shape nil))
                        (props (cons (cons "ID" (format "id%d" n))
                                     (seq-map-indexed
                                      (lambda (v i) (cons (format "K%d" i) v))
                                      values))))
             (cons (concat lead (make-string blanks ?\n)
                           (notes-tests--drawer props style indent blank-inside))
                   (concat lead (notes-tests--drawer props 'canonical nil nil)))))))
    (seq-reduce
     (lambda (acc piece)
       (cons (concat (car acc) (car piece)) (concat (cdr acc) (cdr piece))))
     (append
      (when file
        (let ((top (funcall render 0 file "")))
          (list (cons (concat (car top) "#+title: T\n")
                      (concat (cdr top) "#+title: T\n")))))
      (seq-map-indexed
       (lambda (shape i)
         (let ((drawer (funcall render (1+ i) shape (format "* h%d\n" i))))
           (cons (concat (car drawer) "body\n") (concat (cdr drawer) "body\n"))))
       entries))
     (cons "" ""))))

(describe "org-drawer-lint-fix"
  (it "expands collapsed single-line drawers"
    (with-org-content "* b\n:PROPERTIES: :ID: id-two :CREATED: [2026-01-01] :END:\n"
      (expect (org-drawer-lint-fix) :to-be-greater-than 0)
      (expect (notes-tests--text)
              :to-equal
              "* b\n:PROPERTIES:\n:ID: id-two\n:CREATED: [2026-01-01]\n:END:\n")
      (expect (org-drawer-lint-check) :to-be nil)))

  (it "removes blank lines between heading and drawer"
    (with-org-content "* b\n\n\n:PROPERTIES:\n:ID: x\n:END:\n"
      (org-drawer-lint-fix)
      (expect (notes-tests--text) :to-equal "* b\n:PROPERTIES:\n:ID: x\n:END:\n")))

  (it "removes indentation from drawer lines"
    (with-org-content "* b\n  :PROPERTIES:\n  :ID: x\n  :END:\n"
      (org-drawer-lint-fix)
      (expect (notes-tests--text) :to-equal "* b\n:PROPERTIES:\n:ID: x\n:END:\n")))

  (it "leaves clean buffers alone"
    (with-org-content "* a\n:PROPERTIES:\n:ID: id-one\n:END:\nbody\n"
      (expect (org-drawer-lint-fix) :to-equal 0)))

  (it "fixes every kind of defect from any point and counts each fix"
    (with-org-content
        (concat "\n\n:PROPERTIES:\n:ID: f\n\n:END:\n"
                "* a\n\n:PROPERTIES:\n:ID: a\n\n:CREATED: x\n:END:\n"
                "* b\n  :PROPERTIES:\n  :ID: b\n  :END:\n"
                "* c\n:PROPERTIES: :ID: c :END:\n")
      (goto-char (point-max))
      (expect (org-drawer-lint-fix) :to-equal 8)
      (expect (notes-tests--text)
              :to-equal
              (concat ":PROPERTIES:\n:ID: f\n:END:\n"
                      "* a\n:PROPERTIES:\n:ID: a\n:CREATED: x\n:END:\n"
                      "* b\n:PROPERTIES:\n:ID: b\n:END:\n"
                      "* c\n:PROPERTIES:\n:ID: c\n:END:\n"))))

  (it "tolerates a drawer with no :END:"
    (with-org-content "* a\n:PROPERTIES:\n\n:ID: x\n"
      (expect (org-drawer-lint-fix) :to-equal 0)
      (expect (notes-tests--text) :to-equal "* a\n:PROPERTIES:\n\n:ID: x\n")))

  (it "reports the fix count when called interactively"
    (let (messages)
      (with-org-content "* b\n:PROPERTIES: :ID: x :END:\n"
        (with-captured-messages messages
          (call-interactively #'org-drawer-lint-fix))
        (expect messages :to-equal '("Drawer lint: 1 fix(es) applied")))))

  (it "removes blank lines before an indented file drawer"
    (with-org-content "\n  :PROPERTIES:\n  :ID: f\n  :END:\n"
      (org-drawer-lint-fix)
      (expect (notes-tests--text) :to-equal ":PROPERTIES:\n:ID: f\n:END:\n")))

  (it "turns any malformed drawers into canonical ones the parser reads"
    (tc/checking "drawer fix" (:num-tests 60 :max-size 6)
        [file (gen/one-of [(gen/return nil) notes-tests--drawer-shape-gen])
         entries (gen/list notes-tests--drawer-shape-gen)]
      (pcase-let ((`(,malformed . ,canonical)
                   (notes-tests--drawer-document file entries)))
        (with-org-content malformed
          (let ((fixed (org-drawer-lint-fix)))
            (expect (notes-tests--text) :to-equal canonical)
            (expect (zerop fixed) :to-be (string= malformed canonical))
            (expect (org-drawer-lint-check) :to-be nil)
            (expect (org-drawer-lint-fix) :to-equal 0)))))))

(describe "org-drawer-lint-scan"
  (it "rewrites the fixable files under DIR and reports what stays broken"
    (let* ((dir (make-temp-file "notes-scan" t))
           (fixable (notes-tests--write dir "sub/a.org" "* a\n:PROPERTIES: :ID: a :END:\n"))
           (clean-text "* c\n:PROPERTIES:\n:ID: c\n:END:\n")
           (clean (notes-tests--write dir "c.org" clean-text))
           (broken (notes-tests--write dir "b.org" "* b\nbody\n:PROPERTIES:\n:ID: z\n:END:\n"))
           (other (notes-tests--write dir "x.txt" "* x\n:PROPERTIES: :ID: x :END:\n"))
           messages)
      (unwind-protect
          (progn
            (set-file-times clean '(0 0))
            (with-captured-messages messages
              (org-drawer-lint-scan dir))
            (expect (with-temp-buffer (insert-file-contents fixable) (notes-tests--text))
                    :to-equal "* a\n:PROPERTIES:\n:ID: a\n:END:\n")
            (expect (time-equal-p
                     0 (file-attribute-modification-time (file-attributes clean)))
                    :to-be t)
            (expect (with-temp-buffer (insert-file-contents other) (notes-tests--text))
                    :to-equal "* x\n:PROPERTIES: :ID: x :END:\n")
            (expect broken :to-be-truthy)
            (expect (sort (copy-sequence messages) #'string<)
                    :to-equal
                    '("Fixed 1 issue(s): sub/a.org"
                      "Scanned 3 file(s), fixed 1 issue(s) in 1 file(s), 1 remaining"
                      "UNFIXED L4 z: b.org")))
        (delete-directory dir t))))

  (it "defaults to org-default-folder"
    (let* ((dir (make-temp-file "notes-scan" t))
           (org-default-folder dir)
           messages)
      (unwind-protect
          (progn
            (notes-tests--write dir "a.org" "* a\n")
            (with-captured-messages messages
              (org-drawer-lint-scan))
            (expect messages
                    :to-equal
                    '("Scanned 1 file(s), fixed 0 issue(s) in 0 file(s), 0 remaining")))
        (delete-directory dir t)))))

;;; Attachments

(describe "org-attach-lint-check"
  (it "reports headings whose attachments are missing"
    (let* ((dir (file-name-as-directory (make-temp-file "notes-attach" t)))
           (org-attach-id-dir "data/")
           (org-attach-auto-tag "ATTACH")
           (file (notes-tests--write
                  dir "a.org"
                  (concat "* no id :ATTACH:\n"
                          "* missing dir :ATTACH:\n:PROPERTIES:\n:ID: aa0001\n:END:\n"
                          "* listed :ATTACH:\n:PROPERTIES:\n:ID: bb0001\n"
                          ":ORG_ATTACH_FILES: here.txt, gone.txt, dead.txt\n:END:\n"
                          "* linked :ATTACH:\n:PROPERTIES:\n:ID: cc0001\n:END:\n"
                          "[[attachment:x.txt]]\n** child\n[[attachment:child.txt]]\n"
                          "* plain\n:PROPERTIES:\n:ID: dd0001\n:END:\n")))
           messages)
      (unwind-protect
          (progn
            (notes-tests--write dir "data/bb/0001/here.txt" "x")
            (make-symbolic-link (expand-file-name "nowhere" dir)
                                (expand-file-name "data/bb/0001/dead.txt" dir))
            (make-directory (expand-file-name "data/cc/0001" dir) t)
            (let ((issues (with-captured-messages messages
                            (org-attach-lint-check dir))))
              (expect issues
                      :to-equal
                      `((,file 1 "no :ID:" nil)
                        (,file 2 "missing dir" "")
                        (,file 6 "missing file" "gone.txt")
                        (,file 6 "broken link" "dead.txt")
                        (,file 11 "missing file" "x.txt")))
              (dolist (issue issues)
                (expect issue :to-conform-to :attach-lint/issue)))
            (expect (car messages) :to-equal "Attach lint: 5 issue(s)")
            (let ((rows (reverse (cdr messages))))
              (expect (length rows) :to-equal 5)
              (expect (car rows) :to-equal (format "%s:1    no :ID:       " file))
              (expect (nth 2 rows) :to-equal (format "%s:6    missing file  gone.txt" file))
              (expect (seq-uniq (mapcar (lambda (r) (string-match "  [a-z]" r)) rows))
                      :to-equal (list (1+ (length (format "%s:11" file)))))))
        (delete-directory dir t))))

  (it "lists linked attachments when a missing dir has no file list"
    (let* ((dir (file-name-as-directory (make-temp-file "notes-attach" t)))
           (org-default-folder dir)
           (org-attach-id-dir "data/")
           (org-attach-auto-tag "ATTACH")
           messages)
      (unwind-protect
          (progn
            (notes-tests--write
             dir "a.org"
             "* l :ATTACH:\n:PROPERTIES:\n:ID: ee0001\n:END:\n[[attachment:p.png]] [[attachment:q.png]]\n")
            (expect (mapcar #'cddr (with-captured-messages messages
                                     (org-attach-lint-check)))
                    :to-equal '(("missing dir" "p.png, q.png"))))
        (delete-directory dir t))))

  (it "returns nil and prints only the total when nothing is missing"
    (let* ((dir (file-name-as-directory (make-temp-file "notes-attach" t)))
           (org-attach-id-dir "data/")
           (org-attach-auto-tag "ATTACH")
           messages)
      (unwind-protect
          (progn
            (notes-tests--write
             dir "a.org"
             "* ok :ATTACH:\n:PROPERTIES:\n:ID: ff0001\n:ORG_ATTACH_FILES: a.txt\n:END:\n")
            (notes-tests--write dir "data/ff/0001/a.txt" "x")
            (expect (with-captured-messages messages (org-attach-lint-check dir))
                    :to-be nil)
            (expect messages :to-equal '("Attach lint: 0 issue(s)")))
        (delete-directory dir t)))))

(defun notes-tests--refuse-outside (target root)
  "Signal unless TARGET lies strictly inside ROOT."
  (let ((target (file-name-as-directory (expand-file-name target)))
        (root (file-name-as-directory (expand-file-name root))))
    (unless (and (not (equal target root)) (string-prefix-p root target))
      (error "Refusing to delete %s outside %s" target root))))

(defmacro with-attach-heading (dir attach-dir content &rest body)
  "Run BODY in org CONTENT with `org-attach-dir' returning ATTACH-DIR under DIR."
  (declare (indent 3))
  `(let* ((,dir (file-name-as-directory (make-temp-file "notes-attach" t)))
          (,attach-dir (expand-file-name "data/ab/cdef/" ,dir))
          (org-attach-auto-tag "ATTACH")
          (real-delete-directory (symbol-function 'delete-directory))
          (real-delete-file (symbol-function 'delete-file)))
     (unwind-protect
         (cl-letf (((symbol-function 'org-attach-dir) (lambda (&rest _) ,attach-dir))
                   ((symbol-function 'delete-directory)
                    (lambda (target &rest args)
                      (notes-tests--refuse-outside target (expand-file-name "data/" ,dir))
                      (apply real-delete-directory target args)))
                   ((symbol-function 'delete-file)
                    (lambda (target &rest args)
                      (notes-tests--refuse-outside target (expand-file-name "data/" ,dir))
                      (apply real-delete-file target args))))
           (with-org-content ,content
             ,@body))
       (funcall real-delete-directory ,dir t))))

(describe "org-attach-delete-at-point"
  (it "deletes the attachment dir, its empty parent, the tag and the file list"
    (let (messages)
      (with-attach-heading dir attach-dir
          "* a :ATTACH:\n:PROPERTIES:\n:ID: abcdef\n:ORG_ATTACH_FILES: f.txt\n:END:\nbody\n"
        (notes-tests--write attach-dir "f.txt" "x")
        (search-forward "body")
        (with-captured-messages messages
          (org-attach-delete-at-point))
        (expect (file-exists-p attach-dir) :to-be nil)
        (expect (file-exists-p (expand-file-name "data/ab" dir)) :to-be nil)
        (expect (notes-tests--text)
                :to-equal "* a\n:PROPERTIES:\n:ID: abcdef\n:END:\nbody\n")
        (expect (car messages) :to-equal "Attachment removed: f.txt")
        (expect (cadr messages) :to-equal (format "Deleted dir: %s" attach-dir)))))

  (it "keeps a parent dir that holds other attachments"
    (with-attach-heading dir attach-dir
        "* a :ATTACH:\n:PROPERTIES:\n:ID: abcdef\n:END:\n"
      (make-directory attach-dir t)
      (make-directory (expand-file-name "data/ab/other" dir) t)
      (org-attach-delete-at-point)
      (expect (file-exists-p attach-dir) :to-be nil)
      (expect (file-directory-p (expand-file-name "data/ab/other" dir)) :to-be t)))

  (it "deletes a parent dir that holds only dotfiles"
    (with-attach-heading dir attach-dir
        "* a :ATTACH:\n:PROPERTIES:\n:ID: abcdef\n:END:\n"
      (make-directory attach-dir t)
      (notes-tests--write dir "data/ab/.DS_Store" "x")
      (org-attach-delete-at-point)
      (expect (file-exists-p (expand-file-name "data/ab" dir)) :to-be nil)
      (expect (notes-tests--text) :to-equal "* a\n:PROPERTIES:\n:ID: abcdef\n:END:\n")))

  (it "removes the tag of a heading without an ID and touches no dir"
    (let (messages asked)
      (with-attach-heading dir attach-dir "* a :ATTACH:\nbody\n"
        (make-directory attach-dir t)
        (cl-letf (((symbol-function 'org-attach-dir) (lambda (&rest _) (setq asked t))))
          (with-captured-messages messages
            (org-attach-delete-at-point)))
        (expect asked :to-be nil)
        (expect (file-directory-p attach-dir) :to-be t)
        (expect (notes-tests--text) :to-equal "* a\nbody\n")
        (expect messages :to-equal '("Attachment removed"))))))

;;; Vulpea db verify

(describe "vulpea-db-verify"
  (it "lists IDs missing from the db and db IDs gone from disk"
    (let* ((dir (make-temp-file "notes-verify" t))
           messages)
      (unwind-protect
          (progn
            (notes-tests--write
             dir "a.org"
             (concat "* a1\n:PROPERTIES:\n:ID: a1\n:END:\n"
                     "* a2\n:PROPERTIES:\n:ID:  a2 \n:END:\n"
                     "* a3\n:PROPERTIES:\n:ID: a3\n:VULPEA_IGNORE: t\n:END:\n"))
            (notes-tests--write dir "sub/b.org" ":PROPERTIES:\n:id: b1\n:END:\n")
            (notes-tests--write dir "x.txt" ":PROPERTIES:\n:ID: txt1\n:END:\n")
            (cl-letf (((symbol-function 'vulpea-db) #'ignore)
                      ((symbol-function 'emacsql)
                       (lambda (&rest _) '(("a1") ("b1") ("zz")))))
              (with-captured-messages messages
                (vulpea-db-verify dir)))
            (expect (reverse messages)
                    :to-equal '("Missing from DB (1):" "  a.org: a2"
                                "Stale in DB (1):" "  zz")))
        (delete-directory dir t))))

  (it "reports missing IDs without claiming the db is OK"
    (let* ((dir (make-temp-file "notes-verify" t))
           messages)
      (unwind-protect
          (progn
            (notes-tests--write dir "a.org" "* a\n:PROPERTIES:\n:ID: a1\n:END:\n")
            (cl-letf (((symbol-function 'vulpea-db) #'ignore)
                      ((symbol-function 'emacsql) (lambda (&rest _) nil)))
              (with-captured-messages messages
                (vulpea-db-verify dir)))
            (expect (reverse messages) :to-equal '("Missing from DB (1):" "  a.org: a1")))
        (delete-directory dir t))))

  (it "confirms a db that matches the files under org-default-folder"
    (let* ((dir (make-temp-file "notes-verify" t))
           (org-default-folder dir)
           messages)
      (unwind-protect
          (progn
            (notes-tests--write dir "a.org" "* a\n:PROPERTIES:\n:ID: a1\n:END:\n")
            (cl-letf (((symbol-function 'vulpea-db) #'ignore)
                      ((symbol-function 'emacsql) (lambda (&rest _) '(("a1")))))
              (with-captured-messages messages
                (vulpea-db-verify)))
            (expect messages :to-equal '("Vulpea DB OK: 1 note(s) match filesystem")))
        (delete-directory dir t)))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
