;;; tests/org/link-suggestions-tests.el --- org/autoload/link-suggestions.el specs -*- lexical-binding: t; -*-
;; The vulpea db is stubbed: note names go in as (FILE ID TITLE . ALIASES)
;; lists.  Flymake and Org run for real, in Org buffers.

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'org)
(require 'flymake)
(require 'test-check)
(require 'spec-test)

(load-module-file "modules/org/autoload/link-suggestions.el")

;; owned by vulpea, which the batch tier does not install
(defvar vulpea-mentions-ignore-property-key "MENTIONS")
(defvar vulpea-mentions-ignore-property-value "ignore")
(defvar vulpea-db-sync-directories nil)
(defvar vulpea-db-updated-functions nil)
;; owned by the org module config, which the batch tier never loads
(defvar org-default-folder)

(defconst link-suggestions-tests--notes
  '(("/notes/people.org" "lee-rosalyn" "Rosalyn" "Rosalyn Lee")
    ("/notes/work.org" "sac-1" "SAC-32788 - Mutation testing")
    ("/notes/emacs.org" "emacs-a" "Emacs")
    ("/notes/emacs-2.org" "emacs-b" "Emacs")
    ("/notes/misc.org" "misc" "ab" ".emacs.d" "Two\nlines"))
  "Note names as `link-suggestions--read-notes' returns them.")

(defmacro with-note-names (notes &rest body)
  "Run BODY with the name trie built from NOTES."
  (declare (indent 1))
  `(let ((link-suggestions--notes (link-suggestions--group ,notes))
         (link-suggestions--trie nil)
         (link-suggestions--titles nil)
         (link-suggestions--generation 0)
         (link-suggestions--stale-files nil)
         (link-suggestions--update-timer nil))
     (link-suggestions--rebuild)
     ,@body))

(defmacro with-org-text (text &rest body)
  "Run BODY in an Org buffer holding TEXT, point at its start."
  (declare (indent 1))
  `(with-temp-buffer
     (org-mode)
     (insert ,text)
     (goto-char (point-min))
     ,@body))

(defun link-suggestions-tests--spans (mentions)
  "Return MENTIONS, (BEG END IDS) lists, sorted, each with its IDS sorted."
  (sort (mapcar (pcase-lambda (`(,beg ,end ,ids)) (list beg end (sort ids)))
                mentions)
        :key #'car))

(defun link-suggestions-tests--found ()
  "Return the spans the scan finds in the whole buffer."
  (link-suggestions-tests--spans (link-suggestions--scan (point-min) (point-max))))

(defun link-suggestions-tests--texts ()
  "Return (TEXT IDS) for each mention the scan finds in the buffer."
  (mapcar (pcase-lambda (`(,beg ,end ,ids))
            (list (buffer-substring-no-properties beg end) ids))
          (link-suggestions-tests--found)))

(defun link-suggestions-tests--suggestion-p (overlay)
  "Return the link suggestion OVERLAY shows, if it shows one."
  (when-let* ((diag (overlay-get overlay 'flymake-diagnostic))
              ((eq (flymake-diagnostic-type diag) 'link-suggestion-mention)))
    diag))

(defun link-suggestions-tests--overlay-at (pos)
  "Return the overlay of the link suggestion at POS."
  (seq-find #'link-suggestions-tests--suggestion-p (overlays-at pos)))

(defun link-suggestions-tests--shown ()
  "Return the spans of the link suggestions Flymake shows in the buffer.
They come from the overlays: a diagnostic keeps the positions of its check."
  (link-suggestions-tests--spans
   (mapcar (lambda (ov)
             (list (overlay-start ov) (overlay-end ov)
                   (flymake-diagnostic-data (overlay-get ov 'flymake-diagnostic))))
           (seq-filter #'link-suggestions-tests--suggestion-p
                       (overlays-in (point-min) (point-max))))))

(defun link-suggestions-tests--run (&rest args)
  "Run the backend with ARGS until its check ends.
Return its reports, oldest first, as (SPANS . REGION)."
  (let ((reports nil))
    (apply #'link-suggestions-backend
           (lambda (diags &rest keys)
             (push (cons (link-suggestions-tests--spans
                          (mapcar (lambda (d) (list (flymake-diagnostic-beg d)
                                                    (flymake-diagnostic-end d)
                                                    (flymake-diagnostic-data d)))
                                  diags))
                         (plist-get keys :region))
                   reports))
           args)
    (accept-process-output-until (lambda () (null link-suggestions--run)))
    (nreverse reports)))

(defconst link-suggestions-tests--tokens
  '(("Rosalyn Lee" 0 11 ("lee-rosalyn"))
    ("rosalyn lee" 0 11 ("lee-rosalyn"))
    ("ROSALYN LEE" 0 11 ("lee-rosalyn"))
    ("Rosalyn" 0 7 ("lee-rosalyn"))
    ("Rosalyn's" 0 7 ("lee-rosalyn"))
    ("(Rosalyn)" 1 7 ("lee-rosalyn"))
    ("rosalyn")
    ("Rosalyns")
    ("xRosalyn")
    ("Emacs" 0 5 ("emacs-a" "emacs-b"))
    ("EMACS")
    ("SAC-32788 - mutation testing" 0 28 ("sac-1"))
    ("SAC-32788 mutation testing" 0 9 ("sac-1"))
    ("SAC-327881")
    ("[[id:x][Rosalyn Lee]]")
    ("~Rosalyn~")
    ("=Emacs=")
    ("alpha")
    ("beta,"))
  "Words for generated lines: (TEXT START LENGTH IDS) when TEXT mentions a
note at START, (TEXT) when it mentions none.")

(defun link-suggestions-tests--line (tokens)
  "Return an Org list item made of TOKENS."
  (concat "- " (mapconcat #'car tokens " ") "\n"))

(defun link-suggestions-tests--expected (tokens pos)
  "Return the spans of the mentions in TOKENS laid out from POS."
  (when tokens
    (pcase-let ((`(,text ,start ,length ,ids) (car tokens)))
      (append (and ids (list (list (+ pos start) (+ pos start length) ids)))
              (link-suggestions-tests--expected (cdr tokens)
                                                (+ pos (length text) 1))))))

(defconst link-suggestions-tests--lines-gen
  (gen/fmap (lambda (lines) (mapconcat #'link-suggestions-tests--line lines ""))
            (gen/list (gen/list (gen/elements link-suggestions-tests--tokens))))
  "Generator of Org text: list items made of the test tokens.")

;;; The data crossing into the module and out of its scan

(s/def :link-suggestions/note (s/coll-of stringp :min-count 3))
(s/def :link-suggestions/mention
  (s/cat :beg natnump :end natnump :ids (s/coll-of stringp :min-count 1)))

(s/fdef link-suggestions--multi-word-p
  :args (s/cat :name stringp)
  :ret (lambda (_) t)
  :fn (lambda (%)
        (eq (and (plist-get % :ret) t)
            (< 1 (length (split-string (plist-get (plist-get % :args) :name)
                                       "[^[:alnum:]]+" t))))))

(defun link-suggestions-tests--quiet-backend (_report-fn &rest _)
  "A Flymake backend that never reports.")

(function-put 'link-suggestions-tests--quiet-backend 'flymake-always-safe t)

(describe "link-suggestions--multi-word-p"
  (it "tells names of several words from one-word names"
    (stest/checking 'link-suggestions--multi-word-p
                    '(:spec-test-check/opts (:num-tests 200)))))

(describe "link-suggestions--ticket-key"
  (it "takes the key a title starts with, when no letter, digit or dash follows it"
    (tc/checking "ticket keys" 200
        [prefix (gen/fmap (lambda (cs) (apply #'string (append cs nil)))
                          (gen/vector (gen/choose ?A ?Z) 2 5))
         number (gen/choose 1 999999)
         separator (gen/elements '("" " - " ": " " " ", " "-" "x"))
         rest (gen/elements '("" "Chore: add tests" "fix it"))]
      (let* ((key (format "%s-%d" prefix number))
             (title (concat key separator rest))
             (ends (or (string-empty-p (concat separator rest))
                       (not (string-match-p "\\`[[:alnum:]-]" (concat separator rest))))))
        (expect (link-suggestions--ticket-key title) :to-equal (and ends key))
        (expect (link-suggestions--ticket-key (downcase title)) :to-equal nil))))

  (it "wants two characters before the dash"
    (expect (link-suggestions--ticket-key "A-1 thing") :to-equal nil)
    (expect (link-suggestions--ticket-key "SHA-2") :to-equal "SHA-2")
    (expect (link-suggestions--ticket-key "Rosalyn") :to-equal nil)))

(describe "link-suggestions--names"
  (it "adds the ticket key of the title once"
    (expect (link-suggestions--names '("id" "SAC-1 - Thing" "SAC-1" "Alias"))
            :to-equal '("SAC-1 - Thing" "SAC-1" "Alias"))
    (expect (link-suggestions--names '("id" "Rosalyn" "Rosalyn Lee"))
            :to-equal '("Rosalyn" "Rosalyn Lee"))))

(describe "link-suggestions--name-p"
  (it "takes names of three characters or more that start with a letter or digit"
    (expect (link-suggestions--name-p "Rosalyn") :to-be-truthy)
    (expect (link-suggestions--name-p "2026-12-16 Wednesday") :to-be-truthy)
    (expect (link-suggestions--name-p "C++") :to-be-truthy)
    (expect (link-suggestions--name-p "ab") :not :to-be-truthy)
    (expect (link-suggestions--name-p ".emacs.d") :not :to-be-truthy)
    (expect (link-suggestions--name-p "Two\nlines") :not :to-be-truthy)))

(describe "link-suggestions--read-notes"
  (it "trims the names and leaves out the notes that opt out of mentions"
    (let ((rows '(("/a.org" "a" " Rosalyn " "[\"Rosalyn Lee \"]" "{\"ID\":\"a\"}")
                  ("/a.org" "a2" "Plain" "null" "{\"ID\":\"a2\",\"MENTIONS\":\"keep\"}")
                  ("/b.org" "b" "Quiet" "null" "{\"ID\":\"b\",\"MENTIONS\":\"ignore\"}")))
          (queries nil))
      (with-fake-feature 'vulpea
        (with-fake-feature 'vulpea-mentions
          (cl-letf (((symbol-function 'vulpea-db) (lambda () 'db))
                    ((symbol-function 'emacsql)
                     (lambda (db _sql &rest args)
                       (push (cons db args) queries)
                       (if args
                           (seq-filter (lambda (row) (equal (car row) (car args))) rows)
                         rows))))
            (let ((all (link-suggestions--read-notes)))
              (expect all :to-equal '(("/a.org" "a" "Rosalyn" "Rosalyn Lee")
                                      ("/a.org" "a2" "Plain")))
              (dolist (note all) (expect note :to-conform-to :link-suggestions/note)))
            (expect (link-suggestions--read-notes "/b.org") :to-equal nil)
            (expect (reverse queries) :to-equal '((db) (db "/b.org"))))))))

  (it "loads vulpea and its mentions options before it queries"
    (let ((loaded nil))
      (cl-letf (((symbol-function 'require)
                 (lambda (feature &rest _) (push feature loaded)))
                ((symbol-function 'vulpea-db) #'ignore)
                ((symbol-function 'emacsql)
                 (lambda (&rest _)
                   (and (memq 'vulpea loaded) (memq 'vulpea-mentions loaded)
                        '(("/a.org" "a" "Rosalyn" "null" "{}"))))))
        (expect (link-suggestions--read-notes) :to-equal '(("/a.org" "a" "Rosalyn"))))))

  (it "reads a note without aliases, and skips nulls in an alias list"
    (let ((rows '(("/a.org" "a" "Rosalyn" nil "{}")
                  ("/b.org" "b" "Emacs" "[\"GNU Emacs\",null]" "{}"))))
      (with-fake-feature 'vulpea
        (with-fake-feature 'vulpea-mentions
          (cl-letf (((symbol-function 'vulpea-db) #'ignore)
                    ((symbol-function 'emacsql) (lambda (&rest _) rows)))
            (expect (link-suggestions--read-notes)
                    :to-equal '(("/a.org" "a" "Rosalyn")
                                ("/b.org" "b" "Emacs" "GNU Emacs"))))))))

  (it "reads the opt-out key in any case"
    (let ((vulpea-mentions-ignore-property-key "mentions")
          (rows '(("/b.org" "b" "Quiet" "null" "{\"MENTIONS\":\"ignore\"}"))))
      (with-fake-feature 'vulpea
        (with-fake-feature 'vulpea-mentions
          (cl-letf (((symbol-function 'vulpea-db) #'ignore)
                    ((symbol-function 'emacsql) (lambda (&rest _) rows)))
            (expect (link-suggestions--read-notes) :to-equal nil)))))))

(describe "link-suggestions--rebuild"
  (it "files each name under its first folded word and counts the rebuild"
    (with-note-names link-suggestions-tests--notes
      (expect link-suggestions--generation :to-equal 1)
      (expect (sort (hash-table-keys link-suggestions--trie))
              :to-equal '("emacs" "rosalyn" "sac"))
      (expect (car (gethash "rosalyn" link-suggestions--trie))
              :to-equal '(("Rosalyn" "lee-rosalyn")))
      (expect (car (alist-get "lee" (cdr (gethash "rosalyn" link-suggestions--trie))
                              nil nil #'equal))
              :to-equal '(("Rosalyn Lee" "lee-rosalyn")))
      (expect (gethash "sac-1" link-suggestions--titles)
              :to-equal '("SAC-32788 - Mutation testing" . "/notes/work.org"))))

  (it "keeps one-word names apart by case and merges longer ones"
    (with-note-names '(("/a.org" "a" "Slack" "slack")
                       ("/b.org" "b" "Foo Bar")
                       ("/c.org" "c" "foo bar")
                       ("/d.org" "d" "Emacs")
                       ("/e.org" "e" "Emacs"))
      (expect (sort (mapcar #'car (car (gethash "slack" link-suggestions--trie))))
              :to-equal '("Slack" "slack"))
      (let ((entries (car (alist-get "bar" (cdr (gethash "foo" link-suggestions--trie))
                                     nil nil #'equal))))
        (expect (length entries) :to-equal 1)
        (expect (cdar entries) :to-have-same-items-as '("b" "c")))
      (expect (cdar (car (gethash "emacs" link-suggestions--trie)))
              :to-have-same-items-as '("d" "e"))))

  (it "files a note once under a name it bears twice in different case"
    (with-note-names '(("/a.org" "a" "Foo Bar" "foo bar"))
      (expect (car (alist-get "bar" (cdr (gethash "foo" link-suggestions--trie))
                              nil nil #'equal))
              :to-equal '(("Foo Bar" "a")))))

  (it "orders the names that end at one node longest first"
    (with-note-names '(("/a.org" "a" "Foo Bar") ("/b.org" "b" "Foo  Bar")
                       ("/c.org" "c" "Foo-Bar"))
      (let ((names (mapcar #'car (car (alist-get "bar" (cdr (gethash "foo" link-suggestions--trie))
                                                 nil nil #'equal)))))
        (expect (car names) :to-equal "Foo  Bar")
        (expect (sort (cdr names)) :to-equal '("Foo Bar" "Foo-Bar"))))))

(describe "link-suggestions--group"
  (it "groups the notes by file, ordered by id"
    (let ((table (link-suggestions--group '(("/a.org" "z" "Zed") ("/b.org" "b" "Bee")
                                            ("/a.org" "m" "Em")))))
      (expect (gethash "/a.org" table) :to-equal '(("m" "Em") ("z" "Zed")))
      (expect (gethash "/b.org" table) :to-equal '(("b" "Bee"))))))

(describe "link-suggestions--ensure-dictionary"
  (it "reads the notes once and listens for database updates"
    (let ((link-suggestions--notes nil)
          (link-suggestions--trie nil)
          (link-suggestions--titles nil)
          (link-suggestions--generation 0)
          (vulpea-db-updated-functions nil)
          (reads 0))
      (cl-letf (((symbol-function 'link-suggestions--read-notes)
                 (lambda (&optional _file) (cl-incf reads) link-suggestions-tests--notes)))
        (link-suggestions--ensure-dictionary)
        (link-suggestions--ensure-dictionary)
        (expect reads :to-equal 1)
        (expect (gethash "rosalyn" link-suggestions--trie) :to-be-truthy)
        (expect vulpea-db-updated-functions
                :to-contain #'link-suggestions--db-updated-h)))))

(describe "link-suggestions--reread"
  (it "reports a change only when the names of the file differ"
    (with-note-names link-suggestions-tests--notes
      (cl-letf (((symbol-function 'link-suggestions--read-notes)
                 (lambda (file) (list (list file "lee-rosalyn" "Rosalyn" "Rosalyn Lee")))))
        (expect (link-suggestions--reread "/notes/people.org") :not :to-be-truthy))
      (cl-letf (((symbol-function 'link-suggestions--read-notes)
                 (lambda (file) (list (list file "lee-rosalyn" "Rosalyn" "Nat")))))
        (expect (link-suggestions--reread "/notes/people.org") :to-be-truthy)
        (expect (gethash "/notes/people.org" link-suggestions--notes)
                :to-equal '(("lee-rosalyn" "Rosalyn" "Nat"))))))

  (it "forgets a file whose notes are gone"
    (with-note-names link-suggestions-tests--notes
      (cl-letf (((symbol-function 'link-suggestions--read-notes) #'ignore))
        (expect (link-suggestions--reread "/notes/work.org") :to-be-truthy)
        (expect (gethash "/notes/work.org" link-suggestions--notes) :not :to-be-truthy)))))

(describe "link-suggestions--update"
  (it "rebuilds and rechecks when the names of a stale file changed"
    (with-note-names link-suggestions-tests--notes
      (let ((link-suggestions--stale-files '("/notes/people.org"))
            (rechecks 0))
        (cl-letf (((symbol-function 'link-suggestions--read-notes)
                   (lambda (file) (list (list file "lee-rosalyn" "Nat King")))))
          (cl-letf (((symbol-function 'link-suggestions--recheck)
                     (lambda () (cl-incf rechecks))))
            (link-suggestions--update)))
        (expect rechecks :to-equal 1)
        (expect link-suggestions--generation :to-equal 2)
        (expect link-suggestions--stale-files :to-equal nil)
        (expect link-suggestions--update-timer :to-equal nil)
        (expect (gethash "nat" link-suggestions--trie) :to-be-truthy)
        (expect (gethash "rosalyn" link-suggestions--trie) :not :to-be-truthy))))

  (it "leaves the trie alone when no names changed"
    (with-note-names link-suggestions-tests--notes
      (let ((link-suggestions--stale-files '("/notes/work.org"))
            (rechecks 0))
        (cl-letf (((symbol-function 'link-suggestions--read-notes)
                   (lambda (file) (list (list file "sac-1" "SAC-32788 - Mutation testing")))))
          (cl-letf (((symbol-function 'link-suggestions--recheck)
                     (lambda () (cl-incf rechecks))))
            (link-suggestions--update)))
        (expect rechecks :to-equal 0)
        (expect link-suggestions--generation :to-equal 1))))

  (it "reads 50 stale files one by one"
    (with-note-names link-suggestions-tests--notes
      (let ((link-suggestions--stale-files
             (mapcar (lambda (n) (format "/notes/%d.org" n)) (number-sequence 1 50)))
            (queries nil))
        (cl-letf (((symbol-function 'link-suggestions--read-notes)
                   (lambda (&optional file) (push file queries) nil))
                  ((symbol-function 'link-suggestions--recheck) #'ignore))
          (link-suggestions--update))
        (expect (length queries) :to-equal 50)
        (expect (memq nil queries) :to-be nil))))

  (it "reads every note in one query past 50 stale files"
    (with-note-names link-suggestions-tests--notes
      (let ((link-suggestions--stale-files
             (mapcar (lambda (n) (format "/notes/%d.org" n)) (number-sequence 1 51)))
            (queries nil))
        (cl-letf (((symbol-function 'link-suggestions--read-notes)
                   (lambda (&optional file)
                     (push file queries)
                     '(("/x.org" "x" "Xavier")))))
          (cl-letf (((symbol-function 'link-suggestions--recheck) #'ignore))
            (link-suggestions--update)))
        (expect queries :to-equal '(nil))
        (expect (sort (hash-table-keys link-suggestions--trie)) :to-equal '("xavier"))))))

(describe "link-suggestions--db-updated-h"
  (it "queues each file once behind one idle timer that runs once"
    (let ((link-suggestions--stale-files nil)
          (link-suggestions--update-timer nil)
          (timers nil))
      (cl-letf (((symbol-function 'run-with-idle-timer)
                 (lambda (secs repeat fn) (push (list secs repeat fn) timers) 'timer)))
        (link-suggestions--db-updated-h "/a.org" 1)
        (link-suggestions--db-updated-h "/a.org" 2)
        (link-suggestions--db-updated-h "/b.org" 0))
      (expect link-suggestions--stale-files :to-have-same-items-as '("/a.org" "/b.org"))
      (expect timers :to-equal (list (list 1 nil #'link-suggestions--update))))))

(describe "link-suggestions--recheck"
  (it "starts a deferred check in the buffers of the mode only"
    (let ((started nil)
          (on (generate-new-buffer " on"))
          (off (generate-new-buffer " off")))
      (unwind-protect
          (progn
            (with-current-buffer on (setq-local link-suggestions-mode t))
            (cl-letf (((symbol-function 'flymake-start)
                       (lambda (&optional deferred) (push (cons (current-buffer) deferred) started))))
              (link-suggestions--recheck))
            (expect started :to-equal (list (cons on t))))
        (kill-buffer on)
        (kill-buffer off)))))

(describe "link-suggestions--scan"
  (it "finds a one-word name in its own case only"
    (with-note-names link-suggestions-tests--notes
      (with-org-text "Rosalyn, rosalyn and ROSALYN\n"
        (expect (link-suggestions-tests--texts) :to-equal '(("Rosalyn" ("lee-rosalyn")))))))

  (it "finds a longer name in any case and prefers it to a shorter one"
    (with-note-names link-suggestions-tests--notes
      (with-org-text "rosalyn lee met Rosalyn Lee and Rosalyn\n"
        (expect (link-suggestions-tests--texts)
                :to-equal '(("rosalyn lee" ("lee-rosalyn")) ("Rosalyn Lee" ("lee-rosalyn"))
                            ("Rosalyn" ("lee-rosalyn")))))))

  (it "wants no letter or digit next to a name"
    (with-note-names link-suggestions-tests--notes
      (with-org-text "Rosalyns xRosalyn Rosalyn2 Rosalyn's (Rosalyn)\n"
        (expect (link-suggestions-tests--texts)
                :to-equal '(("Rosalyn" ("lee-rosalyn")) ("Rosalyn" ("lee-rosalyn")))))))

  (it "keeps the separators of a name"
    (with-note-names link-suggestions-tests--notes
      (with-org-text "Rosalyn-Lee, SAC-32788 mutation testing, SAC-32788 - mutation testing\n"
        (expect (link-suggestions-tests--texts)
                :to-equal '(("Rosalyn" ("lee-rosalyn"))
                            ("SAC-32788" ("sac-1"))
                            ("SAC-32788 - mutation testing" ("sac-1")))))))

  (it "finds the ticket key a title starts with, in any case, outside its own note"
    (with-note-names link-suggestions-tests--notes
      (with-org-text (concat "- worked on SAC-32788, sac-32788 and SAC-327881\n"
                             "* SAC-32788 - Mutation testing\n:PROPERTIES:\n:ID: sac-1\n:END:\n"
                             "SAC-32788 is this note.\n")
        (expect (link-suggestions-tests--texts)
                :to-equal '(("SAC-32788" ("sac-1")) ("sac-32788" ("sac-1")))))))

  (it "finds a name that ends the buffer"
    (with-note-names link-suggestions-tests--notes
      (with-org-text "met Rosalyn Lee"
        (expect (link-suggestions-tests--texts)
                :to-equal '(("Rosalyn Lee" ("lee-rosalyn")))))))

  (it "finds no mention inside a name it found"
    (with-note-names '(("/a.org" "atlas" "Project Atlas") ("/b.org" "b" "Atlas"))
      (with-org-text "Project Atlas, then Atlas\n"
        (expect (link-suggestions-tests--texts)
                :to-equal '(("Project Atlas" ("atlas")) ("Atlas" ("b")))))))

  (it "finds a name that ends in punctuation, unless a letter follows"
    (with-note-names '(("/c.org" "cpp" "C++"))
      (with-org-text "C++ and C++x\n"
        (expect (link-suggestions-tests--texts) :to-equal '(("C++" ("cpp")))))))

  (it "finds a name right before a link"
    (with-note-names link-suggestions-tests--notes
      (with-org-text "met Rosalyn[[id:x][here]]\n"
        (expect (link-suggestions-tests--texts) :to-equal '(("Rosalyn" ("lee-rosalyn")))))))

  (it "reads todo keywords in their own case only"
    (with-note-names '(("/t.org" "todo-list" "todo list"))
      (with-org-text "* todo list\n"
        (expect (link-suggestions-tests--texts) :to-equal '(("todo list" ("todo-list")))))))

  (it "finds nothing on a heading without a title"
    (with-note-names link-suggestions-tests--notes
      (with-org-text "* TODO :Rosalyn:\n"
        (expect (link-suggestions-tests--texts) :to-equal nil))))

  (it "offers every note that bears the name, and none for names it cannot find"
    (with-note-names link-suggestions-tests--notes
      (with-org-text "Emacs keeps .emacs.d, ab and Two\n"
        (expect (link-suggestions-tests--texts)
                :to-equal '(("Emacs" ("emacs-a" "emacs-b")))))))

  (it "reads prose only"
    (with-note-names link-suggestions-tests--notes
      (with-org-text (concat ":PROPERTIES:\n:ID: file-id\n:NOTE: Rosalyn\n:END:\n"
                             "#+title: Rosalyn notes\n#+filetags: :Rosalyn:\n\n"
                             "Rosalyn in a paragraph.\n"
                             "* TODO Rosalyn heading :Rosalyn:\n"
                             "- Rosalyn item\n"
                             "- Rosalyn :: tag text\n"
                             "| Rosalyn |\n"
                             "[[id:x][Rosalyn]] and [[id:x][*Rosalyn*]]\n"
                             "~Rosalyn~ and =Rosalyn=\n"
                             "# Rosalyn comment\n"
                             "#+begin_src elisp\nRosalyn\n#+end_src\n"
                             "#+begin_example\nRosalyn\n#+end_example\n"
                             "#+begin_quote\nRosalyn quoted\n#+end_quote\n"
                             "#+begin_verse\nRosalyn verse\n#+end_verse\n"
                             "*Rosalyn* /Rosalyn/ _Rosalyn_ +Rosalyn+\n"
                             ": Rosalyn fixed\n"
                             "- State \"Rosalyn\"    from \"TODO\"    [2026-12-16 Wed 10:00]\n")
        (expect (mapcar (lambda (span) (line-number-at-pos (car span)))
                        (link-suggestions-tests--found))
                :to-equal '(8 9 10 11 12 23 26 28 28 28 28)))))

  (it "leaves out the note a mention sits in and the notes above it"
    (with-note-names (cons '("/notes/atlas.org" "atlas" "Project Atlas")
                           link-suggestions-tests--notes)
      (with-org-text (concat ":PROPERTIES:\n:ID: atlas\n:END:\n#+title: Project Atlas\n"
                             "Rosalyn and Project Atlas at the top.\n"
                             "* Rosalyn\n:PROPERTIES:\n:ID: lee-rosalyn\n:END:\n"
                             "Rosalyn wrote this.\n** Notes\nRosalyn again.\n"
                             "* Others\nRosalyn elsewhere.\n")
        (expect (mapcar (lambda (span) (line-number-at-pos (car span)))
                        (link-suggestions-tests--found))
                :to-equal '(5 14)))))

  (it "finds exactly the plain mentions in lines of names, links, code and other words"
    (with-note-names link-suggestions-tests--notes
      (tc/checking "mentions" 100
          [tokens (gen/list (gen/elements link-suggestions-tests--tokens))]
        (with-org-text (link-suggestions-tests--line tokens)
          (let ((found (link-suggestions-tests--found)))
            (dolist (mention found)
              (expect mention :to-conform-to :link-suggestions/mention))
            (expect found
                    :to-equal (link-suggestions-tests--expected tokens 3))))))))

(describe "link-suggestions--in-title-p and link-suggestions--state-line-p"
  (it "judge the line of the position, wherever point is"
    (with-org-text "* TODO Title :tag:\n- State \"DONE\" from \"TODO\" [2026-12-16 Wed]\n"
      (goto-char (point-max))
      (expect (link-suggestions--in-title-p 8) :to-be-truthy)
      (expect (link-suggestions--in-title-p 12) :to-be-truthy)
      (expect (link-suggestions--in-title-p 13) :not :to-be-truthy)
      (expect (link-suggestions--in-title-p 3) :not :to-be-truthy)
      (expect (link-suggestions--in-title-p 15) :not :to-be-truthy)
      (expect (link-suggestions--state-line-p 22) :to-be-truthy)
      (goto-char 22)
      (expect (link-suggestions--state-line-p 8) :not :to-be-truthy))))

(describe "link-suggestions--labels"
  (it "labels the notes of a name apart, each starting with its title and file"
    (tc/checking "labels" 100
        [notes (gen/list (gen/tuple (gen/elements '("Desmond" "Emacs" "Rosalyn Lee"))
                                    (gen/elements '("/n/coworkers.org" "/n/emacs.org"))))]
      (let* ((link-suggestions--titles (make-hash-table :test #'equal))
             (ids (seq-map-indexed
                   (lambda (note i)
                     (let ((id (format "n%d" i)))
                       (puthash id (cons (aref note 0) (aref note 1)) link-suggestions--titles)
                       id))
                   notes))
             (labels (link-suggestions--labels ids)))
        (expect (length (seq-uniq labels)) :to-equal (length ids))
        (expect (seq-every-p
                 (lambda (pair)
                   (string-prefix-p (format "%s (%s)" (aref (car pair) 0)
                                            (file-name-nondirectory (aref (car pair) 1)))
                                    (cdr pair)))
                 (cl-mapcar #'cons notes labels))
                :to-be-truthy)))))

(describe "link-suggestions--message"
  (it "names a note the title table lacks by its id"
    (let ((link-suggestions--titles (make-hash-table :test #'equal)))
      (expect (link-suggestions--message '("ghost")) :to-equal "Link to ghost"))))

(describe "link-suggestions--at and link-suggestions--link"
  (it "work on the position given, wherever point is"
    (with-note-names link-suggestions-tests--notes
      (with-org-text "- first line\n- met Rosalyn today\n"
        (goto-char (point-max))
        (expect (link-suggestions--at 22) :to-equal '(20 27 ("lee-rosalyn")))
        (expect (link-suggestions--at 27) :to-be nil)
        (link-suggestions--link 20 27 "lee-rosalyn")
        (expect (buffer-string)
                :to-equal "- first line\n- met [[id:lee-rosalyn][Rosalyn]] today\n")))))

(describe "link-suggestions--release"
  (it "points every marker nowhere"
    (with-temp-buffer
      (insert "abc")
      (let ((a (copy-marker 1)) (b (copy-marker 3)))
        (link-suggestions--release a b)
        (expect (list (marker-buffer a) (marker-buffer b)) :to-equal '(nil nil))))))

(describe "link-suggestions--changed-region"
  (it "moves the end out by all the text inserted"
    (expect (link-suggestions--changed-region
             '(:changes-start 5 :changes-end 20
               :recent-changes ((18 20 "xy") (5 8 "abc"))))
            :to-equal '(5 . 25)))

  (it "is nil without a record of changes"
    (expect (link-suggestions--changed-region nil) :to-equal nil)))

(describe "link-suggestions--check-region"
  (it "covers the whole buffer without a record of changes or after new names"
    (with-org-text "one\ntwo\nthree\nfour\n"
      (setq link-suggestions--checked-generation link-suggestions--generation)
      (expect (link-suggestions--check-region nil nil) :to-equal '(1 . 20))
      (setq link-suggestions--checked-generation (1- link-suggestions--generation))
      (expect (link-suggestions--check-region
               '(:changes-start 6 :changes-end 7 :recent-changes ((6 7 "w"))) nil)
              :to-equal '(1 . 20))))

  (it "covers the changed lines and one line on either side"
    (with-org-text "one\ntwo\nthree\nfour\nfive\n"
      (setq link-suggestions--checked-generation link-suggestions--generation)
      (expect (link-suggestions--check-region
               '(:changes-start 10 :changes-end 11 :recent-changes ((10 11 "h"))) nil)
              :to-equal '(5 . 19))))

  (it "takes in what an interrupted check left, before or after the change"
    (with-org-text "one\ntwo\nthree\nfour\nfive\nsix\nseven\neight\n"
      (setq link-suggestions--checked-generation link-suggestions--generation)
      (expect (link-suggestions--check-region
               '(:changes-start 2 :changes-end 3 :recent-changes ((2 3 "n"))) '(15 . 24))
              :to-equal '(1 . 28))
      (expect (link-suggestions--check-region
               '(:changes-start 21 :changes-end 22 :recent-changes ((21 22 "i"))) '(5 . 10))
              :to-equal '(1 . 28))
      (expect (link-suggestions--check-region
               '(:changes-start 6 :changes-end 26 :recent-changes ((6 7 "x"))) '(10 . 14))
              :to-equal '(1 . 34)))))

(describe "link-suggestions-backend"
  (it "reports in slices of whole lines that tile the buffer"
    (with-note-names link-suggestions-tests--notes
      (with-org-text (mapconcat (lambda (n) (format "- %d met Rosalyn and Emacs\n" n))
                                (number-sequence 1 60) "")
        (link-suggestions-mode 1)
        (let* ((link-suggestions-slice-size 200)
               (reports (link-suggestions-tests--run))
               (regions (mapcar #'cdr reports)))
          (expect (length reports) :to-be-greater-than 5)
          (expect (car (car regions)) :to-equal (point-min))
          (expect (cdr (car (last regions))) :to-equal (point-max))
          (expect (seq-every-p (lambda (pair) (= (cdr (car pair)) (car (cadr pair))))
                               (seq-mapn #'list regions (cdr regions)))
                  :to-be-truthy)
          (expect (seq-every-p (lambda (region)
                                 (save-excursion (goto-char (cdr region)) (eolp)))
                               regions)
                  :to-be-truthy)
          (expect (apply #'append (mapcar #'car reports))
                  :to-equal (link-suggestions-tests--found))))))

  (it "reports what one scan of the buffer finds, whatever the slice size"
    (with-note-names link-suggestions-tests--notes
      (tc/checking "slices" 40
          [text link-suggestions-tests--lines-gen
           size (gen/choose 1 300)]
        (with-org-text text
          (link-suggestions-mode 1)
          (let* ((link-suggestions-slice-size size)
                 (reports (link-suggestions-tests--run)))
            (expect (apply #'append (mapcar #'car reports))
                    :to-equal (link-suggestions-tests--found)))))))

  (it "stops an unfinished check and covers what it left in the next one"
    (with-note-names link-suggestions-tests--notes
      (with-org-text (mapconcat (lambda (n) (format "- %d met Rosalyn\n" n))
                                (number-sequence 1 60) "")
        (link-suggestions-mode 1)
        (let ((link-suggestions-slice-size 100)
              (old nil))
          (link-suggestions-backend (lambda (_diags &rest keys)
                                      (push (plist-get keys :region) old)))
          (expect link-suggestions--run :to-be-truthy)
          (let ((reports (link-suggestions-tests--run
                          :changes-start 3 :changes-end 4 :recent-changes '((3 4 "x")))))
            (accept-process-output nil 0.05)
            (expect (length old) :to-equal 1)
            (expect (car (cdr (car reports))) :to-equal (point-min))
            (expect (cdr (cdr (car (last reports)))) :to-equal (point-max)))))))

  (it "stops when the mode is turned off"
    (with-note-names link-suggestions-tests--notes
      (with-org-text (mapconcat (lambda (_) "- met Rosalyn\n") (number-sequence 1 60) "")
        (link-suggestions-mode 1)
        (let ((link-suggestions-slice-size 100)
              (reports 0))
          (link-suggestions-backend (lambda (&rest _) (cl-incf reports)))
          (expect link-suggestions--run :to-be-truthy)
          (link-suggestions-mode -1)
          (expect link-suggestions--run :to-equal nil)
          (accept-process-output nil 0.05)
          (expect reports :to-equal 1)))))

  (it "stops when Flymake is turned off"
    (with-note-names link-suggestions-tests--notes
      (with-org-text (mapconcat (lambda (_) "- met Rosalyn\n") (number-sequence 1 60) "")
        (link-suggestions-mode 1)
        (let ((link-suggestions-slice-size 100)
              (reports 0))
          (link-suggestions-backend (lambda (&rest _) (cl-incf reports)))
          (flymake-mode -1)
          (accept-process-output-until (lambda () (null link-suggestions--run)) 1)
          (accept-process-output nil 0.05)
          (expect reports :to-equal 1)
          (expect link-suggestions--run :to-equal nil)))))

  (it "after any edits leaves what one scan of the buffer finds"
    (with-note-names link-suggestions-tests--notes
      (tc/checking "edits" 60
          [text link-suggestions-tests--lines-gen
           edits (gen/list (gen/tuple gen/nat (gen/choose 0 4)
                                      (gen/elements '("" "Rosalyn" " Lee" "\n" " " "x"
                                                      "~" "- " "rosalyn lee" "Emacs"))))]
        (with-org-text text
          (link-suggestions-mode 1)
          (flymake-start)
          (dolist (edit edits)
            (seq-let (seed width insert) edit
              (let* ((pos (+ (point-min) (mod seed (1+ (buffer-size)))))
                     (end (min (point-max) (+ pos width))))
                (delete-region pos end)
                (goto-char pos)
                (insert insert))))
          (flymake-start)
          (accept-process-output-until (lambda () (null link-suggestions--run)))
          (expect (link-suggestions-tests--shown)
                  :to-equal (link-suggestions-tests--found))))))

  (it "checks the whole buffer when it is narrowed, and keeps the match data"
    (with-note-names link-suggestions-tests--notes
      (with-org-text (mapconcat (lambda (_) "- met Rosalyn\n") (number-sequence 1 30) "")
        (link-suggestions-mode 1)
        (narrow-to-region 20 40)
        (string-match "b" "abc")
        (let* ((data (match-data))
               (link-suggestions-slice-size 100)
               (reports (link-suggestions-tests--run)))
          (expect (length (apply #'append (mapcar #'car reports))) :to-equal 30)
          (expect (match-data) :to-equal data)
          (expect (list (point-min) (point-max)) :to-equal '(20 40))))))

  (it "reads the note names on its first check"
    (let ((link-suggestions--notes nil)
          (link-suggestions--trie nil)
          (link-suggestions--titles nil)
          (link-suggestions--generation 0)
          (vulpea-db-updated-functions nil))
      (cl-letf (((symbol-function 'link-suggestions--read-notes)
                 (lambda (&optional _file) link-suggestions-tests--notes)))
        (with-org-text "- met Rosalyn\n"
          (link-suggestions-mode 1)
          (expect (length (apply #'append (mapcar #'car (link-suggestions-tests--run))))
                  :to-equal 1)))))

  (it "checks only the lines around a change once the buffer was checked"
    (with-note-names link-suggestions-tests--notes
      (with-org-text (mapconcat (lambda (_) "- met Rosalyn\n") (number-sequence 1 20) "")
        (link-suggestions-mode 1)
        (link-suggestions-tests--run)
        (let ((regions (mapcar #'cdr (link-suggestions-tests--run
                                      :changes-start 30 :changes-end 31
                                      :recent-changes '((30 31 "x"))))))
          (expect regions :to-equal '((15 . 56)))))))

  (it "covers text typed at the end of the buffer while it runs"
    (with-note-names link-suggestions-tests--notes
      (with-org-text (mapconcat (lambda (_) "- met Rosalyn\n") (number-sequence 1 30) "")
        (link-suggestions-mode 1)
        (let ((link-suggestions-slice-size 100)
              (found nil))
          (link-suggestions-backend (lambda (diags &rest _) (setq found (append found diags))))
          (goto-char (point-max))
          (insert "- and Rosalyn Lee\n")
          (accept-process-output-until (lambda () (null link-suggestions--run)))
          (expect (length found) :to-equal 31))))))

(describe "link-suggestions-mode, turned back on"
  (it "checks the whole buffer first, whatever starts that check"
    (with-note-names link-suggestions-tests--notes
      (with-org-text (mapconcat (lambda (_) "- met Rosalyn\n") (number-sequence 1 10) "")
        (link-suggestions-mode 1)
        (flymake-start)
        (link-suggestions-mode -1)
        (let ((flymake-start-on-flymake-mode nil))
          (link-suggestions-mode 1))
        (goto-char (point-max))
        (insert "x")
        (flymake-start)
        (expect (length (link-suggestions-tests--shown)) :to-equal 10)))))

(describe "link-suggestions-backend's trust"
  (it "is safe to run on untrusted notes"
    (expect (function-get 'link-suggestions-backend 'flymake-always-safe) :to-be t)))

(describe "link suggestions in Flymake"
  (it "underline a mention, carry the link keymap and add no fringe mark"
    (with-note-names link-suggestions-tests--notes
      (with-org-text "- met Rosalyn today\n"
        (link-suggestions-mode 1)
        (flymake-start)
        (let ((ov (link-suggestions-tests--overlay-at 9)))
          (expect (flymake-diagnostic-message (overlay-get ov 'flymake-diagnostic))
                  :to-equal "Link to Rosalyn")
          (expect (overlay-get ov 'face) :to-be 'link-suggestion)
          (expect (overlay-get ov 'keymap) :to-be link-suggestion-map)
          (expect (overlay-get ov 'before-string) :to-be nil)
          (expect (list (overlay-start ov) (overlay-end ov)) :to-equal '(7 14))
          (expect (link-suggestions-tests--overlay-at 14) :to-be nil)))))

  (it "name the files of the notes that share a name"
    (with-note-names link-suggestions-tests--notes
      (with-org-text "- Emacs\n"
        (link-suggestions-mode 1)
        (flymake-start)
        (expect (flymake-diagnostic-message
                 (overlay-get (link-suggestions-tests--overlay-at 4) 'flymake-diagnostic))
                :to-match "\\`Link to Emacs (emacs\\(-2\\)?\\.org), Emacs (emacs\\(-2\\)?\\.org)\\'")))))

(describe "accept-link-suggestion"
  (it "is what M-RET and M-<return> run on a suggestion"
    (expect (keymap-lookup link-suggestion-map "M-RET") :to-be #'accept-link-suggestion)
    (expect (keymap-lookup link-suggestion-map "M-<return>") :to-be #'accept-link-suggestion))

  (it "links the mention at point, keeps its text and leaves point after the link"
    (with-note-names link-suggestions-tests--notes
      (with-org-text "- met rosalyn lee today\n"
        (link-suggestions-mode 1)
        (flymake-start)
        (search-forward "rosal")
        (accept-link-suggestion)
        (expect (buffer-string) :to-equal "- met [[id:lee-rosalyn][rosalyn lee]] today\n")
        (expect (looking-at-p " today") :to-be-truthy))))

  (it "asks which note to link when several bear the name"
    (with-note-names link-suggestions-tests--notes
      (with-org-text "- Emacs\n"
        (link-suggestions-mode 1)
        (flymake-start)
        (goto-char 4)
        (let ((offered nil)
              (asked nil))
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (prompt choices predicate require-match &rest _)
                       (setq offered (mapcar #'car choices)
                             asked (list prompt predicate require-match))
                       "Emacs (emacs-2.org)")))
            (accept-link-suggestion))
          (expect asked :to-equal '("Link to: " nil t))
          (expect offered :to-have-same-items-as '("Emacs (emacs.org)" "Emacs (emacs-2.org)"))
          (expect (buffer-string) :to-equal "- [[id:emacs-b][Emacs]]\n")))))

  (it "tells apart the notes of one name in one file by their ids"
    (with-note-names '(("/n/coworkers.org" "smith-desmond" "Desmond")
                       ("/n/coworkers.org" "jones-desmond" "Desmond"))
      (with-org-text "- met Desmond\n"
        (link-suggestions-mode 1)
        (flymake-start)
        (goto-char 8)
        (let ((offered nil))
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (_prompt choices &rest _)
                       (setq offered (mapcar #'car choices))
                       "Desmond (coworkers.org) smith-desmond")))
            (accept-link-suggestion))
          (expect offered :to-have-same-items-as
                  '("Desmond (coworkers.org) smith-desmond"
                    "Desmond (coworkers.org) jones-desmond"))
          (expect (buffer-string) :to-equal "- met [[id:smith-desmond][Desmond]]\n")))))

  (it "refuses where there is no suggestion, right after a name too"
    (with-note-names link-suggestions-tests--notes
      (with-org-text "- met Rosalyn\n"
        (link-suggestions-mode 1)
        (flymake-start)
        (expect (accept-link-suggestion) :to-throw 'user-error)
        (goto-char 14)
        (expect (accept-link-suggestion) :to-throw 'user-error)
        (goto-char 13)
        (accept-link-suggestion)
        (expect (buffer-string) :to-equal "- met [[id:lee-rosalyn][Rosalyn]]\n"))))

  (it "reads the note names when nothing read them yet"
    (let ((link-suggestions--notes nil)
          (link-suggestions--trie nil)
          (link-suggestions--titles nil)
          (link-suggestions--generation 0)
          (vulpea-db-updated-functions nil))
      (cl-letf (((symbol-function 'link-suggestions--read-notes)
                 (lambda (&optional _file) link-suggestions-tests--notes)))
        (with-org-text "- met Rosalyn\n"
          (goto-char 8)
          (accept-link-suggestion)
          (expect (buffer-string) :to-equal "- met [[id:lee-rosalyn][Rosalyn]]\n")))))

  (it "links the text the line holds now, when edits came after the check"
    (with-note-names link-suggestions-tests--notes
      (with-org-text "- met Rosalyn today\n"
        (link-suggestions-mode 1)
        (flymake-start)
        (goto-char 3)
        (insert "we ")
        (search-forward "Rosa")
        (accept-link-suggestion)
        (expect (buffer-string) :to-equal "- we met [[id:lee-rosalyn][Rosalyn]] today\n"))))

  (it "refuses when the text under a suggestion stopped being a name"
    (with-note-names link-suggestions-tests--notes
      (with-org-text "- met Rosalyn today\n"
        (link-suggestions-mode 1)
        (flymake-start)
        (search-forward "Rosa")
        (insert "x")
        (expect (link-suggestions-tests--overlay-at (point)) :to-be-truthy)
        (expect (accept-link-suggestion) :to-throw 'user-error)
        (expect (buffer-string) :to-equal "- met Rosaxlyn today\n"))))

  (it "replaces just the mention at point with a link that shows its text"
    (with-note-names link-suggestions-tests--notes
      (tc/checking "accept" 60
          [before (gen/elements '("" "met " "(" "x, " "Emacs and "))
           name (gen/elements '("Rosalyn" "Rosalyn Lee" "ROSALYN LEE" "rosalyn lee"))
           after (gen/elements '("" " today" "'s" ", ok" ")" " and Emacs"))
           offset gen/nat]
        (with-org-text (concat "- " before name after "\n")
          (link-suggestions-mode 1)
          (flymake-start)
          (goto-char (+ 3 (length before) (mod offset (length name))))
          (accept-link-suggestion)
          (expect (buffer-string)
                  :to-equal (concat "- " before "[[id:lee-rosalyn][" name "]]" after "\n")))))))

(describe "link-suggestions-mode"
  (it "runs the backend through Flymake and takes it away when turned off"
    (with-note-names link-suggestions-tests--notes
      (with-org-text "- Rosalyn\n"
        (link-suggestions-mode 1)
        (expect flymake-mode :to-be-truthy)
        (expect flymake-diagnostic-functions :to-contain #'link-suggestions-backend)
        (expect (local-variable-p 'flymake-start-on-save-buffer) :to-be-truthy)
        (expect flymake-start-on-save-buffer :to-be nil)
        (flymake-start)
        (expect (length (link-suggestions-tests--shown)) :to-equal 1)
        (link-suggestions-mode -1)
        (expect (local-variable-p 'flymake-start-on-save-buffer) :to-be nil)
        (expect flymake-mode :not :to-be-truthy)
        (expect (link-suggestions-tests--shown) :to-equal nil)
        (expect (memq #'link-suggestions-backend flymake-diagnostic-functions)
                :not :to-be-truthy))))

  (it "keeps Flymake on for the other backends of the buffer"
    (with-note-names link-suggestions-tests--notes
      (with-org-text "- Rosalyn\n"
        (add-hook 'flymake-diagnostic-functions #'link-suggestions-tests--quiet-backend nil t)
        (link-suggestions-mode 1)
        (flymake-start)
        (link-suggestions-mode -1)
        (expect flymake-mode :to-be-truthy)
        (expect (link-suggestions-tests--shown) :to-equal nil)))))

(defun link-suggestions-tests--prompt (&rest args)
  "Stand in for `vulpea-find': open a prompt, return its text and ARGS."
  (cons (with-temp-buffer (run-hooks 'minibuffer-setup-hook) (buffer-string)) args))

(describe "link-suggestions-prefill-a"
  (it "types the suggestion at point into the prompt and passes the arguments on"
    (with-note-names link-suggestions-tests--notes
      (with-org-text "- met Rosalyn Lee today\n"
        (link-suggestions-mode 1)
        (flymake-start)
        (goto-char 12)
        (let ((minibuffer-setup-hook nil))
          (expect (link-suggestions-prefill-a #'link-suggestions-tests--prompt
                                              :other-window t)
                  :to-equal '("Rosalyn Lee" :other-window t))))))

  (it "leaves the prompt empty off a suggestion and under an active region"
    (with-note-names link-suggestions-tests--notes
      (with-org-text "- met Rosalyn Lee today\n"
        (link-suggestions-mode 1)
        (flymake-start)
        (let ((minibuffer-setup-hook nil))
          (goto-char 3)
          (expect (link-suggestions-prefill-a #'link-suggestions-tests--prompt)
                  :to-equal '(""))
          (goto-char 18)
          (expect (link-suggestions-prefill-a #'link-suggestions-tests--prompt)
                  :to-equal '(""))
          (let ((transient-mark-mode t))
            (set-mark 7)
            (goto-char 12)
            (activate-mark)
            (expect (link-suggestions-prefill-a #'link-suggestions-tests--prompt)
                    :to-equal '(""))))))))

(describe "link-suggestions-in-notes-h"
  (it "turns the mode on in files under the note directories only"
    (let* ((notes (file-name-as-directory (expand-file-name "notes" test-sandbox-dir)))
           (other (file-name-as-directory (expand-file-name "other" test-sandbox-dir)))
           (vulpea-db-sync-directories (list other notes))
           (calls nil))
      (make-directory notes t)
      (make-directory other t)
      (cl-letf (((symbol-function 'link-suggestions-mode)
                 (lambda (arg) (push (cons buffer-file-name arg) calls))))
        (with-temp-buffer
          (setq buffer-file-name (expand-file-name "daily/a.org" notes))
          (link-suggestions-in-notes-h)
          (setq buffer-file-name (expand-file-name "b.org" test-sandbox-dir))
          (link-suggestions-in-notes-h)
          (setq buffer-file-name nil)
          (link-suggestions-in-notes-h)))
      (expect calls :to-equal (list (cons (expand-file-name "daily/a.org" notes) 1)))))

  (it "falls back to the Org notes folder before vulpea is configured"
    (let ((vulpea-db-sync-directories nil)
          (org-default-folder "~/notes/"))
      (expect (link-suggestions--note-directories) :to-equal '("~/notes/")))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
