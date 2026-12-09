;;; tests/org/journal-tests.el --- org/autoload/journal.el specs -*- lexical-binding: t; -*-
;; vulpea is not installed in the batch tier: its struct accessors and
;; the visit/sidebar calls are stubbed.

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'spec-test)
(require 'test-check)
(require 'iso8601)
(require 'calendar)

(load-module-file "modules/org/autoload/journal.el")

;; vulpea-journal is not installed in the batch tier
(defvar vulpea-journal-tag "journal")
(defvar vulpea-ui--current-note)

;; the template plist vulpea-journal reads
(s/def :journal/file-name (lambda (%) (and (stringp %) (string-prefix-p "daily/" %)
                                           (string-suffix-p ".org" %))))
(s/def :journal/title stringp)
(s/def :journal/tags (s/coll-of stringp :min-count 1))
(s/def :journal/entry-level (s/int-in 1 9))
(s/def :journal/entry-title stringp)
(s/def :journal/head stringp)
(s/def :journal/template
  (s/keys :req-un [:journal/file-name :journal/title :journal/tags
                   :journal/entry-level :journal/entry-title :journal/head]))

(defconst journal-tests--date-gen
  (gen/fmap (lambda (ymd) (encode-time (list 0 0 12 (aref ymd 2) (aref ymd 1) (aref ymd 0))))
            (gen/tuple (gen/choose 1990 2090) (gen/choose 1 12) (gen/choose 1 28)))
  "Noon on a day of any month, so no time zone shifts the date.")

(describe "journal-template"
  (it "gives each type a complete template"
    (dolist (type '(work personal))
      (let ((vulpea-journal--type type))
        (expect (journal-template nil) :to-conform-to :journal/template))))

  (it "spells out each type's whole template"
    (let ((vulpea-journal--type 'work))
      (expect (journal-template nil)
              :to-equal '(:file-name "daily/%Y-%m-work-notes.org"
                          :title "%B %Y work notes" :tags ("work-notes")
                          :entry-level 1 :entry-title "%Y-%m-%d %A"
                          :head "#+startup: show2levels")))
    (let ((vulpea-journal--type 'personal))
      (expect (journal-template nil)
              :to-equal '(:file-name "daily/%Y-%m-journal.org"
                          :title "%B %Y personal notes" :tags ("personal-notes")
                          :entry-level 1 :entry-title "%Y-%m-%d %A"
                          :head "#+startup: show2levels"))))

  (it "returns nil for an unknown type"
    (let ((vulpea-journal--type 'other))
      (expect (journal-template nil) :to-be nil)))

  (it "names one monthly file and one dated entry per day"
    (tc/checking "template dates" (:num-tests 60)
        [time journal-tests--date-gen
         type (gen/elements '(work personal))]
      (let* ((vulpea-journal--type type)
             (system-time-locale "C")
             (tpl (journal-template nil))
             (decoded (decode-time time))
             (file (format-time-string (plist-get tpl :file-name) time))
             (entry (format-time-string (plist-get tpl :entry-title) time))
             (parsed (iso8601-parse-date (substring entry 0 10))))
        (expect (string-match "\\`daily/\\([0-9]\\{4\\}\\)-\\([0-9]\\{2\\}\\)-" file)
                :to-equal 0)
        (expect (list (string-to-number (match-string 1 file))
                      (string-to-number (match-string 2 file)))
                :to-equal (list (decoded-time-year decoded) (decoded-time-month decoded)))
        (expect (list (decoded-time-year parsed) (decoded-time-month parsed)
                      (decoded-time-day parsed))
                :to-equal (list (decoded-time-year decoded) (decoded-time-month decoded)
                                (decoded-time-day decoded)))
        (expect (substring entry 11)
                :to-equal (calendar-day-name
                           (list (decoded-time-month decoded) (decoded-time-day decoded)
                                 (decoded-time-year decoded)))))))

  (it "dispatches on the global type"
    (let ((vulpea-journal--type 'work))
      (let ((tpl (journal-template nil)))
        (expect (plist-get tpl :tags) :to-equal '("work-notes"))
        (expect (plist-get tpl :file-name) :to-match "work-notes")))
    (let ((vulpea-journal--type 'personal))
      (expect (plist-get (journal-template nil) :tags)
              :to-equal '("personal-notes"))))
  (it "prefers the buffer-local type over the global"
    (let ((vulpea-journal--type 'work))
      (with-temp-buffer
        (setq-local vulpea-journal--buffer-type 'personal)
        (expect (plist-get (journal-template nil) :tags)
                :to-equal '("personal-notes"))))))

(describe "vulpea-journal--detect-buffer-type"
  (it "detects work journals from filetags under daily/"
    (with-temp-buffer
      (insert "#+filetags: :work-notes:\n")
      (cl-letf (((symbol-function 'buffer-file-name)
                 (lambda (&optional _) "/home/u/org/daily/2026-07-work-notes.org")))
        (expect (vulpea-journal--detect-buffer-type) :to-be 'work))))
  (it "detects personal journals"
    (with-temp-buffer
      (insert "#+filetags: :personal-notes:\n")
      (cl-letf (((symbol-function 'buffer-file-name)
                 (lambda (&optional _) "/home/u/org/daily/2026-07-journal.org")))
        (expect (vulpea-journal--detect-buffer-type) :to-be 'personal))))
  (it "ignores org files outside daily/"
    (with-temp-buffer
      (insert "#+filetags: :work-notes:\n")
      (cl-letf (((symbol-function 'buffer-file-name)
                 (lambda (&optional _) "/home/u/org/notes.org")))
        (expect (vulpea-journal--detect-buffer-type) :to-be nil))))
  (it "ignores buffers without a file"
    (with-temp-buffer
      (expect (vulpea-journal--detect-buffer-type) :to-be nil)))

  (it "reads the filetags line wherever point is"
    (with-temp-buffer
      (insert "#+title: x\n#+filetags: :personal-notes:\n\n* entry\nwork-notes\n")
      (cl-letf (((symbol-function 'buffer-file-name)
                 (lambda (&optional _) "/home/u/org/daily/2026-07-journal.org")))
        (expect (vulpea-journal--detect-buffer-type) :to-be 'personal)
        (goto-char (point-min))
        (expect (vulpea-journal--detect-buffer-type) :to-be 'personal))))

  (it "returns nil for a daily file without filetags or journal tags"
    (cl-letf (((symbol-function 'buffer-file-name)
               (lambda (&optional _) "/home/u/org/daily/2026-07-misc.org")))
      (with-temp-buffer
        (insert "* work-notes and personal-notes in the body\n")
        (expect (vulpea-journal--detect-buffer-type) :to-be nil))
      (with-temp-buffer
        (insert "#+filetags: :misc:\n")
        (expect (vulpea-journal--detect-buffer-type) :to-be nil)))))

(describe "vulpea-journal--type-from-note"
  (it "derives the type from a note's tags"
    (cl-letf (((symbol-function 'vulpea-note-p) #'consp)
              ((symbol-function 'vulpea-note-tags) #'cdr))
      (expect (vulpea-journal--type-from-note '(n "x" "work-notes")) :to-be 'work)
      (expect (vulpea-journal--type-from-note '(n "personal-notes")) :to-be 'personal)
      (expect (vulpea-journal--type-from-note '(n "work-notes" "personal-notes"))
              :to-be 'work)
      (expect (vulpea-journal--type-from-note '(n "x")) :to-be nil)
      (expect (vulpea-journal--type-from-note '(n)) :to-be nil)))
  (it "returns nil for anything that is not a note"
    (cl-letf (((symbol-function 'vulpea-note-p) #'consp)
              ((symbol-function 'vulpea-note-tags)
               (lambda (_) '("work-notes"))))
      (expect (vulpea-journal--type-from-note 'note) :to-be nil))))

(describe "journal-tag"
  (it "names the tag of each journal's notes"
    (expect (journal-tag 'work) :to-equal "work-notes")
    (expect (journal-tag 'personal) :to-equal "personal-notes")))

(describe "journal-context-type"
  (it "prefers the buffer's own type"
    (let ((vulpea-journal--type 'work))
      (with-temp-buffer
        (setq-local vulpea-journal--buffer-type 'personal)
        (expect (journal-context-type) :to-be 'personal))))
  (it "detects the type of a journal buffer"
    (let ((vulpea-journal--type 'personal))
      (with-temp-buffer
        (cl-letf (((symbol-function 'vulpea-journal--detect-buffer-type)
                   (lambda () 'work)))
          (expect (journal-context-type) :to-be 'work)))))
  (it "takes the type of the sidebar's note"
    (defvar vulpea-ui--current-note)
    (let ((vulpea-journal--type 'work)
          (vulpea-ui--current-note 'note))
      (with-temp-buffer
        (cl-letf (((symbol-function 'vulpea-journal--type-from-note)
                   (lambda (note) (and (eq note 'note) 'personal))))
          (expect (journal-context-type) :to-be 'personal)))))
  (it "falls back to the active type"
    (let ((vulpea-journal--type 'personal))
      (with-temp-buffer
        (expect (journal-context-type) :to-be 'personal))))
  (it "falls back to the active type when the sidebar's note has no journal tag"
    (let ((vulpea-journal--type 'work)
          (vulpea-ui--current-note 'note))
      (with-temp-buffer
        (cl-letf (((symbol-function 'vulpea-journal--type-from-note) #'ignore))
          (expect (journal-context-type) :to-be 'work))))))

(defvar journal-tests--sidebar nil
  "Whether the stubbed vulpea sidebar is visible.")

(describe "open-journal"
  (defun journal-tests--open (type date)
    "Run `open-journal' on TYPE and DATE with vulpea stubbed; return the calls."
    (let ((calls nil)
          (target (generate-new-buffer " *journal-tests*")))
      (unwind-protect
          (cl-letf (((symbol-function 'vulpea-journal-note)
                     (lambda (d)
                       (push (list :note d vulpea-journal--type vulpea-journal--buffer-type)
                             calls)
                       'the-note))
                    ((symbol-function 'vulpea-visit)
                     (lambda (note) (push (list :visit note) calls) (set-buffer target)))
                    ((symbol-function 'vulpea-journal--set-active-date)
                     (lambda (d) (push (list :date d) calls)))
                    ((symbol-function 'vulpea-ui--sidebar-visible-p)
                     (lambda () (push (list :visible?) calls) journal-tests--sidebar))
                    ((symbol-function 'vulpea-ui-sidebar-refresh)
                     (lambda () (push (list :refresh) calls))))
            (with-temp-buffer
              (open-journal type date))
            (cons (buffer-local-value 'vulpea-journal--buffer-type target)
                  (nreverse calls)))
        (kill-buffer target))))

  (it "visits the TYPE note for DATE and marks the buffer with TYPE"
    (let ((journal-tests--sidebar nil)
          (vulpea-journal--type 'work))
      (expect (journal-tests--open 'personal 'day)
              :to-equal '(personal (:note day personal personal) (:visit the-note)
                                   (:date day) (:visible?)))
      (expect vulpea-journal--type :to-be 'work)))

  (it "refreshes a visible sidebar"
    (let ((journal-tests--sidebar t))
      (expect (last (journal-tests--open 'work 'day) 2)
              :to-equal '((:visible?) (:refresh)))))

  (it "opens today without a date"
    (let* ((journal-tests--sidebar nil)
           (before (current-time))
           (date (nth 1 (nth 1 (journal-tests--open 'work nil)))))
      (expect (time-less-p date before) :to-be nil)
      (expect (time-less-p (current-time) date) :to-be nil))))

(describe "open-journal-date"
  (it "reads the date while the TYPE journal tag is in effect"
    (let (tags opened)
      (with-fake-feature 'vulpea
        (cl-letf (((symbol-function 'vulpea-journal--read-date)
                   (lambda (_prompt) (push vulpea-journal-tag tags) 'picked))
                  ((symbol-function 'open-journal)
                   (lambda (&rest args) (push args opened))))
          (with-temp-buffer
            ;; a work journal buffer must not lend its type to the prompt
            (setq-local vulpea-journal--buffer-type 'work)
            (open-journal-date 'personal)
            (open-journal-date 'work))))
      (expect (nreverse tags) :to-equal '("personal-notes" "work-notes"))
      (expect (nreverse opened) :to-equal '((personal picked) (work picked)))
      (expect vulpea-journal-tag :to-equal "journal")))

  (it "loads vulpea and prompts with the journal type"
    (let (required prompt)
      (cl-letf* ((real-require (symbol-function 'require))
                 ((symbol-function 'require)
                  (lambda (feature &rest args)
                    (push feature required)
                    (unless (eq feature 'vulpea) (apply real-require feature args))))
                 ((symbol-function 'vulpea-journal--read-date)
                  (lambda (p) (setq prompt p) 'picked))
                 ((symbol-function 'open-journal) #'ignore))
        (open-journal-date 'work))
      (expect required :to-contain 'vulpea)
      (expect prompt :to-equal "Journal date (work): "))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
