;;; modules/org/autoload/journal.el -*- lexical-binding: t; -*-

(defvar vulpea-journal-tag)

(defvar vulpea-journal--type 'work
  "Active journal type: `work' or `personal'.
Set by journal commands, read by the dynamic template function.")

(defvar-local vulpea-journal--buffer-type nil
  "Buffer-local journal type, set when visiting a journal note.
Takes precedence over `vulpea-journal--type' in the template function.")

;;;###autoload
(defun vulpea-journal--detect-buffer-type ()
  "Detect journal type from current buffer's filetags.
Returns `work', `personal', or nil if not a journal buffer."
  (when-let* ((file (buffer-file-name))
              (_ (string-match-p "/daily/" file)))
    (let ((tags (save-excursion
                  (goto-char (point-min))
                  (when (re-search-forward "^#\\+filetags:.*" nil t)
                    (match-string 0)))))
      (cond
       ((and tags (string-match-p "work-notes" tags)) 'work)
       ((and tags (string-match-p "personal-notes" tags)) 'personal)))))

;;;###autoload
(defun vulpea-journal--type-from-note (note)
  "Derive journal type from NOTE's tags.
Returns `work', `personal', or nil."
  (when (vulpea-note-p note)
    (let ((tags (vulpea-note-tags note)))
      (cond
       ((member "work-notes" tags) 'work)
       ((member "personal-notes" tags) 'personal)))))

;;;###autoload
(defun journal-template (_date)
  "Dynamic template function for `vulpea-journal-default-template'.
Dispatches to work or personal config based on the active journal type."
  (pcase (or vulpea-journal--buffer-type vulpea-journal--type)
    ('work
     (list :file-name "daily/%Y-%m-work-notes.org"
           :title "%B %Y work notes"
           :tags '("work-notes")
           :entry-level 1
           :entry-title "%Y-%m-%d %A"
           :head "#+startup: show2levels"))
    ('personal
     (list :file-name "daily/%Y-%m-journal.org"
           :title "%B %Y personal notes"
           :tags '("personal-notes")
           :entry-level 1
           :entry-title "%Y-%m-%d %A"
           :head "#+startup: show2levels"))))

;;;###autoload
(defun journal-tag (type)
  "Tag of the notes in the TYPE journal."
  (let ((vulpea-journal--buffer-type type))
    (car (plist-get (journal-template nil) :tags))))

;;;###autoload
(defun journal-context-type ()
  "Journal type of the current buffer or sidebar note, else the active type."
  (or vulpea-journal--buffer-type
      (vulpea-journal--detect-buffer-type)
      (and (boundp 'vulpea-ui--current-note)
           (vulpea-journal--type-from-note vulpea-ui--current-note))
      vulpea-journal--type))

;;;###autoload
(defun open-journal (type &optional date)
  "Open journal of TYPE for DATE.
TYPE is `work' or `personal'.  When DATE is nil, opens today.

Unlike `vulpea-journal', this does not auto-open the sidebar.
If the sidebar is already visible, it gets refreshed."
  (interactive)
  (let* ((vulpea-journal--type type)
         (vulpea-journal--buffer-type type)
         (date (or date (current-time)))
         (note (vulpea-journal-note date)))
    (vulpea-visit note)
    (vulpea-journal--set-active-date date)
    (setq-local vulpea-journal--buffer-type type)
    ;; refresh sidebar only if already visible, never force-open
    (when (vulpea-ui--sidebar-visible-p)
      (vulpea-ui-sidebar-refresh))))

;;;###autoload
(defun open-journal-date (type)
  "Prompt for a date and open the TYPE journal for it.
Like `vulpea-journal-date', the calendar marks the TYPE journal entries."
  ;; vulpea-journal loads through the :after gates of the org config, and
  ;; it has to load before the let binds its tag
  (require 'vulpea)
  (let* ((vulpea-journal--buffer-type type)
         (vulpea-journal-tag (journal-tag type)))
    (open-journal type (vulpea-journal--read-date
                        (format "Journal date (%s): " type)))))
