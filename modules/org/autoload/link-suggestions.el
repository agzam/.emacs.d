;;; modules/org/autoload/link-suggestions.el -*- lexical-binding: t; -*-
;; Underlines text in Org notes that names a Vulpea note.  The suggestions
;; are Flymake diagnostics; M-RET on one turns it into an id link.

(require 'flymake)
(require 'org)
(require 'org-element)

(defface link-suggestion
  ;; a tint, as links are underlined
  '((((class color) (background light)) :background "#eee6d5")
    (((class color) (background dark)) :background "#3c3a32")
    (t :inverse-video t))
  "Face for text that could link to a note."
  :group 'org)

(defvar-keymap link-suggestion-map
  :doc "Keymap active on a link suggestion."
  "M-RET" #'accept-link-suggestion
  "M-<return>" #'accept-link-suggestion)

(put 'link-suggestion-mention 'flymake-category 'flymake-note)
(put 'link-suggestion-mention 'flymake-type-name "link")
;; Evil binds <M-return> in normal state, and an overlay keymap
;; outranks evil's maps.
(put 'link-suggestion-mention 'flymake-overlay-control
     `((face . link-suggestion)
       (keymap . ,link-suggestion-map)
       (before-string . nil)))

(defvar link-suggestions-slice-size 4000
  "Characters a check scans before it lets Emacs handle input.")

(defconst link-suggestions--prose-types
  '(paragraph headline inlinetask item table-cell verse-block
    bold italic underline strike-through)
  "Org element and object types whose text can mention a note.")

(defvar link-suggestions--notes nil
  "Hash table from a file to the (ID TITLE . ALIASES) of the notes in it.")

(defvar link-suggestions--trie nil
  "Hash table from the folded first word of a note name to a trie node.
A node is (ENTRIES . CHILDREN).  ENTRIES lists (NAME . IDS), longest NAME
first; CHILDREN is an alist from the next folded word to a node.")

(defvar link-suggestions--titles nil
  "Hash table from a note id to its (TITLE . FILE).")

(defvar link-suggestions--generation 0
  "Count of the rebuilds of `link-suggestions--trie'.")

(defvar link-suggestions--stale-files nil
  "Files whose notes changed since their names were read.")

(defvar link-suggestions--update-timer nil
  "Idle timer that rereads `link-suggestions--stale-files'.")

(defvar-local link-suggestions--checked-generation nil
  "The `link-suggestions--generation' this buffer was last checked with.")

(defvar-local link-suggestions--run nil
  "The unfinished check of this buffer: (TIMER START END).
START and END are markers around the text it has yet to scan.")

;;; Note names

(defun link-suggestions--ignored-p (properties)
  "Return non-nil when PROPERTIES, a note's JSON, opt it out of mentions."
  (let ((key (upcase vulpea-mentions-ignore-property-key)))
    (and (string-search key properties)
         (equal vulpea-mentions-ignore-property-value
                (alist-get (intern key)
                           (json-parse-string properties :object-type 'alist))))))

(defun link-suggestions--read-notes (&optional file)
  "Return (FILE ID TITLE . ALIASES) for the notes in FILE, or for all notes.
Notes that opt out of mention detection are left out.  Raw rows allocate
a tenth of what `vulpea-db-query' does to build whole notes."
  (require 'vulpea)
  (require 'vulpea-mentions)
  (thread-last
    (if file
        (emacsql (vulpea-db) [:select [path id title aliases properties] :from notes
                              :where (= path $s1)]
                 file)
      (emacsql (vulpea-db) [:select [path id title aliases properties] :from notes]))
    (seq-remove (lambda (row) (link-suggestions--ignored-p (nth 4 row))))
    (mapcar (pcase-lambda (`(,path ,id ,title ,aliases ,_properties))
              (cons path
                    (cons id
                          (thread-last
                            (if (member aliases '(nil "null"))
                                nil
                              (json-parse-string aliases :array-type 'list))
                            (cons title)
                            (seq-filter #'stringp)
                            (mapcar #'string-trim))))))))

(defun link-suggestions--group (notes)
  "Return a hash table from file to the (ID TITLE . ALIASES) of NOTES in it.
NOTES are (FILE ID TITLE . ALIASES) lists."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (group (seq-group-by #'car notes) table)
      (puthash (car group) (sort (mapcar #'cdr (cdr group)) :key #'car) table))))

(defun link-suggestions--ticket-key (title)
  "Return the ticket key, such as SAC-32788, that TITLE starts with, if any."
  (let ((case-fold-search nil))
    (when (string-match "\\`\\([A-Z][A-Z0-9]+-[0-9]+\\)\\(?:[^[:alnum:]-]\\|\\'\\)"
                        title)
      (match-string 1 title))))

(defun link-suggestions--names (note)
  "Return the names of NOTE, an (ID TITLE . ALIASES) list.
They are its title, its aliases and the ticket key its title starts with."
  (seq-uniq (append (cdr note)
                    (ensure-list (link-suggestions--ticket-key (cadr note))))))

(defun link-suggestions--name-p (name)
  "Return non-nil when NAME can be looked for in text.
It needs three characters or more, a letter or digit first, one line."
  (and (<= 3 (length name))
       (string-match-p "\\`[[:alnum:]]" name)
       (not (string-search "\n" name))))

(defun link-suggestions--multi-word-p (name)
  "Return non-nil when NAME has more than one run of letters and digits."
  (string-match-p "[[:alnum:]][^[:alnum:]]+[[:alnum:]]" name))

(defun link-suggestions--same-name-p (a b)
  "Return non-nil when names A and B match the same text."
  (if (link-suggestions--multi-word-p a)
      (string-equal-ignore-case a b)
    (string= a b)))

(defun link-suggestions--child (node word)
  "Return the child of NODE for WORD, adding an empty one if it has none."
  (or (cdr (assoc word (cdr node)))
      (let ((child (list nil)))
        (setcdr node (cons (cons word child) (cdr node)))
        child)))

(defun link-suggestions--descend (node words)
  "Return the node WORDS lead to from NODE, adding the nodes it lacks."
  (if words
      (link-suggestions--descend (link-suggestions--child node (car words))
                                 (cdr words))
    node))

(defun link-suggestions--add (trie name id)
  "Add NAME of note ID to TRIE."
  (let* ((words (split-string (downcase name) "[^[:alnum:]]+" t))
         (node (link-suggestions--descend
                (or (gethash (car words) trie)
                    (puthash (car words) (list nil) trie))
                (cdr words)))
         (entry (assoc name (car node) #'link-suggestions--same-name-p)))
    (cond ((null entry) (setcar node (cons (list name id) (car node))))
          ((not (member id (cdr entry))) (setcdr entry (cons id (cdr entry)))))))

(defun link-suggestions--sort-node (node)
  "Order the entries of NODE and of the nodes below it longest name first."
  ;; most nodes hold one entry or none, and `sort' allocates even for those
  (when (cdar node)
    (setcar node (sort (car node) :key (lambda (entry) (length (car entry)))
                       :reverse t)))
  (dolist (child (cdr node))
    (link-suggestions--sort-node (cdr child))))

(defun link-suggestions--rebuild ()
  "Rebuild the name trie and the title table from the notes read."
  (let ((trie (make-hash-table :test #'equal))
        (titles (make-hash-table :test #'equal)))
    (maphash (lambda (file notes)
               (dolist (note notes)
                 (puthash (car note) (cons (cadr note) file) titles)
                 (dolist (name (link-suggestions--names note))
                   (when (link-suggestions--name-p name)
                     (link-suggestions--add trie name (car note))))))
             link-suggestions--notes)
    (maphash (lambda (_word node) (link-suggestions--sort-node node)) trie)
    (setq link-suggestions--trie trie
          link-suggestions--titles titles
          link-suggestions--generation (1+ link-suggestions--generation))))

(defun link-suggestions--ensure-dictionary ()
  "Read the note names from Vulpea unless they are read."
  (unless link-suggestions--notes
    (setq link-suggestions--notes
          (link-suggestions--group (link-suggestions--read-notes)))
    (link-suggestions--rebuild)
    (add-hook 'vulpea-db-updated-functions #'link-suggestions--db-updated-h)))

(defun link-suggestions--reread (file)
  "Reread the note names of FILE; return non-nil when they changed."
  (let ((notes (sort (mapcar #'cdr (link-suggestions--read-notes file))
                     :key #'car)))
    (unless (equal notes (gethash file link-suggestions--notes))
      (if notes
          (puthash file notes link-suggestions--notes)
        (remhash file link-suggestions--notes))
      t)))

(defun link-suggestions--recheck ()
  "Start a check in every buffer of `link-suggestions-mode'."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when link-suggestions-mode
        (flymake-start t)))))

(defun link-suggestions--update ()
  "Reread the names of the stale files; recheck the buffers if any changed.
Past 50 files one query of every note is cheaper than one per file."
  (let ((files link-suggestions--stale-files))
    (setq link-suggestions--stale-files nil
          link-suggestions--update-timer nil)
    (when (if (< 50 (length files))
              (progn
                (setq link-suggestions--notes
                      (link-suggestions--group (link-suggestions--read-notes)))
                t)
            (seq-reduce (lambda (changed file)
                          (or (link-suggestions--reread file) changed))
                        files nil))
      (link-suggestions--rebuild)
      (link-suggestions--recheck))))

(defun link-suggestions--db-updated-h (file _count)
  "Queue FILE, whose notes changed in the Vulpea database, for a reread."
  (cl-pushnew file link-suggestions--stale-files :test #'equal)
  (unless link-suggestions--update-timer
    (setq link-suggestions--update-timer
          (run-with-idle-timer 1 nil #'link-suggestions--update))))

;;; Matching

(defun link-suggestions--next-word (pos)
  "Return (WORD . END) for the next run of letters and digits after POS.
WORD is case-folded.  The run has to be on the line of POS."
  (save-excursion
    (goto-char pos)
    (when (re-search-forward "[[:alnum:]]+" (line-end-position) t)
      (cons (downcase (match-string-no-properties 0)) (match-end 0)))))

(defun link-suggestions--name-at-p (name pos)
  "Return non-nil when NAME is the text at POS, with no letter or digit after.
A one-word NAME has to match in its own case."
  (let ((end (+ pos (length name))))
    (and (<= end (point-max))
         (not (save-excursion (goto-char end) (looking-at-p "[[:alnum:]]")))
         (eq t (compare-strings name nil nil
                                (buffer-substring-no-properties pos end) nil nil
                                (link-suggestions--multi-word-p name))))))

(defun link-suggestions--longest (node pos end)
  "Return (END . IDS) for the longest name at POS found from NODE down.
END is where the word that led to NODE ends."
  (or (when-let* ((children (cdr node))
                  (next (link-suggestions--next-word end))
                  (child (cdr (assoc (car next) children))))
        (link-suggestions--longest child pos (cdr next)))
      (when-let* ((entry (assoc pos (car node) #'link-suggestions--name-at-p)))
        (cons (+ pos (length (car entry))) (cdr entry)))))

(defun link-suggestions--in-title-p (pos)
  "Return non-nil when POS is in the title of the heading on its line."
  (save-excursion
    (goto-char pos)
    (forward-line 0)
    (let ((case-fold-search nil))
      (and (looking-at org-complex-heading-regexp)
           (match-beginning 4)
           (<= (match-beginning 4) pos)
           (< pos (match-end 4))))))

(defun link-suggestions--state-line-p (pos)
  "Return non-nil when POS is on a line that logs a change of todo state."
  (save-excursion
    (goto-char pos)
    (forward-line 0)
    (looking-at-p "[ \t]*- State \"")))

(defun link-suggestions--prose-p (context pos)
  "Return non-nil when POS, whose Org CONTEXT is given, is prose.
A heading is prose in its title only; nothing in a link or a line
that logs a todo state change is."
  (and (memq (org-element-type context) link-suggestions--prose-types)
       (not (org-element-lineage context '(link)))
       (or (not (memq (org-element-type context) '(headline inlinetask)))
           (link-suggestions--in-title-p pos))
       (not (link-suggestions--state-line-p pos))))

(defun link-suggestions--targets (pos ids)
  "Return the notes among IDS that a mention at POS may link to.
None when POS is not prose; never a note the mention sits in."
  (save-excursion
    (goto-char pos)
    (let ((context (org-element-context)))
      (when (link-suggestions--prose-p context pos)
        (seq-difference ids (seq-keep (lambda (node) (org-element-property :ID node))
                                      (org-element-lineage context nil t)))))))

(defun link-suggestions--scan (beg end)
  "Return (BEG END IDS) for each mention of a note name from BEG to END.
BEG and END are line boundaries, so no word straddles them."
  (save-excursion
    (goto-char beg)
    (let ((found nil))
      ;; walks buffer text: there is no sequence to map over
      (while (re-search-forward "[[:alnum:]]+" end t)
        (when-let* ((node (gethash (downcase (match-string-no-properties 0))
                                   link-suggestions--trie))
                    (pos (match-beginning 0))
                    (match (link-suggestions--longest node pos (match-end 0))))
          (when-let* ((ids (link-suggestions--targets pos (cdr match))))
            (push (list pos (car match) ids) found))
          ;; the words of a name are no mentions of their own
          (goto-char (car match))))
      (nreverse found))))

;;; Flymake

(defun link-suggestions--label (id)
  "Return the title of note ID with the name of its file."
  (pcase-let ((`(,title . ,file) (gethash id link-suggestions--titles)))
    (if file
        (format "%s (%s)" title (file-name-nondirectory file))
      id)))

(defun link-suggestions--labels (ids)
  "Return a label for each of the notes IDS, no two alike.
A label is the title and file; when two of those match, all get the id."
  (let ((plain (mapcar #'link-suggestions--label ids)))
    (if (equal plain (seq-uniq plain))
        plain
      (cl-mapcar (lambda (label id) (format "%s %s" label id)) plain ids))))

(defun link-suggestions--message (ids)
  "Return the text of a suggestion to link to one of the notes IDS."
  (concat "Link to "
          (if (cdr ids)
              (string-join (link-suggestions--labels ids) ", ")
            (or (car (gethash (car ids) link-suggestions--titles)) (car ids)))))

(defun link-suggestions--diagnostics (beg end)
  "Return a Flymake diagnostic for each suggestion from BEG to END."
  (mapcar (pcase-lambda (`(,pos ,match-end ,ids))
            (flymake-make-diagnostic (current-buffer) pos match-end
                                     'link-suggestion-mention
                                     (link-suggestions--message ids) ids))
          (link-suggestions--scan beg end)))

(defun link-suggestions--release (&rest markers)
  "Point MARKERS nowhere."
  (mapc (lambda (marker) (set-marker marker nil)) markers))

(defun link-suggestions--cancel ()
  "Stop the unfinished check of this buffer.
Return the (BEG . END) of the text it had yet to scan, if any."
  (when-let* ((run link-suggestions--run))
    (setq link-suggestions--run nil)
    (pcase-let ((`(,timer ,start ,end) run))
      (cancel-timer timer)
      (prog1 (cons (marker-position start) (marker-position end))
        (link-suggestions--release start end)))))

(defun link-suggestions--clip (pos)
  "Return POS moved into the accessible part of the buffer."
  (max (point-min) (min pos (point-max))))

(defun link-suggestions--lines (beg end)
  "Return (BEG . END) widened to whole lines, plus one line on either side.
Org emphasis can span a line break, so an edit can change its neighbors."
  (save-excursion
    (cons (progn (goto-char (link-suggestions--clip beg)) (forward-line -1) (point))
          (progn (goto-char (link-suggestions--clip end)) (forward-line 1)
                 (line-end-position)))))

(defun link-suggestions--changed-region (args)
  "Return the (BEG . END) Flymake's ARGS report as changed, if any.
Recorded positions go stale when later edits insert text before them,
so the end moves out by all the text inserted."
  (when-let* ((beg (plist-get args :changes-start)))
    (cons beg (+ (plist-get args :changes-end)
                 (seq-reduce (lambda (sum change) (+ sum (- (cadr change) (car change))))
                             (plist-get args :recent-changes) 0)))))

(defun link-suggestions--check-region (args pending)
  "Return the (BEG . END) of the text a check covers.
ARGS are Flymake's; PENDING is what an interrupted check left unscanned.
New note names or no record of changes mean the whole buffer."
  (if-let* (((eql link-suggestions--checked-generation link-suggestions--generation))
            (changed (link-suggestions--changed-region args)))
      (if pending
          (link-suggestions--lines (min (car changed) (car pending))
                                   (max (cdr changed) (cdr pending)))
        (link-suggestions--lines (car changed) (cdr changed)))
    (cons (point-min) (point-max))))

(defun link-suggestions--step (buffer report-fn start end)
  "Report the suggestions in BUFFER from marker START to END via REPORT-FN.
One call scans `link-suggestions-slice-size' characters, up to a line
end, and leaves the rest to a timer so input is not kept waiting."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq link-suggestions--run nil)
      (if (not (and flymake-mode link-suggestions-mode))
          (link-suggestions--release start end)
        (save-match-data
          (save-restriction
            (widen)
            (let* ((from (marker-position start))
                   (to (min (marker-position end)
                            (save-excursion
                              (goto-char (min (marker-position end)
                                              (+ from link-suggestions-slice-size)))
                              (line-end-position)))))
              (funcall report-fn (link-suggestions--diagnostics from to)
                       :region (cons from to))
              (if (< to end)
                  (progn
                    (set-marker start to)
                    (setq link-suggestions--run
                          (list (run-at-time 0 nil #'link-suggestions--step
                                             buffer report-fn start end)
                                start end)))
                (link-suggestions--release start end)))))))))

(defun link-suggestions-backend (report-fn &rest args)
  "Flymake backend: report via REPORT-FN text that names a Vulpea note.
ARGS carry the changes Flymake saw since the last check."
  (link-suggestions--ensure-dictionary)
  (save-restriction
    (widen)
    (let ((region (link-suggestions--check-region args (link-suggestions--cancel))))
      (setq link-suggestions--checked-generation link-suggestions--generation)
      (link-suggestions--step (current-buffer) report-fn
                              (copy-marker (car region))
                              (copy-marker (cdr region) t)))))

;; It reads the buffer and runs nothing from it, so untrusted notes are fine.
(function-put 'link-suggestions-backend 'flymake-always-safe t)

;;; Linking

(defun link-suggestions--at (pos)
  "Return (BEG END IDS) for the mention of a note name at POS, if any.
It scans the line again: a diagnostic keeps the positions of its check."
  (link-suggestions--ensure-dictionary)
  (save-excursion
    (goto-char pos)
    (seq-find (pcase-lambda (`(,beg ,end ,_ids)) (and (<= beg pos) (< pos end)))
              (link-suggestions--scan (line-beginning-position)
                                      (line-end-position)))))

(defun link-suggestions--choose (ids)
  "Return one of IDS, asking which when there are several."
  (if-let* ((choices (and (cdr ids)
                          (cl-mapcar #'cons (link-suggestions--labels ids) ids))))
      (cdr (assoc (completing-read "Link to: " choices nil t) choices))
    (car ids)))

(defun link-suggestions--link (beg end id)
  "Replace the text from BEG to END with a link to note ID that shows it."
  (let ((text (buffer-substring-no-properties beg end)))
    (goto-char beg)
    (delete-region beg end)
    (insert (org-link-make-string (concat "id:" id) text))))

;;;###autoload
(defun accept-link-suggestion ()
  "Turn the link suggestion at point into an id link."
  (interactive)
  (pcase-let ((`(,beg ,end ,ids) (or (link-suggestions--at (point))
                                     (user-error "No link suggestion at point"))))
    (link-suggestions--link beg end (link-suggestions--choose ids))))

;;;###autoload
(define-minor-mode link-suggestions-mode
  "Underline text that names a Vulpea note; M-RET on it makes the link."
  :lighter nil
  (link-suggestions--cancel)
  (setq link-suggestions--checked-generation nil)
  (if link-suggestions-mode
      (progn
        (add-hook 'flymake-diagnostic-functions #'link-suggestions-backend nil t)
        ;; edits and new note names start every check it needs
        (setq-local flymake-start-on-save-buffer nil)
        (flymake-mode 1))
    (remove-hook 'flymake-diagnostic-functions #'link-suggestions-backend t)
    (kill-local-variable 'flymake-start-on-save-buffer)
    (when flymake-mode
      (if flymake-diagnostic-functions
          (flymake-start)
        (flymake-mode -1)))))

(defun link-suggestions--text-at (pos)
  "Return the text of the link suggestion shown at POS, if any."
  (when-let* ((ov (seq-find (lambda (ov)
                              (when-let* ((diag (overlay-get ov 'flymake-diagnostic)))
                                (eq (flymake-diagnostic-type diag)
                                    'link-suggestion-mention)))
                            (overlays-at pos))))
    (buffer-substring-no-properties (overlay-start ov) (overlay-end ov))))

;;;###autoload
(defun link-suggestions-prefill-a (fn &rest args)
  "Call FN with ARGS, typing the link suggestion at point into its prompt.
FN is `vulpea-find', which starts from an active region on its own."
  (if-let* (((not (region-active-p)))
            (text (link-suggestions--text-at (point))))
      (minibuffer-with-setup-hook (lambda () (insert text))
        (apply fn args))
    (apply fn args)))

(defun link-suggestions--note-directories ()
  "Return the directories Vulpea indexes."
  (or (bound-and-true-p vulpea-db-sync-directories)
      (and (boundp 'org-default-folder) (list org-default-folder))))

;;;###autoload
(defun link-suggestions-in-notes-h ()
  "Turn on `link-suggestions-mode' in a file under the Vulpea directories."
  (when-let* ((file buffer-file-name)
              ((seq-some (lambda (dir) (file-in-directory-p file dir))
                         (link-suggestions--note-directories))))
    (link-suggestions-mode 1)))

;; Autoload files load as source.  These run for every word of a buffer
;; and every note name, and interpreted they allocate two to six times
;; as much.
(require 'bytecomp)
(let ((byte-compile-warnings nil))
  (mapc #'byte-compile
        '(link-suggestions--scan link-suggestions--longest
          link-suggestions--next-word link-suggestions--name-at-p
          link-suggestions--multi-word-p link-suggestions--targets
          link-suggestions--prose-p link-suggestions--in-title-p
          link-suggestions--state-line-p
          link-suggestions--rebuild link-suggestions--add
          link-suggestions--descend link-suggestions--child
          link-suggestions--same-name-p link-suggestions--name-p
          link-suggestions--names link-suggestions--ticket-key
          link-suggestions--sort-node)))
