;;; modules/search/autoload/related.el -*- lexical-binding: t; -*-

;;; Items related to a Jira ticket, a pull request or a Slack thread

;; `find-related-items' runs `autopilot.bb related' and streams what it finds
;; into a buffer.  The links show their labels but keep their URLs, and a
;; note its file, as text, so embark offers the same actions on them as
;; anywhere else.

(require 'seq)
(require 'subr-x)

(defvar related-items-program "bb"
  "Program that runs `related-items-script'.")

(defvar related-items-script
  "~/.config/eca/death-contraptions/scripts/autopilot/autopilot.bb"
  "The autopilot script whose related subcommand walks from a seed.")

(defconst related-items--url-regexp
  (concat "\\`https://\\(?:github\\.com/[^/]+/[^/]+/\\(?:pull\\|issues\\|commit\\)/"
          "\\|[^/]+\\.slack\\.com/archives/\\)")
  "Match the URLs a walk can start from.")

(defconst related-items--sources
  '(("slack" . "Slack") ("github" . "GitHub") ("jira" . "Jira") ("notes" . "Notes"))
  "Sources in the order the buffer shows them, with their titles.")

;;; Seeds

(defun related-items--seed-at-point ()
  "The GitHub or Slack URL, or the Jira key, at point, or nil."
  (or (when-let* ((url (thing-at-point 'url t))
                  ((string-match-p related-items--url-regexp url)))
        url)
      (when-let* ((symbol (thing-at-point 'symbol t))
                  ((let ((case-fold-search nil))
                     (string-match "\\`[A-Z][A-Z0-9_]+-[0-9]+" symbol))))
        (match-string 0 symbol))))

(defun related-items--thread-seed ()
  "The permalink of the Slack thread in this buffer, or nil."
  (when (derived-mode-p 'slacko-thread-mode)
    (save-excursion
      (goto-char (point-min))
      ;; read as text: org parses #+SOURCE as a name for the next element
      (when (re-search-forward "^#\\+SOURCE: *\\(https://[^ \t\n]+\\)" nil t)
        (match-string-no-properties 1)))))

(defun related-items--seed (seed)
  "SEED as a walk starts from it: a Jira browse URL becomes its key.
A URL that no walk reads signals a `user-error'."
  (let ((case-fold-search nil))
    (cond ((string-match "\\`https?://[^/]+/browse/\\([A-Z][A-Z0-9_]+-[0-9]+\\)" seed)
           (match-string 1 seed))
          ((and (string-match-p "\\`[a-z][a-z0-9+.-]*://" seed)
                (not (string-match-p related-items--url-regexp seed)))
           (user-error "No walk starts from %s" seed))
          (t seed))))

(defun related-items--read-seed ()
  "Read a seed, the one at point or this thread's by default.
Embark answers the prompt with its target."
  (let ((default (or (related-items--seed-at-point) (related-items--thread-seed))))
    (read-string (format-prompt "Find related to" default) nil nil default)))

(defun related-items--command (seed)
  "The command that walks from SEED and prints one JSON event per line."
  (list related-items-program (expand-file-name related-items-script)
        "related" seed "--format" "jsonl"))

;;; Events

(defun related-items--split-lines (pending chunk)
  "Split PENDING followed by CHUNK into (LINES . REST).
LINES are the complete lines that are not empty, REST the text after
the last newline."
  (let ((parts (split-string (concat pending chunk) "\n")))
    (cons (seq-remove #'string-empty-p (butlast parts))
          (car (last parts)))))

(defun related-items--parse-line (line)
  "The event LINE holds, or a note event for a line that is not JSON."
  (condition-case nil
      (json-parse-string line :object-type 'plist :array-type 'list
                         :null-object nil :false-object nil)
    (json-error (list :event "note" :message line))))

(defun related-items--put (state &rest pairs)
  "A copy of plist STATE with the keys and values of PAIRS set."
  (seq-reduce (lambda (acc pair) (plist-put acc (car pair) (cadr pair)))
              (seq-partition pairs 2)
              (copy-sequence state)))

(defun related-items--reduce (state event)
  "STATE after EVENT, both plists."
  (pcase (plist-get event :event)
    ("start" (related-items--put state :seed (plist-get event :seed)
                                 :hops (plist-get event :depth)))
    ("hop" (related-items--put state :depth (plist-get event :depth)))
    ("item" (related-items--put state :items (append (plist-get state :items)
                                                     (list (plist-get event :item)))))
    ("warning" (related-items--put state :warnings (append (plist-get state :warnings)
                                                           (list (plist-get event :message)))))
    ("progress" (related-items--put state :checked (plist-get event :checked)
                                    :kept (plist-get event :kept)))
    ("done" (related-items--put state :phase 'done :checked (plist-get event :checked)
                                :kept (plist-get event :kept) :ms (plist-get event :ms)))
    ("error" (related-items--put state :phase 'error :message (plist-get event :message)))
    (_ (related-items--put state :notes (append (plist-get state :notes)
                                                (list (plist-get event :message)))))))

;;; Rendering

(defun related-items--target (item)
  "The text embark acts on for ITEM, a Jira key, a note's file or a URL.
A file or a URL shows as the item's label, dimmed for a weak find."
  (let ((face (if (plist-get item :weak) '(shadow link) 'link)))
    (pcase (plist-get item :source)
      ("jira" (propertize (plist-get item :label) 'face face 'related-items-target t))
      ("notes" (let ((file (abbreviate-file-name (plist-get item :path))))
                 (propertize file
                             'display (propertize (plist-get item :label) 'face face)
                             'help-echo (format "%s:%d" file (plist-get item :line))
                             'related-items-target t)))
      (_ (propertize (plist-get item :url)
                     'display (propertize (plist-get item :label) 'face face)
                     'help-echo (plist-get item :url)
                     'related-items-target t)))))

(defun related-items--how (item)
  "How ITEM was found, from its parent's side."
  (let ((via (plist-get item :via)))
    (concat (if (equal (plist-get item :how) "link")
                (concat "linked from " (car (last via))
                        (when-let* ((relation (plist-get item :relation)))
                          (format " (%s)" relation)))
              (concat "mentions " (car (last via))))
            (when (< 1 (or (plist-get item :depth) 1))
              (concat ", via " (string-join via " > "))))))

(defun related-items--entry (item)
  "Two lines for ITEM, dimmed when it is weak, carrying it as `related-items-item'."
  (let ((title (truncate-string-to-width
                (replace-regexp-in-string "[ \t\n]+" " " (or (plist-get item :title) ""))
                100 nil nil "...")))
    (propertize
     (concat "  " (related-items--target item)
             "  " (if (plist-get item :weak) (propertize title 'face 'shadow) title)
             "\n    "
             (propertize (concat (when-let* ((status (plist-get item :status)))
                                   (concat status ", "))
                                 (related-items--how item))
                         'face 'shadow)
             "\n")
     'related-items-item item)))

(defun related-items--sorted (items)
  "ITEMS of one source, the most related first; an unjudged one counts 0.5."
  (sort (copy-sequence items)
        (lambda (a b)
          (let ((sa (or (plist-get a :score) 0.5))
                (sb (or (plist-get b :score) 0.5)))
            (if (= sa sb)
                (string< (plist-get a :label) (plist-get b :label))
              (< sb sa))))))

(defun related-items--text (state)
  "The buffer text of STATE: the seed, then one section per source."
  (let* ((seed (plist-get state :seed))
         (items (plist-get state :items))
         (sections
          (seq-keep
           (pcase-lambda (`(,source . ,title))
             (when-let* ((entries (seq-filter (lambda (item) (equal source (plist-get item :source)))
                                              items)))
               (concat (propertize (format "%s (%d)" title (length entries)) 'face 'bold) "\n"
                       (mapconcat #'related-items--entry (related-items--sorted entries) ""))))
           related-items--sources)))
    (concat
     (propertize (concat "Related to " (or (plist-get seed :label) (plist-get state :seed-arg))
                         (when-let* ((title (plist-get seed :title))) (concat ": " title)))
                 'face 'bold)
     "\n\n"
     (when (eq (plist-get state :phase) 'error)
       (propertize (concat "Failed: " (plist-get state :message) "\n\n") 'face 'error))
     (cond (sections (string-join sections "\n"))
           ((eq (plist-get state :phase) 'done) "Nothing related found.\n")
           ((eq (plist-get state :phase) 'error) "")
           (t (propertize "Walking...\n" 'face 'shadow)))
     (when-let* ((warnings (plist-get state :warnings)))
       (concat "\n" (propertize "Warnings" 'face 'bold) "\n"
               (mapconcat (lambda (warning) (concat "  - " warning "\n")) warnings ""))))))

(defun related-items--key (key label)
  "KEY in the key binding face, then LABEL."
  (concat (propertize key 'face 'help-key-binding) " " label))

(defun related-items--status (state)
  "One line on where the walk of STATE is."
  (let ((counts (format "checked %d, kept %d"
                        (or (plist-get state :checked) 0) (or (plist-get state :kept) 0))))
    (pcase (plist-get state :phase)
      ('done (format "done in %d s - %s" (/ (or (plist-get state :ms) 0) 1000) counts))
      ('error (propertize (concat "failed: " (plist-get state :message)) 'face 'error))
      (_ (if-let* ((depth (plist-get state :depth)))
             (format "hop %d of %d - %s" depth (or (plist-get state :hops) depth) counts)
           "starting")))))

(defvar-local related-items--state nil
  "Plist of the walk shown in this buffer.")

(defvar-local related-items--pending ""
  "Output of the walk after its last complete line.")

(defun related-items--header-line ()
  "Header line of a `related-items-mode' buffer."
  (concat " "
          (string-join
           ;; a % in a failure message would read as a mode line construct
           (list (string-replace "%" "%%" (related-items--status related-items--state))
                 (related-items--key "RET" "open")
                 (related-items--key "gr" "rerun")
                 (related-items--key "q" "quit"))
           "  ")))

(defun related-items--render ()
  "Show the walk of this buffer, leaving point on its line and column."
  (let ((line (line-number-at-pos))
        (column (current-column))
        (inhibit-read-only t))
    (erase-buffer)
    (insert (related-items--text related-items--state))
    (goto-char (point-min))
    (forward-line (1- line))
    (move-to-column column)
    (force-mode-line-update)))

;;; The walk process

(defun related-items--filter (process output)
  "Apply the events in OUTPUT of PROCESS to the buffer of its walk."
  (when-let* ((buffer (process-buffer process))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (pcase-let ((`(,lines . ,rest) (related-items--split-lines related-items--pending output)))
        (setq related-items--pending rest
              related-items--state (seq-reduce #'related-items--reduce
                                               (mapcar #'related-items--parse-line lines)
                                               related-items--state))
        (related-items--render)))))

(defun related-items--sentinel (process _event)
  "Mark the walk of PROCESS failed when it ends without saying so."
  (when-let* ((buffer (process-buffer process))
              ((buffer-live-p buffer))
              ((not (process-live-p process))))
    ;; a last line without a newline is still part of the output
    (related-items--filter process "\n")
    (with-current-buffer buffer
      (unless (memq (plist-get related-items--state :phase) '(done error))
        (setq related-items--state
              (related-items--put related-items--state :phase 'error
                                  :message (or (car (last (plist-get related-items--state :notes)))
                                               (format "the walk exited with %d"
                                                       (process-exit-status process)))))
        (related-items--render)))))

(defun related-items--start (seed)
  "Walk from SEED in this buffer, stopping a walk that runs in it."
  (when-let* ((process (get-buffer-process (current-buffer))))
    (delete-process process))
  (setq related-items--state (list :seed-arg seed :phase 'running)
        related-items--pending "")
  (related-items--render)
  (make-process :name "related-items"
                :buffer (current-buffer)
                :command (related-items--command seed)
                :coding 'utf-8
                :connection-type 'pipe
                :noquery t
                :filter #'related-items--filter
                :sentinel #'related-items--sentinel))

;;; Buffer

(defun related-items--target-position ()
  "Where the key or link of the item at point starts, or nil."
  (when (get-text-property (point) 'related-items-item)
    (let ((start (previous-single-property-change (min (1+ (point)) (point-max))
                                                  'related-items-item nil (point-min)))
          (end (next-single-property-change (point) 'related-items-item nil (point-max))))
      (text-property-any start end 'related-items-target t))))

(defun related-items--visit-note (item)
  "Show the note of ITEM at its heading."
  (pop-to-buffer (find-file-noselect (plist-get item :path)))
  (goto-char (point-min))
  (forward-line (1- (plist-get item :line)))
  (when (derived-mode-p 'org-mode)
    (org-fold-show-context)))

(defun related-items-visit ()
  "Act on the item at point the way RET acts on its link or key elsewhere.
A note opens at its heading."
  (interactive)
  (if-let* ((position (related-items--target-position)))
      (let ((item (get-text-property position 'related-items-item)))
        (if (equal (plist-get item :source) "notes")
            (related-items--visit-note item)
          (save-excursion
            (goto-char position)
            (embark-dwim))))
    (user-error "No related item on this line")))

(defun related-items-rerun ()
  "Walk again from the seed of this buffer."
  (interactive)
  (related-items--start (plist-get related-items--state :seed-arg)))

(defun related-items-quit ()
  "Quit the window and kill the buffer, which stops its walk."
  (interactive)
  (quit-window t))

(defvar-keymap related-items-mode-map
  :doc "Keys of a `related-items-mode' buffer."
  :parent special-mode-map
  "RET" #'related-items-visit
  "q" #'related-items-quit)

(define-derived-mode related-items-mode special-mode "Related"
  "Items related to a Jira ticket, a GitHub pull request or a Slack thread."
  (setq-local header-line-format '(:eval (related-items--header-line))
              revert-buffer-function (lambda (&rest _) (related-items-rerun))))

(defun related-items--buffer-name (seed)
  "Name of the buffer of the walk from SEED; a URL loses its scheme and query."
  (format "*related: %s*"
          (if (string-match-p "\\`https?://" seed)
              (replace-regexp-in-string "\\`https?://\\|[?#].*\\'" "" seed)
            seed)))

;;;###autoload
(defun find-related-items (seed)
  "Find what is related to SEED in Slack, Jira, GitHub and the notes.
SEED is a Jira key or browse URL, a GitHub pull request or issue URL or
ORG/REPO#N, or a Slack permalink.  The finds stream into a buffer of their own."
  (interactive (list (related-items--read-seed)))
  (let* ((seed (related-items--seed seed))
         (buffer (get-buffer-create (related-items--buffer-name seed))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'related-items-mode)
        (related-items-mode))
      (related-items--start seed))
    (pop-to-buffer buffer)))

;;;###autoload
(defun find-related-items-for-thread ()
  "Find what is related to the Slack thread in this buffer."
  (interactive)
  (find-related-items (or (related-items--thread-seed)
                          (user-error "No Slack thread in this buffer"))))
