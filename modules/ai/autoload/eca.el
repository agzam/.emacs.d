;;; modules/ai/autoload/eca.el -*- lexical-binding: t; -*-

;;;###autoload
(defadvice! eca-chat-seed-code-and-trust-a (_session)
  "Start every new chat in the code agent with trust on.
A new chat copies its selection from the session defaults, which
upstream keeps sticky: switching one chat to plan, or resuming an
untrusted one, would decide how every chat opened afterwards starts.
Overriding that copy keeps the switch a per-chat choice."
  :after #'eca-chat--initialize-selection-state
  (setq-local eca-chat--selected-agent "code"
              eca-chat--selected-trust t))

;;;###autoload
(defun eca-chat-flag-and-fork ()
  "Add a flag at point and immediately fork the conversation from it.
Uses async RPCs to avoid `eca-api-request-sync' throw which drops
sibling notifications from the same process-filter batch."
  (interactive)
  (eca-assert-session-running (eca-session))
  (let ((nearest-id nil)
        (nearest-pos -1)
        (session (eca-session)))
    (dolist (ov (overlays-in (point-min) (1+ (point))))
      (when-let* ((id (overlay-get ov 'eca-chat--expandable-content-id))
                  (pos (overlay-start ov)))
        ;; Only consider message overlays (UUID content-ids).
        ;; Skip tool calls (toolu_*), widgets (eca-chat-*), flags.
        (when (and (> pos nearest-pos)
                   (not (overlay-get ov 'eca-chat--flag-text))
                   (not (overlay-get ov 'eca-chat--tool-call-status))
                   (string-match-p "\\`[0-9a-f]\\{8\\}-" id))
          (setq nearest-id id nearest-pos pos))))
    (if (not nearest-id)
        (user-error "No message found before point")
      (let ((origin-title (or eca-chat--title "chat"))
            (existing-flags
             (mapcar (lambda (ov) (overlay-get ov 'eca-chat--expandable-content-id))
                     (seq-filter (lambda (ov) (overlay-get ov 'eca-chat--flag-text))
                                 (overlays-in (point-min) (point-max)))))
            (existing-bufs (eca-vals (eca--session-chats session)))
            (proc (eca--session-process session))
            (deadline (+ (float-time) 10))
            (rpc-err nil))
        ;; Phase 1 - add flag (async so the contentReceived notification
        ;; in the same pipe chunk is not dropped by throw)
        (eca-api-request-async session
          :method "chat/addFlag"
          :params (list :chatId eca-chat--id
                        :contentId nearest-id
                        :text (format-time-string "fork @ %H:%M"))
          :success-callback #'ignore
          :error-callback (lambda (err) (setq rpc-err err)))
        (let ((new-flag-id nil))
          (while (and (not new-flag-id) (not rpc-err)
                      (< (float-time) deadline))
            (accept-process-output proc 0.2)
            (dolist (ov (overlays-in (point-min) (point-max)))
              (when-let* ((_ft (overlay-get ov 'eca-chat--flag-text))
                          (id (overlay-get ov 'eca-chat--expandable-content-id)))
                (unless (member id existing-flags)
                  (setq new-flag-id id)))))
          (when rpc-err (user-error "addFlag failed: %s" rpc-err))
          (unless new-flag-id (user-error "Timed out waiting for flag"))
          ;; Phase 2 - fork (async so the chat/opened notification is
          ;; not dropped either)
          (setq rpc-err nil)
          (eca-api-request-async session
            :method "chat/fork"
            :params (list :chatId eca-chat--id
                          :contentId new-flag-id)
            :success-callback #'ignore
            :error-callback (lambda (err) (setq rpc-err err)))
          (let ((new-buf nil))
            (while (and (not new-buf) (not rpc-err)
                        (< (float-time) deadline))
              (accept-process-output proc 0.2)
              (dolist (buf (eca-vals (eca--session-chats session)))
                (unless (memq buf existing-bufs)
                  (setq new-buf buf))))
            (when rpc-err (user-error "fork failed: %s" rpc-err))
            (if new-buf
                (progn
                  (setf (eca--session-last-chat-buffer session) new-buf)
                  (switch-to-buffer new-buf)
                  (let ((fork-title (format "Fork: %s" origin-title)))
                    (setq-local eca-chat--title fork-title)
                    (eca-api-request-async session
                      :method "chat/update"
                      :params (list :chatId eca-chat--id :title fork-title)
                      :success-callback #'ignore
                      :error-callback #'ignore)
                    (eca-chat--force-tab-line-update)))
              (user-error "Timed out waiting for forked chat"))))))))

;;;###autoload
(defadvice! eca-hide-buffer-name-a (orig-fn &rest args)
  "Prepend a space to make the buffer name hidden."
  :around 'eca-process--buffer-name
  :around 'eca-process--stderr-buffer-name
  :around 'eca--emacs-errors-buffer-name
  (concat " " (apply orig-fn args)))

;;;###autoload
(defun eca-chat-buffer-name (&optional title)
  "Build a chat buffer name from TITLE, falling back to \"Empty chat\"."
  (format "eca-chat - %s" (or title "Empty chat")))

;;;###autoload
(defun eca-compact-modeline-icons-h ()
  "Scale the trust/elapsed emoji so the chat mode line matches other windows.
Their color-emoji glyphs (Apple Color Emoji) are taller than the text
font, and doom-modeline's height bar is pinned to 1px, so nothing else
clamps the line - it floats up to the emoji height (~33px vs 26px
elsewhere).  The remap is buffer-local, so the minibuffer completion
annotations that reuse the elapsed face are untouched.  Runs from
`eca-chat-mode-hook', which fires twice per buffer, hence the guard
against re-adding a remap that would stack multiplicatively."
  (dolist (face '(eca-chat-trust-on-face
                  eca-chat-trust-off-face
                  eca-chat-elapsed-time-face))
    (unless (assq face face-remapping-alist)
      (face-remap-add-relative face :height 0.7))))

;;;###autoload
(defadvice! eca-chat-input-method-module-a (fn session keyword)
  "Render the `:input-method' module of `eca-chat-mode-line-format'."
  :around 'eca-chat--mode-line-module
  (if (eq keyword :input-method)
      (or (input-method-indicator) "")
    (funcall fn session keyword)))

;;;###autoload
(defadvice! eca-chat-new-buffer-name-a (_session)
  "Override chat buffer naming to use a readable title."
  :override 'eca-chat-new-buffer-name
  (eca-chat-buffer-name))

;;;###autoload
(defun eca-chat-rename-buffer-on-title-change ()
  "Rename the current chat buffer to reflect the new title."
  (when (derived-mode-p 'eca-chat-mode)
    (let* ((title (or eca-chat--custom-title eca-chat--title "Empty chat"))
           (new-name (eca-chat-buffer-name title)))
      (unless (string= (buffer-name) new-name)
        (rename-buffer new-name t)))))

;;;###autoload
(defadvice! eca-chat-rename-after-content-a (session _params)
  "Rename chat buffer after content-received sets the title."
  :after 'eca-chat-content-received
  :after 'eca-chat-opened
  (when-let* ((chats (eca--session-chats session)))
    (dolist (pair chats)
      (when (buffer-live-p (cdr pair))
        (with-current-buffer (cdr pair)
          (eca-chat-rename-buffer-on-title-change))))))

;;;###autoload
(defadvice! eca-chat-exit-cleanup-a (orig-fn session)
  "Around advice to fix closed-buffer cleanup for renamed chat buffers."
  :around 'eca-chat-exit
  (funcall orig-fn session)
  ;; Clean up stale closed chat buffers with new naming scheme.
  (let ((latest nil))
    (dolist (b (buffer-list))
      (when (string-match-p "^eca-chat - .*:closed" (buffer-name b))
        (if latest
            (kill-buffer b)
          (setq latest b))))))

;;;###autoload
(defun eca-toggle-workspaces ()
  "Show, focus, or dismiss the eca-workspaces side window."
  (interactive)
  (if-let* (((boundp 'eca-workspaces-buffer-name))
            (buf (get-buffer eca-workspaces-buffer-name))
            (win (get-buffer-window buf t)))
      (if (eq win (selected-window))
          (delete-window win)
        (select-window win))
    (eca-workspaces)))

;;;###autoload
(defadvice! eca-workspaces-drop-button-local-map-a (&rest _)
  "Strip the `local-map' property from the dashboard's buttons.
It replaces the mode map under point, and evil rebuilds its keymaps from
the maps active at point on each state change, so a change on a button
drops every dashboard key.  The `keymap' property still runs the button."
  :after #'eca-workspaces--render
  (with-silent-modifications
    (remove-list-of-text-properties (point-min) (point-max) '(local-map))))

;;;###autoload
(defun eca-reauth ()
  "Re-trigger Anthropic Max OAuth login on the current session.
Workaround for the OAuth refresh race condition (eca#462).
After token rotation invalidates this session's refresh-token,
the CLI process stays alive, so re-running the max flow gets
a fresh token pair without losing the active chat."
  (interactive)
  (let ((session (eca-session)))
    (unless session
      (user-error "No active ECA session for current buffer"))
    (unless (eca-process-running-p session)
      (user-error "ECA session is not running"))
    (eca-providers--do-login session "anthropic" "max")))


;;;; Guarding the server-side delete

;; `chat/delete' is a hard delete - no trash, no undo.  The archived markdown
;; that survives is a transcript, not the message history the model reads, so
;; nothing can bring a deleted chat back.

;;;###autoload
(defadvice! eca-chat-delete-confirm-a (&rest _)
  "Confirm before `eca-chat-delete' destroys the chat server-side.
It sits one key from `eca-chat-reset', which merely closes."
  :before-while #'eca-chat-delete
  (yes-or-no-p "Delete this chat from the server (cannot be undone)? "))


;;;; Session archiving + resume-from-archive

(defvar eca-archive-dir)                ; real defcustom lives in config.el

(defun eca-archive--slugify (string)
  "Return STRING as a filename-safe slug, or \"\" when blank.
Drops text properties, turns whitespace and characters illegal in
filenames into single hyphens, trims stray hyphens/dots, and caps the
length so titles stay readable but bounded."
  (let* ((s (replace-regexp-in-string
             "[[:cntrl:][:space:]/\\:*?\"<>|]+" "-"
             (substring-no-properties (or string ""))))
         (s (replace-regexp-in-string "-+" "-" s))
         (s (string-trim s "[-.]+" "[-.]+")))
    (if (< 72 (length s))
        (string-trim-right (substring s 0 72) "[-.]+")
      s)))

(defun eca-archive--chat-file-name (project title id-short)
  "Return the archive basename for a chat.
PROJECT and ID-SHORT identify the chat and keep the name unique; TITLE,
when it slugifies to something non-empty, is inserted for readability."
  (let ((slug (eca-archive--slugify title)))
    (if (string-empty-p slug)
        (format "%s_%s.md" project id-short)
      (format "%s__%s_%s.md" project slug id-short))))

(defconst eca-archive--context-regexp
  (rx bol "<" (or "contexts" "changed-contexts" "editor-state" "additionalContext")
      (any " >"))
  "Start of a block eca stores after the typed text of a prompt.")

(defconst eca-archive--notice-regexp
  (rx bos (or "[eca-ghostel] "
              (seq "Background job job-" (+ digit) " ")
              "The conversation was compacted/summarized"))
  "Start of a message that a tool, not the user, sent in the user role.")

(defun eca-archive--prompt (item)
  "The text the user typed in chat/history ITEM, or nil when ITEM is no prompt."
  (when-let* (((equal (plist-get item :role) "user"))
              (content (plist-get item :content))
              ((equal (plist-get content :type) "text"))
              (stored (plist-get content :text))
              (text (string-trim
                     (substring stored 0 (string-match eca-archive--context-regexp stored))))
              ((not (string-empty-p text)))
              ((not (string-match-p eca-archive--notice-regexp text))))
    text))

(defun eca-archive--turns (items)
  "Group chat/history ITEMS into turns, each a list (PROMPT ITEM...).
Subagent items and items ahead of the first prompt are left out."
  (let* ((own (seq-remove (lambda (item) (plist-get item :parentChatId)) items))
         (turns (seq-reduce (lambda (turns item)
                              (if-let* ((prompt (eca-archive--prompt item)))
                                  (cons (list prompt) turns)
                                (and turns (cons (cons item (car turns)) (cdr turns)))))
                            own nil)))
    (reverse (mapcar #'reverse turns))))

(defun eca-archive--clip (text width)
  "The first line of TEXT, cut to WIDTH columns."
  (truncate-string-to-width (car (split-string text "\n")) width nil nil "..."))

(defun eca-archive--tool-calls (events)
  "The tool calls among EVENTS that finished or were rejected, minus task updates."
  (seq-filter (lambda (item)
                (let ((content (plist-get item :content)))
                  (and (member (plist-get content :type) '("toolCalled" "toolCallRejected"))
                       (not (equal (list (plist-get content :server) (plist-get content :name))
                                   '("eca" "task"))))))
              events))

(defun eca-archive--tool-counts (calls)
  "A \"NAME COUNT\" string per tool CALLS used, the most used first."
  (let ((names (mapcar (lambda (call) (plist-get (plist-get call :content) :name)) calls)))
    (thread-last
      (seq-uniq names)
      (mapcar (lambda (name) (cons name (seq-count (lambda (other) (equal other name)) names))))
      (seq-sort (lambda (a b) (< (cdr b) (cdr a))))
      (mapcar (pcase-lambda (`(,name . ,count)) (format "%s %d" name count))))))

(defun eca-archive--changed-files (calls)
  "A \"- PATH (+ADDED -REMOVED)\" line per file the edits among CALLS changed."
  (let* ((edits (seq-keep (lambda (call)
                            (let* ((content (plist-get call :content))
                                   (details (plist-get content :details)))
                              (and (equal (plist-get content :type) "toolCalled")
                                   (not (plist-get content :error))
                                   (equal (plist-get details :type) "fileChange")
                                   details)))
                          calls))
         (sum (lambda (path key)
                (apply #'+ (seq-keep (lambda (edit)
                                       (when (equal (plist-get edit :path) path)
                                         (or (plist-get edit key) 0)))
                                     edits)))))
    (mapcar (lambda (path)
              (format "- %s (+%d -%d)" (abbreviate-file-name path)
                      (funcall sum path :linesAdded) (funcall sum path :linesRemoved)))
            (seq-uniq (mapcar (lambda (edit) (plist-get edit :path)) edits)))))

(defun eca-archive--failure-reason (content)
  "The first line of tool CONTENT's output that says why the call failed.
Shell and git calls lead with an exit code and a Stdout or Stderr header."
  (or (seq-find (lambda (line)
                  (not (string-match-p
                        (rx bos (or (seq "Exit code: " (+ digit)) "Stdout:" "Stderr:" (* blank)) eos)
                        line)))
                (seq-mapcat (lambda (output) (split-string (or (plist-get output :text) "") "\n"))
                            (plist-get content :outputs)))
      ""))

(defun eca-archive--failures (calls)
  "A line per call among CALLS that was rejected or failed."
  (seq-keep (lambda (call)
              (let* ((content (plist-get call :content))
                     (label (or (plist-get content :summary) (plist-get content :name))))
                (cond ((equal (plist-get content :type) "toolCallRejected")
                       (format "- rejected: %s" label))
                      ((plist-get content :error)
                       (format "- failed: %s: %s" label
                               (eca-archive--clip (eca-archive--failure-reason content) 100))))))
            calls))

(defun eca-archive--activity (events)
  "Lines that sum up the tool calls among EVENTS, or nil when there were none."
  (when-let* ((calls (eca-archive--tool-calls events)))
    (string-join
     (append (list (format "Tools: %d call%s - %s" (length calls)
                           (if (= 1 (length calls)) "" "s")
                           (string-join (eca-archive--tool-counts calls) ", ")))
             (when-let* ((changed (eca-archive--changed-files calls)))
               (cons "Changed:" changed))
             (eca-archive--failures calls))
     "\n")))

(defun eca-archive--answers (events)
  "The text of each assistant message among EVENTS."
  (seq-keep (lambda (item)
              (when-let* (((equal (plist-get item :role) "assistant"))
                          (content (plist-get item :content))
                          ((equal (plist-get content :type) "text"))
                          (text (string-trim (or (plist-get content :text) "")))
                          ((not (string-empty-p text))))
                text))
            events))

(defun eca-archive--render-turn (turn)
  "Markdown of TURN, a list (PROMPT ITEM...).
The prompt heads it, quoted in full when the heading cuts it short."
  (pcase-let* ((`(,prompt . ,events) turn)
               (heading (eca-archive--clip prompt 90)))
    (string-join
     (remq nil (append (list (concat "# " heading)
                             (unless (equal heading prompt)
                               (replace-regexp-in-string "^" "> " prompt))
                             (eca-archive--activity events))
                       (eca-archive--answers events)))
     "\n\n")))

(defun eca-archive--render (items)
  "Markdown transcript of chat/history ITEMS, one heading per prompt."
  (concat (mapconcat #'eca-archive--render-turn (eca-archive--turns items) "\n\n")
          "\n"))

(defun eca-archive--write (file meta items)
  "Write FILE: the metadata line for META, then chat/history ITEMS as Markdown.
Return FILE, after deleting the files an earlier title left for the chat."
  (let ((dir (file-name-directory file)))
    (make-directory dir t)
    (with-temp-file file
      ;; `eca-archive--read-meta' reads the first line only
      (insert (let ((print-escape-newlines t))
                (format "<!-- eca: %S -->\n\n" meta))
              (eca-archive--render items)))
    ;; `file-equal-p' compares access times too, which a reader such as
    ;; Spotlight moves between its two stats
    (let ((id (file-attribute-file-identifier (file-attributes file))))
      (dolist (old (file-expand-wildcards
                    (expand-file-name (format "*_%s.md" (eca-archive--id-short meta)) dir)))
        (unless (equal id (file-attribute-file-identifier (file-attributes old)))
          (ignore-errors (delete-file old)))))
    file))

;;;###autoload
(defun eca-archive-chat (&optional buffer)
  "Write BUFFER's chat to `eca-archive-dir' as Markdown, from the server history.
One file per chat, named after its project, title and short id.  The
history arrives asynchronously, and a failed request leaves the file as
it was.  Return the file, or nil when BUFFER is no archivable chat."
  (interactive)
  (with-demoted-errors "eca-archive: %S"
    (with-current-buffer (or buffer (current-buffer))
      (when-let* (((derived-mode-p 'eca-chat-mode))
                  (id eca-chat--id)
                  ((stringp id))
                  ((not (string-prefix-p "subagent-" id)))
                  (session (seq-find (lambda (s)
                                       (memq (current-buffer) (eca-vals (eca--session-chats s))))
                                     (eca-vals eca--sessions))))
        (let* ((project (replace-regexp-in-string
                         "\\`[.]+" "" (eca--session-project-name session)))
               (title (when (or eca-chat--custom-title eca-chat--title)
                        (substring-no-properties (eca-chat-title))))
               (meta (list :id id
                           :workspace (car (eca--session-workspace-folders session))
                           :model (or eca-chat--selected-model "unknown")
                           :project project
                           :title title))
               (file (expand-file-name
                      (eca-archive--chat-file-name project title (eca-archive--id-short meta))
                      (expand-file-name eca-archive-dir)))
               (report (called-interactively-p 'interactive))
               (keep (lambda (why)
                       (message "eca-archive: %s unchanged, chat/history failed: %s" file why))))
          (eca-api-request-async
           session
           :method "chat/history"
           :params (list :chatId id)
           :success-callback
           (lambda (res)
             (with-demoted-errors "eca-archive: %S"
               (if-let* ((err (plist-get res :error)))
                   (funcall keep (plist-get err :message))
                 (eca-archive--write file meta (plist-get res :contents))
                 (when report
                   (eca-info "Archived chat to %s" file)))))
           :error-callback keep)
          file)))))

(defun eca-archive--read-meta (file)
  "Return the metadata plist on FILE's first line, or nil."
  (with-temp-buffer
    (insert-file-contents file nil 0 4096)
    (goto-char (point-min))
    (let ((line (buffer-substring-no-properties (point) (line-end-position))))
      (when (and (string-prefix-p "<!-- eca: " line)
                 (string-suffix-p " -->" line))
        (read (string-remove-suffix
               " -->" (string-remove-prefix "<!-- eca: " line)))))))

(defun eca-archive--parse-name (file)
  "Return (PROJECT . TITLE) read off FILE's name.
`eca-archive--chat-file-name' builds PROJECT__TITLE_ID.md, or
PROJECT_ID.md when the title slugified away.  Only archives written
before the metadata line carried both need this; their title keeps the
slug's hyphens rather than being guessed back into words."
  (let ((base (file-name-base file)))
    (cond
     ((string-match "\\`\\(.+?\\)__\\(.+\\)_[0-9a-f]+\\'" base)
      (cons (match-string 1 base) (match-string 2 base)))
     ((string-match "\\`\\(.+\\)_[0-9a-f]+\\'" base)
      (cons (match-string 1 base) nil))
     (t (cons base nil)))))

(defun eca-archive--entry (file)
  "Describe archive FILE as a plist, or nil when it records no chat.
Keys: :file :id :workspace :model :project :title :time."
  (when-let* ((meta (eca-archive--read-meta file))
              (id (plist-get meta :id)))
    (pcase-let ((`(,project . ,title) (eca-archive--parse-name file)))
      (list :file file
            :id id
            :workspace (plist-get meta :workspace)
            :model (plist-get meta :model)
            :project (or (plist-get meta :project) project)
            :title (or (plist-get meta :title) title)
            :time (file-attribute-modification-time (file-attributes file))))))

(defun eca-archive-entries ()
  "Every archived chat, most recently written first."
  (let ((dir (expand-file-name eca-archive-dir)))
    (sort (delq nil (mapcar #'eca-archive--entry
                            (and (file-directory-p dir)
                                 (directory-files dir t "\\.md\\'"))))
          (lambda (a b) (time-less-p (plist-get b :time) (plist-get a :time))))))

(defun eca-archive--id-short (entry)
  "The leading 8 characters of ENTRY's chat id."
  (let ((id (plist-get entry :id)))
    (substring id 0 (min 8 (length id)))))

(defun eca-archive--column (text width)
  "TEXT padded with spaces or truncated to exactly WIDTH columns.
Both halves matter: without padding the titles start at a different
column on every row, without truncation one long title pushes the dates
of the rows below it out of line."
  (truncate-string-to-width (or text "") width nil ?\s t))

(defun eca-archive--project (entry)
  "ENTRY's project as displayed."
  (or (plist-get entry :project) "?"))

(defun eca-archive--title (entry)
  "ENTRY's title as displayed."
  (or (plist-get entry :title) "untitled"))

(defun eca-archive--width (entries accessor cap)
  "Width of ACCESSOR's column across ENTRIES, at most CAP.
Measures what gets rendered, fallbacks included: sizing a column by the
raw field collapses it to nothing when every entry falls back."
  (min cap (apply #'max 0 (mapcar (lambda (entry)
                                    (string-width (funcall accessor entry)))
                                  entries))))

(defun eca-archive--label (entry project-width title-width)
  "A row describing ENTRY, its columns sized by PROJECT-WIDTH and TITLE-WIDTH."
  (format "%s  %s"
          (eca-archive--column (eca-archive--project entry) project-width)
          (eca-archive--column (eca-archive--title entry) title-width)))

(defun eca-archive--table (entries)
  "Alist of label to entry over ENTRIES, keeping their order.
Columns are sized to the entries in hand rather than fixed, so a set of
short project names does not leave a gutter across every row.

Two chats in one project can carry the same title, so a repeated label
gains the chat id - unique by construction - rather than shadowing the
entry it collides with."
  (let ((project-width (eca-archive--width entries #'eca-archive--project 20))
        (title-width (eca-archive--width entries #'eca-archive--title 60))
        table)
    (dolist (entry entries (nreverse table))
      (let ((label (eca-archive--label entry project-width title-width)))
        (when (assoc label table)
          (setq label (format "%s  [%s]" label (eca-archive--id-short entry))))
        (push (cons label entry) table)))))

(defun eca-archive--completion-table (labels)
  "Completion table over LABELS that keeps them in the given order.
The list arrives newest first and that is the useful order; completion
would otherwise sort it alphabetically."
  (lambda (string pred action)
    (if (eq action 'metadata)
        '(metadata (category . eca-archive-chat)
                   (display-sort-function . identity)
                   (cycle-sort-function . identity))
      (complete-with-action action labels string pred))))

(defun eca-archive--annotation-function (table)
  "An annotation function dating each row of TABLE in one column.
The uniquifying id suffix makes some rows longer than the rest, so the
dates are padded out to the widest row instead of trailing each one."
  (let ((width (apply #'max 0 (mapcar (lambda (row) (string-width (car row))) table))))
    (lambda (label)
      (when-let* ((entry (cdr (assoc label table))))
        (concat (make-string (max 1 (- (+ width 2) (string-width label))) ?\s)
                (propertize (format-time-string "%Y-%m-%d %H:%M"
                                                (plist-get entry :time))
                            'face 'completions-annotations))))))

(defun eca-archive-read-entry (&optional prompt)
  "Prompt with PROMPT for an archived chat and return its entry."
  (let* ((table (eca-archive--table (eca-archive-entries)))
         (completion-extra-properties
          (list :annotation-function (eca-archive--annotation-function table))))
    (unless table
      (user-error "No archived chats under %s" eca-archive-dir))
    (cdr (assoc (completing-read (or prompt "Continue chat: ")
                                 (eca-archive--completion-table (mapcar #'car table))
                                 nil t)
                table))))

;;;; Columns for the resume picker

;; `eca-chat-resume' concatenates model, message count and age onto the end
;; of the title, so every field begins wherever the title above it happened
;; to stop.  Only the layout is rewritten here; which chats are offered and
;; what happens to the chosen one stay upstream's.

(defun eca-resume--fields (annotation)
  "Return (MODEL COUNT AGE) pulled out of upstream's ANNOTATION.
The age is found by its own face.  Model and message count share one,
so they arrive as a single run and the count is split off its tail;
neither can be found by splitting on whitespace, which both contain."
  (let* ((end (length annotation))
         (age-at (text-property-any 0 end 'face 'eca-chat-elapsed-time-face annotation))
         (age (when age-at
                (string-trim (substring-no-properties annotation age-at))))
         (rest (string-trim (substring-no-properties annotation 0 (or age-at end))))
         (count (when (string-match "\\([0-9]+ msgs\\)\\'" rest)
                  (match-string 1 rest)))
         (model (string-trim (if count (substring rest 0 (match-beginning 1)) rest))))
    (list (unless (string-empty-p model) model) count age)))

(defun eca-resume--rows (labels annotate)
  "Alist of aligned display string to its LABEL, annotated by ANNOTATE.
The label is kept as the value so the caller can hand upstream back the
exact string it indexed its chats by."
  (let* ((rows (mapcar (lambda (label)
                         (cons label (eca-resume--fields (or (funcall annotate label) ""))))
                       labels))
         (width (lambda (get) (apply #'max 0 (mapcar (lambda (row)
                                                       (string-width (or (funcall get row) "")))
                                                     rows))))
         (label-width (min 60 (funcall width #'car)))
         (model-width (funcall width #'cadr))
         (count-width (funcall width #'caddr)))
    (mapcar
     (pcase-lambda (`(,label ,model ,count ,age))
       (cons (concat (eca-archive--column label label-width)
                     "  " (propertize (eca-archive--column (or model "") model-width)
                                      'face 'shadow)
                     ;; right-aligned, so the digits line up rather than the
                     ;; word after them
                     "  " (propertize (string-pad (or count "") count-width nil t)
                                      'face 'shadow)
                     "  " (propertize (or age "") 'face 'eca-chat-elapsed-time-face))
             label))
     rows)))

(defun eca-resume--completing-read (read prompt collection &rest args)
  "Read from COLLECTION with PROMPT via READ, in columns, passing ARGS along.
READ is the real `completing-read', handed in because the symbol is
shadowed while this runs and calling it by name would recurse.  Falls
back to READ untouched for a collection that annotates nothing, so this
only ever reshapes the picker it was written for."
  (let* ((metadata (ignore-errors (funcall collection "" nil 'metadata)))
         (annotate (alist-get 'annotation-function (cdr-safe metadata))))
    (if (not (functionp annotate))
        (apply read prompt collection args)
      (let* ((rows (eca-resume--rows (all-completions "" collection) annotate))
             (chosen (apply read prompt
                            (lambda (string pred action)
                              (if (eq action 'metadata)
                                  '(metadata (display-sort-function . identity)
                                             (cycle-sort-function . identity))
                                (complete-with-action action (mapcar #'car rows)
                                                      string pred)))
                            args)))
        (cdr (assoc chosen rows))))))

;;;###autoload
(defadvice! eca-chat-resume-in-columns-a (fn &rest args)
  "Lay the chats `eca-chat-resume' offers out in columns."
  :around #'eca-chat-resume
  (let ((read (symbol-function 'completing-read)))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest args) (apply #'eca-resume--completing-read read args))))
      (apply fn args))))


(defun eca-archive--session-for-root (root)
  "Return a running session whose workspace folders include ROOT."
  (when (and (stringp root) (not (string-empty-p root)))
    (let ((root (file-name-as-directory (expand-file-name root))))
      (thread-last
       eca--sessions
       eca-vals
       (seq-find
        (lambda (s)
          (thread-last
           (eca--session-workspace-folders s)
           (seq-some (lambda (f)
                       (string= (file-name-as-directory (expand-file-name f))
                                root))))))))))

(defvar eca-archive-session-timeout 60
  "Seconds to wait for a session to finish starting before giving up.")

(defun eca-archive--when-started (session callback &optional deadline)
  "Call CALLBACK with SESSION once it reports started.
Starting spans several round trips, so this polls on a timer instead of
blocking Emacs, and stops at DEADLINE rather than rescheduling forever."
  (let ((deadline (or deadline (time-add nil eca-archive-session-timeout))))
    (pcase (eca--session-status session)
      ('started (funcall callback session))
      ('stopped (user-error "ECA session stopped before it finished starting"))
      (_ (if (time-less-p deadline nil)
             (user-error "Timed out waiting for the ECA session to start")
           (run-at-time 0.3 nil #'eca-archive--when-started
                        session callback deadline))))))

(defun eca-archive--ensure-session (root callback)
  "Call CALLBACK with a started session for ROOT, starting one if needed.
Resuming usually happens after a restart, when nothing is running for
the chat's workspace yet; requiring the session to exist first would
push that chore back onto whoever wants to read an old chat."
  (if-let* ((session (eca-archive--session-for-root root)))
      (eca-archive--when-started session callback)
    ;; `eca-error' only messages, so aborting here has to signal
    (unless (and (stringp root) (file-directory-p root))
      (user-error "Archive records no usable workspace to start (%s)" root))
    (let ((session (eca-create-session
                    (list (file-name-as-directory (expand-file-name root))))))
      (eca-info "Starting ECA in %s to continue the chat..." root)
      (eca-process-start session
                         (lambda () (eca--initialize session))
                         (apply-partially #'eca--handle-message session))
      (eca-archive--when-started session callback))))

(defun eca-archive--attach-chat (session chat-id open-res from-buf)
  "Surface CHAT-ID's restored buffer in SESSION after OPEN-RES.
FROM-BUF is where the command ran, so an empty welcome buffer it left
behind can be reclaimed.  Mirrors the open path of `eca-chat-resume'."
  (let ((chat-buf (eca-get (eca--session-chats session) chat-id)))
    (setf (eca--session-last-chat-buffer session) chat-buf)
    (eca-chat--with-current-buffer chat-buf
      (eca-chat--apply-history-meta (plist-get open-res :meta))
      (eca-chat--refresh-load-older-control)
      (eca-chat--protect-non-prompt))
    (eca-chat-open session)
    (eca-chat--kill-empty-welcome-buffer session from-buf chat-buf)))

(defun eca-archive--gone (entry &optional detail)
  "Report that ENTRY's chat cannot be resumed, DETAIL saying why.
Resuming means the server replaying the messages the model actually
read.  When it no longer holds the chat there is nothing to resume, and
a new chat fed the transcript would be a different conversation wearing
its clothes - so this stops instead of pretending."
  ;; only ever called from a chat/open callback, i.e. inside the process
  ;; filter, where signalling buys nothing but an `error in process filter'
  ;; wrapper around the sentence worth reading.  Nothing may branch on this.
  (eca-error "Chat %s is no longer on the server%s; the archive %s is all that is left"
             (eca-archive--id-short entry)
             (if detail (format " (%s)" detail) "")
             (abbreviate-file-name (plist-get entry :file))))

(defun eca-archive--continue-in (session entry)
  "Reopen ENTRY's chat inside SESSION, in its own buffer."
  (eca-assert-session-running session)
  (let ((chat-id (plist-get entry :id))
        (from-buf (current-buffer)))
    (eca-api-request-async
     session
     :method "chat/open"
     :params (append (list :chatId chat-id)
                     (when eca-chat-history-page-size
                       (list :limit eca-chat-history-page-size)))
     :success-callback
     (lambda (open-res)
       (cond
        ((not (plist-get open-res :found?))
         (eca-archive--gone entry))
        ((not (buffer-live-p (eca-get (eca--session-chats session) chat-id)))
         (eca-archive--gone entry "the server found it but registered no buffer"))
        (t (eca-archive--attach-chat session chat-id open-res from-buf))))
     :error-callback
     (lambda (err) (eca-archive--gone entry (format "%s" err))))))

;;;###autoload
(defun eca-continue-from-file (&optional file)
  "Reopen an archived ECA chat, prompting for one unless FILE is given.
A file visited from `eca-archive-dir' is taken as the chat to reopen.
Starts the chat's workspace session when none is running, then restores
the chat itself - same chat, same history.  Says so and opens nothing
when the server no longer holds it."
  (interactive)
  (let* ((entry (cond
                 (file (eca-archive--entry file))
                 ((and buffer-file-name
                       (file-in-directory-p buffer-file-name
                                            (expand-file-name eca-archive-dir)))
                  (eca-archive--entry buffer-file-name))
                 (t (eca-archive-read-entry)))))
    (unless entry
      (user-error "No chat metadata found in %s" (or file buffer-file-name)))
    (eca-archive--ensure-session
     (plist-get entry :workspace)
     (lambda (session) (eca-archive--continue-in session entry)))))

;;;###autoload
(defun eca-mcp-restart-server (name &optional session)
  "Restart MCP server NAME: stop it, then start it once it has stopped.
Stop and start race (each runs on its own server thread), so the start
is deferred until the stop lands.  A one-shot timer reschedules itself
until then, so this never blocks Emacs and self-terminates after ~10s.
Interactively prompt for a server; SESSION defaults to the one hosting
NAME, else the current buffer's."
  (interactive
   (let ((session (eca-session)))
     (eca-assert-session-running session)
     (list (completing-read "Restart MCP server: "
                            (mapcar (lambda (s) (plist-get s :name))
                                    (eca-mcp-servers session))
                            nil t)
           session)))
  (let ((session (or session
                     (seq-find (lambda (s) (eca-get (eca--session-tool-servers s) name))
                               (eca-vals eca--sessions))
                     (eca-session))))
    (eca-assert-session-running session)
    (unless (eca-get (eca--session-tool-servers session) name)
      (user-error "No MCP server named %s" name))
    (eca-api-notify session :method "mcp/stopServer" :params (list :name name))
    (let ((deadline (+ (float-time) 10)))
      (cl-labels ((resume ()
                    (if (or (member (plist-get (eca-get (eca--session-tool-servers session) name)
                                               :status)
                                    '("stopped" "failed" "disabled"))
                            (< deadline (float-time)))
                        (progn
                          (eca-api-notify session :method "mcp/startServer" :params (list :name name))
                          (eca-info "Restarted MCP server %s" name))
                      (run-with-timer 0.1 nil #'resume))))
        (resume)))))


;;;; eca-ghostel buffers a chat started

(declare-function consult--read "consult")
(declare-function consult--buffer-preview "consult")

;; eca-ghostel.el comes with the elisp-eval MCP and loads on its first
;; call; before that no chat can have started a run.
(declare-function eca-ghostel-list "eca-ghostel")
(declare-function eca-ghostel-visit "eca-ghostel")

(defun eca-chat-ghostel--runs (chat)
  "The `eca-ghostel-list' entries of the runs CHAT started, newest first."
  (when (fboundp 'eca-ghostel-list)
    (seq-filter (lambda (run) (equal (plist-get run :origin) (buffer-name chat)))
                (eca-ghostel-list))))

(defun eca-chat-ghostel--annotations (runs)
  "Alist of buffer name to annotation for RUNS, in aligned columns."
  (let ((name-width (apply #'max 0 (mapcar (lambda (run) (string-width (plist-get run :buffer)))
                                           runs)))
        (status-width (apply #'max 0 (mapcar (lambda (run) (string-width (plist-get run :status)))
                                             runs))))
    (mapcar
     (lambda (run)
       (let ((name (plist-get run :buffer)))
         (cons name
               (concat (make-string (- (+ name-width 2) (string-width name)) ?\s)
                       (truncate-string-to-width (plist-get run :status) status-width nil ?\s)
                       "  "
                       (propertize (concat (plist-get run :started) "  "
                                           (string-join (split-string (plist-get run :command)) " "))
                                   'face 'completions-annotations)))))
     runs)))

(defun eca-chat-ghostel--read (runs)
  "Prompt for one of RUNS, in the order given, and return its buffer name.
Moving the selection shows that buffer in the window the prompt came from."
  (require 'consult)
  (let ((annotations (eca-chat-ghostel--annotations runs)))
    (consult--read (mapcar #'car annotations)
                   :prompt "eca-ghostel buffer: "
                   :require-match t
                   :sort nil
                   :annotate (lambda (name) (cdr (assoc name annotations)))
                   :preview-key 'any
                   :state (consult--buffer-preview))))

;;;###autoload
(defun eca-chat-ghostel-buffers ()
  "Pick one of the eca-ghostel buffers this chat started and show it.
The picked buffer stays in the window that previewed it."
  (interactive)
  (if-let* (((fboundp 'eca-ghostel-visit))
            (runs (eca-chat-ghostel--runs (current-buffer))))
      (let ((name (eca-chat-ghostel--read runs)))
        (let ((display-buffer-overriding-action '(display-buffer-same-window)))
          (eca-ghostel-visit name)))
    (user-error "No eca-ghostel buffers from this chat")))
