;;; tests/e2e/note-search.el --- search notes by meaning, RET visits one -*- lexical-binding: t; -*-
;; Loaded by scripts/e2e-check.el inside a fully booted Emacs.  consult,
;; vertico and Org run for real over a small index in the work directory;
;; Ollama and the index worker are stubbed, and Vulpea never loads.

(require 'cl-lib)

(defvar note-embeddings-database)
(defvar note-embeddings--db)
(defvar note-embeddings--synced)

(defconst note-search-e2e--files
  '(("car.org" . "#+title: Car\n* Tires\n** Discount Tire\n:PROPERTIES:\n:ID: tire\n:END:\nQuote for new tires.\n")
    ("work.org" . "#+title: Work\n* Mutation testing\n:PROPERTIES:\n:ID: work\n:END:\nThe tests caught two bugs.\n** Replied to Shai, their repro attempt missed things\n"))
  "Files of the scenario and their text.")

(defun note-search-e2e--case (label got want)
  "A harness result for LABEL comparing GOT with WANT."
  (list :label (concat "note search: " label) :ok (equal got want)
        :got (format "%S" got) :want (format "%S" want)))

(defun note-search-e2e--index (dir)
  "Write the scenario's files into DIR and index them; return the index file.
The tire note points along the first axis, the work note along the second;
texts, first lines and sections come from the files, as the index worker
takes them."
  (let* ((file (expand-file-name "index.db" dir))
         (db (note-embeddings--open file))
         (notes (mapcar (pcase-lambda (`(,name ,id ,level ,title ,file-title ,outline ,vector))
                          (let ((path (expand-file-name name dir)))
                            (with-temp-file path
                              (insert (alist-get name note-search-e2e--files nil nil #'equal)))
                            (list (list id path level
                                        (with-temp-buffer
                                          (insert-file-contents path)
                                          (search-forward (concat "* " title))
                                          (pos-bol))
                                        title file-title outline)
                                  vector)))
                        '(("car.org" "tire" 2 "Discount Tire" "Car" ("Tires") [1.0 0.0 0.0])
                          ("work.org" "work" 1 "Mutation testing" "Work" nil [0.0 1.0 0.0])))))
    (unwind-protect
        (progn
          (dolist (document (note-embeddings--documents (mapcar #'car notes)))
            (note-embeddings--store db document (cadr (assoc (car document) notes))))
          (note-embeddings--write-sections db nil (note-embeddings--all-sections (mapcar #'car notes))))
      (sqlite-close db))
    file))

(defun note-search-e2e--brackets (string)
  "Return the text of STRING that shows, each match in brackets."
  (let ((marked-p (lambda (i) (and (< -1 i (length string))
                                   (memq 'consult-highlight-match
                                         (ensure-list (get-text-property i 'face string)))))))
    (mapconcat (lambda (i)
                 (if (get-text-property i 'invisible string)
                     ""
                   (concat (and (funcall marked-p i) (not (funcall marked-p (1- i))) "[")
                           (string (aref string i))
                           (and (funcall marked-p i) (not (funcall marked-p (1+ i))) "]"))))
               (number-sequence 0 (1- (length string)))
               "")))

(defun note-search-e2e--candidates ()
  "Return the rows the open search shows: note lines as titles, lines under them.
A line keeps only its candidate's text, without the arrow and icon before
it, and each match shows in brackets."
  (when-let* ((window (active-minibuffer-window)))
    (with-current-buffer (window-buffer window)
      (seq-keep (lambda (row)
                  (let ((own (mapconcat (lambda (i)
                                          (if (get-text-property i 'consult--candidate row)
                                              (substring row i (1+ i))
                                            ""))
                                        (number-sequence 0 (1- (length row)))
                                        "")))
                    (if (string-empty-p own)
                        (let ((title (string-trim (substring-no-properties row))))
                          (unless (string-empty-p title) title))
                      (note-search-e2e--brackets own))))
                (split-string (overlay-get vertico--candidates-ov 'before-string) "\n")))))

(defun note-search-e2e--run (keys finish)
  "Run the search with KEYS as typed input; once results show, call FINISH.
FINISH gets the candidates and returns the keys that end the search.
Return what FINISH saw, or why the search did not end."
  (let* ((seen 'no-results)
         (poll (run-with-timer
                0.05 0.05
                (lambda ()
                  (when-let* (((eq seen 'no-results))
                              (candidates (note-search-e2e--candidates)))
                    (setq seen candidates
                          unread-command-events
                          (append unread-command-events
                                  (listify-key-sequence (funcall finish candidates))))))))
         (guard (run-with-timer 10 nil (lambda ()
                                         (when (active-minibuffer-window)
                                           (abort-recursive-edit))))))
    (unwind-protect
        (condition-case err
            (let ((unread-command-events (listify-key-sequence keys)))
              (call-interactively #'search-notes-by-meaning)
              seen)
          (quit seen)
          (error (list 'error err seen)))
      (cancel-timer poll)
      (cancel-timer guard)
      (discard-input))))

(defun note-search-e2e ()
  "SPC n s searches; typing shows ranked notes; RET opens one at its heading."
  (let* ((dir (file-name-as-directory (expand-file-name "note-search" e2e-work-dir)))
         (queued nil)
         (start (current-buffer)))
    (make-directory dir t)
    ;; load the autoloaded file first, or its defuns replace the stubs below
    (autoload-do-load (symbol-function 'search-notes-by-meaning))
    ;; vertico turns on at the first command (doom-first-input)
    (with-temp-buffer (execute-kbd-macro "0"))
    (let ((note-embeddings-database (note-search-e2e--index dir))
          (note-embeddings--db nil)
          (note-embeddings--synced t))
      (cl-letf (((symbol-function 'note-embeddings--embed)
                 (lambda (inputs callback)
                   ;; a query about the repro means the work note, any other the tire note
                   (run-at-time 0.05 nil callback (if (string-search "repro" (car inputs))
                                                      [[0.1 0.9 0.0]]
                                                    [[0.9 0.1 0.0]]))))
                ((symbol-function 'note-embeddings--queue)
                 (lambda (files) (push files queued))))
        (unwind-protect
            (list
             (note-search-e2e--case
              "SPC n s runs the search in normal state"
              (progn (evil-normal-state) (key-binding (kbd "SPC n s")))
              'search-notes-by-meaning)
             (note-search-e2e--case
              "typed words rank the notes, each a title over its lines, the words marked"
              (note-search-e2e--run "tires" (lambda (_) (kbd "C-g")))
              '("Discount Tire  Car > Tires  0.90" "Discount [Tire]" "Quote for new [tires]."
                "Mutation testing  Work  0.10" "The tests caught two bugs."
                "Replied to Shai, their repro attempt missed things"))
             (note-search-e2e--case
              "RET on a line that reads as the note's title visits its heading, unfolded"
              (condition-case err
                  (progn
                    (with-current-buffer (find-file-noselect (expand-file-name "car.org" dir))
                      (org-overview))
                    (note-search-e2e--run "tires" (lambda (_) (kbd "RET")))
                    (list (file-name-nondirectory (or buffer-file-name (buffer-name)))
                          (buffer-substring-no-properties (pos-bol) (pos-eol))
                          (save-excursion
                            (and (search-forward "Quote" nil t)
                                 (invisible-p (point))))))
                (error err))
              '("car.org" "** Discount Tire" nil))
             (note-search-e2e--case
              "RET on a line visits that line at its first match, unfolded"
              (condition-case err
                  (progn
                    (with-current-buffer (find-file-noselect (expand-file-name "car.org" dir))
                      (org-overview))
                    (note-search-e2e--run "tires" (lambda (_) (kbd "C-n RET")))
                    (list (file-name-nondirectory (or buffer-file-name (buffer-name)))
                          (buffer-substring-no-properties (pos-bol) (pos-eol))
                          (buffer-substring-no-properties (point) (pos-eol))
                          (invisible-p (point))))
                (error err))
              '("car.org" "Quote for new tires." "tires." nil))
             (note-search-e2e--case
              "a note found by its words shows their line, and RET opens it there"
              (condition-case err
                  (let ((seen (note-search-e2e--run "repro attempt" (lambda (_) (kbd "RET")))))
                    (list (file-name-nondirectory (or buffer-file-name (buffer-name)))
                          (buffer-substring-no-properties (pos-bol) (pos-eol))
                          (buffer-substring-no-properties (point) (pos-eol))
                          (take 2 seen)))
                (error err))
              '("work.org" "** Replied to Shai, their repro attempt missed things"
                "repro attempt missed things"
                ("Mutation testing  Work  0.90" "Replied to Shai, their [repro] [attempt] missed things")))
             (note-search-e2e--case
              "a search from a region leaves out the note that holds it"
              (condition-case err
                  (with-current-buffer (find-file-noselect (expand-file-name "car.org" dir))
                    (switch-to-buffer (current-buffer))
                    (goto-char (point-min))
                    (search-forward "Quote")
                    (set-mark (point))
                    (end-of-line)
                    (activate-mark)
                    (note-search-e2e--run "" (lambda (_) (kbd "C-g"))))
                (error err))
              '("Mutation testing  Work  0.10" "The tests caught two bugs."
                "Replied to Shai, their repro attempt missed things"))
             (note-search-e2e--case
              "the search left the index worker alone"
              queued nil))
          (when note-embeddings--db (sqlite-close note-embeddings--db))
          (dolist (name (mapcar #'car note-search-e2e--files))
            (when-let* ((buffer (find-buffer-visiting (expand-file-name name dir))))
              (with-current-buffer buffer (set-buffer-modified-p nil))
              (kill-buffer buffer)))
          (when (buffer-live-p start) (switch-to-buffer start))
          (discard-input))))))

(add-to-list 'e2e-scenarios #'note-search-e2e)
