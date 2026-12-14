;;; tests/e2e/related-items.el --- walks to related items from embark and Slack -*- lexical-binding: t; -*-
;; Loaded by scripts/e2e-check.el inside a fully booted Emacs, not by
;; buttercup (the name stays clear of *-tests.el so discovery skips it).
;;
;; Only a real boot has embark's finders in their real order, the url types
;; of embark-url-config, the jira map, evil's keys in the results buffer and
;; slacko's thread mode with its localleader keys.  A shell script stands in
;; for the walk and writes down the seed it was given.

(require 'cl-lib)

(defvar related-items-program)
(defvar related-items-script)
(defvar related-items--state)

(defconst related-items-e2e--slack-url "https://qlikdev.slack.com/archives/C1/p1700000000000001")

(defconst related-items-e2e--lines
  (list "{\"event\":\"start\",\"depth\":2,\"seed\":{\"label\":\"SAC-1\",\"title\":\"Tap fails\",\"source\":\"jira\"}}"
        "{\"event\":\"hop\",\"depth\":1,\"candidates\":3}"
        (concat "{\"event\":\"item\",\"item\":{\"id\":\"jira:SAC-2\",\"source\":\"jira\",\"label\":\"SAC-2\","
                "\"title\":\"Tap fails again\",\"url\":\"https://qlik-dev.atlassian.net/browse/SAC-2\","
                "\"status\":\"Open\",\"score\":0.6,\"depth\":1,\"via\":[\"SAC-1\"],\"how\":\"link\","
                "\"relation\":\"relates to\"}}")
        (concat "{\"event\":\"item\",\"item\":{\"id\":\"gh:o/r#3\",\"source\":\"github\",\"label\":\"o/r#3\","
                "\"title\":\"SAC-1: fix\",\"url\":\"https://github.com/o/r/pull/3\",\"status\":\"merged\","
                "\"score\":0.95,\"depth\":1,\"via\":[\"SAC-1\"],\"how\":\"mention\"}}")
        (concat "{\"event\":\"item\",\"item\":{\"id\":\"slack:C1/1700000000.000001\",\"source\":\"slack\","
                "\"label\":\"#reviews\",\"title\":\"review please\",\"url\":\"" related-items-e2e--slack-url "\","
                "\"status\":\"2026-11-02\",\"score\":0.8,\"depth\":2,\"via\":[\"SAC-1\",\"o/r#3\"],"
                "\"how\":\"mention\"}}")
        "{\"event\":\"progress\",\"depth\":2,\"checked\":5,\"kept\":3}"
        "{\"event\":\"done\",\"checked\":5,\"kept\":3,\"ms\":1200}")
  "The JSON lines of a walk that finds a ticket, a pull request and a thread.")

(defun related-items-e2e--result (label got want)
  "A harness result plist for LABEL comparing GOT with WANT."
  (list :label (format "related items: %s" label)
        :ok (equal got want) :got (format "%S" got) :want (format "%S" want)))

(defun related-items-e2e--seed-file ()
  "File the stand-in walk writes its seed to."
  (expand-file-name "related-seed.txt" e2e-work-dir))

(defun related-items-e2e--script (name tail)
  "Write the stand-in walk NAME: it saves its seed, then runs TAIL."
  (let ((file (expand-file-name name e2e-work-dir)))
    (with-temp-file file
      (insert "printf '%s' \"$2\" > " (shell-quote-argument (related-items-e2e--seed-file)) "\n"
              tail "\n"))
    file))

(defun related-items-e2e--seed ()
  "The seed the stand-in walk was last given, or nil."
  (when (file-exists-p (related-items-e2e--seed-file))
    (with-temp-buffer
      (insert-file-contents (related-items-e2e--seed-file))
      (buffer-string))))

(defun related-items-e2e--wait (buffer)
  "Wait up to 10 s for the walk in BUFFER to end."
  (let ((deadline (+ (float-time) 10)))
    ;; polls the walk process: there is no sequence to map over
    (while (and (buffer-live-p buffer)
                (eq 'running (plist-get (buffer-local-value 'related-items--state buffer) :phase))
                (< (float-time) deadline))
      (accept-process-output nil 0.05))))

(defun related-items-e2e--keys (keys)
  "Press KEYS, a key vector, with a guard against a read that never ends."
  (let ((guard (run-with-timer 10 nil (lambda ()
                                        (when (active-minibuffer-window)
                                          (abort-recursive-edit))))))
    (unwind-protect
        (condition-case err
            (progn (execute-kbd-macro keys) nil)
          ((error quit) err))
      (cancel-timer guard))))

(defun related-items-e2e--target-type (buffer text)
  "The first embark target type on TEXT in BUFFER."
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-min))
      (search-forward text)
      (goto-char (match-beginning 0))
      (plist-get (car (embark--targets)) :type))))

(defun related-items-e2e--forget-seed ()
  "Remove the seed the stand-in walk wrote last."
  (when (file-exists-p (related-items-e2e--seed-file))
    (delete-file (related-items-e2e--seed-file))))

;;; Cases

(defun related-items-e2e--walk-from (label text search type seed &optional ext)
  "Press f r on the TYPE target after SEARCH in a file holding TEXT.
LABEL names the target in the transcript; the walk must start from SEED.
EXT picks the file's mode, txt by default."
  (related-items-e2e--forget-seed)
  (let* ((act (e2e-act-case (list :label (format "related items: embark f r on a %s" label)
                                  :ext (or ext "txt") :text text :search search :type type
                                  :keys "f r" :want text)))
         (buffer (get-buffer (related-items--buffer-name seed))))
    (when buffer (related-items-e2e--wait buffer))
    (list act
          (related-items-e2e--result
           (format "f r on a %s walks from it in a results buffer" label)
           (list (related-items-e2e--seed)
                 (and buffer (buffer-local-value 'major-mode buffer))
                 (and buffer (plist-get (buffer-local-value 'related-items--state buffer) :phase)))
           (list seed 'related-items-mode 'done)))))

(defun related-items-e2e--results (buffer jira)
  "Check the targets and RET in the filled results BUFFER; JIRA, the ticket ones."
  (pop-to-buffer buffer)
  (delete-other-windows)
  (let (captured viewed)
    (append
     (list (related-items-e2e--result
            "each link and key is the embark target it is anywhere else"
            (list (related-items-e2e--target-type buffer "https://github.com/o/r/pull/3")
                  (related-items-e2e--target-type buffer related-items-e2e--slack-url)
                  (and jira (related-items-e2e--target-type buffer "SAC-2")))
            (list 'github-pr 'slack-message (and jira 'jira-ticket)))
           (related-items-e2e--result
            "the buffer is read-only, in normal state"
            (with-current-buffer buffer (list buffer-read-only evil-state))
            '(t normal))
           (cl-letf (((symbol-function 'slacko-thread-capture)
                      (lambda (&optional _url)
                        (interactive)
                        (push (thing-at-point 'url t) captured))))
             (with-current-buffer buffer
               (goto-char (point-min))
               (search-forward "via SAC-1 > o/r#3"))
             (let ((err (related-items-e2e--keys (kbd "RET"))))
               (related-items-e2e--result "RET on a thread's second line opens the thread"
                                          (list err captured)
                                          (list nil (list related-items-e2e--slack-url))))))
     (when jira
       (list (cl-letf (((symbol-function 'go-jira-view-ticket)
                        (lambda (ticket)
                          (interactive "sJira ticket number: ")
                          (push ticket viewed))))
               (pop-to-buffer buffer)
               (with-current-buffer buffer
                 (goto-char (point-min))
                 (search-forward "Tap fails again"))
               (let ((err (related-items-e2e--keys (kbd "RET"))))
                 (related-items-e2e--result "RET on a ticket views the ticket"
                                            (list err viewed) '(nil ("SAC-2"))))))))))

(defun related-items-e2e--bug-reference ()
  "Press f r on an ORG/REPO#N bug reference."
  (require 'bug-reference)
  (let ((bug-reference-bug-regexp bug-reference-bug-regexp)
        (bug-reference-url-format bug-reference-url-format))
    ;; scenarios run in load order, and the mode hook that installs the
    ;; org/repo#N regexp may not have run yet
    (init-bug-reference-mode-settings)
    (cl-letf (((symbol-function 'bug-reference-github-resolve-url) #'identity))
      (related-items-e2e--walk-from "bug reference" "see singer-io/tap-workday-raas#40 now" "#40"
                                    'bug-reference-link "singer-io/tap-workday-raas#40"))))

(defun related-items-e2e--refused ()
  "Press f r on a URL that no walk reads."
  (related-items-e2e--forget-seed)
  (let* ((text "see https://example.com/page now")
         (act (e2e-act-case (list :label "related items: f r on a URL that no walk reads"
                                  :ext "txt" :text text :search "example" :type 'url
                                  :keys "f r" :want text))))
    (related-items-e2e--result "f r on a URL that no walk reads refuses it and starts no walk"
                               (list (plist-get act :type) (car (plist-get act :err))
                                     (related-items-e2e--seed)
                                     (get-buffer "*related: example.com/page*"))
                               (list 'url 'user-error nil nil))))

(defun related-items-e2e--note-file ()
  "Write the note the stand-in walk finds, its heading on line 2."
  (let ((file (expand-file-name "notes.org" e2e-work-dir)))
    (with-temp-file file
      (insert "* 2026-12-14 Monday\n** Lewis asking about the driver\nSAC-1\n* Later\n"))
    file))

(defun related-items-e2e--note-line (file)
  "The JSON line of a find in the note FILE, at its heading on line 2."
  (json-serialize
   (list :event "item"
         :item (list :id "note:notes.org:2" :source "notes" :kind "note" :label "notes"
                     :title "Lewis asking about the driver" :url (concat "file://" file)
                     :path file :line 2 :status "2026-12-14 Monday" :score 0.9 :depth 1
                     :via ["SAC-1"] :how "mention"))))

(defun related-items-e2e--note (buffer file)
  "Check the find in the note FILE in the results BUFFER."
  (pop-to-buffer buffer)
  (delete-other-windows)
  (let ((type (related-items-e2e--target-type buffer (abbreviate-file-name file))))
    (with-current-buffer buffer
      (goto-char (point-min))
      (search-forward "Lewis asking about the driver"))
    (let* ((err (related-items-e2e--keys (kbd "RET")))
           (note (find-buffer-visiting file))
           (got (list type err
                      (and note (eq note (window-buffer (selected-window))))
                      (and note (with-current-buffer note
                                  (list (line-number-at-pos)
                                        (buffer-substring-no-properties (line-beginning-position)
                                                                        (line-end-position))))))))
      (when note (kill-buffer note))
      (related-items-e2e--result "a note is a file target, and RET opens it at its heading"
                                 got (list 'file nil t '(2 "** Lewis asking about the driver"))))))

(defun related-items-e2e--quit ()
  "Press q in the buffer of a walk that still runs."
  (let ((related-items-script
         (related-items-e2e--script
          "slow.sh" "echo '{\"event\":\"start\",\"depth\":2,\"seed\":{\"label\":\"SAC-7\"}}'; sleep 30")))
    (find-related-items "SAC-7")
    (let* ((buffer (get-buffer "*related: SAC-7*"))
           (process (get-buffer-process buffer))
           (err (related-items-e2e--keys (kbd "q")))
           (deadline (+ (float-time) 5)))
      ;; polls the walk process: there is no sequence to map over
      (while (and (process-live-p process) (< (float-time) deadline))
        (accept-process-output nil 0.05))
      (related-items-e2e--result "q quits, killing the buffer and its walk"
                                 (list err (buffer-live-p buffer) (process-live-p process))
                                 '(nil nil nil)))))

(defun related-items-e2e--thread ()
  "Press , R in a real Slack thread buffer."
  (if (not (require 'slacko-thread nil t))
      (list (list :label "related items: , R SKIPPED, no slacko here" :ok t :got "skip" :want "skip"))
    (let ((thread (generate-new-buffer "*related-e2e thread*"))
          (name (related-items--buffer-name related-items-e2e--slack-url)))
      (when-let* ((old (get-buffer name))) (kill-buffer old))
      (related-items-e2e--forget-seed)
      (unwind-protect
          (progn
            (with-current-buffer thread
              (insert "#+TITLE: #reviews\n#+SOURCE: " related-items-e2e--slack-url "\n\n* @al\nhi\n")
              (slacko-thread-mode)
              (goto-char (point-max)))
            (switch-to-buffer thread)
            (delete-other-windows)
            (let* ((state (buffer-local-value 'evil-state thread))
                   (err (related-items-e2e--keys (kbd ", R")))
                   (buffer (get-buffer name)))
              (when buffer (related-items-e2e--wait buffer))
              (list (related-items-e2e--result
                     ", R in a thread buffer walks from the thread's permalink"
                     (list state err (related-items-e2e--seed)
                           (and buffer (buffer-local-value 'major-mode buffer)))
                     (list 'normal nil related-items-e2e--slack-url 'related-items-mode)))))
        (kill-buffer thread)))))

(defun related-items-e2e ()
  "Walk from embark targets and a Slack thread, and drive the results buffer."
  (let ((fn (symbol-function 'find-related-items)))
    (when (autoloadp fn)
      (autoload-do-load fn 'find-related-items)))
  (require 'embark)
  (let* ((jira (and (memq 'jira active-modules) (require 'go-jira nil t) t))
         (pr "https://github.com/o/r/pull/3")
         (note (related-items-e2e--note-file))
         (lines (append (butlast related-items-e2e--lines 2)
                        (list (related-items-e2e--note-line note))
                        (last related-items-e2e--lines 2)))
         (related-items-program "sh")
         (related-items-script
          (related-items-e2e--script
           "walk.sh" (concat "cat <<'EOF'\n" (string-join lines "\n") "\nEOF"))))
    (unwind-protect
        (append
         (related-items-e2e--walk-from "pull request URL" (concat "see " pr " now") "github.com/o"
                                       'github-pr pr)
         (related-items-e2e--results (get-buffer (related-items--buffer-name pr)) jira)
         (list (related-items-e2e--note (get-buffer (related-items--buffer-name pr)) note))
         (if jira
             (related-items-e2e--walk-from "Jira ticket" "see SAC-1 soon" "SAC-" 'jira-ticket "SAC-1")
           (list (list :label "related items: embark f r on a Jira ticket SKIPPED, no jira module here"
                       :ok t :got "skip" :want "skip")))
         (related-items-e2e--walk-from "Slack permalink" (concat "see " related-items-e2e--slack-url " now")
                                       "qlikdev" 'slack-message related-items-e2e--slack-url)
         (related-items-e2e--walk-from "Slack link in an org file"
                                       (concat "* x\nsee [[" related-items-e2e--slack-url "][the thread]] now\n")
                                       "qlikdev" 'org-url-link related-items-e2e--slack-url "org")
         (related-items-e2e--walk-from "Slack link in markdown"
                                       (concat "see [the thread](" related-items-e2e--slack-url ") now\n")
                                       "qlikdev" 'markdown-link related-items-e2e--slack-url "md")
         (list (related-items-e2e--refused))
         (related-items-e2e--bug-reference)
         (list (related-items-e2e--quit))
         (related-items-e2e--thread))
      (discard-input)
      (mapc #'kill-buffer
            (seq-filter (lambda (buffer) (string-prefix-p "*related: " (buffer-name buffer)))
                        (buffer-list))))))

(add-to-list 'e2e-scenarios #'related-items-e2e)
