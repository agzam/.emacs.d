;;; tests/ai/eca-tests.el --- ai/autoload/eca.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)
(require 'spec-test)
;; for `truncate-string-ellipsis', which Emacs 31 does not autoload
(require 'mule-util)

;; eca's macro, defined before the module loads so its calls expand to it
;; rather than to a call of an unknown function.
(defmacro eca-chat--with-current-buffer (buffer &rest body)
  `(with-current-buffer ,buffer ,@body))

;; eca's session, defined before the module loads so `setf' of a slot expands.
(cl-defstruct (eca--session (:constructor eca-tests--session))
  id status workspace-folders chats last-chat-buffer project-name process tool-servers)

;; Loading registers advice against not-yet-defined eca functions; that is
;; the boot-time behavior too (advice takes effect when eca loads).
(load-module-file "modules/ai/autoload/eca.el")

;; eca is absent here; declare the per-chat selection the seeding advice
;; overrides, which eca-chat.el would otherwise provide.
(defvar eca-chat--selected-agent nil)
(defvar eca-chat--selected-trust nil)

;; config.el's defcustom; the module file only declares it, and a bodiless
;; `defvar' marks a variable special just inside its own file, so binding it
;; from here needs the global declaration.
(defvar eca-archive-dir nil)

(load-module-file "modules/writing/autoload/input-method.el")

(describe "eca-chat-input-method-module-a"
  (let ((stock (lambda (_session keyword) (format "stock %s" keyword))))
    (it "renders the input method for the :input-method module"
      (with-temp-buffer
        (activate-input-method "russian-computer")
        (expect (eca-chat-input-method-module-a stock 'session :input-method)
                :to-equal " RU ")))

    (it "renders nothing for it without an input method"
      (with-temp-buffer
        (expect (eca-chat-input-method-module-a stock 'session :input-method)
                :to-equal "")))

    (it "leaves eca's own modules to eca"
      (expect (eca-chat-input-method-module-a stock 'session :trust)
              :to-equal "stock :trust"))))

(describe "eca-chat-delete-confirm-a"
  (it "lets the delete through once confirmed"
    (spy-on 'yes-or-no-p :and-return-value t)
    (expect (eca-chat-delete-confirm-a) :to-be-truthy))

  ;; :before-while, so a nil here means `eca-chat-delete' never runs
  (it "stops the delete when declined"
    (spy-on 'yes-or-no-p :and-return-value nil)
    (expect (eca-chat-delete-confirm-a) :to-be nil))

  (it "guards the command itself"
    (expect (advice-member-p 'eca-chat-delete-confirm-a 'eca-chat-delete)
            :to-be-truthy)))

(defconst eca-tests--slug-text-gen
  (gen/fmap (lambda (parts) (apply #'concat parts))
            (gen/list (gen/elements '("a" "Z" "9" " " "-" "." ".." "--" "/" ":" "\n" "\t"
                                      "é" "*" "|" "\"" "\\" "<" "\1"))))
  "Text made of the pieces a title slug has to clean up.")

(describe "eca-archive--slugify"
  (it "returns empty string for nil or blank input"
    (expect (eca-archive--slugify nil) :to-equal "")
    (expect (eca-archive--slugify "  ") :to-equal ""))

  (it "collapses whitespace and filename-illegal characters into hyphens"
    (expect (eca-archive--slugify "a b/c:d*e?f") :to-equal "a-b-c-d-e-f"))

  (it "trims stray hyphens and dots at both ends"
    (expect (eca-archive--slugify "..hello world--") :to-equal "hello-world"))

  (it "drops text properties"
    (expect (eca-archive--slugify (propertize "hi there" 'face 'bold))
            :to-equal "hi-there"))

  (it "caps length at 72 characters"
    (expect (length (eca-archive--slugify (make-string 100 ?a)))
            :to-equal 72))

  (it "cuts a 73-character slug to 72 and leaves a 72-character one whole"
    (expect (eca-archive--slugify (make-string 73 ?a)) :to-equal (make-string 72 ?a))
    (expect (eca-archive--slugify (make-string 72 ?a)) :to-equal (make-string 72 ?a)))

  (it "trims a hyphen the cap leaves at the end"
    (expect (eca-archive--slugify (concat (make-string 71 ?a) " bcd"))
            :to-equal (make-string 71 ?a)))

  (it "gives a filename-safe slug for any text, and keeps a slug as it is"
    (tc/checking "slug rules" (:num-tests 100 :max-size 30)
        [text eca-tests--slug-text-gen]
      (let ((slug (eca-archive--slugify text)))
        (expect (string-match-p "[\0-\37 \t\n/\\:*?\"<>|]\\|--\\|\\`[-.]\\|[-.]\\'" slug)
                :to-be nil)
        (expect (<= (length slug) 72) :to-be t)
        (expect (eca-archive--slugify slug) :to-equal slug)))))

(describe "eca-archive--chat-file-name"
  (it "includes the slugified title when non-empty"
    (expect (eca-archive--chat-file-name "proj" "My: Chat" "abc12345")
            :to-equal "proj__My-Chat_abc12345.md"))

  (it "falls back to project and id when the title slugifies away"
    (expect (eca-archive--chat-file-name "proj" nil "abc12345")
            :to-equal "proj_abc12345.md")
    (expect (eca-archive--chat-file-name "proj" "///" "abc12345")
            :to-equal "proj_abc12345.md")))

;; chat/history items shaped like the server's: a stored text starts with a
;; newline, and tool outputs are a vector of text contents.
(defun eca-tests--item (role content)
  "A chat/history item from ROLE carrying CONTENT."
  (list :chatId "c1" :role role :content content))

(defun eca-tests--prompt (text)
  "The prompt TEXT as the server stores it."
  (eca-tests--item "user" (list :type "text" :contentId "u1" :text (concat "\n" text))))

(defun eca-tests--answer (text)
  "The assistant's answer TEXT."
  (eca-tests--item "assistant" (list :type "text" :text (concat "\n" text))))

(defun eca-tests--call (name &rest props)
  "A finished call of tool NAME; PROPS add to its content or override it."
  (eca-tests--item "assistant" (append props (list :type "toolCalled" :name name :server "eca"))))

(defun eca-tests--output (&rest texts)
  "Tool outputs holding TEXTS."
  (apply #'vector (mapcar (lambda (text) (list :type "text" :text text)) texts)))

(describe "eca-archive--prompt"
  (it "keeps what the user typed and drops what eca stored after it"
    (expect (eca-archive--prompt
             (eca-tests--prompt
              (concat "Fix the parser\nplease\n"
                      "<editor-state description=\"x\">\n<cursor path=\"/a\"/>\n</editor-state>\n"
                      "<additionalContext>\nstyle reminder\n</additionalContext>")))
            :to-equal "Fix the parser\nplease"))

  ;; an attached file can hold anything, its closing tag included
  (it "drops attached contexts whatever they hold"
    (expect (eca-archive--prompt
             (eca-tests--prompt "Look at @a.el\n<contexts description=\"x\">\n</contexts>\n</contexts>"))
            :to-equal "Look at @a.el"))

  (it "is nil for what tools send in the user role"
    (dolist (text '("[eca-ghostel] *eca-ghostel: ci* exited 0 after 18.7s. Read it with (eca-ghostel-output \"*eca-ghostel: ci*\")."
                    "Background job job-1 (`make test`) completed with exit code 0."
                    "The conversation was compacted/summarized, consider this summary:\nwe fixed it"))
      (expect (eca-archive--prompt (eca-tests--prompt text)) :to-be nil)))

  (it "keeps the first character of a prompt stored without a leading newline"
    (expect (eca-archive--prompt (eca-tests--item "user" '(:type "text" :text "Fix it")))
            :to-equal "Fix it"))

  (it "is nil for anything but typed user text"
    (expect (eca-archive--prompt (eca-tests--answer "Done.")) :to-be nil)
    (expect (eca-archive--prompt (eca-tests--call "grep")) :to-be nil)
    (expect (eca-archive--prompt (eca-tests--prompt "<editor-state>\n</editor-state>"))
            :to-be nil)))

;; chat/history items as the server sends them, parsed into plists.
(s/def :eca/role '("user" "assistant"))
(s/def :eca/parentChatId stringp)
(s/def :eca.content/type '("text" "toolCalled" "toolCallRejected" "toolCallRun" "reasonStarted"))
(s/def :eca.content/text stringp)
(s/def :eca.content/name '("grep" "edit_file" "task"))
(s/def :eca.content/server '("eca" "git"))
(s/def :eca.content/summary stringp)
(s/def :eca.content/error booleanp)
(s/def :eca.output/text stringp)
(s/def :eca/output (s/keys :opt-un [:eca.output/text]))
(s/def :eca.content/outputs (s/coll-of :eca/output :kind vectorp :max-count 3))
(s/def :eca.details/type '("fileChange"))
(s/def :eca.details/path stringp)
(s/def :eca.details/linesAdded natnump)
(s/def :eca.details/linesRemoved natnump)
(s/def :eca.content/details
       (s/keys :req-un [:eca.details/type :eca.details/path]
               :opt-un [:eca.details/linesAdded :eca.details/linesRemoved]))
(s/def :eca/content
       (s/keys :req-un [:eca.content/type]
               :opt-un [:eca.content/text :eca.content/name :eca.content/server
                        :eca.content/summary :eca.content/error :eca.content/outputs
                        :eca.content/details]))
(s/def :eca/history-item (s/keys :req-un [:eca/role :eca/content] :opt-un [:eca/parentChatId]))
(s/def :eca/history (s/coll-of :eca/history-item :kind vectorp :max-count 6))

(s/fdef eca-archive--prompt :args (s/cat :item :eca/history-item) :ret (s/nilable stringp))
(s/fdef eca-archive--activity :args (s/cat :events :eca/history) :ret (s/nilable stringp))
(s/fdef eca-archive--render :args (s/cat :items :eca/history) :ret stringp)

(describe "chat/history items"
  (it "describes the items these specs build"
    (dolist (item (list (eca-tests--prompt "p") (eca-tests--answer "a")
                        (eca-tests--call "grep" :error t :outputs (eca-tests--output "x"))
                        (eca-tests--call "edit_file" :details '(:type "fileChange" :path "/a"
                                                                 :linesAdded 1))))
      (expect item :to-conform-to :eca/history-item)))

  (it "takes any history to a prompt or nil, a summary or nil, and a transcript"
    (stest/checking 'eca-archive--prompt '(:spec-test-check/opts (:num-tests 50 :max-size 10)))
    (stest/checking 'eca-archive--activity '(:spec-test-check/opts (:num-tests 50 :max-size 10)))
    (stest/checking 'eca-archive--render '(:spec-test-check/opts (:num-tests 50 :max-size 10)))))

(defconst eca-tests--history-gen
  (gen/list (gen/one-of [(gen/fmap (lambda (n) (list :prompt (format "ask %d" n))) gen/nat)
                         (gen/fmap (lambda (n) (eca-tests--answer (format "a%d" n))) gen/nat)
                         (gen/fmap #'eca-tests--call (gen/elements '("grep" "read_file")))
                         (gen/return (append (eca-tests--answer "inner")
                                             '(:parentChatId "sub")))]))
  "Histories with (:prompt TEXT) standing for the prompt TEXT.")

(describe "eca-archive--turns"
  (it "gives back every item after the first prompt, in order, minus subagent ones"
    (tc/checking "turns flatten back" (:num-tests 100 :max-size 20)
        [marked eca-tests--history-gen]
      (let ((items (mapcar (lambda (item)
                             (if (eq (car item) :prompt)
                                 (eca-tests--prompt (cadr item))
                               item))
                           marked)))
        (expect (seq-mapcat (lambda (turn) (cons (list :prompt (car turn)) (cdr turn)))
                            (eca-archive--turns items))
                :to-equal (thread-last
                            marked
                            (seq-remove (lambda (item) (plist-get item :parentChatId)))
                            (seq-drop-while (lambda (item) (not (eq (car item) :prompt)))))))))

  (it "puts each item under the prompt before it"
    (let ((turns (eca-archive--turns
                  (list (eca-tests--prompt "one") (eca-tests--answer "a1")
                        (eca-tests--prompt "two") (eca-tests--call "grep")
                        (eca-tests--answer "a2")))))
      (expect (mapcar #'car turns) :to-equal '("one" "two"))
      (expect (mapcar #'length turns) :to-equal '(2 3))))

  ;; a job report arrives between the tool calls of the turn that started it
  (it "keeps a tool's message inside the turn it arrived in"
    (expect (mapcar #'car (eca-archive--turns
                           (list (eca-tests--prompt "one")
                                 (eca-tests--prompt "Background job job-2 (`x`) completed with exit code 0.")
                                 (eca-tests--answer "a1"))))
            :to-equal '("one")))

  (it "leaves out subagent items and items ahead of the first prompt"
    (expect (eca-archive--turns
             (list (eca-tests--answer "orphan")
                   (eca-tests--prompt "one")
                   (append (eca-tests--answer "inner") '(:parentChatId "sub"))
                   (eca-tests--answer "a1")))
            :to-equal (list (list "one" (eca-tests--answer "a1"))))))

(describe "eca-archive--activity"
  (it "counts the calls per tool, the most used first"
    (expect (eca-archive--activity
             (list (eca-tests--call "grep") (eca-tests--call "read_file")
                   (eca-tests--call "read_file")))
            :to-equal "Tools: 3 calls - read_file 2, grep 1"))

  (it "counts neither eca's task list nor a call that is still running"
    (expect (eca-archive--activity
             (list (eca-tests--call "task") (eca-tests--call "grep" :type "toolCallRunning")))
            :to-be nil))

  (it "sums what each file gained and lost, leaving out a failed edit"
    (expect (eca-archive--activity
             (list (eca-tests--call "edit_file" :details '(:type "fileChange" :path "/w/a.el"
                                                           :linesAdded 3 :linesRemoved 1))
                   (eca-tests--call "edit_file" :details '(:type "fileChange" :path "/w/a.el"
                                                           :linesAdded 2 :linesRemoved 0))
                   (eca-tests--call "write_file" :details '(:type "fileChange" :path "/w/b.el"
                                                            :linesAdded 9 :linesRemoved 0))
                   (eca-tests--call "edit_file" :error t :outputs (eca-tests--output "no match")
                                    :details '(:type "fileChange" :path "/w/c.el"
                                               :linesAdded 1 :linesRemoved 1))))
            :to-equal (string-join '("Tools: 4 calls - edit_file 3, write_file 1"
                                     "Changed:"
                                     "- /w/a.el (+5 -1)"
                                     "- /w/b.el (+9 -0)"
                                     "- failed: edit_file: no match")
                                   "\n")))

  ;; git and shell calls lead their output with an exit code and a header
  (it "gives a failure the line that says why it failed"
    (expect (eca-archive--activity
             (list (eca-tests--call "git" :summary "Git commit: fix" :error t
                                    :outputs (eca-tests--output
                                              "Exit code: 128"
                                              "Stderr:\nfatal: Unable to create 'index.lock': File exists."))))
            :to-equal (concat "Tools: 1 call - git 1\n"
                              "- failed: Git commit: fix: fatal: Unable to create 'index.lock': File exists.")))

  (it "names a rejected call"
    (expect (eca-archive--activity
             (list (eca-tests--call "shell_command" :type "toolCallRejected"
                                    :summary "$ docker run x")))
            :to-equal "Tools: 1 call - shell_command 1\n- rejected: $ docker run x")))

(describe "eca-archive--tool-counts"
  (it "keeps tools used equally often in the order first used"
    (expect (eca-archive--tool-counts (list (eca-tests--call "grep") (eca-tests--call "read_file")))
            :to-equal '("grep 1" "read_file 1")))

  (it "names each tool once with its count, the most used first"
    (tc/checking "tool counts" (:num-tests 100 :max-size 20)
        [names (gen/list (gen/elements '("grep" "read_file" "edit_file" "git")))]
      (let* ((rows (mapcar (lambda (row) (split-string row " "))
                           (eca-archive--tool-counts (mapcar #'eca-tests--call names))))
             (counts (mapcar (lambda (row) (string-to-number (cadr row))) rows)))
        (expect (mapcar #'car rows) :to-have-same-items-as (seq-uniq names))
        (dolist (row rows)
          (expect (string-to-number (cadr row))
                  :to-equal (seq-count (lambda (name) (equal name (car row))) names)))
        (expect counts :to-equal (reverse (sort (copy-sequence counts) #'<)))))))

(describe "eca-archive--changed-files"
  (it "counts a line total the edit leaves out as zero"
    (expect (eca-archive--changed-files
             (list (eca-tests--call "write_file" :details '(:type "fileChange" :path "/w/n.el"
                                                             :linesAdded 4))))
            :to-equal '("- /w/n.el (+4 -0)"))))

(describe "eca-archive--failures"
  (it "gives a failure with no text output an empty reason"
    (expect (eca-archive--failures
             (list (eca-tests--call "grep" :error t :outputs (vector '(:type "image")))))
            :to-equal '("- failed: grep: ")))

  (it "cuts a long reason to 100 columns"
    (expect (eca-archive--failures
             (list (eca-tests--call "grep" :error t
                                    :outputs (eca-tests--output (make-string 150 ?x)))))
            :to-equal (list (concat "- failed: grep: " (make-string 97 ?x) "...")))))

(describe "eca-archive--render"
  (it "heads each turn with its prompt, sums up its tools, then gives the answers"
    (expect (eca-archive--render
             (list (eca-tests--prompt "Fix it")
                   (eca-tests--item "assistant" '(:type "reasonStarted" :id "r1"))
                   (eca-tests--item "assistant" '(:type "reasonFinished" :id "r1" :totalTimeMs 0))
                   (eca-tests--answer "Looking.")
                   (eca-tests--item "assistant" '(:type "toolCallRun" :name "grep" :server "eca"))
                   (eca-tests--call "grep")
                   (eca-tests--answer "Fixed.")
                   (eca-tests--prompt "Thanks")))
            :to-equal "# Fix it\n\nTools: 1 call - grep 1\n\nLooking.\n\nFixed.\n\n# Thanks\n"))

  (it "skips an answer that carries no text"
    (expect (eca-archive--render
             (list (eca-tests--prompt "Fix it")
                   (eca-tests--item "assistant" '(:type "text"))))
            :to-equal "# Fix it\n"))

  (it "quotes a prompt in full when the heading holds only its first line"
    (expect (eca-archive--render (list (eca-tests--prompt "First line\n\nsecond line")))
            :to-equal "# First line\n\n> First line\n> \n> second line\n"))

  (it "cuts a long first line short in the heading"
    (expect (car (split-string (eca-archive--render
                                (list (eca-tests--prompt (make-string 200 ?a))))
                               "\n"))
            :to-equal (concat "# " (make-string 87 ?a) "..."))))

(describe "eca-chat-buffer-name"
  (it "falls back to Empty chat"
    (expect (eca-chat-buffer-name) :to-equal "eca-chat - Empty chat"))
  (it "embeds the title"
    (expect (eca-chat-buffer-name "Fix parser") :to-equal "eca-chat - Fix parser")))

(defconst eca-tests--text-gen
  (gen/fmap (lambda (parts) (apply #'concat parts))
            (gen/list (gen/elements '("a" "Z" "0" " " "\"" "\\" "\n" "\t" "é" "—"
                                      "-->" "(" ")" ":"))))
  "Text made of the pieces a metadata line has to survive.")

(defconst eca-tests--meta-gen
  (gen/let [id (gen/fmap (lambda (s) (concat "c" s)) gen/string-alphanumeric)
            workspace eca-tests--text-gen
            model eca-tests--text-gen
            project eca-tests--text-gen
            title (gen/one-of [(gen/return nil) eca-tests--text-gen])]
    (list :id id :workspace workspace :model model :project project :title title))
  "Metadata plists as `eca-archive-chat' builds them.")

(describe "eca-archive--write"
  :var (dir)
  (before-each
    (setq dir (file-name-as-directory (make-temp-file "eca-archive" t))))
  (after-each
    (delete-directory dir t))

  (it "makes the directory it writes into, and returns the file"
    (let ((file (expand-file-name "new/proj_abcdef12.md" dir)))
      (expect (eca-archive--write file '(:id "abcdef1234") []) :to-equal file)
      (expect (file-exists-p file) :to-be t)))

  (it "keeps a field holding a line break on the metadata line"
    (let ((meta '(:id "c" :workspace "\n" :model "" :project "" :title nil)))
      (expect (eca-archive--read-meta
               (eca-archive--write (expand-file-name "p_c.md" dir) meta []))
              :to-equal meta)))

  (it "reads back the metadata it wrote, whatever text it holds"
    (tc/checking "metadata round trip" (:num-tests 100 :max-size 20)
        [meta eca-tests--meta-gen]
      (expect (eca-archive--read-meta
               (eca-archive--write (expand-file-name "p.md" dir) meta []))
              :to-equal meta))))

(describe "eca-archive--read-meta"
  (it "reads the metadata plist from the first line"
    (let ((f (make-temp-file "eca-archive" nil ".md")))
      (unwind-protect
          (progn
            (with-temp-file f
              (insert "<!-- eca: (:id \"abc\" :workspace \"/w/\" :model \"m\") -->\n\nbody\n"))
            (let ((meta (eca-archive--read-meta f)))
              (expect (plist-get meta :id) :to-equal "abc")
              (expect (plist-get meta :workspace) :to-equal "/w/")))
        (delete-file f))))

  (it "returns nil when the file has no metadata line"
    (let ((f (make-temp-file "eca-archive" nil ".md")))
      (unwind-protect
          (progn
            (with-temp-file f (insert "just a markdown file\n"))
            (expect (eca-archive--read-meta f) :to-be nil))
        (delete-file f))))

  (it "returns nil for a first line that opens the comment but never closes it"
    (let ((f (make-temp-file "eca-archive" nil ".md" "<!-- eca: (:id \"x\")\n")))
      (unwind-protect (expect (eca-archive--read-meta f) :to-be nil)
        (delete-file f))))

  (it "returns nil for a first line that closes a comment it never opened"
    (let ((f (make-temp-file "eca-archive" nil ".md" "(:id \"x\") -->\n")))
      (unwind-protect (expect (eca-archive--read-meta f) :to-be nil)
        (delete-file f)))))

;; What `eca-archive--entry' hands the picker and the continue command.
(s/def :eca.entry/file stringp)
(s/def :eca.entry/id stringp)
(s/def :eca.entry/workspace (s/nilable stringp))
(s/def :eca.entry/model (s/nilable stringp))
(s/def :eca.entry/project (s/nilable stringp))
(s/def :eca.entry/title (s/nilable stringp))
(s/def :eca.entry/time consp)
(s/def :eca/archive-entry
       (s/keys :req-un [:eca.entry/file :eca.entry/id :eca.entry/workspace :eca.entry/model
                        :eca.entry/project :eca.entry/title :eca.entry/time]))

(defun eca-tests--archive-dir (&rest files)
  "A throwaway archive dir holding FILES, each (NAME META-PLIST . BODY).
A nil META writes no metadata line.  Files are stamped a minute apart in
the order given, oldest first, so recency is deterministic."
  (let ((dir (file-name-as-directory (make-temp-file "eca-archive" t)))
        (stamp (encode-time '(0 0 12 1 1 2020 nil -1 nil))))
    (pcase-dolist (`(,name ,meta . ,body) files)
      (let ((file (expand-file-name name dir)))
        (with-temp-file file
          (when meta (insert (format "<!-- eca: %S -->\n\n" meta)))
          (insert (or body "body\n")))
        (set-file-times file (time-add stamp (* 60 (cl-position name (mapcar #'car files)
                                                               :test #'equal))))))
    dir))

(describe "eca-archive--parse-name"
  (it "splits project, title and id"
    (expect (eca-archive--parse-name "/a/emacs.d__Fixing-the-thing_1b22794a.md")
            :to-equal '("emacs.d" . "Fixing-the-thing")))

  (it "reads a name whose title slugified away"
    (expect (eca-archive--parse-name "/a/emacs.d_1b22794a.md")
            :to-equal '("emacs.d" . nil)))

  ;; project names carry underscores, so the first `__' has to win
  (it "keeps an underscore inside the project name out of the title"
    (expect (eca-archive--parse-name "/a/my_proj__Some-title_1b22794a.md")
            :to-equal '("my_proj" . "Some-title")))

  (it "falls back to the whole name when nothing matches"
    (expect (eca-archive--parse-name "/a/notes.md") :to-equal '("notes" . nil))))

(describe "eca-archive--entry"
  (it "prefers the title and project the metadata records"
    (let* ((dir (eca-tests--archive-dir
                 '("proj__Slugged-title_abc12345.md"
                   (:id "abc12345-full" :workspace "/w/" :model "m"
                    :project "real-proj" :title "Real Title: with punctuation"))))
           (entry (eca-archive--entry
                   (expand-file-name "proj__Slugged-title_abc12345.md" dir))))
      (expect entry :to-conform-to :eca/archive-entry)
      (expect (plist-get entry :id) :to-equal "abc12345-full")
      (expect (plist-get entry :project) :to-equal "real-proj")
      (expect (plist-get entry :title) :to-equal "Real Title: with punctuation")
      (expect (plist-get entry :workspace) :to-equal "/w/")))

  ;; the 300-odd archives written before the metadata carried them
  (it "falls back to the file name when the metadata predates them"
    (let* ((dir (eca-tests--archive-dir
                 '("proj__Slugged-title_abc12345.md"
                   (:id "abc12345-full" :workspace "/w/" :model "m"))))
           (entry (eca-archive--entry
                   (expand-file-name "proj__Slugged-title_abc12345.md" dir))))
      (expect entry :to-conform-to :eca/archive-entry)
      (expect (plist-get entry :project) :to-equal "proj")
      (expect (plist-get entry :title) :to-equal "Slugged-title")))

  (it "ignores a markdown file that records no chat"
    (let ((dir (eca-tests--archive-dir '("stray.md" nil))))
      (expect (eca-archive--entry (expand-file-name "stray.md" dir)) :to-be nil))))

(describe "eca-archive-entries"
  (it "lists the most recently written chat first"
    (let ((eca-archive-dir
           (eca-tests--archive-dir
            '("proj_aaaaaaaa.md" (:id "aaaaaaaa" :title "oldest"))
            '("proj_bbbbbbbb.md" (:id "bbbbbbbb" :title "middle"))
            '("proj_cccccccc.md" (:id "cccccccc" :title "newest")))))
      (expect (mapcar (lambda (e) (plist-get e :title)) (eca-archive-entries))
              :to-equal '("newest" "middle" "oldest"))))

  (it "skips files that are not archived chats"
    (let ((eca-archive-dir
           (eca-tests--archive-dir '("proj_aaaaaaaa.md" (:id "aaaaaaaa" :title "kept"))
                                   '("README.md" nil))))
      (expect (length (eca-archive-entries)) :to-equal 1)))

  (it "returns nothing when the archive dir does not exist"
    (let ((eca-archive-dir "/definitely/not/here/"))
      (expect (eca-archive-entries) :to-be nil))))

(describe "eca-archive--table"
  (it "keeps the entries in the order given"
    (let ((table (eca-archive--table
                  '((:id "aaaaaaaa1" :project "p" :title "second")
                    (:id "bbbbbbbb1" :project "p" :title "first")))))
      (expect (mapcar (lambda (row) (string-trim (car row))) table)
              :to-equal '("p  second" "p  first"))))

  ;; the point of the columns: every title starts in the same place, whatever
  ;; the project name beside it
  (it "pads the project column so the titles line up"
    (let ((table (eca-archive--table
                  '((:id "a" :project "short" :title "one")
                    (:id "b" :project "a-much-longer-project" :title "two")))))
      (expect (mapcar (lambda (row) (string-match-p "one\\|two" (car row))) table)
              :to-equal '(22 22))))

  (it "gives every row the same width, so annotations cannot go ragged"
    (let* ((table (eca-archive--table
                   '((:id "a" :project "p" :title "a short one")
                     (:id "b" :project "longer-project" :title "a considerably longer title"))))
           (widths (mapcar (lambda (row) (string-width (car row))) table)))
      (expect (car widths) :to-equal (cadr widths))))

  ;; one enormous title would otherwise push every date below it out of line
  (it "truncates a title past the column cap"
    (let* ((long (make-string 100 ?x))
           (label (caar (eca-archive--table (list (list :id "a" :project "p" :title long))))))
      (expect (string-width label) :to-equal 63)
      (expect label :not :to-match long)))

  ;; a repeated label would otherwise make `assoc' hand back the wrong chat
  (it "disambiguates a repeated project and title with the chat id"
    (let ((table (eca-archive--table
                  '((:id "aaaaaaaa-1111" :project "p" :title "same")
                    (:id "bbbbbbbb-2222" :project "p" :title "same")))))
      (expect (mapcar (lambda (row) (string-trim (car row))) table)
              :to-equal '("p  same" "p  same  [bbbbbbbb]"))
      (expect (plist-get (cdr (nth 1 table)) :id) :to-equal "bbbbbbbb-2222")))

  (it "names an untitled chat rather than showing a blank"
    (expect (string-trim (caar (eca-archive--table '((:id "a" :project "p" :title nil)))))
            :to-equal "p  untitled")))

(describe "eca-archive--column"
  (it "pads a missing text to blanks"
    (expect (eca-archive--column nil 3) :to-equal "   "))

  (it "marks a cut text with an ellipsis"
    (expect (eca-archive--column "abcdefgh" 6) :to-match "\\`abc")
    (expect (eca-archive--column "abcdefgh" 6) :to-equal
            (concat (substring "abcdef" 0 (- 6 (string-width (truncate-string-ellipsis))))
                    (truncate-string-ellipsis))))

  ;; truncate-string-to-width cannot cut to a width narrower than its
  ;; ellipsis, three columns where a batch Emacs lacks …; the callers cap
  ;; a column at 20 columns and up, so none asks for that
  (it "fills exactly the width, keeping a text that fits"
    (tc/checking "column width" (:num-tests 100 :max-size 15)
        [text (gen/fmap (lambda (parts) (apply #'concat parts))
                        (gen/list (gen/elements '("a" "Z" " " "é" "中" "-"))))
         width (gen/choose (string-width (truncate-string-ellipsis)) 12)]
      (let ((cell (eca-archive--column text width)))
        (expect (string-width cell) :to-equal width)
        (if (<= (string-width text) width)
            (progn (expect (string-prefix-p text cell) :to-be t)
                   (expect (string-blank-p (substring cell (length text))) :to-be-truthy))
          (expect (string-suffix-p (truncate-string-ellipsis) (string-trim-right cell))
                  :to-be t))))))

(describe "eca-archive--project"
  (it "marks an entry without a project"
    (expect (eca-archive--project '(:id "a")) :to-equal "?")))

(describe "eca-archive--width"
  (it "is zero for no entries, or for fields that render empty"
    (expect (eca-archive--width nil #'eca-archive--project 20) :to-equal 0)
    (expect (eca-archive--width '((:project "")) #'eca-archive--project 20) :to-equal 0)))

(describe "eca-archive--annotation-function"
  (it "puts two spaces between the widest row and its date"
    (let* ((table (eca-archive--table
                   (list (list :id "a" :project "p" :title "one" :time '(0 0))
                         (list :id "b" :project "p" :title "a longer one" :time '(0 0)))))
           (annotate (eca-archive--annotation-function table)))
      (expect (funcall annotate (car (nth 1 table))) :to-match "\\`  [0-9]"))
    (expect (funcall (eca-archive--annotation-function (list (list "" :time '(0 0)))) "")
            :to-match "\\`  [0-9]"))

  (it "starts every date in the same column, including a uniquified row"
    (let* ((table (eca-archive--table
                   '((:id "aaaaaaaa-1" :project "p" :title "same")
                     (:id "bbbbbbbb-2" :project "p" :title "same")
                     (:id "cccccccc-3" :project "p" :title "other"))))
           (annotate (eca-archive--annotation-function table))
           (columns (mapcar (lambda (row)
                              (+ (string-width (car row))
                                 (- (string-width (funcall annotate (car row)))
                                    (string-width (string-trim (funcall annotate (car row)))))))
                            table)))
      (expect (seq-uniq columns) :to-have-same-items-as (list (car columns)))))

  (it "dates each row from its own archive" ; not from whatever row was first
    (let* ((table (eca-archive--table
                   (list (list :id "a" :project "p" :title "one"
                               :time (encode-time '(0 0 12 1 1 2020 nil -1 nil)))
                         (list :id "b" :project "p" :title "two"
                               :time (encode-time '(0 0 12 2 2 2021 nil -1 nil))))))
           (annotate (eca-archive--annotation-function table)))
      (expect (funcall annotate (car (nth 0 table))) :to-match "2020-01-01")
      (expect (funcall annotate (car (nth 1 table))) :to-match "2021-02-02")))

  (it "ignores a label it does not know"
    (expect (funcall (eca-archive--annotation-function nil) "nope") :to-be nil)))

(describe "eca-archive--completion-table"
  (it "tells completion not to reorder the candidates"
    (let ((metadata (funcall (eca-archive--completion-table '("b" "a"))
                             "" nil 'metadata)))
      (expect (alist-get 'display-sort-function (cdr metadata)) :to-be #'identity)
      (expect (alist-get 'cycle-sort-function (cdr metadata)) :to-be #'identity)))

  (it "still completes over the labels"
    (expect (funcall (eca-archive--completion-table '("proj  one" "proj  two"))
                     "proj" nil t)
            :to-have-same-items-as '("proj  one" "proj  two"))))

;; eca is absent from the batch harness, so the session plumbing the
;; continue path drives is stood in for here.  The e2e scenario asserts the
;; real symbols exist and still take these shapes, so a rename upstream
;; cannot leave these specs passing against a fiction.  The session struct
;; is defined above the module load, which expands `setf' of its slots.

(defvar eca--sessions nil)
(defvar eca-chat-history-page-size 50)

(defun eca-vals (plist)
  (cl-loop for (_k v) on plist by #'cddr collect v))
(defun eca-get (plist key) (plist-get plist key #'equal))
(defun eca-info (&rest _))
(defun eca-warn (&rest _))
;; upstream's eca-error only messages - it does not signal, so nothing may
;; use it to abort
(defun eca-error (fmt &rest args) (apply #'message fmt args))
(defun eca-assert-session-running (_session))
(defun eca-api-request-async (&rest _))
(defun eca-create-session (&rest _))
(defun eca-process-start (&rest _))
(defun eca--initialize (&rest _))
(defun eca--handle-message (&rest _))
(defun eca-session () nil)
(defun eca-process-running-p (_session) t)
(defun eca-providers--do-login (&rest _))
(defun eca-api-notify (&rest _))
(defun eca-chat--force-tab-line-update ())
(defun eca-chat--apply-history-meta (_meta))
(defun eca-chat--refresh-load-older-control ())
(defun eca-chat--protect-non-prompt ())
(defun eca-chat-open (_session))
(defun eca-chat--kill-empty-welcome-buffer (&rest _))


(defun eca-tests--resume-annotation (model count age)
  "Upstream's resume annotation for MODEL, COUNT and AGE, faces and all."
  (concat (when model (propertize (concat "  " model) 'face 'shadow))
          (when count (propertize (format "  %d msgs" count) 'face 'shadow))
          (when age (propertize (concat "  " age) 'face 'eca-chat-elapsed-time-face))))

(defconst eca-tests--model-gen
  (gen/fmap (lambda (parts) (concat "m" (apply #'concat parts) "x"))
            (gen/list (gen/elements '("a" "4" "-" "/" "." " "))))
  "Model names: no edge blanks, and no tail that reads as a message count.")

(defconst eca-tests--age-gen
  (gen/fmap (lambda (parts) (concat "1" (apply #'concat parts) "o"))
            (gen/list (gen/elements '("m" "d" " " "ago" "3"))))
  "Ages with no edge blanks.")

(describe "eca-resume--fields"
  ;; model and count share the shadow face, so they arrive as one run
  (it "separates the model from the message count beside it"
    (expect (eca-resume--fields
             (eca-tests--resume-annotation "anthropic/claude-opus-5" 686 "1m ago"))
            :to-equal '("anthropic/claude-opus-5" "686 msgs" "1m ago")))

  (it "reads a model name containing digits"
    (expect (car (eca-resume--fields
                  (eca-tests--resume-annotation "anthropic/claude-opus-4-8" 46 "56d ago")))
            :to-equal "anthropic/claude-opus-4-8"))

  ;; ages read like "3 days ago", so whitespace cannot be the separator
  (it "keeps a multi-word age whole"
    (expect (nth 2 (eca-resume--fields
                    (eca-tests--resume-annotation "m" 1 "3 days ago")))
            :to-equal "3 days ago"))

  (it "tolerates any field being absent"
    (expect (eca-resume--fields (eca-tests--resume-annotation nil 5 nil))
            :to-equal '(nil "5 msgs" nil))
    (expect (eca-resume--fields (eca-tests--resume-annotation "m" nil "1m ago"))
            :to-equal '("m" nil "1m ago"))
    (expect (eca-resume--fields "") :to-equal '(nil nil nil)))

  (it "reads an annotation whose first field has no leading spaces"
    (expect (eca-resume--fields
             (concat (propertize "m1 5 msgs" 'face 'shadow)
                     (propertize "  1m ago" 'face 'eca-chat-elapsed-time-face)))
            :to-equal '("m1" "5 msgs" "1m ago"))
    (expect (eca-resume--fields (propertize "1m ago" 'face 'eca-chat-elapsed-time-face))
            :to-equal '(nil nil "1m ago")))

  (it "gives back the fields upstream built the annotation from"
    (tc/checking "fields round trip" (:num-tests 100 :max-size 10)
        [model (gen/one-of [(gen/return nil) eca-tests--model-gen])
         count (gen/one-of [(gen/return nil) gen/nat])
         age (gen/one-of [(gen/return nil) eca-tests--age-gen])]
      (expect (eca-resume--fields (eca-tests--resume-annotation model count age))
              :to-equal (list model (and count (format "%d msgs" count)) age)))))

(describe "eca-resume--rows"
  (defun eca-tests--annotate (alist)
    (lambda (label) (cdr (assoc label alist))))

  (it "starts the model column at the same place on every row"
    (let* ((rows (eca-resume--rows
                  '("short" "a considerably longer chat title")
                  (eca-tests--annotate
                   (list (cons "short" (eca-tests--resume-annotation "m1" 1 "1m ago"))
                         (cons "a considerably longer chat title"
                               (eca-tests--resume-annotation "m2" 2 "2m ago"))))))
           (columns (mapcar (lambda (row) (string-match-p "m[12]" (car row))) rows)))
      (expect (car columns) :to-equal (cadr columns))))

  (it "right-aligns the message counts so the digits line up"
    (let* ((rows (eca-resume--rows
                  '("a" "b")
                  (eca-tests--annotate
                   (list (cons "a" (eca-tests--resume-annotation "m" 7 "1m ago"))
                         (cons "b" (eca-tests--resume-annotation "m" 694 "2m ago"))))))
           (ends (mapcar (lambda (row)
                           (+ (string-match-p "msgs" (car row)) 4))
                         rows)))
      (expect (car ends) :to-equal (cadr ends))))

  ;; upstream indexes its chats by the label it built, so that exact string
  ;; has to come back out - a padded one looks up nothing
  (it "keeps the original label as the value behind the padded row"
    (let ((rows (eca-resume--rows
                 '("a chat")
                 (eca-tests--annotate
                  (list (cons "a chat" (eca-tests--resume-annotation "m" 1 "1m ago")))))))
      (expect (cdar rows) :to-equal "a chat")
      (expect (caar rows) :to-match "\\`a chat +m +1 msgs  1m ago\\'")))

  (it "lays out a row with no annotation as the label and empty columns"
    (expect (caar (eca-resume--rows '("chat") (lambda (_) nil))) :to-equal "chat      "))

  (it "caps the label column at 60"
    (let ((row (caar (eca-resume--rows (list (make-string 80 ?a)) (lambda (_) nil)))))
      (expect (string-width row) :to-equal 66)
      (expect row :to-match "\\`a\\{55\\}")
      (expect row :not :to-match "a\\{61\\}")))

  (it "ends every column but the age at the same place on every row"
    (tc/checking "rows align" (:num-tests 50 :max-size 8)
        [fields (gen/list (gen/fmap (lambda (field) (append field nil))
                                    (gen/tuple (gen/one-of [(gen/return nil) eca-tests--model-gen])
                                               (gen/one-of [(gen/return nil) gen/nat])
                                               (gen/one-of [(gen/return nil) eca-tests--age-gen]))))]
      (let* ((labels (seq-map-indexed (lambda (_ i) (format "chat %s" (make-string i ?x)))
                                      fields))
             (annotations (seq-mapn (lambda (label field)
                                      (cons label (apply #'eca-tests--resume-annotation field)))
                                    labels fields))
             (rows (eca-resume--rows labels (eca-tests--annotate annotations))))
        (expect (mapcar #'cdr rows) :to-equal labels)
        (expect (length (seq-uniq (seq-mapn (lambda (row field)
                                              (- (string-width (car row))
                                                 (string-width (or (nth 2 field) ""))))
                                            rows fields)))
                :to-be-less-than 2)))))

(describe "eca-resume--completing-read"
  (it "returns the label upstream knows, not the row it displayed"
    (let* ((labels '("first chat" "second chat"))
           (collection (lambda (string pred action)
                         (if (eq action 'metadata)
                             `(metadata (annotation-function
                                         . ,(lambda (_) (eca-tests--resume-annotation "m" 3 "1m ago"))))
                           (complete-with-action action labels string pred))))
           ;; the real completing-read, standing in for the user picking row 2
           (read (lambda (_prompt table &rest _)
                   (nth 1 (all-completions "" table)))))
      (expect (eca-resume--completing-read read "Resume: " collection nil t)
              :to-equal "second chat")))

  (it "leaves a collection that annotates nothing alone"
    (let* ((collection '("plain" "candidates"))
           (seen nil)
           (read (lambda (_prompt table &rest _) (setq seen table) "plain")))
      (expect (eca-resume--completing-read read "P: " collection nil t) :to-equal "plain")
      (expect seen :to-be collection))))

(describe "eca-archive--session-for-root"
  (it "matches a session whose root is recorded unexpanded"
    (let ((eca--sessions (list :s (eca-tests--session
                                   :workspace-folders '("~/.emacs.d/")))))
      (expect (eca-archive--session-for-root (expand-file-name "~/.emacs.d"))
              :not :to-be nil)))

  (it "matches whichever of several roots the chat was archived under"
    (let ((eca--sessions (list :s (eca-tests--session
                                   :workspace-folders '("/a/" "/b/")))))
      (expect (eca-archive--session-for-root "/b") :not :to-be nil)))

  (it "returns nothing for an unknown root, or none at all"
    (let ((eca--sessions (list :s (eca-tests--session :workspace-folders '("/a/")))))
      (expect (eca-archive--session-for-root "/elsewhere/") :to-be nil)
      (expect (eca-archive--session-for-root nil) :to-be nil)
      (expect (eca-archive--session-for-root "") :to-be nil))))

(describe "eca-archive--when-started"
  (it "runs the callback at once for a started session"
    (let ((got nil)
          (session (eca-tests--session :status 'started)))
      (eca-archive--when-started session (lambda (s) (setq got s)))
      (expect got :to-be session)))

  ;; a dead process would otherwise be polled until the deadline
  (it "gives up immediately when the session stopped"
    (expect (eca-archive--when-started (eca-tests--session :status 'stopped)
                                       #'ignore)
            :to-throw 'error))

  (it "gives up once the deadline passes rather than rescheduling forever"
    (expect (eca-archive--when-started (eca-tests--session :status 'starting)
                                       #'ignore
                                       (time-add nil -1))
            :to-throw 'error))

  (it "keeps waiting while the session is still starting"
    (spy-on 'run-at-time)
    (eca-archive--when-started (eca-tests--session :status 'starting) #'ignore)
    (expect 'run-at-time :to-have-been-called))

  (it "polls again within a second, once, with the same deadline"
    (spy-on 'run-at-time)
    (let ((session (eca-tests--session :status 'starting))
          (deadline (time-add nil 30)))
      (eca-archive--when-started session #'ignore deadline)
      (pcase-let ((`(,delay ,repeat ,fn . ,args) (spy-calls-args-for 'run-at-time 0)))
        (expect (< delay 1) :to-be t)
        (expect repeat :to-be nil)
        (expect fn :to-be #'eca-archive--when-started)
        (expect args :to-equal (list session #'ignore deadline))))))

(describe "eca-archive--ensure-session"
  (it "reuses a running session for the recorded workspace"
    (let* ((session (eca-tests--session :status 'started
                                        :workspace-folders '("/w/")))
           (eca--sessions (list :s session))
           (got nil))
      (spy-on 'eca-create-session)
      (eca-archive--ensure-session "/w/" (lambda (s) (setq got s)))
      (expect got :to-be session)
      (expect 'eca-create-session :not :to-have-been-called)))

  ;; resuming normally happens after a restart, with nothing running yet
  (it "starts a session for the workspace when none is running"
    (let* ((dir (file-name-as-directory (make-temp-file "eca-ws" t)))
           (eca--sessions nil)
           (started (eca-tests--session :status 'started))
           (got nil))
      (unwind-protect
          (progn
            (spy-on 'eca-create-session :and-return-value started)
            (spy-on 'eca-process-start)
            (spy-on 'eca-info)
            (eca-archive--ensure-session dir (lambda (s) (setq got s)))
            (expect 'eca-create-session :to-have-been-called-with (list dir))
            (expect 'eca-process-start :to-have-been-called)
            (expect got :to-be started)
            (expect (car (spy-calls-args-for 'eca-info 0)) :to-match "\\`Starting ECA in "))
        (delete-directory dir t))))

  (it "refuses a workspace that is no longer a directory"
    (let ((eca--sessions nil))
      (spy-on 'eca-create-session)
      (expect (eca-archive--ensure-session "/gone/" #'ignore) :to-throw 'error)
      (expect (eca-archive--ensure-session nil #'ignore) :to-throw 'error)
      (expect 'eca-create-session :not :to-have-been-called))))

(describe "eca-archive--continue-in"
  (before-each
    (spy-on 'eca-archive--attach-chat)
    (spy-on 'eca-archive--gone))

  (defun eca-tests--continue (open-res &optional buffer error?)
    "Drive the chat/open callback with OPEN-RES, BUFFER registered for the chat."
    (let* ((session (eca-tests--session
                     :status 'started
                     :chats (when buffer (list "chat-1" buffer))))
           (entry '(:id "chat-1" :file "/a.md" :title "t")))
      ;; session comes first, the keywords after it
      (spy-on 'eca-api-request-async
              :and-call-fake
              (lambda (_session &rest args)
                (funcall (plist-get args (if error? :error-callback :success-callback))
                         open-res)))
      (eca-archive--continue-in session entry)))

  (it "reopens the chat itself when the server still has it"
    (with-temp-buffer
      (eca-tests--continue '(:found? t) (current-buffer))
      (expect 'eca-archive--attach-chat :to-have-been-called)
      (expect 'eca-archive--gone :not :to-have-been-called)))

  ;; a new chat fed the transcript is a different conversation, so a chat
  ;; the server no longer holds has to fail rather than be approximated
  (it "reports a chat the server no longer has, opening nothing"
    (eca-tests--continue '(:found? nil))
    (expect 'eca-archive--gone :to-have-been-called)
    (expect 'eca-archive--attach-chat :not :to-have-been-called))

  ;; found, but nothing was registered - attaching would surface a dead buffer
  (it "reports when the server claims the chat but no buffer appeared"
    (eca-tests--continue '(:found? t))
    (expect 'eca-archive--gone :to-have-been-called)
    (expect 'eca-archive--attach-chat :not :to-have-been-called))

  (it "reports when the request itself fails"
    (eca-tests--continue '(:code -1) nil t)
    (expect 'eca-archive--gone :to-have-been-called)
    (expect 'eca-archive--attach-chat :not :to-have-been-called))

  (it "asks a running session to open the chat, a page at a time"
    (spy-on 'eca-assert-session-running)
    (with-temp-buffer (eca-tests--continue '(:found? t) (current-buffer)))
    (let ((args (cdr (spy-calls-args-for 'eca-api-request-async 0))))
      (expect (plist-get args :method) :to-equal "chat/open")
      (expect (plist-get args :params) :to-equal '(:chatId "chat-1" :limit 50)))
    (expect 'eca-assert-session-running :to-have-been-called))

  (it "asks for the whole chat when no page size is set"
    (let ((eca-chat-history-page-size nil))
      (eca-tests--continue '(:found? nil)))
    (expect (plist-get (cdr (spy-calls-args-for 'eca-api-request-async 0)) :params)
            :to-equal '(:chatId "chat-1")))

  (it "trusts the server's not-found over a buffer left from before"
    (with-temp-buffer (eca-tests--continue '(:found? nil) (current-buffer)))
    (expect 'eca-archive--gone :to-have-been-called-with '(:id "chat-1" :file "/a.md" :title "t"))
    (expect 'eca-archive--attach-chat :not :to-have-been-called))

  (it "says why a chat it found cannot be reopened"
    (eca-tests--continue '(:found? t))
    (expect 'eca-archive--gone :to-have-been-called-with
            '(:id "chat-1" :file "/a.md" :title "t")
            "the server found it but registered no buffer"))

  (it "passes the request's error on as the reason"
    (eca-tests--continue '(:code -1) nil t)
    (expect 'eca-archive--gone :to-have-been-called-with
            '(:id "chat-1" :file "/a.md" :title "t") "(:code -1)")))

(describe "eca-archive--gone"
  (it "names the chat and the archive that outlived it"
    (let (said)
      (spy-on 'eca-error :and-call-fake (lambda (fmt &rest args)
                                          (setq said (apply #'format fmt args))))
      (eca-archive--gone '(:id "abcdef1234" :file "/a/chat.md"))
      (expect said :to-match "abcdef12")
      (expect said :to-match "chat.md")))

  ;; it runs inside the process filter, where a signal only wraps the message
  ;; in `error in process filter' - and nothing downstream may depend on it
  (it "gives the reason when there is one, and no empty one otherwise"
    (let (said)
      (spy-on 'eca-error :and-call-fake (lambda (fmt &rest args)
                                          (setq said (apply #'format fmt args))))
      (eca-archive--gone '(:id "abcdef1234" :file "/a/chat.md") "boom")
      (expect said :to-match "server (boom); the archive")
      (eca-archive--gone '(:id "abcdef1234" :file "/a/chat.md"))
      (expect said :to-match "server; the archive")))

  (it "reports without signalling"
    (spy-on 'eca-error)
    (expect (eca-archive--gone '(:id "abcdef1234" :file "/a/chat.md"))
            :not :to-throw)))

;; The chat buffer state `eca-archive-chat' reads, stood in like the session
;; above and checked against the real eca by the same e2e scenario.
(define-derived-mode eca-chat-mode fundamental-mode "ECA")
(defvar-local eca-chat--id nil)
(defvar-local eca-chat--title nil)
(defvar-local eca-chat--custom-title nil)
(defvar-local eca-chat--selected-model nil)
(defun eca-chat-title () (or eca-chat--custom-title eca-chat--title))

(describe "eca-archive-chat"
  :var (dir)
  (before-each
    (setq dir (file-name-as-directory (make-temp-file "eca-archive" t))))
  (after-each
    (delete-directory dir t))

  (defun eca-tests--archive (reply &optional id model)
    "Archive chat ID, titled \"Fix it\", whose `chat/history' answers REPLY.
REPLY :fail fails the request itself.  MODEL :none selects no model."
    (with-temp-buffer
      (eca-chat-mode)
      (setq-local eca-chat--id (or id "abcdef1234")
                  eca-chat--title "Fix it"
                  eca-chat--selected-model (if (eq model :none) nil (or model "m")))
      (let ((eca-archive-dir dir)
            (eca--sessions (list :s (eca-tests--session
                                     :project-name ".proj" :workspace-folders '("/w/")
                                     :chats (list eca-chat--id (current-buffer))))))
        (spy-on 'eca-api-request-async :and-call-fake
                (lambda (_session &rest args)
                  (if (eq reply :fail)
                      (funcall (plist-get args :error-callback) "timeout")
                    (funcall (plist-get args :success-callback) reply))))
        (eca-archive-chat))))

  (defun eca-tests--read (file)
    "FILE's contents."
    (with-temp-buffer (insert-file-contents file) (buffer-string)))

  (it "writes the chat's history under the metadata line"
    (let ((file (eca-tests--archive
                 (list :contents (vector (eca-tests--prompt "Fix it")
                                         (eca-tests--answer "Done."))))))
      (expect (file-name-nondirectory file) :to-equal "proj__Fix-it_abcdef12.md")
      (expect (eca-tests--read file)
              :to-equal (concat "<!-- eca: (:id \"abcdef1234\" :workspace \"/w/\" :model \"m\""
                                " :project \"proj\" :title \"Fix it\") -->\n\n"
                                "# Fix it\n\nDone.\n"))))

  ;; Spotlight reads a new file right after it lands, moving its access time
  (it "keeps the file it wrote when its access time moves between two stats"
    (let ((real (symbol-function 'file-attributes))
          (reads 0))
      (cl-letf (((symbol-function 'file-attributes)
                 (lambda (file &optional id-format)
                   (when-let* ((attrs (funcall real file id-format)))
                     (append (seq-take attrs 4)
                             (list (time-add (nth 4 attrs) (cl-incf reads)))
                             (nthcdr 5 attrs))))))
        (expect (file-exists-p (eca-tests--archive (list :contents []))) :to-be t))))

  ;; a resumed chat's buffer holds only the newest page of its history
  (it "asks the server for the whole history, not a page of it"
    (eca-tests--archive (list :contents []))
    (expect (plist-get (cdr (spy-calls-args-for 'eca-api-request-async 0)) :params)
            :to-equal '(:chatId "abcdef1234")))

  (it "drops the file the chat had under an earlier title"
    (let ((old (expand-file-name "proj_abcdef12.md" dir)))
      (with-temp-file old (insert "old"))
      (eca-tests--archive (list :contents []))
      (expect (file-exists-p old) :to-be nil)))

  (it "leaves the archive as it was when the request fails"
    (let ((file (expand-file-name "proj__Fix-it_abcdef12.md" dir)))
      (with-temp-file file (insert "earlier turns"))
      (eca-tests--archive :fail)
      (expect (eca-tests--read file) :to-equal "earlier turns")))

  (it "leaves the archive as it was when the server cannot find the chat"
    (let ((file (expand-file-name "proj__Fix-it_abcdef12.md" dir)))
      (with-temp-file file (insert "earlier turns"))
      (eca-tests--archive (list :error '(:code "chat_not_found" :message "gone")))
      (expect (eca-tests--read file) :to-equal "earlier turns")))

  (it "asks for the chat's history"
    (eca-tests--archive (list :contents []))
    (expect (plist-get (cdr (spy-calls-args-for 'eca-api-request-async 0)) :method)
            :to-equal "chat/history"))

  (it "records an unknown model when the chat selected none"
    (expect (plist-get (eca-archive--read-meta (eca-tests--archive (list :contents []) nil :none))
                       :model)
            :to-equal "unknown"))

  (it "says where the archive went when run as a command, and only then"
    (spy-on 'eca-info)
    (eca-tests--archive (list :contents []))
    (expect 'eca-info :not :to-have-been-called)
    (cl-letf (((symbol-function 'called-interactively-p) (lambda (_kind) t)))
      (eca-tests--archive (list :contents [])))
    (expect 'eca-info :to-have-been-called-with
            "Archived chat to %s" (expand-file-name "proj__Fix-it_abcdef12.md" dir)))

  (it "reports an error before the request instead of signalling it"
    (let ((debug-on-error nil)
          (said nil))
      (spy-on 'message :and-call-fake
              (lambda (fmt &rest args) (setq said (apply #'format-message fmt args))))
      (with-temp-buffer
        (eca-chat-mode)
        (setq-local eca-chat--id "abcdef1234")
        (let ((eca-archive-dir dir)
              (eca--sessions (list :s (eca-tests--session
                                       :chats (list "abcdef1234" (current-buffer))))))
          (expect (eca-archive-chat) :to-be nil)))
      (expect said :to-match "\\`eca-archive: ")))

  (it "reports an error writing the archive instead of signalling it"
    (let ((debug-on-error nil)
          (said nil))
      (spy-on 'eca-archive--write :and-throw-error 'file-error)
      (spy-on 'message :and-call-fake
              (lambda (fmt &rest args) (setq said (apply #'format-message fmt args))))
      (eca-tests--archive (list :contents []))
      (expect said :to-match "\\`eca-archive: (file-error")))

  (it "archives neither a subagent chat nor a buffer that is no chat"
    (expect (eca-tests--archive (list :contents []) "subagent-1") :to-be nil)
    (expect (with-temp-buffer (eca-archive-chat)) :to-be nil)
    (expect 'eca-api-request-async :not :to-have-been-called)))

(describe "eca-compact-modeline-icons-h"
  ;; Regression: ECA's trust/elapsed mode-line segments use color emoji
  ;; taller than the text font.  With doom-modeline's height bar pinned to
  ;; 1px nothing clamps the line, so eca windows floated to ~33px while
  ;; ordinary windows stayed 26px.  This hook caps those faces per-buffer.
  (it "adds a 0.7 :height remap for each emoji-bearing face"
    (with-temp-buffer
      (eca-compact-modeline-icons-h)
      (dolist (face '(eca-chat-trust-on-face
                      eca-chat-trust-off-face
                      eca-chat-elapsed-time-face))
        (let ((entry (assq face face-remapping-alist)))
          (expect entry :not :to-be nil)
          (expect (seq-some (lambda (s)
                              (and (consp s) (equal (plist-get s :height) 0.7)))
                            (cdr entry))
                  :to-be-truthy)))))

  (it "is idempotent - repeat runs never stack remaps (the hook fires twice)"
    (with-temp-buffer
      (dotimes (_ 3) (eca-compact-modeline-icons-h))
      (dolist (face '(eca-chat-trust-on-face
                      eca-chat-trust-off-face
                      eca-chat-elapsed-time-face))
        (let* ((entry (assq face face-remapping-alist))
               (heights (seq-filter (lambda (s)
                                      (and (consp s) (plist-member s :height)))
                                    (cdr entry))))
          (expect (length heights) :to-equal 1)))))

  (it "keeps the remap buffer-local so minibuffer/other buffers are untouched"
    (with-temp-buffer
      (eca-compact-modeline-icons-h)
      (with-temp-buffer
        (expect (assq 'eca-chat-trust-on-face face-remapping-alist) :to-be nil)))))

(describe "eca-chat-seed-code-and-trust-a"
  ;; Every new chat copies its selection from the session defaults, and a
  ;; per-chat switch writes back into them - so one plan chat, or resuming
  ;; an untrusted one, used to decide how every later chat starts.
  (it "overrides the selection the new chat just copied"
    (with-temp-buffer
      (setq-local eca-chat--selected-agent "plan"
                  eca-chat--selected-trust nil)
      (eca-chat-seed-code-and-trust-a nil)
      (expect eca-chat--selected-agent :to-equal "code")
      (expect eca-chat--selected-trust :to-be t)))

  (it "stays buffer-local, so a chat switched to plan keeps it"
    (with-temp-buffer
      (eca-chat-seed-code-and-trust-a nil)
      (with-temp-buffer
        (expect (local-variable-p 'eca-chat--selected-agent) :to-be nil))))

  (it "hooks the seeding call itself, so nothing else has to run first"
    (expect (advice-member-p 'eca-chat-seed-code-and-trust-a
                             'eca-chat--initialize-selection-state)
            :to-be-truthy)))


;; The side window and the command that pops it up both come from eca.
(defvar eca-workspaces-buffer-name "*eca-workspaces*")
(defun eca-workspaces ())

(describe "eca-toggle-workspaces"
  ;; Real windows here, not a `with-temp-buffer' replica: which window holds
  ;; the point is the whole decision.
  (before-each
    (spy-on 'eca-workspaces))

  (after-each
    (when-let* ((buf (get-buffer eca-workspaces-buffer-name)))
      (kill-buffer buf)))

  (it "pops up the side window when it is not shown"
    (eca-toggle-workspaces)
    (expect 'eca-workspaces :to-have-been-called))

  (it "focuses the window when the point is elsewhere"
    (save-window-excursion
      (let* ((other (selected-window))
             (win (split-window other)))
        (set-window-buffer win (get-buffer-create eca-workspaces-buffer-name))
        (select-window other)
        (eca-toggle-workspaces)
        (expect (selected-window) :to-be win)
        (expect (window-live-p win) :to-be t)
        (expect 'eca-workspaces :not :to-have-been-called))))

  (it "dismisses the window when the point is in it"
    (save-window-excursion
      (let* ((win (split-window)))
        (set-window-buffer win (get-buffer-create eca-workspaces-buffer-name))
        (select-window win)
        (eca-toggle-workspaces)
        (expect (window-live-p win) :to-be nil)
        (expect 'eca-workspaces :not :to-have-been-called))))

  (it "reaches the window on another frame"
    (save-window-excursion
      (get-buffer-create eca-workspaces-buffer-name)
      (let ((elsewhere (split-window)))
        (spy-on 'get-buffer-window :and-call-fake
                (lambda (_buf &optional all-frames) (and (eq all-frames t) elsewhere)))
        (eca-toggle-workspaces)
        (expect (selected-window) :to-be elsewhere))))

  ;; the leader key can come before anything has loaded eca-workspaces.el,
  ;; which is what defines the buffer name
  (it "opens the dashboard before eca-workspaces.el has loaded"
    (let ((name eca-workspaces-buffer-name))
      (makunbound 'eca-workspaces-buffer-name)
      (unwind-protect
          (progn (eca-toggle-workspaces)
                 (expect 'eca-workspaces :to-have-been-called))
        (setq eca-workspaces-buffer-name name)))))

(describe "eca-workspaces-drop-button-local-map-a"
  (it "strips local-map and keeps the keymap that runs the button"
    (with-temp-buffer
      (let ((button-map (make-sparse-keymap)))
        (insert (propertize "▼ project" 'local-map button-map 'keymap button-map)
                "  1 chat\n")
        ;; the dashboard is a `special-mode' buffer
        (setq buffer-read-only t)
        (set-buffer-modified-p nil)
        (eca-workspaces-drop-button-local-map-a)
        (expect (text-property-not-all (point-min) (point-max) 'local-map nil)
                :to-be nil)
        (expect (get-text-property (point-min) 'keymap) :to-be button-map)
        (expect (buffer-modified-p) :to-be nil))))

  (it "runs after every render of the dashboard"
    (expect (advice-member-p 'eca-workspaces-drop-button-local-map-a
                             'eca-workspaces--render)
            :to-be-truthy)))


;; eca-ghostel.el is not part of this config, so its `eca-ghostel-list'
;; entries are written out here; the e2e scenario presses the real key.
(defun eca-tests--run (buffer origin &rest props)
  "An `eca-ghostel-list' entry for BUFFER, started from the chat named ORIGIN.
PROPS override the defaults."
  (append props
          (list :buffer buffer :status "exited 0 after 1.0s" :command "make test"
                :origin origin :started "12:00:00" :log nil)))

(defun eca-tests--fake-consult (pick)
  "Make `consult--read' answer with its PICK-th candidate.
Return a function giving what the read saw: its candidates, its options
and `display-buffer-overriding-action'."
  (let (seen)
    (spy-on 'consult--buffer-preview :and-return-value 'buffer-preview)
    (spy-on 'consult--read :and-call-fake
            (lambda (candidates &rest options)
              (setq seen (list candidates options display-buffer-overriding-action))
              (nth pick candidates)))
    (lambda () seen)))

(describe "eca-chat-ghostel-buffers"
  ;; the stand-in picks the second row, so a picker that dropped the
  ;; order, or offered another chat's run, hands back a different buffer
  (it "offers only the runs this chat started, in the order eca-ghostel lists them"
    (with-temp-buffer
      (let ((chat (buffer-name)))
        (spy-on 'eca-ghostel-list :and-return-value
                (list (eca-tests--run "*eca-ghostel: zeta*" chat)
                      (eca-tests--run "*eca-ghostel: theirs*" "eca-chat - other")
                      (eca-tests--run "*eca-ghostel: alpha*" chat)
                      (eca-tests--run "*eca-ghostel: mid*" chat)))
        (spy-on 'eca-ghostel-visit)
        (let ((seen (eca-tests--fake-consult 1)))
          (with-fake-feature 'consult
            (eca-chat-ghostel-buffers))
          (expect (car (funcall seen))
                  :to-equal '("*eca-ghostel: zeta*" "*eca-ghostel: alpha*"
                              "*eca-ghostel: mid*"))
          (expect 'eca-ghostel-visit :to-have-been-called-with "*eca-ghostel: alpha*")))))

  (it "keeps that order, annotates each row and previews it as the selection moves"
    (with-temp-buffer
      (spy-on 'eca-ghostel-list :and-return-value
              (list (eca-tests--run "*eca-ghostel: a*" (buffer-name))))
      (spy-on 'eca-ghostel-visit)
      (let ((seen (eca-tests--fake-consult 0)))
        (with-fake-feature 'consult
          (eca-chat-ghostel-buffers))
        (let ((options (nth 1 (funcall seen))))
          (expect (plist-member options :sort) :to-be-truthy)
          (expect (plist-get options :sort) :to-be nil)
          (expect (funcall (plist-get options :annotate) "*eca-ghostel: a*")
                  :to-match "exited 0 after 1\\.0s +12:00:00  make test\\'")
          ;; `any' previews with no key to press
          (expect (plist-get options :preview-key) :to-be 'any)
          (expect (plist-get options :prompt) :to-equal "eca-ghostel buffer: ")
          (expect (plist-get options :require-match) :to-be t)
          (expect (plist-get options :state) :to-be 'buffer-preview)))))

  ;; the read itself runs unoverridden, or vertico-buffer would land in the
  ;; window the previews need
  (it "shows the picked buffer in the window that previewed it"
    (with-temp-buffer
      (let (action)
        (spy-on 'eca-ghostel-list :and-return-value
                (list (eca-tests--run "*eca-ghostel: a*" (buffer-name))))
        (spy-on 'eca-ghostel-visit :and-call-fake
                (lambda (_name) (setq action display-buffer-overriding-action)))
        (let ((seen (eca-tests--fake-consult 0)))
          (with-fake-feature 'consult
            (eca-chat-ghostel-buffers))
          (expect action :to-equal '(display-buffer-same-window))
          (expect (nth 2 (funcall seen))
                  :to-equal (default-value 'display-buffer-overriding-action))))))

  (it "says so when the chat started no run"
    (with-temp-buffer
      (spy-on 'eca-ghostel-list :and-return-value
              (list (eca-tests--run "*eca-ghostel: theirs*" "eca-chat - other")))
      (spy-on 'consult--read)
      (expect (eca-chat-ghostel-buffers) :to-throw 'user-error)
      (expect 'consult--read :not :to-have-been-called)))

  ;; a fresh Emacs, before the elisp-eval MCP has loaded eca-ghostel.el
  (it "says so before eca-ghostel has loaded"
    (expect (fboundp 'eca-ghostel-list) :to-be nil)
    (with-temp-buffer
      (expect (eca-chat-ghostel-buffers) :to-throw 'user-error)))

  ;; the list and the visit come from one file, but a version may lack one
  (it "says so when eca-ghostel lists runs it offers no way to visit"
    (with-temp-buffer
      (spy-on 'eca-ghostel-list :and-return-value
              (list (eca-tests--run "*eca-ghostel: a*" (buffer-name))))
      (spy-on 'consult--read)
      (cl-letf (((symbol-function 'eca-ghostel-visit) nil))
        (expect (eca-chat-ghostel-buffers) :to-throw 'user-error))
      (expect 'consult--read :not :to-have-been-called))))

(describe "eca-chat-ghostel--annotations"
  (it "starts every status and every start time in the same column"
    (let* ((rows (eca-chat-ghostel--annotations
                  (list (eca-tests--run "*eca-ghostel: a-long-label*" "c"
                                        :status "running 3.0s" :started "12:00:01")
                        (eca-tests--run "*eca-ghostel: b*" "c"
                                        :status "exited 1 after 120.5s" :started "11:59:00"))))
           (columns (lambda (regexp)
                      (seq-uniq (mapcar (lambda (row)
                                          (string-match-p regexp (concat (car row) (cdr row))))
                                        rows)))))
      (expect (length (funcall columns "running\\|exited")) :to-equal 1)
      (expect (length (funcall columns "[0-9][0-9]:[0-9][0-9]:[0-9][0-9]")) :to-equal 1)))

  (it "shows each run's own status, start time and command"
    (let ((rows (eca-chat-ghostel--annotations
                 (list (eca-tests--run "*eca-ghostel: a*" "c" :status "running 3.0s"
                                       :started "12:00:01" :command "bb test")
                       (eca-tests--run "*eca-ghostel: b*" "c" :status "exited 2 after 9.0s"
                                       :started "11:00:00" :command "bb e2e")))))
      (expect (cdr (assoc "*eca-ghostel: a*" rows))
              :to-match "running 3\\.0s +12:00:01  bb test\\'")
      (expect (cdr (assoc "*eca-ghostel: b*" rows))
              :to-match "exited 2 after 9\\.0s +11:00:00  bb e2e\\'")))

  (it "pads each column with exactly the spaces it needs"
    (let ((rows (eca-chat-ghostel--annotations
                 (list (eca-tests--run "*eca-ghostel: a*" "c" :status "" :command "x")
                       (eca-tests--run "*eca-ghostel: b*" "c" :status "" :command "y")))))
      (expect (substring-no-properties (cdr (assoc "*eca-ghostel: a*" rows)))
              :to-equal "    12:00:00  x"))
    (let ((rows (eca-chat-ghostel--annotations
                 (list (eca-tests--run "*eca-ghostel: a*" "c" :status "running 1s" :command "x")
                       (eca-tests--run "*eca-ghostel: b*" "c" :status "exited 0 after 2.0s"
                                       :command "y")))))
      (expect (substring-no-properties (cdr (assoc "*eca-ghostel: a*" rows)))
              :to-equal (concat "  running 1s" (make-string 9 ?\s) "  12:00:00  x"))))

  ;; vertico prints an annotation as is, so a newline in it splits the row
  (it "puts a multi-line command on one line"
    (let ((annotation (cdar (eca-chat-ghostel--annotations
                             (list (eca-tests--run "*eca-ghostel: a*" "c"
                                                   :command "set -x\n  cd /tmp &&\n\tmake"))))))
      (expect annotation :to-match "set -x cd /tmp && make\\'")
      (expect annotation :not :to-match "\n"))))

(describe "eca-chat-rename-buffer-on-title-change"
  (it "names the chat after its custom title first, then its title"
    (with-temp-buffer
      (eca-chat-mode)
      (setq-local eca-chat--title "Server title")
      (eca-chat-rename-buffer-on-title-change)
      (expect (buffer-name) :to-equal "eca-chat - Server title")
      (setq-local eca-chat--custom-title "Mine")
      (eca-chat-rename-buffer-on-title-change)
      (expect (buffer-name) :to-equal "eca-chat - Mine")))

  (it "calls an untitled chat Empty chat"
    (with-temp-buffer
      (eca-chat-mode)
      (eca-chat-rename-buffer-on-title-change)
      (expect (buffer-name) :to-match "\\`eca-chat - Empty chat")))

  (it "keeps two chats of one title apart"
    (with-temp-buffer
      (eca-chat-mode)
      (setq-local eca-chat--title "Same title")
      (eca-chat-rename-buffer-on-title-change)
      (with-temp-buffer
        (eca-chat-mode)
        (setq-local eca-chat--title "Same title")
        (eca-chat-rename-buffer-on-title-change)
        (expect (buffer-name) :to-equal "eca-chat - Same title<2>"))))

  (it "leaves a buffer that is no chat alone"
    (with-temp-buffer
      (let ((name (buffer-name)))
        (eca-chat-rename-buffer-on-title-change)
        (expect (buffer-name) :to-equal name)))))

(describe "eca-reauth"
  (it "runs the Anthropic Max login on the running session"
    (let ((session (eca-tests--session)))
      (spy-on 'eca-session :and-return-value session)
      (spy-on 'eca-providers--do-login)
      (eca-reauth)
      (expect 'eca-providers--do-login :to-have-been-called-with session "anthropic" "max")))

  (it "refuses without a session"
    (spy-on 'eca-providers--do-login)
    (expect (eca-reauth) :to-throw 'user-error)
    (expect 'eca-providers--do-login :not :to-have-been-called))

  (it "refuses a session that is not running"
    (spy-on 'eca-session :and-return-value (eca-tests--session))
    (spy-on 'eca-process-running-p :and-return-value nil)
    (spy-on 'eca-providers--do-login)
    (expect (eca-reauth) :to-throw 'user-error)
    (expect 'eca-providers--do-login :not :to-have-been-called)))

(describe "eca-archive-read-entry"
  (it "returns the entry of the row picked, newest first, from a strict prompt"
    (let ((eca-archive-dir (eca-tests--archive-dir
                            '("p_aaaaaaaa.md" (:id "aaaaaaaa" :project "p" :title "old"))
                            '("p_bbbbbbbb.md" (:id "bbbbbbbb" :project "p" :title "new"))))
          (seen nil))
      (spy-on 'completing-read :and-call-fake
              (lambda (prompt table pred require-match &rest _)
                (setq seen (list prompt require-match
                                 (plist-get completion-extra-properties :annotation-function)))
                (nth 1 (all-completions "" table pred))))
      (expect (plist-get (eca-archive-read-entry) :id) :to-equal "aaaaaaaa")
      (expect (seq-take seen 2) :to-equal '("Continue chat: " t))
      (expect (functionp (nth 2 seen)) :to-be t)
      (eca-archive-read-entry "Pick: ")
      (expect (car seen) :to-equal "Pick: ")))

  (it "refuses an empty archive"
    (let ((eca-archive-dir "/definitely/not/here/"))
      (expect (eca-archive-read-entry) :to-throw 'user-error))))

(describe "eca-archive--attach-chat"
  (it "restores the chat in its own buffer, shows it and drops the welcome buffer"
    (let* ((chat (generate-new-buffer " *eca-chat*"))
           (session (eca-tests--session :chats (list "chat-1" chat)))
           (calls nil))
      (unwind-protect
          (progn
            (spy-on 'eca-chat--apply-history-meta :and-call-fake
                    (lambda (meta) (push (list 'meta meta (current-buffer)) calls)))
            (spy-on 'eca-chat--refresh-load-older-control :and-call-fake
                    (lambda () (push (list 'older (current-buffer)) calls)))
            (spy-on 'eca-chat--protect-non-prompt :and-call-fake
                    (lambda () (push (list 'protect (current-buffer)) calls)))
            (spy-on 'eca-chat-open)
            (spy-on 'eca-chat--kill-empty-welcome-buffer)
            (eca-archive--attach-chat session "chat-1" '(:meta (:title "t")) 'from)
            (expect (eca--session-last-chat-buffer session) :to-be chat)
            (expect (reverse calls)
                    :to-equal (list (list 'meta '(:title "t") chat) (list 'older chat)
                                    (list 'protect chat)))
            (expect 'eca-chat-open :to-have-been-called-with session)
            (expect 'eca-chat--kill-empty-welcome-buffer
                    :to-have-been-called-with session 'from chat))
        (kill-buffer chat)))))

(describe "eca-continue-from-file"
  :var (dir file)
  (before-each
    (setq dir (eca-tests--archive-dir '("p_aaaaaaaa.md" (:id "aaaaaaaa" :workspace "/w/")))
          file (expand-file-name "p_aaaaaaaa.md" dir))
    (spy-on 'eca-archive--continue-in)
    (spy-on 'eca-archive--ensure-session :and-call-fake
            (lambda (_root callback) (funcall callback 'session))))
  (after-each
    (delete-directory dir t))

  (it "continues the chat FILE records in a session for its workspace"
    (eca-continue-from-file file)
    (expect (car (spy-calls-args-for 'eca-archive--ensure-session 0)) :to-equal "/w/")
    (pcase-let ((`(,session ,entry) (spy-calls-args-for 'eca-archive--continue-in 0)))
      (expect session :to-be 'session)
      (expect (plist-get entry :id) :to-equal "aaaaaaaa")))

  (it "takes the archive the buffer visits"
    (with-temp-buffer
      (let ((buffer-file-name file)
            (eca-archive-dir dir))
        (spy-on 'eca-archive-read-entry)
        (eca-continue-from-file)
        (expect 'eca-archive-read-entry :not :to-have-been-called)
        (expect (car (spy-calls-args-for 'eca-archive--ensure-session 0)) :to-equal "/w/"))))

  (it "prompts when the buffer visits no archive"
    (spy-on 'eca-archive-read-entry :and-return-value '(:id "bbbbbbbb" :workspace "/v/"))
    (with-temp-buffer
      (let ((buffer-file-name "/elsewhere/notes.md")
            (eca-archive-dir dir))
        (eca-continue-from-file)))
    (with-temp-buffer
      (eca-continue-from-file))
    (expect (spy-calls-count 'eca-archive-read-entry) :to-equal 2)
    (expect (car (spy-calls-args-for 'eca-archive--ensure-session 0)) :to-equal "/v/"))

  (it "refuses a file that records no chat, naming it"
    (let ((stray (expand-file-name "stray.md" dir)))
      (with-temp-file stray (insert "notes\n"))
      (expect (eca-continue-from-file stray)
              :to-throw 'user-error (list (format "No chat metadata found in %s" stray)))
      (expect 'eca-archive--ensure-session :not :to-have-been-called))))

(describe "eca-mcp-restart-server"
  (before-each
    (spy-on 'eca-api-notify)
    (spy-on 'eca-assert-session-running))

  (defun eca-tests--notified ()
    "The methods `eca-api-notify' was called with, in order."
    (mapcar (lambda (args) (plist-get (cdr args) :method))
            (spy-calls-all-args 'eca-api-notify)))

  (it "starts the server again once it has stopped"
    (let ((session (eca-tests--session :tool-servers (list "srv" '(:status "stopped")))))
      (eca-mcp-restart-server "srv" session)
      (expect 'eca-assert-session-running :to-have-been-called-with session)
      (expect (eca-tests--notified) :to-equal '("mcp/stopServer" "mcp/startServer"))
      (expect (spy-calls-all-args 'eca-api-notify)
              :to-equal (list (list session :method "mcp/stopServer" :params '(:name "srv"))
                              (list session :method "mcp/startServer" :params '(:name "srv"))))))

  (it "waits while the server is still running"
    (spy-on 'run-with-timer)
    (eca-mcp-restart-server "srv" (eca-tests--session :tool-servers (list "srv" '(:status "running"))))
    (expect (eca-tests--notified) :to-equal '("mcp/stopServer"))
    (expect 'run-with-timer :to-have-been-called))

  (it "starts it anyway once 10 seconds have passed"
    (spy-on 'run-with-timer)
    (let ((now -11))
      (cl-letf (((symbol-function 'float-time) (lambda (&optional _) (cl-incf now 11))))
        (eca-mcp-restart-server "srv" (eca-tests--session
                                       :tool-servers (list "srv" '(:status "running"))))))
    (expect (eca-tests--notified) :to-equal '("mcp/stopServer" "mcp/startServer")))

  (it "finds the session hosting the server"
    (let* ((other (eca-tests--session :tool-servers (list "x" '(:status "stopped"))))
           (host (eca-tests--session :tool-servers (list "srv" '(:status "stopped"))))
           (eca--sessions (list :a other :b host)))
      (spy-on 'eca-session :and-return-value other)
      (eca-mcp-restart-server "srv")
      (expect (car (spy-calls-args-for 'eca-api-notify 0)) :to-be host)))

  (it "refuses a server the session does not have"
    (expect (eca-mcp-restart-server "srv" (eca-tests--session :tool-servers (list "x" nil)))
            :to-throw 'user-error)
    (expect 'eca-api-notify :not :to-have-been-called)))

(defun eca-tests--fork-chat ()
  "Insert messages, tool calls, a flag and a widget, and leave point on the widget.
The message the fork starts from is bbbbbbbb-2."
  (pcase-dolist (`(,text ,id . ,props)
                 '(("msg A" "aaaaaaaa-1")
                   ("tool" "toolu_1" eca-chat--tool-call-status done)
                   ("msg B" "bbbbbbbb-2")
                   ("old flag" "cccccccc-3" eca-chat--flag-text "flag")
                   ("tool two" "dddddddd-4" eca-chat--tool-call-status done)
                   ("widget" "eca-chat-x")
                   ("msg C" "eeeeeeee-5")))
    (let ((ov (make-overlay (point) (progn (insert text) (point)))))
      (insert "\n")
      (overlay-put ov 'eca-chat--expandable-content-id id)
      (cl-loop for (prop value) on props by #'cddr do (overlay-put ov prop value))))
  (goto-char (point-min))
  (search-forward "widget")
  (goto-char (match-beginning 0)))

(defun eca-tests--flag-and-fork (&rest opts)
  "Run `eca-chat-flag-and-fork' in the current chat and return what it did.
OPTS: :flag-error and :fork-error fail that request, :no-flag and
:no-fork make the server never answer it."
  (let* ((chat (current-buffer))
         (new (generate-new-buffer " *eca-fork*"))
         (session (eca-tests--session :chats (list "chat-1" chat)))
         (requests nil)
         (now 0))
    (with-current-buffer new (setq-local eca-chat--id "chat-2"))
    (spy-on 'eca-session :and-return-value session)
    (spy-on 'eca-assert-session-running)
    (spy-on 'eca-chat--force-tab-line-update)
    (spy-on 'eca-api-request-async :and-call-fake
            (lambda (_session &rest args)
              (let ((method (plist-get args :method)))
                (setq requests (append requests (list (cons method (plist-get args :params)))))
                (pcase method
                  ("chat/addFlag"
                   (cond ((plist-get opts :flag-error)
                          (funcall (plist-get args :error-callback) "boom"))
                         ((not (plist-get opts :no-flag))
                          (let ((ov (make-overlay (point-min) (1+ (point-min)))))
                            (overlay-put ov 'eca-chat--flag-text "fork")
                            (overlay-put ov 'eca-chat--expandable-content-id "flag-1")))))
                  ("chat/fork"
                   (cond ((plist-get opts :fork-error)
                          (funcall (plist-get args :error-callback) "boom"))
                         ((not (plist-get opts :no-fork))
                          (setf (eca--session-chats session)
                                (list "chat-1" chat "chat-2" new)))))))))
    (unwind-protect
        (save-window-excursion
          (cl-letf (((symbol-function 'accept-process-output) #'ignore)
                    ((symbol-function 'float-time) (lambda (&optional _) (cl-incf now 3))))
            (eca-chat-flag-and-fork)
            (list :requests requests :buffer (current-buffer) :session session :new new
                  :title (buffer-local-value 'eca-chat--title new))))
      (kill-buffer new))))

(describe "eca-chat-flag-and-fork"
  (it "flags the nearest message before point and forks the chat from that flag"
    (with-temp-buffer
      (eca-chat-mode)
      (setq-local eca-chat--id "chat-1"
                  eca-chat--title "Origin")
      (eca-tests--fork-chat)
      (let* ((result (eca-tests--flag-and-fork))
             (requests (plist-get result :requests)))
        (expect (mapcar #'car requests) :to-equal '("chat/addFlag" "chat/fork" "chat/update"))
        (expect (seq-take (cdr (nth 0 requests)) 4)
                :to-equal '(:chatId "chat-1" :contentId "bbbbbbbb-2"))
        (expect (plist-get (cdr (nth 0 requests)) :text)
                :to-match "\\`fork @ [0-9][0-9]:[0-9][0-9]\\'")
        (expect (cdr (nth 1 requests)) :to-equal '(:chatId "chat-1" :contentId "flag-1"))
        (expect (cdr (nth 2 requests)) :to-equal '(:chatId "chat-2" :title "Fork: Origin"))
        (expect (plist-get result :buffer) :to-be (plist-get result :new))
        (expect (eca--session-last-chat-buffer (plist-get result :session))
                :to-be (plist-get result :new))
        (expect (plist-get result :title) :to-equal "Fork: Origin")
        (expect 'eca-assert-session-running :to-have-been-called)
        (expect 'eca-chat--force-tab-line-update :to-have-been-called))))

  (it "takes a message that starts at point, and calls an untitled chat chat"
    (with-temp-buffer
      (eca-chat-mode)
      (setq-local eca-chat--id "chat-1")
      (eca-tests--fork-chat)
      (goto-char (point-min))
      (search-forward "msg B")
      (goto-char (match-beginning 0))
      (let ((requests (plist-get (eca-tests--flag-and-fork) :requests)))
        (expect (plist-get (cdr (nth 0 requests)) :contentId) :to-equal "bbbbbbbb-2")
        (expect (plist-get (cdr (nth 2 requests)) :title) :to-equal "Fork: chat"))))

  (it "refuses when no message precedes point"
    (with-temp-buffer
      (eca-chat-mode)
      (insert "welcome\n")
      (expect (eca-tests--flag-and-fork) :to-throw 'user-error '("No message found before point"))
      (expect 'eca-api-request-async :not :to-have-been-called)))

  (it "stops at a failed request or one the server never answers"
    (dolist (case '(((:flag-error t) . "addFlag failed: boom")
                    ((:no-flag t) . "Timed out waiting for flag")
                    ((:fork-error t) . "fork failed: boom")
                    ((:no-fork t) . "Timed out waiting for forked chat")))
      (with-temp-buffer
        (eca-chat-mode)
        (setq-local eca-chat--id "chat-1")
        (eca-tests--fork-chat)
        (expect (apply #'eca-tests--flag-and-fork (car case))
                :to-throw 'user-error (list (cdr case)))))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End: