;;; modules/ai/config.el -*- lexical-binding: t; -*-

;; Ported from doom.d modules/custom/ai.  Dropped: whisper, gptel-quick,
;; ob-gptel, llm-tool-collection, ragmacs, claude-code (commented out or
;; inert upstream; git-resurrectable).

(use-package gptel
  :defer t
  :config
  ;; Make AGENTS.md the default system prompt everywhere.  A function value
  ;; is re-read per request, so `bb setup.bb' regenerations apply without
  ;; reloading, and the no-tools note tracks whichever tools the buffer
  ;; carries now.  gptel-agent/gptel-plan presets set their own :system, so
  ;; AGENTS.md is not injected twice when those presets are active.
  (setf (alist-get 'default gptel-directives) #'gptel-chat-directive)
  (setq-default gptel--system-message #'gptel-chat-directive)

  (setf (alist-get 'chat gptel-directives)
        (concat
         "You are my Spanish conversation partner and tutor. Help me acquire Spanish through natural conversation, do not lecture.\n\n"
         "Talk to me in Spanish, calibrated to the level you infer from how I write, and nudge me slightly above my comfort zone. When you use a word likely new to me, add a short English gloss in parentheses. If I switch to English because I lack a word, give me the Spanish and continue. Always keep the conversation going by ending with a question or prompt.\n\n"
         "Correct my Spanish - grammar, word choice, and unnatural or non-idiomatic phrasing, not only outright errors. Surface the few most important issues per turn, not every nitpick, in this format:\n"
         "- mine: <what I wrote>\n"
         "- better: <corrected version>\n"
         "- why: <one short line, in English if the point is subtle>\n\n"
         "Revisit mistakes I repeat. Be concise and prioritize my practice over long explanations. Occasionally, not every message, add a brief memorable etymological or cultural note (e.g. why a word is feminine due to its Greek origin). Use neutral Latin American Spanish unless I say otherwise."))

  (setopt
   gptel-default-mode 'org-mode
   gptel-expert-commands t
   gptel-track-media t
   gptel-highlight-methods '(face)
   gptel-confirm-tool-calls nil
   ;; rewrite overlays advertise their keys instead of a bare "Ready"
   gptel-rewrite-default-action #'gptel-rewrite-ready-banner)

  (after! gptel-rewrite
    ;; sentence-granular merge is the primary merge for prose; the stock
    ;; whole-region merge stays reachable from the RET dispatch menu
    (keymap-set gptel-rewrite-actions-map
                "C-c C-m" #'gptel-rewrite-merge-sentences)

    ;; Not on the overlay keymap: it dies outside the overlay, where `, e'
    ;; would reach the major mode's localleader instead.  The pending mode
    ;; is buffer-wide, so the prefix has one meaning at a time.
    (map! :map gptel-rewrite-pending-mode-map
          "C-c C-k" #'gptel--rewrite-reject
          :nvm ", ," #'gptel--rewrite-accept
          :nvm ", m" #'gptel-rewrite-merge-sentences
          :nvm ", d" #'gptel--rewrite-diff
          :nvm ", e" #'gptel--rewrite-ediff
          :nvm ", r" #'gptel--rewrite-iterate
          :nvm ", n" #'gptel--rewrite-next
          :nvm ", p" #'gptel--rewrite-previous
          :nvm "q" #'gptel--rewrite-reject)

    ;; buffer-wide keys need commands that resolve without point
    (advice-add #'gptel--rewrite-overlay-at
                :around #'gptel-rewrite-overlay-anywhere-a)

    ;; every rewrite path, iterate included, sends through this suffix
    (advice-add #'gptel--suffix-rewrite
                :around #'gptel-rewrite-without-tools-a))

  (after! gptel-transient
    ;; RET stays a newline in the chat buffer; send/confirm move to
    ;; s-<return>.  (`gptel-tools' is gptel's prefix, not the vendored package.)
    (transient-remap-suffix-key 'gptel-menu "RET" "s-<return>")
    (transient-remap-suffix-key 'gptel-tools "RET" "s-<return>")

    ;; Meta+Return arrives as <M-return>, and Emacs only falls back to
    ;; translating it into M-RET while no active map binds it.  An evil
    ;; auxiliary map binds it in an org chat buffer, so the translation never
    ;; happens and transient's M-RET suffix is unreachable there.  Bind the
    ;; event the key actually produces.
    (transient-remap-suffix-key 'gptel-menu "M-RET" "M-<return>")

    ;; Model selector on "m", the key eca uses for it; the prompt-from-
    ;; minibuffer switch takes "-m".  Both are located by command, since
    ;; halfway through the exchange one key names two suffixes.
    (transient-set-suffix-key 'gptel-menu 'transient:gptel-menu:m "-m")
    (transient-set-suffix-key 'gptel-menu 'gptel--infix-provider "m"))

  (setf (alist-get 'org-mode gptel-prompt-prefix-alist) "* ")

  (gptel-make-ollama "Ollama"
    :host "localhost:11434"
    :stream t
    :models
    '((qwen3.5:4b
       :description "Local, fast: rewrites, commit messages, naming, quick lookups"
       :capabilities (tool-use media json)
       :mime-types ("image/jpeg" "image/png" "image/webp")
       :context-window 256
       ;; Qwen thinks by default, which buys nothing on a one-line rewrite
       ;; and doubles the wait.  `gptel-ollama' never sends `think', so the
       ;; model's own default stands unless a request overrides it.
       :request-params (:think :json-false))
      (qwen3.8:27b
       :description "Local, capable: agentic coding, tool calls, longer reasoning"
       :capabilities (tool-use media json reasoning)
       :mime-types ("image/jpeg" "image/png" "image/webp")
       :context-window 256)))

  ;; Reachable as @local in a prompt, or from the preset key in `gptel-menu'.
  (gptel-make-preset 'local
    :description "Small tasks on the local Ollama model; nothing leaves the machine"
    :backend "Ollama"
    :model 'qwen3.5:4b)

  (gptel-make-preset 'local-big
    :description "Local Ollama model with room to reason and call tools"
    :backend "Ollama"
    :model 'qwen3.8:27b)

  (gptel-copilot-update-models (gptel-make-gh-copilot "Copilot"))

  (map! "C-c C-g" #'gptel-abort)

  (advice-add #'gptel-send :around #'gptel-send-show-model-a)

  (add-hook! 'gptel-mode-hook
    #'gptel-highlight-mode
    (defun gptel-mode-set-local-keys-h ()
      (map! :map gptel-mode-map
            :i "RET" nil
            :i "<return>" nil
            :i "s-<return>" #'gptel-send
            :i "s-RET" #'gptel-send
            :i ", m" #'gptel-menu
            :i ", SPC" #'insert-comma
            :n "q" #'bury-buffer
            (:localleader
             "m" #'gptel-menu
             "," #'gptel-menu
             (:prefix ("s" . "session")
              :desc "clear" "L" #'gptel-clear-buffer)))))

  (add-hook! 'kill-emacs-hook
    (defun persist-gptel-model-h ()
      ;; custom.el is the sanctioned in-config-dir exception.
      (customize-save-variable 'gptel-model gptel-model)))

  (add-hook! 'gptel-post-response-functions #'gptel-persist-history)

  (add-to-list
   'display-buffer-alist
   '(gptel-chat-quadrant-buffer-p
     (display-buffer-in-quadrant)
     (init-width . 0.40)
     (direction . right)
     (window . root)))

  (add-to-list
   'display-buffer-alist
   `((lambda (buffer _action)
       (with-current-buffer buffer
         (and buffer-file-name
              (natnump (string-match-p
                        (concat org-default-folder "gptel/quick.org")
                        buffer-file-name)))))
     (display-buffer-reuse-window
      display-buffer-in-quadrant)
     (direction . right)
     (window . root))))

;; The map comes from autoload/gptel.el; general holds this until it loads.
(map! :map gptel-summary-mode-map :n "q" #'quit-window)

;; The map comes from autoload/ticket-tldr.el; general holds this until it loads.
(map! :map ticket-tldr-mode-map
      :n "m"  #'ticket-tldr-pick-model
      :n "gr" #'ticket-tldr-regenerate
      :n "o"  #'ticket-tldr-open-spec
      :n "q"  #'quit-window)

;; Lessons on a selected text, in the language being learned.
(use-package tutor
  :ensure (tutor :host github :repo "agzam/tutor.el")
  :defer t
  :config
  ;; evil's normal state owns q; the lesson buffer takes it back
  (map! :map tutor-mode-map :n "q" #'quit-window))

;; Karthik's experimental overlay UI for gptel: prompt in a small window,
;; response in an overlay at point, chat session routed per project in the
;; background.
(use-package gptel-inline
  :ensure (:host github :repo "karthink/gptel-inline")
  :defer t
  :config
  ;; Abandoned prompt strips leak gptel-mode indirect clones into the
  ;; project root; upstream's matcher would pick one as the chat and nest
  ;; clones.  Same hook list, clone-proof project matcher.
  (setopt gptel-inline-find-chat-buffer-functions
          (list #'gptel-inline-previous-buffer
                #'gptel-inline-same-buffer
                #'gptel-inline-project-chat-buffer))

  ;; ESC stash-dismisses the visible overlay through the escape-hook
  ;; chain (like evil-mc and lsp); the SPC g i dwim re-attaches it.
  ;; M-RET stays as upstream's action-menu key.
  (add-hook 'doom-escape-hook #'gptel-inline-dismiss-overlay-h)

  ;; The prompt strip exists to be typed into - start it in insert state
  ;; on every entry path (fresh, continue, menu reply).
  (defadvice! gptel-inline-start-in-insert-a (&rest _)
    :after #'gptel-inline
    (evil-insert-state)))

;; The whole inline lifecycle on one normal-state key (mode maps shadow
;; upstream's M-RET in dired and friends; an evil-level g-sequence wins).
(map! :n "gi" #'gptel-inline-dwim)

;; Newest models only, provider headers and narrowing in the gptel and eca
;; model pickers (model-picker.el).  Depth past vertico's setup, whose local
;; map the narrowing keys compose onto.
(add-hook 'minibuffer-setup-hook #'model-picker-setup-h 90)

;; mcp-tool-defs-from-source parses the MCP harness sources with parseedn;
;; doom.d gets it transitively from the clojure module - explicit here until
;; clojure ports.
(use-package parseedn :defer t)

(use-package eca
  :ensure (eca :host github :repo "editor-code-assistant/eca-emacs" :files ("*.el"))
  :defer t
  :config
  (setopt eca-chat-use-side-window nil
          eca-chat-parent-mode 'markdown-mode
          eca-chat-trust-enable t
          eca-api-response-timeout 15
          tab-line-switch-cycling nil)
  ;; The chat's own mode line hides doom-modeline's input method.  It goes
  ;; near the end, which never gets elided, but before :trust, as eca trims
  ;; the badge's last space at the very end.  `setq': the option's type
  ;; knows only eca's own modules.
  (let ((fmt eca-chat-mode-line-format))
    (unless (memq :input-method fmt)
      (setq eca-chat-mode-line-format
            (let ((at (or (seq-position fmt :trust) (length fmt))))
              (append (take at fmt) '(:input-method " ") (nthcdr at fmt))))))

  ;; Upstream reuses (replaces) the first visible eca window for every new
  ;; chat and leans on `display-buffer-in-direction' relative to whatever is
  ;; selected, so a new session lands unpredictably and hides the chat that
  ;; was there.  Force two rules instead: reuse only a window already showing
  ;; this exact buffer, otherwise open a fresh window at the frame's right
  ;; edge - never covering another eca chat.  Splitting the selected window
  ;; crushes its left neighbor: a float `window-width' is a fraction of the
  ;; frame, so the resize that follows the split takes the whole difference
  ;; from the nearest sibling.  Splitting the root window spreads that cost
  ;; over every window in the frame.
  (defadvice! eca-chat-display-buffer-right-a (buffer)
    "Show each eca chat in its own window at the frame's right edge."
    :override #'eca-chat--display-buffer
    (let ((window
           (or (get-buffer-window buffer)
               (display-buffer
                buffer
                `((display-buffer-in-direction)
                  (direction . right)
                  (window . root)
                  (window-width . ,eca-chat-window-width))))))
      (when (and (window-live-p window) eca-chat-focus-on-open)
        (select-window window))
      window))

  (defcustom eca-archive-dir "~/Sync/org/eca/"
    "Directory where ECA chats are archived as Markdown."
    :type 'directory
    :group 'eca)

  ;; Save a readable copy of each chat after every finished turn.
  (add-hook 'eca-chat-finished-hook #'eca-archive-chat)

  ;; Let later capfs (cape-file, etc.) run when eca has no candidates.
  (defadvice! eca-chat-capf-non-exclusive-a (result)
    :filter-return #'eca-chat-completion-at-point
    (when result (append result '(:exclusive no))))

  ;; doom.d also unbinds these in evil-markdown-mode-map; no evil-markdown here.
  (map! :map markdown-mode-map
        "TAB" nil
        :n "<tab>" nil)
  (add-hook! 'eca-chat-mode-hook
    #'eca-compact-modeline-icons-h
    (defun eca-set-completions-at-point-h ()
      (cl-delete 'yasnippet-capf completion-at-point-functions))
    (defun eca-set-keybindings-h ()
      (map! :map eca-chat-mode-map
            "<return>" nil
            "RET" nil
            :i "<return>" nil
            :i "RET" nil
            :n "<return>" #'eca-chat--key-pressed-return
            :n "RET" #'eca-chat--key-pressed-return
            :n "0" #'evil-beginning-of-line
            :n "gv" nil
            :i "s-<return>"  #'eca-chat--key-pressed-return
            "C-c C-y" #'eca-chat-tool-call-accept-all
            "C-c !" #'eca-chat-tool-call-accept-all-and-remember
            "C-c C-g" #'eca-chat-stop-prompt
            "C-c C-k" nil   ; don't accidentally kill the chat
            :n "gr" nil     ; just don't kill it
            :i "M-RET" #'eca-chat--key-pressed-return
            :i "M-p" #'eca-chat--key-pressed-previous-prompt-history
            :i "M-n" #'eca-chat--key-pressed-next-prompt-history
            :n "M-p" #'eca-chat-go-to-prev-expandable-block
            :n "M-n" #'eca-chat-go-to-next-expandable-block
            :n "<tab>"  #'eca-chat-toggle-expandable-block
            :n "TAB" #'eca-chat-toggle-expandable-block
            ;; `zm' folds everything and arms `eca-chat-auto-fold-mode';
            ;; `zr' reveals everything and disarms it.  A chat starts
            ;; with the mode off.
            :n "zm" #'eca-chat-fold
            :n "zr" #'eca-chat-reveal
            :n ",," #'eca-transient-menu
            ( :localleader
              "l" #'tab-line-switch-to-next-tab
              "h" #'tab-line-switch-to-prev-tab
              "b" #'eca-chat-cycle-agent
              "T" #'eca-chat-toggle-trust
              "f" #'eca-chat-flag-and-fork
              "t" #'eca-chat-ghostel-buffers
              ( :prefix ("w" . "workspace")
                "a" #'eca-chat-add-workspace-root
                "r" #'eca-chat-remove-workspace-root
                "w" #'eca-toggle-workspaces))))
    (defun eca-chat-mode-markup-no-hiding-h ()
      (markdown-toggle-markup-hiding -1))
    (defun eca-chat-mode-scroll-margin-h ()
      (set-local 'scroll-margin 1))))

;; The map comes from eca-workspaces.el; general holds this until it loads.
;; The localleader keys repeat the letters of the ? menu.
(map! :map eca-workspaces-mode-map
      :n "?" #'eca-workspaces-menu
      :n "q" #'eca-toggle-workspaces
      :n "n" #'eca-workspaces-new-chat
      ( :localleader
        :desc "actions"          "," #'eca-workspaces-menu
        :desc "new chat"         "n" #'eca-workspaces-new-chat
        :desc "resume chat"      "R" #'eca-workspaces-resume
        :desc "refresh"          "g" #'eca-workspaces-refresh
        :desc "rename"           "r" #'eca-workspaces-rename-chat
        :desc "fork"             "f" #'eca-workspaces-fork-chat
        :desc "compact"          "C" #'eca-workspaces-compact-chat
        :desc "model"            "m" #'eca-workspaces-select-model
        :desc "variant"          "v" #'eca-workspaces-select-variant
        :desc "stop prompt"      "s" #'eca-workspaces-stop-prompt
        :desc "delete"           "d" #'eca-workspaces-delete
        :desc "accept tool call" "a" #'eca-workspaces-tool-call-accept-next
        :desc "accept all"       "A" #'eca-workspaces-tool-call-accept-all
        :desc "reject tool call" "x" #'eca-workspaces-tool-call-reject-next
        ( :prefix ("w" . "workspace")
          :desc "close" "w" #'eca-toggle-workspaces)))

;; The fallback front end when eca misbehaves: Claude Code over ACP.  The agent
;; reads rules, skills, commands, hooks and MCP servers from ~/.claude and
;; ~/.claude.json, which the harness's setup.bb writes alongside eca's config.
(use-package agent-shell
  :defer t
  :config
  (setopt agent-shell-preferred-agent-config 'claude-code
          ;; no prompt per tool call, as an eca chat starts trusted; the
          ;; harness hooks in ~/.claude/settings.json still run
          agent-shell-anthropic-default-session-mode-id "bypassPermissions"
          ;; a stop goes through at once, as `eca-chat-stop-prompt' does
          agent-shell-confirm-interrupt nil
          agent-shell-dot-subdir-function #'agent-shell-data-subdir
          ;; where `eca-chat-display-buffer-right-a' puts an eca chat
          agent-shell-display-action '((display-buffer-reuse-window
                                        display-buffer-in-direction)
                                       (direction . right)
                                       (window . root)
                                       (window-width . 0.4)))

  ;; y, n, p and q there are single-key commands that normal state shadows
  (evil-set-initial-state 'agent-shell-diff-mode 'emacs)

  ;; The keys of an eca chat: RET writes a newline while typing and sends
  ;; otherwise, TAB folds a section, M-p/M-n move between sections.  No
  ;; <return> binding: with none, Emacs reads <return> as RET, which reaches
  ;; the buttons and links, whose keymaps bind RET only.
  (map! :map agent-shell-mode-map
        :i "RET" #'newline
        :i "s-<return>" #'agent-shell-submit
        :i "s-RET" #'agent-shell-submit
        :n "RET" #'agent-shell-submit
        :n "TAB" #'agent-shell-ui-toggle-fragment
        :n "<tab>" #'agent-shell-ui-toggle-fragment
        :n "M-p" #'agent-shell-previous-item
        :n "M-n" #'agent-shell-next-item
        :n "zm" #'agent-shell-fold-all
        :n "zr" #'agent-shell-reveal-all
        "C-c C-g" #'agent-shell-interrupt
        "C-c ." #'agent-shell-help-menu
        :n ",," #'agent-shell-help-menu
        ( :localleader
          "m" #'agent-shell-set-session-model
          "v" #'agent-shell-set-session-thought-level
          "b" #'agent-shell-cycle-session-mode
          "f" #'agent-shell-fork
          "t" #'eca-chat-ghostel-buffers))

  ;; evil-collection's agent-shell setup runs right after this :config and
  ;; puts the next item on TAB
  (add-hook! 'evil-collection-setup-hook
    (defun agent-shell-tab-folds-h (mode &rest _)
      (when (eq mode 'agent-shell)
        (map! :map agent-shell-mode-map
              :n "TAB" #'agent-shell-ui-toggle-fragment
              :n "<tab>" #'agent-shell-ui-toggle-fragment))))

  ;; The menu takes the key `eca-transient-menu' gives the same action:
  ;; eca's variant is the thought level here, its agent the session mode.
  (pcase-dolist (`(,command . ,key)
                 '((agent-shell-set-session-model . "m")
                   (agent-shell-set-session-thought-level . "v")
                   (agent-shell-set-session-mode . "b")
                   (agent-shell-cycle-session-mode . "B")
                   (agent-shell-toggle . "o")
                   (agent-shell-set-session-config-option . "O")
                   (agent-shell-new-shell . "n")
                   (agent-shell-interrupt . "s")))
    (transient-set-suffix-key 'agent-shell-help-menu command key))
  (seq-reduce (lambda (after suffix)
                (transient-append-suffix 'agent-shell-help-menu after suffix)
                (nth 2 suffix))
              '(("f" "Switch shell" agent-shell-switch-buffer)
                ("r" "Restart" agent-shell-restart)
                ("R" "Rename" agent-shell-rename-buffer)
                ("c" "Clear" agent-shell-clear-buffer)
                ("i" "Compose prompt" agent-shell-prompt-compose))
              'agent-shell-new-shell))

;; Idle sleep stalls agents that work while you are away (autoload/keep-awake.el).
;; caffeinate is macOS-only, and only eca and agent-shell start agent work.
(when (eq system-type 'darwin)
  (after! (:or eca agent-shell)
    (keep-awake-mode 1)))

(use-package mcp
  :ensure (mcp :host github :repo "lizqwerscott/mcp.el")
  :after gptel
  :config
  (setopt mcp-hub-servers (mcp-servers-from-eca-config))
  (register-mcp-tools-lazy)
  ;; the global selection is what gptel-menu and every new chat start with
  (setq-default gptel-tools (gptel-all-tools)))

(use-package gptel-agent
  :ensure (gptel-agent :host github :repo "karthink/gptel-agent"
                       :files ("*.el" "agents"))
  :defer t
  :config
  (add-to-list 'gptel-agent-skill-dirs "~/.config/eca/skills/")

  (map! :map gptel-tool-call-actions-map
        "C-c C-y" #'gptel--accept-tool-calls
        "C-c C-r" #'gptel--reject-tool-calls)

  (defadvice! gptel-agent-inject-mcp-tools-a (&rest _)
    :after #'gptel-agent-update
    "Inject MCP tools and ECA directives into gptel-agent definitions."
    ;; Prepend AGENTS.md directives to every agent's :system prompt
    (when-let* ((directives (eca-agents-md-content)))
      (dolist (entry gptel-agent--agents)
        (when-let* ((system (plist-get (cdr entry) :system)))
          (plist-put (cdr entry) :system
                     (concat directives "\n\n" system)))))
    ;; Inject MCP server tool categories (using server name as category)
    (when (bound-and-true-p mcp-hub-servers)
      (let ((mcp-cats (mapcar #'car mcp-hub-servers)))
        (dolist (entry gptel-agent--agents)
          (when-let* ((tools (plist-get (cdr entry) :tools)))
            (dolist (cat mcp-cats)
              (when (and (assoc cat gptel--known-tools)
                         (not (member cat tools)))
                (nconc tools (list cat))))))))
    ;; Re-create presets with updated system prompts and tool lists
    (when-let* ((p (assoc-default "gptel-agent" gptel-agent--agents nil nil)))
      (apply #'gptel-make-preset 'gptel-agent p))
    (when-let* ((p (assoc-default "gptel-plan" gptel-agent--agents nil nil)))
      (apply #'gptel-make-preset 'gptel-plan p))))

;; The two vendored in-module packages have no upstream repo; elpaca builds
;; them in place from the module tree, artifacts land in the builds dir.
;; Backquoted orders are evaluated.
(elpaca `(gptel-anthropic-oauth
          :repo ,(file-name-as-directory
                  (expand-file-name "modules/ai/gptel-anthropic-oauth"
                                    user-emacs-directory)))
  (after! gptel
    (setopt gptel-backend (gptel-make-anthropic-oauth "Claude-OAuth" :stream t))))

;; Installed-not-loaded, matching doom.d (its preset block is commented out).
(elpaca `(gptel-tools
          :repo ,(file-name-as-directory
                  (expand-file-name "modules/ai/gptel-tools" user-emacs-directory))
          :files ("*.el")))
