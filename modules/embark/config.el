;;; modules/embark/config.el -*- lexical-binding: t; -*-

;; Ported from doom.d modules/custom/embark; +names de-plussed, link/eww/mpv
;; action references updated to the lab renames (see Decisions log).
;; consult-gh-embark glue stays out - consult-gh is package-only (git module).
;; Doom kept [remap describe-bindings], C-;, SPC a and the minibuffer rows
;; inside embark's :config, where only an already-loaded live session
;; resolves them; here they bind at startup ([remap] + minibuffer rows in
;; :init below; C-;, SPC a and C-c C-s embark-collect live in root
;; config.el - root layer wins on the collect key).

(use-package embark
  :commands (embark-act)
  :defer t
  :init
  (setopt which-key-use-C-h-commands nil
          prefix-help-command #'embark-prefix-help-command)

  (map! [remap describe-bindings] #'embark-bindings
        (:map minibuffer-local-map
              "C-c C-;" #'embark-export
              :desc "Export to writable buffer" "C-c C-e" #'vertico-embark-export-write))

  :config
  ;; also pulls embark-consult in: embark.el requires it once consult loads
  (require 'consult)

  (setopt embark-cycle-key "C-;"
          embark-help-key "M-h"
          embark-confirm-act-all nil
          embark-quit-after-action t)

  (setopt embark-indicators '(embark-which-key-indicator
                              embark-highlight-indicator
                              embark-isearch-highlight-indicator))

  (advice-add #'embark-completing-read-prompter
              :around #'embark-hide-which-key-indicator)

  (advice-add #'embark-keymap-prompter :around #'embark-cycle-backward-a)
  ;; embark-bindings and prefix help reach the completing-read prompter
  ;; without this one, so only embark-act's M-h list shows command names
  (advice-add #'embark-keymap-prompter :around #'embark-command-names-a)

  (defadvice! embark-select-next-line-a (orig-fn &rest args)
    "embark-select always moves to the next item upon selection."
    :around #'embark-select
    (apply orig-fn args)
    (when (minibufferp)
      (vertico-next)))

  (defcustom embark-url-config
    '((nil :actions (("b e" . eww-open-in-other-window)
                     ("b o" . browse-url-externally)
                     ("c m" . link-plain->link-markdown)
                     ("c o" . link-plain->link-org-mode)
                     ("RET" . eww-open-in-other-window)))
      (yt-video
       :pattern "\\(youtube\\.com/watch\\|youtu\\.be/\\)"
       :actions (("b b" . media-open)
                 ("RET" . media-open)
                 ("b t" . transcripto-embark-transcribe)))
      (github-repo
       :pattern "github\\.com/[^/]+/[^/]+/?$"
       :actions (("b b" . remoto-browse)
                 ("RET" . remoto-browse)
                 ("b f" . forge-visit-topic-via-url)
                 ("c s" . git-https-url->ssh)
                 ("g c" . magit-clone-simple)))
      (github-pulls
       :pattern "github\\.com/[^/]+/[^/]+/pulls\\(?:\\?.*\\)?$"
       :actions (("b b" . forge-browse-topics)
                 ("RET" . forge-browse-topics)))
      (github-issues
       :pattern "github\\.com/[^/]+/[^/]+/issues\\(?:\\?.*\\)?$"
       :actions (("b b" . forge-browse-topics)
                 ("RET" . forge-browse-topics)))
      (github-pr
       :pattern "github\\.com/[^/]+/[^/]+/pull/[0-9]+"
       :actions (("b b" . forge-visit-topic-via-url)
                 ("RET" . forge-visit-topic-via-url)
                 ("c b" . link->link-bug-reference)
                 ("f r" . find-related-items)
                 ("g c" . magit-clone-simple)))
      (github-issue
       :pattern "github\\.com/[^/]+/[^/]+/issues/[0-9]+"
       :actions (("b b" . forge-visit-topic-via-url)
                 ("RET" . forge-visit-topic-via-url)
                 ("c b" . link->link-bug-reference)
                 ("f r" . find-related-items)
                 ("g c" . magit-clone-simple)))
      (github-file
       :pattern "github\\.com/[^/]+/[^/]+/blob/[^/]+/.+"
       :actions (("b b" . fetch-github-raw-file)
                 ("RET" . fetch-github-raw-file)))
      (github-compare-link
       :pattern "github\\.com/[^/]+/[^/]+/compare/.+"
       :actions ())
      (github-commit
       :pattern "github\\.com/[^/]+/[^/]+/commit/[0-9a-f]+"
       :actions ())
      (reddit-link
       :pattern "https\\:\\/\\/www.reddit.com\\/.*"
       :actions (("b b" . reddigg-view-comments)
                 ("RET" . reddigg-view-comments)))
      (hackernews-link
       :pattern "https\\:\\/\\/news.ycombinator.com\\/.*"
       :actions (("b b" . hnreader-comment)
                 ("RET" . hnreader-comment)))
      (circle-ci-log
       :pattern "https\\:\\/\\/circleci.com\\/api\\/.*"
       :actions (("b b" . open-circleci-log)
                 ("RET" . open-circleci-log)))
      (slack-message
       :pattern "\\`https://[^/]+\\.slack\\.com/archives/[^/]+/p[0-9]+"
       :actions (("b b" . slacko-thread-capture)
                 ("RET" . slacko-thread-capture)
                 ("f r" . find-related-items))))
    "Complete url configuration with patterns and actions."
    :type '(alist :key-type (choice (const nil) symbol)
            :value-type plist)
    :group 'embark)

  (embark-setup-url-types)

  ;; vulpea-note: consult-vulpea sets :category 'vulpea-note on candidates,
  ;; but neither it nor vulpea register an embark action for it.
  ;; Without this, embark-collect buffers inherit `vertico-exit' as the
  ;; default action (via embark--command) which crashes outside a minibuffer.
  (setf (alist-get 'vulpea-note embark-default-action-overrides)
        (lambda (candidate)
          (when-let* ((id (get-text-property 0 'vulpea-note-id candidate))
                      (note (vulpea-db-get-by-id id)))
            (vulpea-visit note)
            ;; When coming from vulpea-backlinks, reveal all headings
            ;; containing links to the target note via sparse tree.
            (when (bound-and-true-p vulpea-backlinks--target-id)
              (vulpea-backlinks-sparse-tree
               vulpea-backlinks--target-id)))))

  ;; target finders + keymaps for the custom target types (the url-type
  ;; keymaps come out of `embark-setup-url-types' above)
  (add-to-list 'embark-target-finders 'embark-target-org-block)
  (dolist (finder '(embark-target-markdown-link-at-point
                    embark-target-bug-reference-link-at-point
                    embark-target-RFC-number-at-point
                    embark-target-timestamp-at-point))
    (add-to-list 'embark-target-finders finder))
  ;; Inside-out: what point sits on wins, and the snippet around it is the
  ;; next target to cycle to.  A snippet contains other targets and is
  ;; contained by none, so its finder goes behind every narrower one - the
  ;; link finders above and the url catch-all `embark-setup-url-types'
  ;; splices just ahead of the file finder.  Same slot, spliced the same way
  ;; and after it, so a rerun of either keeps the pair in order; still ahead
  ;; of embark's own identifier and sentence finders.
  (setq embark-target-finders
        (remq 'embark-target-code-snippet embark-target-finders))
  (cl-callf2 cons 'embark-target-code-snippet
    (nthcdr (or (cl-position 'embark-target-file-at-point embark-target-finders)
                (length embark-target-finders))
            embark-target-finders))

  (defvar-keymap embark-org-block-map
    :doc "Embark actions for org blocks"
    :parent embark-general-map)
  (add-to-list 'embark-keymap-alist '(org-block . embark-org-block-map))

  (defvar-keymap embark-code-snippet-map
    :doc "Embark actions for inline code and fenced code blocks"
    :parent embark-general-map)
  (add-to-list 'embark-keymap-alist '(code-snippet . embark-code-snippet-map))
  ;; the terminal picker prompts for something that is not the target; left
  ;; alone, embark types the snippet into it and exits the read on its own
  (setf (alist-get 'send-to-terminal embark-target-injection-hooks)
        '(embark--ignore-target))

  (defvar-keymap embark-markdown-link-map
    :doc "Keymap for Embark markdown link actions."
    :parent embark-general-map)
  (add-to-list 'embark-keymap-alist '(markdown-link embark-markdown-link-map))

  (defvar-keymap embark-bug-reference-link-map
    :doc "Keymap for Embark bug-reference link actions."
    :parent embark-general-map)
  (add-to-list 'embark-keymap-alist '(bug-reference-link embark-bug-reference-link-map))

  (defvar-keymap embark-rfc-number-map
    :doc "Keymap for Embark RFC number link actions."
    :parent embark-general-map)
  (add-to-list 'embark-keymap-alist '(rfc-number embark-rfc-number-map))

  (defvar-keymap embark-timestamp-map
    :doc "Embark actions for timestamps."
    :parent embark-general-map)
  (add-to-list 'embark-keymap-alist '(timestamp . embark-timestamp-map))
  ;; embark-org targets org timestamps but gives them no keymap of their own
  (add-to-list 'embark-keymap-alist '(org-timestamp . embark-timestamp-map))

  (map!
   ;; every browseable target answers the same two keys: "b b" opens it
   ;; inside Emacs (its own view where there is one, eww otherwise), "b o"
   ;; in the external browser, and "b e" forces eww where "b b" is neither
   (:map embark-general-map
         "C-<return>" #'embark-dwim
         "m" #'embark-select
         "/" #'embark-project-search
         ;; the cycle key walks targets forward, DEL walks them back;
         ;; embark's own DEL action moves aside for it
         "DEL" #'embark-cycle-backward
         "C-d" #'delete-region)
   ;; doom.d also bound "x p" awesome-switch-to-prev-app-and-type on
   ;; embark-general-map - hammerspoon-era, void even there; dropped

   (:map embark-file-map
         "x" #'embark-open-externally
         "o" nil
         ( :prefix ("o" . "open")
           "j" (embark-split-action find-file window-split-and-follow)
           "l" (embark-split-action find-file window-vsplit-and-follow)
           "h" (embark-split-action find-file split-window-horizontally)
           "k" (embark-split-action find-file split-window-vertically)
           "a" (embark-ace-action find-file)))

   (:map embark-org-block-map
         ( :prefix ("c" . "convert")
           "c" #'embark-org-block-convert-to-src
           "e" #'embark-org-block-convert-to-example
           "q" #'embark-org-block-convert-to-quote))

   (:map embark-command-map
         "h" #'helpful-command)

   (:map
    embark-buffer-map
    "o" nil
    ( :prefix ("o" . "open")
      "j" (embark-split-action switch-to-buffer window-split-and-follow)
      "a" (embark-ace-action switch-to-buffer)))

   (:map
    embark-function-map
    "o" nil
    ( :prefix ("d" . "definition")
      "j" (embark-split-action embark-find-definition window-split-and-follow)
      "l" (embark-split-action embark-find-definition window-vsplit-and-follow)
      "h" (embark-split-action embark-find-definition split-window-horizontally)
      "k" (embark-split-action embark-find-definition split-window-vertically)
      "a" (embark-ace-action embark-find-definition)))

   (:map
    embark-url-map
    "RET" #'eww-open-in-other-window
    ( :prefix
      ("b" . "browse")
      :desc "default" "b" #'process-external-url
      :desc "browser" "o" #'browse-url-externally
      :desc "eww" "e" #'eww-open-in-other-window
      :desc "HN discussion" "h" #'hn-discussion)
    ( :prefix
      ("c" . "convert")
      :desc "markdown link" "m" #'link-plain->link-markdown
      :desc "org-mode link" "o" #'link-plain->link-org-mode
      :desc "bug-reference" "b" #'link-plain->link-bug-reference)
    ;; org links reach this map too, as embark-org composes it into
    ;; org-url-link's; a URL no walk reads is refused right away
    ( :prefix ("f" . "find")
      :desc "related" "r" #'find-related-items))

   (:map embark-markdown-link-map
         ( :prefix
           ("b" . "browse")
           :desc "default" "b" (cmd! (process-external-url (markdown-link-url-at-point)))
           :desc "browser" "o" (cmd! (browse-url-externally (markdown-link-url-at-point)))
           :desc "eww" "e" (cmd! (eww-open-in-other-window (markdown-link-url-at-point))))
         ( :prefix ("f" . "find")
           :desc "related" "r" (cmd! (find-related-items (markdown-link-url-at-point))))
         "v" #'forge-visit-topic-via-url
         ( :prefix
           ("c" . "convert")
           :desc "org-mode link" "o" #'link-markdown->link-org-mode
           :desc "plain" "p" #'link-markdown->link-plain
           :desc "strip" "s" #'link-markdown->just-text
           :desc "bug-reference" "b" #'link-markdown->link-bug-reference))

   (:map embark-org-link-map
         ;; the url types compose this map with `embark-url-map', which
         ;; supplies "b o" and "b e" - a plain "b" here would shadow them
         ( :prefix
           ("b" . "browse")
           :desc "default" "b" #'open-org-link-in-emacs)
         "V" #'open-link-in-vlc
         "v" #'forge-visit-topic-via-url
         ( :prefix
           ("c" . "convert")
           :desc "markdown link" "m" #'link-org->link-markdown
           :desc "plain" "p" #'link-org->link-plain
           :desc "strip" "s" #'link-org->just-text
           :desc "bug-reference" "b" #'link-org->link-bug-reference
           :desc "roam heading" "r" #'link-org->roam-heading))

   ;; the visit/browse actions take the reference string embark hands them;
   ;; point-based ones only work where `bug-reference-mode' left an overlay,
   ;; which a collect or export buffer never has
   (:map embark-bug-reference-link-map
         "v" #'bug-reference-visit-topic
         ( :prefix ("b" . "browse")
           "b" #'bug-reference-visit-topic
           "o" #'bug-reference-browse)
         ( :prefix ("f" . "find")
           :desc "related" "r" #'find-related-items)
         ( :prefix
           ("c" . "convert")
           :desc "markdown link" "m" #'link-bug-reference->link-markdown
           :desc "org-mode link" "o" #'link-bug-reference->link-org-mode
           :desc "plain" "p" #'link-bug-reference->link-plain))

   (:map embark-rfc-number-map
         ( :prefix ("b" . "browse")
           :desc "rfc-mode" "b" #'browse-rfc-number-at-point
           :desc "browser" "o" #'search-rfc-number-online))

   (:map embark-timestamp-map
         "RET" #'show-timestamp-in-zones
         ( :prefix ("t" . "time zones")
           :desc "popup" "t" #'show-timestamp-in-zones
           :desc "buffer" "b" #'list-timestamp-in-zones))

   (:map
    embark-collect-mode-map
    :n "[" #'embark-previous-symbol
    :n "]" #'embark-next-symbol
    :n "TAB" #'embark-collect-outline-cycle
    :n "m" #'embark-select)

   (:map
    (embark-command-map embark-symbol-map)
    ( :after edebug
      ( :prefix ("D" . "debug")
        "f" #'edebug-instrument-symbol
        "F" #'edebug-remove-instrumentation)))

   ;; one key for "put this code at a shell prompt", whether it came from a
   ;; snippet or from a selection; "t" would shadow embark's transpose-regions
   (:map (embark-code-snippet-map embark-region-map)
         :desc "send to terminal" "T" #'send-to-terminal)

   (:map embark-region-map
         ;; plain `browse-url' on a region opens another instance of Emacs
         ( :prefix ("b" . "browse")
           :desc "default" "b" (cmd! (process-external-url
                                      (buffer-substring-no-properties
                                       (region-beginning) (region-end))))
           :desc "browser" "o" (cmd! (browse-url-externally
                                      (buffer-substring-no-properties
                                       (region-beginning) (region-end))))))

   (:map
    (embark-identifier-map
     embark-region-map
     embark-sentence-map
     embark-paragraph-map)
    ( :prefix
      ("x" . "text")
      ( :when (modulep! :custom writing)
        ( :prefix ("l" . "language")
          :desc "define" "d" #'define-it-at-point
          :desc "sdcv" "l" #'sdcv-search-pointer
          :desc "Merriam Webster" "m" #'mw-thesaurus-lookup-dwim
          :desc "wiktionary" "w" #'wiktionary-bro-dwim)
        ( :prefix ("g" . "translate")
          :desc "en->ru" "e" #'google-translate-query-translate-reverse
          :desc "ru->en" "r" #'google-translate-query-translate
          :desc "es->en" "s" #'google-translate-es->en
          :desc "en->es" "S" #'google-translate-en->es
          :desc "translate" "g" #'google-translate-at-point)))))

  (add-hook! 'embark-collect-mode-hook
    (defun visual-line-mode-off-h ()
      (visual-line-mode -1)))

  ;; don't ask when killing buffers
  (setopt embark-pre-action-hooks
          (cl-remove
           '(kill-buffer embark--confirm)
           embark-pre-action-hooks :test #'equal))

  (defadvice! embark-prev-next-recenter-a ()
    :after #'embark-previous-symbol
    :after #'embark-next-symbol
    (recenter)))

(use-package embark-consult
  :defer t)
