;;; tests/lua/lua-tests.el --- lua/autoload/lua.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)

(load-module-file "modules/lua/autoload/lua.el")

(defvar lua-tests--last-cmd nil
  "Shell command captured from the last stubbed installer run.")

(defvar lua-tests--calls nil
  "Plist of the stubbed calls the last installer run made.")

(defun lua-tests--run (fn present arg)
  "Call installer FN with executable-find -> PRESENT and prefix ARG.
Records the shelled command in `lua-tests--last-cmd' and every stubbed
call in `lua-tests--calls'."
  (setq lua-tests--last-cmd nil
        lua-tests--calls nil)
  (cl-letf (((symbol-function 'executable-find)
             (lambda (name &rest _)
               (setq lua-tests--calls (plist-put lua-tests--calls :found name))
               present))
            ((symbol-function 'start-process-shell-command)
             (lambda (name buf cmd)
               (setq lua-tests--last-cmd cmd
                     lua-tests--calls (plist-put (plist-put lua-tests--calls :name name)
                                                 :buffer buf))
               nil))
            ((symbol-function 'pop-to-buffer)
             (lambda (buf &rest _)
               (setq lua-tests--calls (plist-put lua-tests--calls :popped buf)))))
    (funcall fn arg)))

(describe "fennel toolchain installers"
  (it "errors when antifennel present and no prefix"
    (expect (lua-tests--run #'antifennel-install t nil) :to-throw 'user-error))

  (it "installs antifennel when absent"
    (lua-tests--run #'antifennel-install nil nil)
    (expect lua-tests--last-cmd :to-match "git clone")
    (expect lua-tests--last-cmd :to-match "make install PREFIX=\\$HOME/\\.local"))

  ;; Regression: doom.d's antifennel command ended in a dangling "&&" (its
  ;; cleanup rm was commented out, leaving a broken shell invocation).
  (it "does not leave a trailing && in the antifennel command"
    (lua-tests--run #'antifennel-install nil nil)
    (expect lua-tests--last-cmd :not :to-match "&&[[:space:]]*$"))

  (it "reinstalls antifennel with a prefix even when present"
    (lua-tests--run #'antifennel-install t t)
    (expect lua-tests--last-cmd :to-match "git clone"))

  (it "errors when fnlfmt present and no prefix"
    (expect (lua-tests--run #'fennel-fnlfmt-install t nil) :to-throw 'user-error))

  (it "installs fnlfmt when absent, cleaning up its clone"
    (lua-tests--run #'fennel-fnlfmt-install nil nil)
    (expect lua-tests--last-cmd :to-match "rm -rf /tmp/fnlfmt$"))

  (it "errors when fennel-ls present and no prefix"
    (expect (lua-tests--run #'fennel-lsp-server-install t nil) :to-throw 'user-error))

  (it "installs fennel-ls when absent"
    (lua-tests--run #'fennel-lsp-server-install nil nil)
    (expect lua-tests--last-cmd :to-match "git clone .*fennel-ls")))

(describe "fennel installer commands"
  (it "runs the full antifennel build, keeping the clone"
    (lua-tests--run #'antifennel-install nil nil)
    (expect lua-tests--last-cmd :to-equal
            (concat "rm -rf /tmp/antifennel &&"
                    "git clone https://git.sr.ht/~technomancy/antifennel /tmp/antifennel &&"
                    "cd /tmp/antifennel && make && make install PREFIX=$HOME/.local"))
    (expect lua-tests--calls :to-equal
            '(:found "antifennel" :name "Clone and install antifennel"
              :buffer "install antifennel" :popped "install antifennel")))

  (it "runs the full fnlfmt build and removes the clone"
    (lua-tests--run #'fennel-fnlfmt-install nil nil)
    (expect lua-tests--last-cmd :to-equal
            (concat "rm -rf /tmp/fnlfmt &&"
                    "git clone https://git.sr.ht/~technomancy/fnlfmt /tmp/fnlfmt &&"
                    "cd /tmp/fnlfmt && make && make install PREFIX=$HOME/.local &&"
                    "rm -rf /tmp/fnlfmt"))
    (expect lua-tests--calls :to-equal
            '(:found "fnlfmt" :name "Clone and install fnlfmt"
              :buffer "install fnlfmt" :popped "install fnlfmt")))

  (it "runs the full fennel-ls build and removes the clone"
    (lua-tests--run #'fennel-lsp-server-install nil nil)
    (expect lua-tests--last-cmd :to-equal
            (concat "rm -rf /tmp/fennel-ls &&"
                    "git clone https://git.sr.ht/~xerool/fennel-ls /tmp/fennel-ls &&"
                    "cd /tmp/fennel-ls && make && make install PREFIX=$HOME/.local &&"
                    "rm -rf /tmp/fennel-ls"))
    (expect lua-tests--calls :to-equal
            '(:found "fennel-ls" :name "Clone and install fennel-ls"
              :buffer "install fennel-ls" :popped "install fennel-ls"))))

(describe "friar drop"
  ;; friar was an AwesomeWM (Linux) fennel REPL; nothing should resurrect its
  ;; awesomewm-repl alias here.
  (it "leaves no awesomewm-repl alias behind"
    (expect (fboundp 'awesomewm-repl) :to-be nil)))
