;;; tests/web-browsing/browser-tests.el --- web-browsing/autoload/browser.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)
(require 'spec-test)
(require 'org)
(require 'json)

(load-module-file "modules/web-browsing/autoload/browser.el")

;; the tab records browser-get-tabs reads from JXA's JSON.stringify
(s/def :browser-tab/windowIndex natnump)
(s/def :browser-tab/tabIndex natnump)
(s/def :browser-tab/url stringp)
(s/def :browser-tab/title stringp)
(s/def :browser-tab/active '(t :json-false))
(s/def :browser/tab
  (s/keys :req-un [:browser-tab/windowIndex :browser-tab/tabIndex
                   :browser-tab/url :browser-tab/title :browser-tab/active]))
(s/def :browser/tabs (s/coll-of :browser/tab :kind vectorp))

;; the page record browser-active-tab->eww reads
(s/def :browser-page/content stringp)
(s/def :browser/page
  (s/keys :req-un [:browser-tab/url :browser-tab/title :browser-page/content]))

(defconst browser-tests-tabs-json
  (concat "[{\"windowIndex\":1,\"tabIndex\":1,\"url\":\"https://a.example\","
          "\"title\":\"(3) Tab A\",\"active\":false},"
          "{\"windowIndex\":1,\"tabIndex\":2,\"url\":\"https://b.example\","
          "\"title\":\"Tab B\",\"active\":true},"
          "{\"windowIndex\":2,\"tabIndex\":1,\"url\":\"https://c.example\","
          "\"title\":\"Tab C\",\"active\":false}]")
  "Recorded shape of the JXA tab listing.")

(defun browser-tests-tabs ()
  "Parse `browser-tests-tabs-json' the way `browser-get-tabs' does."
  (let ((json-object-type 'plist))
    (json-read-from-string browser-tests-tabs-json)))

(defmacro browser-tests-with-system (system &rest body)
  "Run BODY with doom's :system feature reporting SYSTEM."
  (declare (indent 1))
  `(cl-letf (((get :system 'subfeatures) ,system))
     ,@body))

(defconst browser-tests-tab-gen
  (gen/hash-map :windowIndex (gen/choose 1 9)
                :tabIndex (gen/choose 1 40)
                :url (gen/fmap (lambda (s) (concat "https://" s ".example/"))
                               gen/string-alphanumeric)
                :title gen/string-ascii
                :active (gen/elements '(t :json-false)))
  "Tab records as JXA reports them.")

(describe "the JXA tab listing"
  (it "conforms to the tab spec"
    (expect (browser-tests-tabs) :to-conform-to :browser/tabs))
  (it "is what the generator draws"
    (tc/checking "tab gen" (:num-tests 30 :max-size 10) [tab browser-tests-tab-gen]
      (expect tab :to-conform-to :browser/tab))))

(describe "run-jxa"
  (it "refuses to run off macOS"
    (let ((system-type 'gnu/linux))
      (expect (run-jxa "1") :to-throw 'user-error)))

  (it "runs osascript in JavaScript mode and returns the non-empty lines"
    (let ((system-type 'darwin) seen dest)
      (cl-letf (((symbol-function 'executable-find)
                 (lambda (p &rest _) (concat "/usr/bin/" p)))
                ((symbol-function 'call-process)
                 (lambda (prog in out disp &rest args)
                   (setq seen (append (list prog in disp) args) dest out)
                   (with-current-buffer (car out) (insert "one\n\ntwo\n"))
                   0)))
        (expect (run-jxa "SCRIPT") :to-equal '("one" "two"))
        (expect seen :to-equal
                '("/usr/bin/osascript" nil nil "-l" "JavaScript" "-e" "SCRIPT"))
        (expect (cadr dest) :to-be t))))

  (it "returns nil and reports the exit code and output on failure"
    (let ((system-type 'darwin) msg)
      (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) "osascript"))
                ((symbol-function 'call-process)
                 (lambda (_prog _in out &rest _)
                   (with-current-buffer (car out) (insert "boom"))
                   1))
                ((symbol-function 'message)
                 (lambda (&rest args) (setq msg (apply #'format args)))))
        (expect (run-jxa "SCRIPT") :to-be nil)
        (expect msg :to-equal "JXA Error (exit code 1): boom"))))

  (it "returns the lines osascript printed"
    (let ((system-type 'darwin))
      (tc/checking "lines round trip" (:num-tests 50 :max-size 10)
          [lines (gen/list (gen/not-empty gen/string-ascii))
           trailing gen/boolean]
        (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) "osascript"))
                  ((symbol-function 'call-process)
                   (lambda (_prog _in out &rest _)
                     (with-current-buffer (car out)
                       (insert (string-join lines "\n") (if trailing "\n" "")))
                     0)))
          (expect (run-jxa "S") :to-equal lines))))))

(describe "browser-find-default"
  (it "refuses to run off macOS"
    (let ((system-type 'gnu/linux))
      (expect (browser-find-default) :to-throw 'user-error)))

  (it "needs jq"
    (let ((system-type 'darwin))
      (cl-letf (((symbol-function 'executable-find)
                 (lambda (p &rest _) (unless (equal p "jq") "/usr/bin/x"))))
        (expect (browser-find-default) :to-throw 'user-error))))

  (it "asks Finder for the app that handles https, trimmed"
    (let ((system-type 'darwin) cmd)
      (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) "/usr/bin/jq"))
                ((symbol-function 'shell-command-to-string)
                 (lambda (c) (setq cmd c) "Brave Browser.app\n")))
        (expect (browser-find-default) :to-equal "Brave Browser.app")
        (expect cmd :to-match "\\`osascript -e .*Finder.*application file id")
        (expect cmd :to-match "plutil -convert json .*launchservices\\.secure\\.plist")
        (expect cmd :to-match "| jq -r .*LSHandlerURLScheme==\"https\".*LSHandlerRoleAll")))))

(describe "browser-get-tabs"
  (it "lists the default browser's tabs as plists"
    (let (script)
      (cl-letf (((symbol-function 'browser-find-default) (lambda () "Brave Browser"))
                ((symbol-function 'run-jxa)
                 (lambda (s) (setq script s) (list browser-tests-tabs-json))))
        (let ((tabs (browser-get-tabs)))
          (expect tabs :to-conform-to :browser/tabs)
          (expect (plist-get (aref tabs 1) :url) :to-equal "https://b.example")
          (expect (plist-get (aref tabs 1) :active) :to-be t))
        (expect script :to-match "Application(\"Brave Browser\")")
        (expect script :to-match "JSON\\.stringify(tabsInfo)"))))

  (it "returns nil when JXA fails"
    (cl-letf (((symbol-function 'browser-find-default) (lambda () "Brave Browser"))
              ((symbol-function 'run-jxa) #'ignore))
      (expect (browser-get-tabs) :to-be nil))))

(describe "browser-activate-tab"
  (it "runs a script that raises the given window and tab"
    (let (script)
      (cl-letf (((symbol-function 'browser-find-default) (lambda () "Brave Browser"))
                ((symbol-function 'run-jxa) (lambda (s) (setq script s) '("ok"))))
        (expect (browser-activate-tab "2" "5") :to-equal '("ok"))
        (expect script :to-match "Application('Brave Browser')")
        (expect script :to-match "const winIndex = 2;")
        (expect script :to-match "const tabIndex = 5;")))))

(describe "browser--goto-tab-completing-fn"
  :var* ((coll '(("https://a.example\tTab A\t#window:1 #tab:2"
                  . (:windowIndex 1 :tabIndex 2 :url "https://a.example"
                     :title "Tab A" :active t))
                 ("https://b.example\tTab B\t#window:1 #tab:3"
                  . (:windowIndex 1 :tabIndex 3 :url "https://b.example"
                     :title "Tab B" :active nil)))))

  (it "completes over the row strings"
    (let ((table (browser--goto-tab-completing-fn coll)))
      (expect (funcall table "" nil t)
              :to-have-same-items-as (mapcar #'car coll))
      (expect (funcall table "https://b" nil t)
              :to-equal (list (car (nth 1 coll))))))

  (it "returns url-category metadata with a tab/url annotation"
    (let* ((table (browser--goto-tab-completing-fn coll))
           (md (funcall table "" nil 'metadata))
           ;; entries are (KEY . CLOSURE) - the closure is spliced in
           (ann (cdr (assq 'annotation-function (cdr md))))
           (text (funcall ann (caar coll))))
      (expect (car md) :to-be 'metadata)
      (expect (alist-get 'category (cdr md)) :to-equal 'url)
      (expect text :to-equal "\n\t2 https://a.example")
      (expect (get-text-property 3 'face text) :to-be 'completions-annotations)))

  (it "keeps rows in given order via display-sort-function"
    (let* ((table (browser--goto-tab-completing-fn coll))
           (md (funcall table "" nil 'metadata))
           (sort-fn (cdr (assq 'display-sort-function (cdr md)))))
      (expect (funcall sort-fn '("z" "a")) :to-equal '("z" "a")))))

(defun browser-tests-goto (tabs pick)
  "Run `browser-goto-tab' over TABS, choosing the row PICK selects.
Return (PROMPT ROWS ACTIVATED)."
  (let (prompt rows activated)
    (cl-letf (((symbol-function 'browser-get-tabs) (lambda () tabs))
              ((symbol-function 'completing-read)
               (lambda (p table &rest _)
                 (setq prompt p rows (funcall table "" nil t))
                 (funcall pick rows)))
              ((symbol-function 'browser-activate-tab)
               (lambda (w tab) (setq activated (list w tab)))))
      (browser-goto-tab))
    (list prompt rows activated)))

(describe "browser-goto-tab"
  (it "offers the last tab first and activates the chosen one"
    (pcase-let ((`(,prompt ,rows ,activated)
                 (browser-tests-goto (browser-tests-tabs)
                                     (lambda (rows) (nth 1 rows)))))
      (expect prompt :to-equal "Browser tab: ")
      (expect (mapcar #'substring-no-properties rows)
              :to-equal '("https://c.example\tTab C\t#window:2 #tab:1"
                          "https://b.example\tTab B\t#window:1 #tab:2"
                          "https://a.example\t(3) Tab A\t#window:1 #tab:1"))
      (expect activated :to-equal '("1" "2"))))

  (it "hides the title and the window/tab tag of a row"
    (pcase-let* ((`(,_ ,rows ,_) (browser-tests-goto (browser-tests-tabs) #'car))
                 (row (car rows)))
      (expect (get-text-property 0 'invisible row) :to-be nil)
      (expect (get-text-property (string-search "Tab C" row) 'invisible row) :to-be t)
      (expect (get-text-property (string-search "#window" row) 'invisible row) :to-be t)))

  (it "activates the window and tab of whichever row is chosen"
    (tc/checking "goto any tab" (:num-tests 50 :max-size 10)
        [tabs (gen/not-empty (gen/vector browser-tests-tab-gen))
         i gen/nat]
      (let* ((n (mod i (length tabs)))
             (tab (aref (reverse tabs) n)))
        (expect (nth 2 (browser-tests-goto tabs (lambda (rows) (nth n rows))))
                :to-equal (list (number-to-string (plist-get tab :windowIndex))
                                (number-to-string (plist-get tab :tabIndex))))))))

(describe "browser--get-active-tab"
  (it "picks the tab JXA reports active"
    (cl-letf (((symbol-function 'browser-get-tabs) #'browser-tests-tabs))
      (expect (plist-get (browser--get-active-tab) :url) :to-equal "https://b.example")))

  (it "returns nil when no tab is active"
    (cl-letf (((symbol-function 'browser-get-tabs)
               (lambda () (vector '(:url "x" :active :json-false)))))
      (expect (browser--get-active-tab) :to-be nil))))

(defun browser-tests-insert-link (mode tab &optional text region)
  "Insert the link of TAB in a buffer in MODE holding TEXT.
REGION, a (BEG . END) pair, is made the active region first."
  (with-temp-buffer
    (if (eq mode 'org-mode) (org-mode) (setq major-mode mode))
    (insert (or text ""))
    (let ((transient-mark-mode t))
      (when region
        (goto-char (car region))
        (set-mark (car region))
        (goto-char (cdr region))
        (activate-mark))
      (cl-letf (((symbol-function 'browser--get-active-tab) (lambda () tab)))
        (browser-tests-with-system '(macos bsd)
          (browser-insert-link-from-active-tab))))
    (buffer-string)))

(describe "browser-insert-link-from-active-tab"
  :var ((tab '(:url "https://b.example" :title "(3) Tab B" :active t)))

  (it "inserts an org link without the unread-count prefix"
    (expect (browser-tests-insert-link 'org-mode tab)
            :to-equal "[[https://b.example][Tab B]]"))

  (it "inserts a markdown link in markdown"
    (expect (browser-tests-insert-link 'markdown-mode tab)
            :to-equal "[Tab B](https://b.example)"))

  (it "inserts the bare url in eca chats and other modes"
    ;; eca-chat-mode derives from markdown-mode by default
    (cl-letf (((get 'eca-chat-mode 'derived-mode-parent) 'markdown-mode))
      (expect (browser-tests-insert-link 'eca-chat-mode tab) :to-equal "https://b.example"))
    (expect (browser-tests-insert-link 'fundamental-mode tab) :to-equal "https://b.example"))

  (it "turns the active region into the link text"
    (expect (browser-tests-insert-link 'org-mode tab "see here now" '(5 . 9))
            :to-equal "see [[https://b.example][here]] now"))

  (it "inserts nothing without an active tab"
    (expect (browser-tests-insert-link 'org-mode nil "x") :to-equal "x"))

  (it "strips only a leading (N) count from the title"
    (tc/checking "title prefix" (:num-tests 100 :max-size 20)
        [n gen/nat
         title (gen/fmap (lambda (s) (concat "T" s)) gen/string-alphanumeric)
         prefixed gen/boolean]
      (let ((raw (if prefixed (format "(%d) %s" n title) title)))
        (expect (browser-tests-insert-link 'org-mode (list :url "u" :title raw))
                :to-equal (format "[[u][%s]]" title)))))

  (describe "on Linux"
    (it "inserts and prints the url it copies from the browser"
      (with-temp-buffer
        (let (kill-ring kill-ring-yank-pointer)
          (kill-new "older")
          (cl-letf (((symbol-function 'browser-copy-tab-link)
                     (lambda () (kill-new "https://l.example"))))
            (expect (with-output-to-string
                      (browser-tests-with-system '(linux)
                        (browser-insert-link-from-active-tab)))
                    :to-equal "\n\"https://l.example\"\n")))
        (expect (buffer-string) :to-equal "https://l.example")))

    (it "leaves org buffers to org-cliplink"
      (with-temp-buffer
        (org-mode)
        (let (kill-ring kill-ring-yank-pointer cliplinked (standard-output #'ignore))
          (cl-letf (((symbol-function 'browser-copy-tab-link)
                     (lambda () (kill-new "https://l.example")))
                    ((symbol-function 'org-cliplink) (lambda () (setq cliplinked t))))
            (browser-tests-with-system '(linux)
              (browser-insert-link-from-active-tab)))
          (expect cliplinked :to-be t)
          (expect (buffer-string) :to-equal ""))))

    (it "inserts the url in org buffers without org-cliplink"
      (with-temp-buffer
        (org-mode)
        (let (kill-ring kill-ring-yank-pointer (standard-output #'ignore))
          (cl-letf (((symbol-function 'browser-copy-tab-link)
                     (lambda () (kill-new "https://l.example")))
                    ((symbol-function 'org-cliplink) nil))
            (browser-tests-with-system '(linux)
              (browser-insert-link-from-active-tab))))
        (expect (buffer-string) :to-equal "https://l.example")))))

(describe "browser-get-default"
  (it "reads the default browser's class from xdg-settings"
    (let (cmd)
      (cl-letf (((symbol-function 'executable-find)
                 (lambda (p &rest _) (concat "/usr/bin/" p)))
                ((symbol-function 'shell-command-to-string)
                 (lambda (c) (setq cmd c) "brave-browser.desktop\n")))
        (browser-tests-with-system '(linux)
          (expect (browser-get-default) :to-equal "brave-browser"))
        (expect cmd :to-equal "/usr/bin/xdg-settings get default-web-browser"))))

  (it "fails without xdg-settings"
    (cl-letf (((symbol-function 'executable-find) #'ignore))
      (browser-tests-with-system '(linux)
        (expect (browser-get-default) :to-throw 'user-error))))

  (it "fails off Linux"
    (browser-tests-with-system '(macos bsd)
      (expect (browser-get-default) :to-throw 'user-error))))

(describe "browser-copy-tab-link"
  (it "copies and prints the active tab's url on macOS"
    (let (kill-ring kill-ring-yank-pointer)
      (cl-letf (((symbol-function 'browser--get-active-tab)
                 (lambda () '(:url "https://b.example" :active t))))
        (browser-tests-with-system '(macos bsd)
          (expect (with-output-to-string
                    (expect (browser-copy-tab-link) :to-equal "https://b.example"))
                  :to-equal "\n\"https://b.example\"\n")))
      (expect (car kill-ring) :to-equal "https://b.example")))

  (it "copies nothing on macOS without an active tab"
    (let (kill-ring kill-ring-yank-pointer)
      (cl-letf (((symbol-function 'browser--get-active-tab) #'ignore))
        (browser-tests-with-system '(macos bsd)
          (expect (browser-copy-tab-link) :to-be nil)))
      (expect kill-ring :to-be nil)))

  (it "drives the browser's address bar with xdotool on Linux"
    (let (kill-ring kill-ring-yank-pointer call xclip)
      (cl-letf (((symbol-function 'browser-get-default) (lambda () "firefox"))
                ((symbol-function 'executable-find)
                 (lambda (p &rest _) (concat "/usr/bin/" p)))
                ((symbol-function 'call-process)
                 (lambda (&rest args) (setq call args) 0))
                ((symbol-function 'shell-command-to-string)
                 (lambda (c) (setq xclip c) "https://l.example")))
        (browser-tests-with-system '(linux)
          (expect (browser-copy-tab-link) :to-equal "https://l.example")))
      (expect (car kill-ring) :to-equal "https://l.example")
      (expect xclip :to-equal "xclip -o")
      (expect (seq-take call 2) :to-equal '("/bin/sh" nil))
      (expect (nthcdr 3 (butlast call)) :to-equal '(nil "-c"))
      (let ((script (car (last call))))
        (expect script :to-match "\\`cur_win_id=$(/usr/bin/xdotool getactivewindow);")
        (expect script :to-match "/usr/bin/xdotool search --onlyvisible --class firefox search --role browser windowactivate --sync key --clearmodifiers ctrl\\+l keyup ctrl\\+l; ")
        (expect script :to-match "/usr/bin/xdotool key --clearmodifiers ctrl\\+c sleep 0\\.2 keyup ctrl\\+c keyup shift; ")
        (expect script :to-match "/usr/bin/xdotool windowactivate \\$cur_win_id\\'"))))

  (it "copies nothing on Linux without xdotool"
    (let (kill-ring kill-ring-yank-pointer called)
      (cl-letf (((symbol-function 'browser-get-default) (lambda () "firefox"))
                ((symbol-function 'executable-find) #'ignore)
                ((symbol-function 'call-process) (lambda (&rest _) (setq called t))))
        (browser-tests-with-system '(linux)
          (expect (browser-copy-tab-link) :to-be nil)))
      (expect called :to-be nil))))

(describe "browser-active-tab->eww"
  (it "opens the active tab's html in eww from a temp file it then deletes"
    (let* ((tmp (file-name-as-directory (file-truename temporary-file-directory)))
           (real-delete (symbol-function 'delete-file))
           script opened html deleted)
      (cl-letf (((symbol-function 'browser-find-default) (lambda () "Brave Browser"))
                ((symbol-function 'run-jxa)
                 (lambda (s)
                   (setq script s)
                   (list (json-encode '(:url "https://b.example" :title "B"
                                        :content "<html>hi</html>")))))
                ((symbol-function 'eww-open-file)
                 (lambda (f)
                   (setq opened f
                         html (with-temp-buffer (insert-file-contents f) (buffer-string)))))
                ((symbol-function 'delete-file)
                 (lambda (f &rest _)
                   (unless (string-prefix-p tmp (file-truename f))
                     (error "Refusing to delete %s" f))
                   (setq deleted f)
                   (funcall real-delete f))))
        (browser-active-tab->eww))
      (expect script :to-match "Application(\"Brave Browser\")")
      (expect script :to-match "document\\.documentElement\\.outerHTML")
      (expect html :to-equal "<html>hi</html>")
      (expect opened :to-match "/eww-[^/]*\\.html\\'")
      (expect deleted :to-equal opened)
      (expect (file-exists-p opened) :to-be nil)))

  (it "opens nothing when the page has no content"
    (let (opened)
      (cl-letf (((symbol-function 'browser-find-default) (lambda () "Brave Browser"))
                ((symbol-function 'run-jxa)
                 (lambda (_) (list (json-encode '(:url "u" :title "t")))))
                ((symbol-function 'eww-open-file) (lambda (f) (setq opened f))))
        (browser-active-tab->eww))
      (expect opened :to-be nil))))

(describe "browser-tab-act"
  (it "acts with embark on the active tab's url"
    (let (acted)
      (cl-letf (((symbol-function 'browser-copy-tab-link) (lambda () "https://b.example"))
                ((symbol-function 'embark-ephemeral-act) (lambda (x) (setq acted x))))
        (browser-tab-act))
      (expect acted :to-equal "https://b.example"))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
