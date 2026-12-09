;;; tests/web-browsing/eww-tests.el --- web-browsing/autoload/eww.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'eww)
(require 'test-check)

(load-module-file "modules/web-browsing/autoload/eww.el")

(defconst eww-tests--label-gen
  (gen/fmap (lambda (parts) (apply #'concat parts))
            (gen/not-empty
             (gen/list (gen/elements '("a" "Link" " " "\n" "(" ")" "7" "~" "@" "(2) ~")))))
  "Link labels, with the characters the capture format itself uses.")

(defconst eww-tests--page-gen
  (gen/tuple (gen/elements '("" "intro "))
             (gen/list (gen/tuple eww-tests--label-gen
                                  (gen/elements '("https://a.example/" "https://b.example/x?y=1"))
                                  (gen/elements '(" " "prose\n" "two\nlines ")))))
  "A page as [LEAD LINKS]: LEAD text, then [LABEL URL PROSE] per link.")

(defun eww-tests--insert-page (page)
  "Insert PAGE; return each link as (START LABEL URL), in buffer order."
  (pcase-let ((`[,lead ,links] page))
    (insert lead)
    (mapcar (pcase-lambda (`[,label ,url ,prose])
              (let ((start (point)))
                (insert (propertize label 'shr-url url) prose)
                (list start label url)))
            links)))

(defun eww-tests--coordinates (pos)
  "Line, column and POS as the capture format writes them, counted by hand."
  (let* ((before (buffer-substring-no-properties (point-min) pos))
         (line-start (if-let* ((nl (string-match "\n[^\n]*\\'" before))) (1+ nl) 0)))
    (format "%d,%d (%d)" (1+ (cl-count ?\n before)) (- (length before) line-start) pos)))

(defun eww-tests--insert-links ()
  "Two shr links with surrounding prose; returns (start-a . start-b)."
  (insert "intro ")
  (let ((a (point)))
    (insert (propertize "Link A" 'shr-url "https://a.example/"))
    (insert "\nmiddle text\n")
    (let ((b (point)))
      (insert (propertize "Link B" 'shr-url "https://b.example/"))
      (insert " outro\n")
      (cons a b))))

(describe "eww--capture-url-on-page"
  (it "collects LABEL @ URL strings in buffer order"
    (with-temp-buffer
      (eww-tests--insert-links)
      (let ((links (eww--capture-url-on-page)))
        (expect (length links) :to-equal 2)
        (expect (nth 0 links) :to-match "Link A  @ https://a\\.example/")
        (expect (nth 1 links) :to-match "Link B  @ https://b\\.example/"))))

  (it "prepends line,column (point) coordinates when POSITION is non-nil"
    (with-temp-buffer
      (let ((starts (eww-tests--insert-links)))
        (let ((links (eww--capture-url-on-page t)))
          (expect (nth 0 links)
                  :to-match (format "(%d)[ \t]+~ Link A  @ https://a\\.example/"
                                    (car starts)))))))

  (it "writes line and column of each link, and labels on one line"
    (with-temp-buffer
      (insert "intro ")
      (insert (propertize "two\nlines" 'shr-url "https://a.example/"))
      (insert "\n  ")
      (insert (propertize "B" 'shr-url "https://b.example/"))
      (expect (mapcar #'substring-no-properties (eww--capture-url-on-page t))
              :to-equal '("1,6 (7)         ~ two lines  @ https://a.example/"
                          "3,2 (19)        ~ B  @ https://b.example/"))))

  (it "counts lines from the buffer start when the buffer is narrowed"
    (with-temp-buffer
      (insert "one\ntwo\n")
      (let ((start (point)))
        (insert "x " (propertize "L" 'shr-url "https://a.example/"))
        (narrow-to-region start (point-max))
        (expect (substring-no-properties (car (eww--capture-url-on-page t)))
                :to-match "\\`3,2 (11) "))))

  (it "lists every link, in order, with its coordinates, label and url"
    (tc/checking "capture" (:num-tests 60 :max-size 15)
        [page eww-tests--page-gen]
      (with-temp-buffer
        (let ((links (eww-tests--insert-page page)))
          (expect (mapcar #'substring-no-properties (eww--capture-url-on-page t))
                  :to-equal
                  (mapcar (pcase-lambda (`(,start ,label ,url))
                            (format "%-15s ~ %s  @ %s" (eww-tests--coordinates start)
                                    (string-replace "\n" " " label) url))
                          links))
          (expect (mapcar #'substring-no-properties (eww--capture-url-on-page))
                  :to-equal
                  (mapcar (pcase-lambda (`(,_ ,label ,url))
                            (format "%s  @ %s" (string-replace "\n" " " label) url))
                          links)))))))

(describe "eww-jump-to-url-on-page"
  (it "jumps to the selected link's position"
    (with-temp-buffer
      ;; fill first - eww-mode buffers are read-only
      (let ((starts (eww-tests--insert-links)))
        (delay-mode-hooks (eww-mode))
        (goto-char (point-min))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_prompt coll &rest _)
                     (seq-find (lambda (s) (string-match-p "Link B" s)) coll)))
                  ((symbol-function 'recenter) #'ignore))
          ;; ARG t = whole buffer, no window narrowing (batch has no window)
          (eww-jump-to-url-on-page t))
        (expect (point) :to-equal (cdr starts)))))

  (it "lands on a link whose label looks like the coordinates"
    (with-temp-buffer
      (insert "intro " (propertize "(2) ~" 'shr-url "https://a.example/"))
      (delay-mode-hooks (eww-mode))
      (goto-char (point-min))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt coll &rest _) (car coll)))
                ((symbol-function 'recenter) #'ignore))
        (eww-jump-to-url-on-page t))
      (expect (point) :to-equal 7)))

  (it "lands on the start of whichever link is picked"
    (tc/checking "jump" (:num-tests 60 :max-size 15)
        [page eww-tests--page-gen pick gen/nat]
      (with-temp-buffer
        (let ((links (eww-tests--insert-page page)))
          (delay-mode-hooks (eww-mode))
          (when links
            (let ((index (mod pick (length links))))
              (goto-char (point-min))
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (_prompt coll &rest _) (nth index coll)))
                        ((symbol-function 'recenter) #'ignore))
                (eww-jump-to-url-on-page t))
              (expect (point) :to-equal (car (nth index links)))))))))

  (it "offers only the visible links, and asks for a match among them"
    (with-temp-buffer
      (let ((starts (eww-tests--insert-links))
            asked recentered)
        (delay-mode-hooks (eww-mode))
        (goto-char (point-min))
        (cl-letf (((symbol-function 'window-start) (lambda (&rest _) (cdr starts)))
                  ((symbol-function 'window-end) (lambda (&rest _) (point-max)))
                  ((symbol-function 'completing-read)
                   (lambda (prompt coll predicate require-match &rest _)
                     (setq asked (list prompt (length coll) predicate require-match))
                     (car coll)))
                  ((symbol-function 'recenter) (lambda (&rest _) (setq recentered t))))
          (eww-jump-to-url-on-page))
        (expect asked :to-equal '("Jump to visible URL: " 1 nil t))
        (expect (point) :to-equal (cdr starts))
        (expect (buffer-narrowed-p) :to-be nil)
        (expect recentered :to-be t))))

  (it "names the whole page in the prompt under a prefix argument"
    (with-temp-buffer
      (eww-tests--insert-links)
      (delay-mode-hooks (eww-mode))
      (let (prompt)
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (p coll &rest _) (setq prompt p) (car coll)))
                  ((symbol-function 'recenter) #'ignore))
          (eww-jump-to-url-on-page t))
        (expect (substring-no-properties prompt) :to-equal "Jump to URL on the page: ")
        (expect (get-text-property 8 'face prompt) :to-be 'warning))))

  (it "does nothing outside eww"
    (with-temp-buffer
      (eww-tests--insert-links)
      (goto-char (point-min))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) (error "Should not ask"))))
        (eww-jump-to-url-on-page t))
      (expect (point) :to-equal 1))))

(describe "eww-copy-current-url"
  (it "copies the url and echoes it"
    (with-temp-buffer
      (setq-local eww-data '(:url "https://a.example/page"))
      (let (kill-ring kill-ring-yank-pointer echoed)
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (setq echoed (apply #'format-message fmt args)))))
          (eww-copy-current-url))
        (expect (car kill-ring) :to-equal "https://a.example/page")
        (expect echoed :to-equal "https://a.example/page"))))

  (it "echoes a url holding percent escapes as it is"
    (with-temp-buffer
      (setq-local eww-data '(:url "https://a.example/a%20b"))
      (let (kill-ring kill-ring-yank-pointer echoed)
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (setq echoed (apply #'format-message fmt args)))))
          (eww-copy-current-url))
        (expect (car kill-ring) :to-equal "https://a.example/a%20b")
        (expect echoed :to-equal "https://a.example/a%20b")))))

(describe "eww-open-in-other-window"
  (it "opens the url in a new eww buffer in the other window"
    (let (calls)
      (cl-letf (((symbol-function 'other-window-prefix)
                 (lambda () (push :other-window calls)))
                ((symbol-function 'eww)
                 (lambda (&rest args) (push (cons :eww args) calls))))
        (eww-open-in-other-window "https://a.example/"))
      (expect (reverse calls)
              :to-equal '(:other-window (:eww "https://a.example/" :new-buffer))))))

(defun eww-tests--font-step (command fonts height)
  "Run COMMAND with `shr-use-fonts' FONTS and shr-text at HEIGHT.
Return the new height, or the text-scale calls when FONTS is nil."
  (let ((saved (face-attribute 'shr-text :height nil))
        (shr-use-fonts fonts)
        scaled)
    (unwind-protect
        (progn
          (set-face-attribute 'shr-text nil :height height)
          (cl-letf (((symbol-function 'text-scale-increase)
                     (lambda (n) (push (list :increase n) scaled)))
                    ((symbol-function 'text-scale-decrease)
                     (lambda (n) (push (list :decrease n) scaled))))
            (funcall command))
          (if fonts (face-attribute 'shr-text :height nil) scaled))
      (set-face-attribute 'shr-text nil :height saved))))

(describe "eww font size commands"
  (it "grow and shrink the shr-text height by a tenth"
    (expect (eww-tests--font-step #'eww-increase-font-size t 1.2) :to-be-close-to 1.3 6)
    (expect (eww-tests--font-step #'eww-decrease-font-size t 1.2) :to-be-close-to 1.1 6))

  (it "start from 1.0 when the height is not a scale"
    (expect (eww-tests--font-step #'eww-increase-font-size t 'unspecified) :to-be-close-to 1.1 6)
    (expect (eww-tests--font-step #'eww-decrease-font-size t 'unspecified) :to-be-close-to 0.9 6))

  (it "scale the buffer text by half a step without shr fonts"
    (expect (eww-tests--font-step #'eww-increase-font-size nil 1.2)
            :to-equal '((:increase 0.5)))
    (expect (eww-tests--font-step #'eww-decrease-font-size nil 1.2)
            :to-equal '((:decrease 0.5))))

  (it "let a failed text scale increase pass"
    (cl-letf (((symbol-function 'text-scale-increase) (lambda (_) (error "No scale"))))
      (let ((shr-use-fonts nil))
        (expect (eww-increase-font-size) :not :to-throw)))))

(describe "eww--rename-buffer"
  (it "uses the page title when present"
    (with-temp-buffer
      (setq-local eww-data '(:title "Some Page" :url "https://x.example/"))
      (eww--rename-buffer)
      (expect (buffer-name) :to-match "\\*Some Page # eww\\*")))

  (it "falls back to the url for untitled pages"
    (with-temp-buffer
      (setq-local eww-data (list :title "" :url "https://y.example/"))
      (eww--rename-buffer)
      (expect (buffer-name) :to-match "\\*https://y\\.example/ # eww\\*")))

  (it "picks a free name when another buffer shows the same page"
    (let ((other (get-buffer-create "*Twice # eww*")))
      (unwind-protect
          (with-temp-buffer
            (setq-local eww-data '(:title "Twice" :url "https://x.example/"))
            (eww--rename-buffer)
            (expect (buffer-name) :to-equal "*Twice # eww*<2>"))
        (kill-buffer other)))))

(defun eww-tests--readable (setup)
  "Run `eww-make-readable-a' with npm and nbb stubbed; SETUP prepares the cache.
SETUP gets the work dir.  Return what the run did."
  (let* ((cache (make-temp-file "eww-tests-cache" t))
         (doom-cache-dir (file-name-as-directory (expand-file-name "deep/er" cache)))
         (work-dir (expand-file-name "readable/" doom-cache-dir))
         (user-emacs-directory test-config-root)
         commands read-in temp-files called)
    (unwind-protect
        (progn
          (funcall setup work-dir)
          (with-temp-buffer
            (insert "<head>skipped</head><p>page</p>")
            (goto-char 21)
            (let ((buffer (generate-new-buffer " *eww-tests-page*")))
              (with-current-buffer buffer
                (insert "old page")
                (setq buffer-read-only t))
              (unwind-protect
                  (cl-letf (((symbol-function 'executable-find)
                         (lambda (name &rest _) (concat "/bin/" name)))
                        ((symbol-function 'shell-command)
                         (lambda (command &rest _)
                           (push (cons command default-directory) commands)
                           (when (string-prefix-p "/bin/nbb " command)
                             (pcase-let ((`(,_ ,_ ,in ,out) (split-string command " ")))
                               (setq temp-files (list in out)
                                     read-in (with-temp-buffer
                                               (insert-file-contents in)
                                               (buffer-string)))
                               (with-temp-file out (insert "<p>readable</p>")))))))
                    (eww-make-readable-a
                     (lambda (&rest args)
                       (setq called (cons (buffer-string) (butlast args))))
                     'utf-8 "https://a.example/" 'document 21 buffer))
                (kill-buffer buffer))))
          (list :commands (reverse commands)
                :read-in read-in
                :called called
                :temp-left (seq-filter #'file-exists-p temp-files)
                :script (and (file-exists-p (expand-file-name "extract.cljs" work-dir))
                             (with-temp-buffer
                               (insert-file-contents (expand-file-name "extract.cljs" work-dir))
                               (buffer-string)))
                :files (and (file-directory-p work-dir)
                            (directory-files work-dir nil "\\`[^.]"))
                :work-dir work-dir))
      (delete-directory cache t))))

(describe "eww-make-readable-a"
  (it "installs nbb into the cache work dir on first use, then extracts"
    (let* ((run (eww-tests--readable #'ignore))
           (work-dir (plist-get run :work-dir))
           (commands (plist-get run :commands)))
      (expect (length commands) :to-equal 2)
      (expect (car commands)
              :to-equal (cons "/bin/npm install -g nbb && /bin/npm install" work-dir))
      (expect (car (cadr commands))
              :to-match (concat "\\`/bin/nbb " (regexp-quote (expand-file-name "extract.cljs" work-dir))
                                " [^ ]+\\.html [^ ]+\\.html\\'"))
      (expect (plist-get run :script)
              :to-equal (with-temp-buffer
                          (insert-file-contents
                           (expand-file-name "modules/web-browsing/readable/extract.cljs"
                                             test-config-root))
                          (buffer-string)))
      (expect (plist-get run :files) :to-equal '("extract.cljs" "package.json"))))

  (it "copies fresh assets over stale ones"
    (let ((run (eww-tests--readable
                (lambda (work-dir)
                  (make-directory work-dir t)
                  (with-temp-file (expand-file-name "extract.cljs" work-dir)
                    (insert "stale"))))))
      (expect (plist-get run :script) :not :to-equal "stale")
      (expect (length (plist-get run :commands)) :to-equal 2)))

  (it "skips the install once node_modules is there"
    (let ((run (eww-tests--readable
                (lambda (work-dir)
                  (make-directory (expand-file-name "node_modules" work-dir) t)))))
      (expect (length (plist-get run :commands)) :to-equal 1)
      (expect (car (car (plist-get run :commands))) :to-match "\\`/bin/nbb ")
      (expect (plist-get run :script) :to-be nil)))

  (it "feeds the page from point on and renders what comes back"
    (let ((run (eww-tests--readable #'ignore)))
      (expect (plist-get run :read-in) :to-equal "<p>page</p>")
      (expect (plist-get run :called)
              :to-equal '("<p>readable</p>" utf-8 "https://a.example/" document 21))
      (expect (plist-get run :temp-left) :to-be nil))))

(cl-defun eww-tests--sliced (spec alt flags &key (width 500) (height 100) multi animate
                                  (column 0) rescale)
  "Run `shr-put-sliced-image' on a graphic display with the image primitives stubbed.
WIDTH and HEIGHT size the image, MULTI is what `image-multi-frame-p'
answers, ANIMATE is `shr-image-animate', COLUMN where it inserts, RESCALE
replaces `shr-rescale-image'.  Return what it did."
  (let ((shr-image-animate animate)
        calls)
    (with-temp-buffer
      (insert (make-string column ?x))
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                ((symbol-function 'create-image)
                 (lambda (&rest args) (push (cons :create args) calls) '(image :made)))
                ((symbol-function 'shr-rescale-image)
                 (or rescale
                     (lambda (&rest args) (push (cons :rescale args) calls) '(image :rescaled))))
                ((symbol-function 'image-size)
                 (lambda (_image &optional pixels &rest _)
                   (and pixels (cons width height))))
                ((symbol-function 'default-font-height) (lambda (&rest _) 20))
                ((symbol-function 'insert-sliced-image)
                 (lambda (_image string area rows cols)
                   (push (list :slice string area rows cols) calls)
                   (insert string)))
                ((symbol-function 'image-multi-frame-p) (lambda (_) multi))
                ((symbol-function 'image-animate)
                 (lambda (&rest args) (push (cons :animate args) calls))))
        (let ((image (shr-put-sliced-image spec alt flags)))
          (list :image image
                :calls (reverse calls)
                :text (buffer-substring-no-properties (1+ column) (point-max))
                :size (get-text-property (1+ column) 'image-size)))))))

(describe "shr-put-sliced-image"
  (it "inserts the alt text, or nothing, on a text terminal"
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) nil)))
      (with-temp-buffer
        (expect (shr-put-sliced-image "DATA" "alt" nil) :to-be nil)
        (shr-put-sliced-image "DATA" nil nil)
        (expect (buffer-string) :to-equal "alt"))))

  (it "slices a rescaled image into rows a line high"
    (let ((run (eww-tests--sliced '("DATA" image/png) "alt" nil)))
      (expect (plist-get run :image) :to-equal '(image :rescaled))
      (expect (plist-get run :calls)
              :to-equal '((:rescale "DATA" image/png nil nil)
                          (:slice "alt" nil 5 1)))
      (expect (plist-get run :text) :to-equal "alt")))

  (it "rescales a bare blob of data the same way, and marks the full size"
    (let ((run (eww-tests--sliced "DATA" nil '((size . full)))))
      (expect (plist-get run :calls)
              :to-equal '((:rescale "DATA" nil nil nil) (:slice "*" nil 5 1)))
      (expect (plist-get run :size) :to-be 'full)))

  (it "keeps an original-size image as it is"
    (let ((run (eww-tests--sliced '("DATA" image/png) "alt" '((size . original)))))
      (expect (car (plist-get run :calls))
              :to-equal '(:create "DATA" nil t :ascent 100 :format image/png))
      (expect (plist-get run :size) :to-be 'original)))

  (it "creates an svg image without rescaling"
    (expect (car (plist-get (eww-tests--sliced '("<svg/>" image/svg+xml) "alt" nil) :calls))
            :to-equal '(:create "<svg/>" svg t :ascent 100)))

  (it "starts a wide image on its own line"
    (expect (plist-get (eww-tests--sliced "DATA" "alt" nil :column 1 :width 401) :text)
            :to-equal "\nalt")
    (expect (plist-get (eww-tests--sliced "DATA" "alt" nil :column 3 :width 400) :text)
            :to-equal "alt")
    (expect (plist-get (eww-tests--sliced "DATA" "alt" nil :column 0 :width 401) :text)
            :to-equal "alt"))

  (it "animates a multi-frame image with a delay when animation is on"
    (expect (car (last (plist-get (eww-tests--sliced "DATA" "alt" nil :animate t
                                                     :multi '(3 . 0.1))
                                  :calls)))
            :to-equal '(:animate (image :rescaled) nil 60))
    (expect (assq :animate (plist-get (eww-tests--sliced "DATA" "alt" nil :animate t
                                                         :multi '(3))
                                      :calls))
            :to-be nil)
    (expect (assq :animate (plist-get (eww-tests--sliced "DATA" "alt" nil :animate nil
                                                         :multi '(3 . 0.1))
                                      :calls))
            :to-be nil))

  (it "inserts nothing when the image cannot be decoded"
    (let ((run (eww-tests--sliced "DATA" "alt" nil
                                  :rescale (lambda (&rest _) (error "Bad image")))))
      (expect (plist-get run :image) :to-be nil)
      (expect (plist-get run :text) :to-equal ""))))

(describe "hn-discussion"
  (it "searches HN for URL, on the url attribute alone"
    (let (call)
      (cl-letf (((symbol-function 'consult-hn)
                 (lambda (&rest args) (setq call args))))
        (hn-discussion "https://example.com/post"))
      (expect call :to-equal '("https://example.com/post" :url-match t))))

  (it "reads the url as a command, so embark can inject its target"
    (expect (commandp 'hn-discussion) :to-be-truthy)
    (expect (interactive-form 'hn-discussion) :to-equal '(interactive "sURL: "))))

(describe "eww-hn-discussion"
  (it "searches HN for the page's url, on the url attribute alone"
    (with-temp-buffer
      (setq-local eww-data '(:url "https://example.com/post"))
      (let (call)
        (cl-letf (((symbol-function 'consult-hn)
                   (lambda (&rest args) (setq call args))))
          (eww-hn-discussion))
        (expect call :to-equal '("https://example.com/post" :url-match t)))))

  (it "refuses to search when the buffer shows no page"
    (with-temp-buffer
      (cl-letf (((symbol-function 'consult-hn) #'ignore))
        (expect (eww-hn-discussion) :to-throw 'user-error)))))

(defun eww-tests--eww-config-forms ()
  "Read the (use-package eww ...) :config forms out of web-browsing/config.el."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "modules/web-browsing/config.el" test-config-root))
    (let (form)
      (while (and (setq form (ignore-errors (read (current-buffer))))
                  (not (and (eq (car-safe form) 'use-package)
                            (eq (cadr form) 'eww)))))
      (expect form :to-be-truthy)
      (use-package-body-forms (cddr form) :config))))

(describe "eww :config"
  (it "gives every eww buffer variable-pitch prose and visual wrapping"
    (let ((eww-mode-hook nil)
          (eww-after-render-hook nil))
      (eval `(progn ,@(eww-tests--eww-config-forms)) t)
      (expect (memq 'variable-pitch-mode eww-mode-hook) :to-be-truthy)
      (expect (memq 'visual-line-mode eww-mode-hook) :to-be-truthy)))

  (it "binds the HN search under the localleader"
    (expect (cl-search '("h" function eww-hn-discussion)
                       (flatten-tree (eww-tests--eww-config-forms))
                       :test #'equal)
            :to-be-truthy)))

(describe "eww readable-by-default"
  ;; run the real :config against the real built-in eww, so a future
  ;; eww-readable-urls format change breaks here and not at browse time
  (before-all
    (eval `(progn ,@(eww-tests--eww-config-forms)) t))

  (it "makes eww render any url readable"
    (expect (eww-default-readable-p "https://anything.example/some/page")
            :to-be-truthy))

  (it "keeps the (REGEXP . nil) opt-out lane working"
    (let ((eww-readable-urls (cons '("\\`https://opt\\.out/" . nil)
                                   eww-readable-urls)))
      (expect (eww-default-readable-p "https://opt.out/page") :to-be nil)
      (expect (eww-default-readable-p "https://still.example/page")
              :to-be-truthy))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
